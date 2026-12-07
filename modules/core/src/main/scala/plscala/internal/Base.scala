package plscala.internal

import plscala.*

import scala.quoted.*

/** Shared helpers for the translator: errors, Scala-to-SQL type mapping, table metadata. */
private[plscala] trait Base:
  val q: Quotes
  given Quotes = q
  import q.reflect.*

  // ---------------------------------------------------------------------------------------------
  // Errors

  final class TranslationError(val msg: String, val pos: Option[Position]) extends Exception(msg)

  def fail(msg: String, at: Tree | Null): Nothing = throw TranslationError(msg, Option(at).map(_.nn.pos))
  def failNoPos(msg: String): Nothing = throw TranslationError(msg, None)

  def show(t: Tree): String =
    try t.show(using Printer.TreeShortCode)
    catch case scala.util.control.NonFatal(_) => t.toString

  // ---------------------------------------------------------------------------------------------
  // Scalar types

  /** A Scala type stored as one SQL value. `valueType` excludes the `Option`. `mapped` is the [[Mapped]] instance
    * converting `valueType` from/to the representation of `kind`.
    */
  final case class ScalarInfo(kind: ScalarKind, nullable: Boolean, valueType: TypeRepr, mapped: Option[Term]):
    def sqlType: String = kind.sqlName
    def asNullable: ScalarInfo = copy(nullable = true)
    def nonNull: ScalarInfo = copy(nullable = false)
    def scalaType: TypeRepr = if nullable then TypeRepr.of[Option].appliedTo(valueType) else valueType

  private lazy val builtins: List[(TypeRepr, ScalarKind)] = List(
    TypeRepr.of[Int] -> ScalarKind.Int4,
    TypeRepr.of[Long] -> ScalarKind.Int8,
    TypeRepr.of[Short] -> ScalarKind.Int2,
    TypeRepr.of[Double] -> ScalarKind.Float8,
    TypeRepr.of[Float] -> ScalarKind.Float4,
    TypeRepr.of[Boolean] -> ScalarKind.Bool,
    TypeRepr.of[String] -> ScalarKind.Text,
    TypeRepr.of[BigDecimal] -> ScalarKind.Numeric,
    TypeRepr.of[java.util.UUID] -> ScalarKind.Uuid,
    TypeRepr.of[java.time.LocalDate] -> ScalarKind.Date,
    TypeRepr.of[java.time.LocalTime] -> ScalarKind.Time,
    TypeRepr.of[java.time.LocalDateTime] -> ScalarKind.Timestamp,
    TypeRepr.of[java.time.OffsetDateTime] -> ScalarKind.Timestamptz,
    TypeRepr.of[Array[Byte]] -> ScalarKind.Bytea
  )

  def normalize(t: TypeRepr): TypeRepr =
    val w = t.widenTermRefByName.widen
    namedTupleForm(w).getOrElse(w.dealias.simplified match
      case ByNameType(u) => normalize(u)
      case other => other)

  // ---------------------------------------------------------------------------------------------
  // Named tuples

  private def isNamedTupleCon(tc: TypeRepr): Boolean =
    val sym = tc.typeSymbol
    sym.name == "NamedTuple" && sym.maybeOwner.fullName.startsWith("scala.NamedTuple")

  /** `t` as `NamedTuple[N, V]`, looking through type aliases. */
  private def namedTupleForm(t: TypeRepr): Option[TypeRepr] = t match
    case AppliedType(tc, List(_, _)) if isNamedTupleCon(tc) => Some(t)
    case _ =>
      val d = t.dealias
      if d == t then None
      else
        d match
          case AppliedType(tc, List(_, _)) if isNamedTupleCon(tc) => Some(d)
          case _ => None

  /** Element types of a tuple type (`(A, B)` or `A *: B *: EmptyTuple`). */
  def tupleElems(t0: TypeRepr): List[TypeRepr] =
    val t = t0.widenTermRefByName.dealias
    t match
      case AppliedType(tc, args) if tc.typeSymbol.fullName.matches("scala\\.Tuple[0-9]+") => args
      case AppliedType(tc, List(h, tl)) if tc.typeSymbol.name == "*:" => h :: tupleElems(tl)
      case _ if t =:= TypeRepr.of[EmptyTuple] => Nil
      case other => failNoPos(s"Expected a tuple type, found ${other.show}")

  /** Field names and types of a named tuple type. */
  def namedTupleParts(t: TypeRepr): Option[(List[String], List[TypeRepr])] =
    namedTupleForm(t.widenTermRefByName.widen).map {
      case AppliedType(_, List(names, values)) =>
        val ns = tupleElems(names).map {
          case ConstantType(StringConstant(n)) => n
          case other => failNoPos(s"Unexpected named tuple name ${other.show}")
        }
        (ns, tupleElems(values))
      case other => failNoPos(s"Unexpected named tuple ${other.show}")
    }

  def isNamedTupleType(t: TypeRepr): Boolean = namedTupleParts(t).isDefined

  def tupleType(types: List[TypeRepr]): TypeRepr =
    if types.isEmpty then TypeRepr.of[EmptyTuple]
    else if types.size <= 22 then defn.TupleClass(types.size).typeRef.appliedTo(types)
    else types.foldRight(TypeRepr.of[EmptyTuple])((h, tl) => TypeRepr.of[*:].appliedTo(List(h, tl)))

  def namedTupleType(names: List[String], types: List[TypeRepr]): TypeRepr =
    TypeRepr.of[NamedTuple.NamedTuple].appliedTo(
      List(tupleType(names.map(n => ConstantType(StringConstant(n)))), tupleType(types))
    )

  def builtinKind(t0: TypeRepr): Option[ScalarKind] =
    val t = normalize(t0)
    if t =:= TypeRepr.of[Nothing] || t =:= TypeRepr.of[Null] then None
    else builtins.collectFirst { case (b, k) if t =:= b => k }

  def isOpaque(t: TypeRepr): Boolean = t match
    case r: TypeRef => r.isOpaqueAlias
    case _ => false

  def opaqueUnderlying(t: TypeRepr): TypeRepr = t match
    case r: TypeRef if r.isOpaqueAlias => normalize(r.translucentSuperType)
    case other => other

  /** The `T` of `Option[T]`, `Some[T]`; `None` for other types. */
  def optionArg(t0: TypeRepr): Option[TypeRepr] =
    val t = normalize(t0)
    if t =:= TypeRepr.of[Nothing] || t =:= TypeRepr.of[Null] then None
    else if t <:< TypeRepr.of[Option[Any]] then
      t.baseType(TypeRepr.of[Option[Any]].typeSymbol).typeArgs.headOption
    else None

  private val infoCache = collection.mutable.Map.empty[String, Option[ScalarInfo]]

  /** The SQL type of a Scala value type, or `None` when it is not a scalar. */
  def scalarInfo(t0: TypeRepr): Option[ScalarInfo] =
    val t = normalize(t0)
    optionArg(t) match
      case Some(inner) =>
        if optionArg(inner).isDefined then None
        else valueInfo(inner).map(_.asNullable)
      case None => valueInfo(t)

  private def valueInfo(t0: TypeRepr): Option[ScalarInfo] =
    val t = normalize(t0)
    if t =:= TypeRepr.of[Nothing] || t =:= TypeRepr.of[Null] || t =:= TypeRepr.of[Unit] then None
    else
      val key = t.show
      infoCache.getOrElseUpdate(
        key,
        builtinKind(t) match
          case Some(k) => Some(ScalarInfo(k, false, t, None))
          case None if isOpaque(t) =>
            builtinKind(opaqueUnderlying(t)).map(k => ScalarInfo(k, false, t, None))
          case None => mappedInfo(t)
      )

  private def mappedInfo(t: TypeRepr): Option[ScalarInfo] =
    t.asType match
      case '[a] =>
        Expr.summon[Mapped[a, ?]] match
          case Some(inst) =>
            val term = inst.asTerm
            val baseArgs = term.tpe.widen.baseType(TypeRepr.of[Mapped[Any, Any]].typeSymbol).typeArgs
            baseArgs match
              case List(_, base) =>
                val baseKind =
                  builtinKind(base).orElse(if isOpaque(base) then builtinKind(opaqueUnderlying(base)) else None)
                baseKind.map(k => ScalarInfo(k, false, t, Some(term)))
              case _ => None
          case None => None
      case _ => None

  def scalarInfoOrFail(t: TypeRepr, at: Tree): ScalarInfo =
    scalarInfo(t).getOrElse(
      fail(
        s"Type ${normalize(t).show} can not be stored in PostgreSQL. Supported: Int, Long, Short, Double, Float, " +
          "Boolean, String, BigDecimal, UUID, LocalDate, LocalTime, LocalDateTime, OffsetDateTime, Instant, " +
          "Array[Byte], opaque types over them, types with a given Mapped[T, Base], and Option of these.",
        at
      )
    )

  // ---------------------------------------------------------------------------------------------
  // Rows (case classes and tuples)

  def isTupleType(t0: TypeRepr): Boolean =
    val t = normalize(t0)
    t.typeSymbol.fullName.matches("scala\\.Tuple[0-9]+")

  def isRowType(t0: TypeRepr): Boolean =
    val t = normalize(t0)
    val sym = t.typeSymbol
    isNamedTupleType(t) ||
    sym.isClassDef &&
    (isTupleType(t) || (sym.flags.is(Flags.Case) && !sym.flags.is(Flags.Abstract) && !sym.flags.is(Flags.Module)))

  /** Fields of a case class or tuple: (accessor, name, type). */
  def rowFields(t0: TypeRepr): List[(Symbol, String, TypeRepr)] =
    val t = normalize(t0)
    namedTupleParts(t) match
      case Some((names, types)) => names.zip(types).map((n, tp) => (Symbol.noSymbol, n, normalize(tp)))
      case None => plainRowFields(t)

  private def plainRowFields(t: TypeRepr): List[(Symbol, String, TypeRepr)] =
    if isTupleType(t) then
      // Tuples come from the Scala 2 library: build their fields from the type arguments.
      t.typeArgs.zipWithIndex.map { (arg, i) =>
        val name = s"_${i + 1}"
        (t.typeSymbol.fieldMember(name), name, normalize(arg))
      }
    else t.typeSymbol.caseFields.map(f => (f, f.name, normalize(t.memberType(f))))

  // ---------------------------------------------------------------------------------------------
  // Tables

  final case class ColMeta(
      field: String,
      name: String,
      info: ScalarInfo,
      primaryKey: Boolean,
      unique: Boolean,
      generated: Boolean
  )

  final case class TableMeta(schema: Option[String], name: String, tpe: TypeRepr, columns: List[ColMeta]):
    def qualified: String = SqlIdent.qualified(schema, name)

  def snakeCase(name: String): String =
    val sb = new StringBuilder
    val chars = name.toCharArray
    for i <- chars.indices do
      val c = chars(i)
      if c.isUpper then
        val prevLower = i > 0 && (chars(i - 1).isLower || chars(i - 1).isDigit)
        val nextLower = i + 1 < chars.length && chars(i + 1).isLower
        val prevUpper = i > 0 && chars(i - 1).isUpper
        if i > 0 && (prevLower || (prevUpper && nextLower)) then sb.append('_')
        sb.append(c.toLower)
      else sb.append(c)
    sb.toString

  private def annotationArgs(annot: Term): List[Option[String]] = annot match
    case Apply(_, args) =>
      args.map {
        case Literal(StringConstant(s)) => Some(s)
        case NamedArg(_, Literal(StringConstant(s))) => Some(s)
        case _ => None
      }
    case _ => Nil

  private def annotation(sym: Symbol, cls: Symbol): Option[Term] = sym.getAnnotation(cls)

  private val tableCache = collection.mutable.Map.empty[String, TableMeta]

  def tableMeta(t0: TypeRepr, at: Tree): TableMeta =
    snapshotTable(t0, at) match
      case Some(table) => snapshotTableMeta(table, t0.widenTermRefByName)
      case None =>
        val t = normalize(t0)
        tableCache.getOrElseUpdate(t.show, computeTableMeta(t, at))

  // ---------------------------------------------------------------------------------------------
  // Schema snapshots

  /** For a table type of a generated snapshot (`PlscalaSchema.account`): its description, read from the `inline val`
    * with the same name next to the type alias.
    */
  def snapshotTable(t: TypeRepr, at: Tree | Null): Option[SchemaSnapshot.Table] = t.widenTermRefByName match
    case ref @ TypeRef(prefix, name)
        if prefix.typeSymbol.isClassDef && prefix.derivesFrom(TypeRepr.of[SchemaSnapshot].typeSymbol) =>
      val owner = prefix.typeSymbol
      val field = owner.declaredField(name)
      if field.isNoSymbol then fail(s"The schema snapshot has no description for $name: regenerate it", at)
      prefix.memberType(field).widenTermRefByName match
        case ConstantType(StringConstant(text)) =>
          val table = SchemaSnapshot.parseTable(text)
          val expected = snapshotColumns(table).map(c => (c._1.name, c._3))
          val actual = rowFields(ref)
          if expected.map(_._1) != actual.map(_._2) || !expected.map(_._2).zip(actual.map(_._3)).forall(_ =:= _) then
            fail(s"The schema snapshot type $name does not match its description: regenerate the snapshot", at)
          Some(table)
        case _ => fail(s"The schema snapshot description of $name must be an inline val: regenerate the snapshot", at)
    case _ => None

  private def scalaTypeOf(kind: ScalarKind): TypeRepr = kind match
    case ScalarKind.Int2 => TypeRepr.of[Short]
    case ScalarKind.Int4 => TypeRepr.of[Int]
    case ScalarKind.Int8 => TypeRepr.of[Long]
    case ScalarKind.Float4 => TypeRepr.of[Float]
    case ScalarKind.Float8 => TypeRepr.of[Double]
    case ScalarKind.Numeric => TypeRepr.of[BigDecimal]
    case ScalarKind.Bool => TypeRepr.of[Boolean]
    case ScalarKind.Text => TypeRepr.of[String]
    case ScalarKind.Uuid => TypeRepr.of[java.util.UUID]
    case ScalarKind.Date => TypeRepr.of[java.time.LocalDate]
    case ScalarKind.Time => TypeRepr.of[java.time.LocalTime]
    case ScalarKind.Timestamp => TypeRepr.of[java.time.LocalDateTime]
    case ScalarKind.Timestamptz => TypeRepr.of[java.time.OffsetDateTime]
    case ScalarKind.Bytea => TypeRepr.of[Array[Byte]]

  /** The supported columns of a snapshot table, with their Scala types. Columns of other types (json, arrays, enums,
    * ...) are left out of the row type.
    */
  def snapshotColumns(t: SchemaSnapshot.Table): List[(SchemaSnapshot.Column, ScalarKind, TypeRepr)] =
    t.columns.flatMap { c =>
      SchemaSnapshot.kindOf(c.udtName).map { k =>
        val base = scalaTypeOf(k)
        (c, k, if c.nullable then TypeRepr.of[Option].appliedTo(base) else base)
      }
    }

  def snapshotTableMeta(t: SchemaSnapshot.Table, rowType: TypeRepr): TableMeta =
    val schema = if t.schema == "public" then None else Some(t.schema)
    val columns = snapshotColumns(t).map { (c, k, tpe) =>
      ColMeta(c.name, c.name, ScalarInfo(k, c.nullable, scalaTypeOf(k), None), false, false, c.generated)
    }
    TableMeta(schema, t.name, rowType, columns)

  private def computeTableMeta(t: TypeRepr, at: Tree): TableMeta =
    val cls = t.typeSymbol
    if !isRowType(t) || isTupleType(t) then fail(s"table[${t.show}] needs a case class", at)
    val tableAnnot = annotation(cls, TypeRepr.of[plscala.tableName].typeSymbol).map(annotationArgs)
    val (schema, name) = tableAnnot match
      case Some(args) =>
        val n = args.headOption.flatten.getOrElse(fail("@tableName needs a literal name", at))
        val s = args.lift(1).flatten.filter(_.nonEmpty)
        (s, n)
      case None => (None, snakeCase(cls.name))
    val ctorParams = cls.primaryConstructor.paramSymss.flatten.filter(_.isTerm).map(p => p.name -> p).toMap
    def has(field: Symbol, annot: Symbol): Boolean =
      field.getAnnotation(annot).isDefined || ctorParams.get(field.name).exists(_.getAnnotation(annot).isDefined)
    val columnSym = TypeRepr.of[plscala.columnName].typeSymbol
    val columns = rowFields(t).map { (field, fieldName, fieldType) =>
      val info = scalarInfo(fieldType).getOrElse(
        fail(
          s"Field ${cls.name}.$fieldName has type ${fieldType.show}, which can not be stored in a column. " +
            "Use a supported type, an opaque type, or provide a given Mapped[T, Base].",
          at
        )
      )
      val customName = field
        .getAnnotation(columnSym)
        .orElse(ctorParams.get(fieldName).flatMap(_.getAnnotation(columnSym)))
        .flatMap(a => annotationArgs(a).headOption.flatten)
      ColMeta(
        field = fieldName,
        name = customName.getOrElse(snakeCase(fieldName)),
        info = info,
        primaryKey = has(field, TypeRepr.of[plscala.primaryKey].typeSymbol),
        unique = has(field, TypeRepr.of[plscala.unique].typeSymbol),
        generated = has(field, TypeRepr.of[plscala.generated].typeSymbol)
      )
    }
    if columns.isEmpty then fail(s"Case class ${cls.name} has no fields", at)
    TableMeta(schema, name, t, columns)

  // ---------------------------------------------------------------------------------------------
  // Tree helpers

  def stripTyped(t: Term): Term = t match
    case Typed(e, _) => stripTyped(e)
    case Inlined(_, Nil, e) => stripTyped(e)
    case Block(Nil, e) => stripTyped(e)
    case other => other

  /** A method call: receiver, method, type arguments and argument lists. */
  final case class Call(recv: Option[Term], sym: Symbol, name: String, targs: List[TypeRepr], argss: List[List[Term]])

  object CallOf:
    def unapply(t: Term): Option[Call] = t match
      case Apply(fn, args) => unapply(fn).map(c => c.copy(argss = c.argss :+ args))
      case TypeApply(fn, targs) => unapply(fn).map(c => c.copy(targs = c.targs ++ targs.map(_.tpe)))
      case Select(recv, name) => Some(Call(Some(recv), t.symbol, name, Nil, Nil))
      case Ident(name) if t.symbol.isDefDef => Some(Call(None, t.symbol, name, Nil, Nil))
      case _ => None

  /** Flattens varargs arguments. */
  def varargs(t: Term): List[Term] = t match
    case Typed(Repeated(elems, _), _) => elems
    case Repeated(elems, _) => elems
    case Inlined(_, Nil, e) => varargs(e)
    case other => List(other)

  def ownerChainContains(sym: Symbol, pred: Symbol => Boolean): Boolean =
    var s = sym
    var found = false
    while !found && !s.isNoSymbol && s != defn.RootClass do
      if pred(s) then found = true
      s = s.maybeOwner
    found

  private lazy val dslOwners: Set[Symbol] = Set(
    TypeRepr.of[Query[?]].typeSymbol,
    TypeRepr.of[Table[?]].typeSymbol,
    TypeRepr.of[Insert[?]].typeSymbol,
    TypeRepr.of[PgFunction[?]].typeSymbol
  )

  /** Symbols whose meaning is defined by plscala, not by their Scala implementation. */
  def isDslSymbol(sym: Symbol): Boolean =
    !sym.isNoSymbol && (
      dslOwners.contains(sym.maybeOwner) ||
        sym.maybeOwner.fullName.startsWith("plscala.PgFunction") ||
        (sym.maybeOwner.fullName == "plscala.dsl$package" || sym.maybeOwner.fullName == "plscala.dsl$package$") ||
        false
    )
