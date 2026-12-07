package plscala.internal

import plscala.*

import scala.collection.mutable.ListBuffer

/** Translates Scala expressions and queries to SQL expressions and selects. */
private[plscala] trait Translate extends Ir:
  import q.reflect.*
  import SExpr.*
  import Shape.*

  // ---------------------------------------------------------------------------------------------
  // Context

  enum Mode:
    /** `db { ... }`: values that do not depend on rows are evaluated in Scala and sent as parameters. */
    case Client

    /** `dbFunction { ... }`: everything runs in the database; nothing can be captured. */
    case Server

  def mode: Mode

  enum Binding:
    case Value(shape: Shape)

    /** Re-translated at each use (pure values and queries). */
    case Lazy(rhs: Term, env: Env)

    /** A local `def`, inlined at each call. */
    case Def(params: List[Symbol], body: Term, env: Env)

  type Env = Map[Symbol, Binding]

  /** Symbols defined inside the translated code: lambda parameters, local vals and defs. */
  var localSymbols: Set[Symbol] = Set.empty

  // Effects, used to choose the volatility of database functions.
  var readsTables = false
  var writes = false
  var volatile = false
  var stable = false

  /** Values evaluated in Scala (client mode). */
  val liftedRoots = ListBuffer.empty[Term]

  /** Parameters: (root index, field path, type). */
  val params = ListBuffer.empty[(Int, List[String], ScalarInfo)]

  private var inlineDepth = 0

  // ---------------------------------------------------------------------------------------------
  // Types

  def isQueryType(t: TypeRepr): Boolean =
    val n = normalize(t)
    !(n =:= TypeRepr.of[Nothing]) && n <:< TypeRepr.of[Query[?]]

  def queryElem(t: TypeRepr): TypeRepr =
    normalize(t).baseType(TypeRepr.of[Query[?]].typeSymbol).typeArgs.head

  def infoOf(t: Term): ScalarInfo = scalarInfoOrFail(t.tpe, t)

  lazy val intInfo: ScalarInfo = ScalarInfo(ScalarKind.Int4, false, TypeRepr.of[Int], None)
  lazy val longInfo: ScalarInfo = ScalarInfo(ScalarKind.Int8, false, TypeRepr.of[Long], None)
  lazy val doubleInfo: ScalarInfo = ScalarInfo(ScalarKind.Float8, false, TypeRepr.of[Double], None)
  lazy val textInfo: ScalarInfo = ScalarInfo(ScalarKind.Text, false, TypeRepr.of[String], None)

  /** The shape of a value of type `t` made of NULLs (for `None` of rows). */
  def nullShape(t: TypeRepr, at: Tree): Shape =
    scalarInfo(t) match
      case Some(info) => Scalar(sx("CAST(NULL AS ", info.sqlType, ")"), info)
      case None =>
        optionArg(t) match
          case Some(inner) if isRowType(inner) => OptRow(FalseE, nullShape(inner, at), normalize(inner))
          case _ if isRowType(t) => Row(normalize(t), rowFields(t).map((_, n, ft) => n -> nullShape(ft, at)))
          case _ => fail(s"Unsupported type ${t.show}", at)

  /** Gives `s` the type `t` when `s` is an untyped `None`. */
  def coerce(s: Shape, t: TypeRepr, at: Tree): Shape = s match
    case NullValue =>
      val n = normalize(t)
      if n <:< TypeRepr.of[None.type] then NullValue else nullShape(n, at)
    case other => other

  // ---------------------------------------------------------------------------------------------
  // Lifting (client mode)

  private def isConstant(t: Term): Boolean = normalizeConst(t.tpe).isDefined

  private def normalizeConst(t: TypeRepr): Option[Constant] = t.widenTermRefByName.dealias match
    case ConstantType(c) => Some(c)
    case _ => None

  def referencesLocalOrDsl(t: Tree): Boolean =
    var found = false
    val acc = new TreeTraverser:
      override def traverseTree(tree: Tree)(owner: Symbol): Unit =
        if !found then
          tree match
            case i: Ident if localSymbols.contains(i.symbol) || isDslSymbol(i.symbol) => found = true
            case s: SelectQ if isDslSymbol(s.symbol) => found = true
            case _ => super.traverseTree(tree)(owner)
    acc.traverseTree(t)(Symbol.spliceOwner)
    found

  def liftableType(t: TypeRepr): Boolean =
    scalarInfo(t).isDefined || (isRowType(t) && rowFields(t).forall((_, _, ft) => liftableType(ft)))

  def canLift(t: Term): Boolean =
    !isConstant(t) && !isLiteralConversion(t) && liftableType(t.tpe) && !referencesLocalOrDsl(t) && !isUnitLike(t) &&
      (mode == Mode.Client || isStablePath(t))

  private def isLiteral(t: Term): Boolean = t match
    case Literal(_) => true
    case _ => false

  /** `BigDecimal(2)`, `BigDecimal("1.5")`, implicit widening of literals: written inline. */
  private def isLiteralConversion(t: Term): Boolean = stripTyped(t) match
    case Apply(fn, List(arg)) if isLiteral(stripTyped(arg)) =>
      val n = fn.symbol.fullName
      n == "scala.math.BigDecimal$.apply" || n.startsWith("scala.math.BigDecimal$.") && n.endsWith("2bigDecimal") ||
      n == "scala.Some$.apply" || n == "scala.Option$.apply"
    case _ => false

  /** An immutable value reachable from a static path (object members, enum cases). Database functions may capture
    * these: they are written as literals in the function body.
    */
  def isStablePath(t: Term): Boolean =
    // Owners may still be completing (for example a def without result type that encloses the
    // macro call); reading their flags then raises a cyclic reference: such paths are not stable.
    try stablePath(t)
    catch case scala.util.control.NonFatal(_) => false

  private def stablePath(t: Term): Boolean = t match
    case i: Ident if i.symbol.flags.is(Flags.Param) => false
    case Inlined(_, Nil, e) => isStablePath(e)
    case Typed(e, _) => isStablePath(e)
    case i: Ident =>
      val s = i.symbol
      !localSymbols.contains(s) && s.isTerm && !s.flags.is(Flags.Mutable) && !s.isDefDef &&
      (s.flags.is(Flags.Module) || s.maybeOwner.flags.is(Flags.Module) || s.maybeOwner.isPackageDef)
    case sel @ Select(qual, _) =>
      val s = sel.symbol
      s.isTerm && !s.flags.is(Flags.Mutable) && !(s.isDefDef && s.paramSymss.exists(_.nonEmpty)) &&
      (qual match
        case _: This => s.maybeOwner.flags.is(Flags.Module)
        case other => isStablePath(other) || other.symbol.isPackageDef)
    case _ => false

  private def isUnitLike(t: Term): Boolean = normalize(t.tpe) =:= TypeRepr.of[Unit]

  def lift(t: Term): Shape =
    val root = liftedRoots.size
    liftedRoots += t
    def go(tpe: TypeRepr, path: List[String]): Shape = scalarInfo(tpe) match
      case Some(info) =>
        val i = params.size
        params += ((root, path, info))
        Scalar(sx("(", P(i), "::", info.sqlType, ")"), info)
      case None =>
        val named = isNamedTupleType(tpe)
        Row(
          normalize(tpe),
          rowFields(tpe).zipWithIndex.map { case ((_, n, ft), i) => n -> go(ft, path :+ (if named then s"#$i" else n)) }
        )
    go(t.tpe, Nil)

  // ---------------------------------------------------------------------------------------------
  // Literals

  def literal(c: Constant, at: Tree): Shape = c match
    case IntConstant(v) => Scalar(Text(if v < 0 then s"($v)" else v.toString), intInfo)
    case LongConstant(v) => Scalar(Text(s"($v::int8)"), longInfo)
    case ShortConstant(v) => Scalar(Text(s"($v::int2)"), scalarInfo(TypeRepr.of[Short]).get)
    case DoubleConstant(v) => Scalar(Text(floatLit(v.toString, "float8")), doubleInfo)
    case FloatConstant(v) => Scalar(Text(floatLit(v.toString, "float4")), scalarInfo(TypeRepr.of[Float]).get)
    case BooleanConstant(v) => Scalar(if v then TrueE else FalseE, boolInfo)
    case StringConstant(v) => Scalar(Text(quoteString(v) + "::text"), textInfo)
    case CharConstant(v) => Scalar(Text(quoteString(v.toString) + "::text"), textInfo)
    case UnitConstant() => UnitValue
    case NullConstant() => NullValue
    case other => fail(s"Unsupported literal $other", at)

  private def floatLit(s: String, tpe: String): String = s match
    case "NaN" => s"'NaN'::$tpe"
    case "Infinity" => s"'Infinity'::$tpe"
    case "-Infinity" => s"'-Infinity'::$tpe"
    case other => s"($other::$tpe)"

  // ---------------------------------------------------------------------------------------------
  // Lambdas

  def lambda(t: Term, arity: Int): (List[Symbol], Term) = stripTyped(t) match
    case Lambda(params, body) if params.size == arity => (params.map(_.symbol), body)
    case Inlined(_, bindings, e) if bindings.isEmpty => lambda(e, arity)
    case Block(List(DefDef(_, List(TermParamClause(ps)), _, Some(body))), Closure(_, _)) if ps.size == arity =>
      (ps.map(_.symbol), body)
    case other =>
      fail(s"Expected a function literal here (like x => ...), found: ${show(other)}", t)

  def applyLambda(fn: Term, args: List[Shape], env: Env): Shape =
    val (syms, body) = lambda(fn, args.size)
    localSymbols ++= syms
    te(body, env ++ syms.zip(args.map(Binding.Value(_))))

  def applyLambdaQuery(fn: Term, args: List[Shape], env: Env): SelectQ =
    val (syms, body) = lambda(fn, args.size)
    localSymbols ++= syms
    tq(body, env ++ syms.zip(args.map(Binding.Value(_))))

  // ---------------------------------------------------------------------------------------------
  // Blocks and bindings

  def bindDefinitions(defs: List[Statement], env: Env): Env =
    defs.foldLeft(env) { (e, d) =>
      d match
        case v: ValDef =>
          localSymbols += v.symbol
          if v.symbol.flags.is(Flags.Mutable) then
            fail("var is only supported in the statements of a dbFunction body", v)
          v.rhs match
            case Some(rhs) => e + (v.symbol -> Binding.Lazy(rhs, e))
            case None => fail("Uninitialized val", v)
        case d: DefDef =>
          localSymbols += d.symbol
          val ps = d.termParamss.flatMap(_.params).map(_.symbol)
          d.rhs match
            case Some(rhs) => e + (d.symbol -> Binding.Def(ps, rhs, e))
            case None => fail("Abstract local def", d)
        case _: Import => e
        case _: TypeDef => e
        case other: Term => fail(s"Statements are only supported in dbFunction bodies: ${show(other)}", other)
        case other => fail(s"Unsupported definition: ${show(other)}", other)
    }

  /** Expands a call to a user `inline def` (the macro sees it before the compiler inlines it). */
  def expandInline(t: Term, env: Env): Option[(Term, Env)] = stripTyped(t) match
    case term @ CallOf(call)
        if call.sym.isDefDef && call.sym.flags.is(Flags.Inline) && !isDslSymbol(call.sym) &&
          !call.sym.fullName.startsWith("scala.") =>
      call.sym.tree match
        case DefDef(_, paramss, _, Some(rhs)) =>
          val params = paramss.collect { case TermParamClause(ps) => ps }.flatten
          val args = call.argss.flatten
          if params.size != args.size then None
          else
            localSymbols ++= params.map(_.symbol)
            Some((rhs, env ++ params.map(_.symbol).zip(args.map(a => Binding.Lazy(a, env)))))
        case _ => None
    case _ => None

  def withInline[A](t: Term, env: Env)(body: (Term, Env) => A): Option[A] =
    expandInline(t, env).map { (rhs, env2) =>
      inlineDepth += 1
      if inlineDepth > 64 then fail("Inlining too deep (recursive inline def?)", t)
      try body(rhs, env2)
      finally inlineDepth -= 1
    }

  def resolve(sym: Symbol, env: Env, at: Tree): Shape = env(sym) match
    case Binding.Value(s) => s
    case Binding.Lazy(rhs, e) => te(rhs, e)
    case Binding.Def(_, _, _) => fail("A local def must be applied", at)

  // ---------------------------------------------------------------------------------------------
  // Expressions

  def scalar(s: Shape, at: Tree): (SExpr, ScalarInfo) = s match
    case Scalar(e, info) => (e, info)
    case NullValue => (Text("NULL"), textInfo.asNullable)
    case other => fail(s"Expected a single value, found ${shapeDesc(other)}", at)

  def sexpr(t: Term, env: Env): SExpr = scalar(te(t, env), t)._1

  def bool(t: Term, env: Env): SExpr = sexpr(t, env)

  /** Translates a value. */
  def te(t: Term, env: Env): Shape =
    if canLift(t) then lift(t)
    else coerce(teRaw(t, env), t.tpe, t)

  private def teRaw(t: Term, env: Env): Shape = t match
    case Inlined(Some(call: Term), _, _) if namedTupleOp(call, env).isDefined => namedTupleOp(call, env).get
    case Inlined(_, bindings, expansion) =>
      inlineDepth += 1
      if inlineDepth > 64 then fail("Inlining too deep (recursive inline def?)", t)
      try te(expansion, bindDefinitions(bindings, env))
      finally inlineDepth -= 1
    case Typed(e, _) => te(e, env)
    case NamedArg(_, e) => te(e, env)
    case Block(Nil, e) => te(e, env)
    case Block(stats, e) => te(e, bindDefinitions(stats, env))
    case Literal(c) => literal(c, t)
    case _ if isConstant(t) && !env.contains(t.symbol) => literal(normalizeConst(t.tpe).get, t)
    case i: Ident if env.contains(i.symbol) => resolve(i.symbol, env, t)
    case If(c, a, b) => ifExpr(c, a, b, t, env)
    case Match(sel, cases) => matchExpr(sel, cases, t, env)
    case _ if expandInline(t, env).isDefined =>
      withInline(t, env)(te).get
    case _ if isQueryType(t.tpe) => Q(tq(t, env))
    case _ if isNoneRef(t) => NullValue
    case CallOf(call) => translateCall(call, t, env)
    case i: Ident => unsupported(Call(None, i.symbol, i.name, Nil, Nil), i)
    case other => fail(s"Can not translate to SQL: ${show(other)}", other)

  private def isNamedTupleModule(q: Term): Boolean = q.symbol.fullName == "scala.NamedTuple"

  /** Field access (`row.name` is `NamedTuple.apply(row)(i)`) and construction (`(a = x, b = y)` is
    * `NamedTuple.build[("a", "b")]()((x, y))`) of named tuples.
    */
  def namedTupleOp(call: Term, env: Env): Option[Shape] = call match
    case Apply(Apply(TypeApply(Select(q, "apply"), _), List(x)), List(idx)) if isNamedTupleModule(q) =>
      (te(x, env), stripTyped(idx)) match
        case (Row(_, fields), Literal(IntConstant(i))) => Some(fields(i)._2)
        case (other, _) => fail(s"Unsupported named tuple access on ${shapeDesc(other)}", call)
    case Apply(TypeApply(Apply(TypeApply(Select(q, "build"), List(namesTpt)), Nil), _), List(tuple))
        if isNamedTupleModule(q) =>
      val names = tupleElems(namesTpt.tpe).map {
        case ConstantType(StringConstant(n)) => n
        case other => fail(s"Unexpected named tuple name ${other.show}", call)
      }
      te(tuple, env) match
        case Row(_, fields) if fields.size == names.size =>
          val types = tupleElems(tuple.tpe).map(normalize)
          Some(Row(namedTupleType(names, types), names.zip(fields.map(_._2))))
        case other => fail(s"Unsupported named tuple value ${shapeDesc(other)}", call)
    case _ => None

  private def isNoneRef(t: Term): Boolean = t match
    case _: Ident | _: SelectQ => t.symbol.fullName == "scala.None" || t.symbol.fullName == "scala.None$"
    case _ => false

  def ifExpr(c: Term, a: Term, b: Term, t: Term, env: Env): Shape =
    val cond = bool(c, env)
    conditionalShape(List(cond -> te(a, env)), Some(te(b, env)), t)

  /** Combines conditional branches into CASE expressions, field by field for rows. */
  def conditionalShape(cases: List[(SExpr, Shape)], otherwise: Option[Shape], t: Term): Shape =
    val all = cases.map(_._2) ++ otherwise.toList
    val tpe = normalize(t.tpe)
    def caseExpr(exprs: List[SExpr], other: Option[SExpr]): SExpr =
      val whens = cases.map(_._1).zip(exprs).map((c, e) => sx(" WHEN ", c, " THEN ", e))
      Cat(Text("(CASE") :: whens ::: other.map(o => sx(" ELSE ", o)).toList ::: List(Text(" END)")))
    val nonNull = all.filterNot(_ == NullValue)
    nonNull.headOption match
      case None => NullValue
      case Some(_: Scalar) | Some(UnitValue) if scalarInfo(tpe).isDefined || nonNull.forall(_.isInstanceOf[Scalar]) =>
        val info = scalarInfo(tpe).getOrElse(nonNull.collectFirst { case Scalar(_, i) => i }.get)
        def ex(s: Shape): SExpr = s match
          case NullValue => Text("NULL")
          case other => scalar(other, t)._1
        Scalar(caseExpr(cases.map(c => ex(c._2)), otherwise.map(ex)), info)
      case Some(UnitValue) => UnitValue
      case Some(Row(rt, fields)) =>
        Row(
          rt,
          fields.map { (name, _) =>
            def field(s: Shape): Shape = s match
              case Row(_, fs) => fs.find(_._1 == name).get._2
              case other => fail(s"Branches have different shapes: ${shapeDesc(other)}", t)
            name -> conditionalShape(cases.map((c, s) => c -> field(s)), otherwise.map(field), t)
          }
        )
      case Some(OptRow(_, inner, rt)) =>
        def asOpt(s: Shape): Shape = s match
          case o: OptRow => o
          case NullValue => OptRow(FalseE, nullShape(rt, t), rt)
          case other => fail(s"Branches have different shapes: ${shapeDesc(other)}", t)
        val opts = cases.map((c, s) => c -> asOpt(s).asInstanceOf[OptRow])
        val other = otherwise.map(asOpt(_).asInstanceOf[OptRow])
        val present = caseExpr(opts.map(o => presentExpr(o._2.present)), other.map(o => presentExpr(o.present)))
        val innerT = Typed(Literal(NullConstant()), Inferred(rt))
        OptRow(present, conditionalShape(opts.map((c, o) => c -> o.inner), other.map(_.inner), innerT), rt)
      case Some(other) => fail(s"Conditional values of type ${shapeDesc(other)} are not supported", t)

  // ---------------------------------------------------------------------------------------------
  // Pattern matching

  def matchExpr(selector: Term, cases: List[CaseDef], t: Term, env: Env): Shape =
    val sel = te(selector, env)
    val translated = cases.map { cd =>
      val (cond, binds) = pattern(cd.pattern, sel, selector.tpe, env)
      val env2 = env ++ binds
      val guard = cd.guard.map(g => bool(g, env2))
      val fullCond = (cond.toList ++ guard.toList) match
        case Nil => TrueE
        case cs => and(cs)
      fullCond -> te(cd.rhs, env2)
    }
    // A last case that always matches becomes the ELSE branch.
    translated.lastOption match
      case Some((TrueE, last)) if translated.size == 1 => last
      case Some((TrueE, last)) => conditionalShape(translated.init, Some(last), t)
      case _ => conditionalShape(translated, None, t)

  /** Returns the condition (None when always true) and the bound variables. */
  def pattern(p: Tree, s: Shape, tpe: TypeRepr, env: Env): (Option[SExpr], List[(Symbol, Binding)]) = p match
    case Wildcard() => (None, Nil)
    case Bind(_, inner) =>
      localSymbols += p.symbol
      val (c, b) = pattern(inner, s, tpe, env)
      (c, (p.symbol -> Binding.Value(s)) :: b)
    case Literal(c) => (Some(equality(s, literal(c, p), negate = false, p)), Nil)
    case Alternatives(ps) =>
      val conds = ps.map(pattern(_, s, tpe, env))
      if conds.exists(_._2.nonEmpty) then fail("Alternatives can not bind variables", p)
      if conds.exists(_._1.isEmpty) then (None, Nil)
      else
        (
          Some(Cat(Text("(") ::
            conds.flatMap(_._1).zipWithIndex.flatMap((c, i) => if i == 0 then List(c) else List(Text(" OR "), c)) :::
            List(Text(")")))),
          Nil
        )
    case TypedOrTest(inner, tpt) =>
      inner match
        case Unapply(_, _, _) => pattern(inner, s, tpe, env)
        case _ if normalize(tpe) <:< normalize(tpt.tpe) => pattern(inner, s, tpe, env)
        case _ => fail(s"Type tests are not supported in SQL patterns: ${show(p)}", p)
    case Unapply(fun, _, subs) =>
      val owner = fun.symbol.maybeOwner
      if owner.fullName == "scala.Some$" || owner.fullName == "scala.Some" then
        val sub = subs.head
        s match
          case Scalar(e, info) =>
            val (c, b) = pattern(sub, Scalar(e, info.nonNull), info.valueType, env)
            (Some(and(sx("(", e, " IS NOT NULL)") :: c.toList)), b)
          case OptRow(present, inner, rt) =>
            val (c, b) = pattern(sub, inner, rt, env)
            (Some(and(presentExpr(present) :: c.toList)), b)
          case NullValue => (Some(FalseE), Nil)
          case other => fail(s"Can not match Some(...) on ${shapeDesc(other)}", p)
      else
        s match
          case Row(rt, fields) if fields.size == subs.size =>
            val results = subs.zip(fields).zip(rowFields(rt)).map { case ((sp, (_, fs)), (_, _, ft)) =>
              pattern(sp, fs, ft, env)
            }
            val conds = results.flatMap(_._1)
            (if conds.isEmpty then None else Some(and(conds)), results.flatMap(_._2))
          case other => fail(s"Unsupported pattern ${show(p)} for ${shapeDesc(other)}", p)
    case i: Ident if i.symbol.fullName == "scala.None" || i.symbol.fullName == "scala.None$" =>
      (Some(isNone(s, p)), Nil)
    case term: Term =>
      (Some(equality(s, te(term, env), negate = false, p)), Nil)
    case other => fail(s"Unsupported pattern: ${show(other)}", other)

  def isNone(s: Shape, at: Tree): SExpr = s match
    case Scalar(e, _) => sx("(", e, " IS NULL)")
    case OptRow(present, _, _) => sx("(NOT ", presentExpr(present), ")")
    case NullValue => TrueE
    case other => fail(s"Can not compare ${shapeDesc(other)} with None", at)

  // ---------------------------------------------------------------------------------------------
  // Equality

  def equality(a: Shape, b: Shape, negate: Boolean, at: Tree): SExpr =
    val e = (a, b) match
      case (NullValue, NullValue) => TrueE
      case (NullValue, other) => isNone(other, at)
      case (other, NullValue) => isNone(other, at)
      case (Scalar(x, xi), Scalar(y, yi)) =>
        if xi.nullable || yi.nullable then sx("(", x, " IS NOT DISTINCT FROM ", y, ")")
        else sx("(", x, " = ", y, ")")
      case (Row(_, xs), Row(_, ys)) if xs.size == ys.size =>
        and(xs.zip(ys).map((x, y) => equality(x._2, y._2, negate = false, at)))
      case (OptRow(px, x, _), OptRow(py, y, _)) =>
        sx(
          "((NOT ",
          presentExpr(px),
          " AND NOT ",
          presentExpr(py),
          ") OR (",
          presentExpr(px),
          " AND ",
          presentExpr(py),
          " AND ",
          equality(x, y, false, at),
          "))"
        )
      case (x, y) => fail(s"Can not compare ${shapeDesc(x)} with ${shapeDesc(y)}", at)
    if negate then sx("(NOT ", e, ")") else e

  // ---------------------------------------------------------------------------------------------
  // Calls

  private def fullNameOf(sym: Symbol): String = sym.fullName

  private def ownerName(sym: Symbol): String = sym.maybeOwner.fullName

  /** Standard library extension methods (`x.max(y)` is `Int.max(x)(y)` in recent versions) are translated like the
    * equivalent member call.
    */
  def normalizeExtension(call: Call): Call =
    if call.sym.flags.is(Flags.ExtensionMethod) && call.sym.fullName.startsWith("scala.") &&
      call.argss.headOption.exists(_.size == 1)
    then
      Call(Some(call.argss.head.head), call.sym, call.name, call.targs, call.argss.tail)
    else call

  def translateCall(call0: Call, t: Term, env: Env): Shape =
    namedTupleOp(t, env) match
      case Some(shape) => shape
      case None => translateCall1(call0, t, env)

  private def translateCall1(call0: Call, t: Term, env: Env): Shape =
    val call = normalizeExtension(call0)
    val name = call.name
    val args = call.argss.flatten
    call.recv match
      // Local def application
      case None if env.get(call.sym).exists(_.isInstanceOf[Binding.Def]) =>
        val Binding.Def(ps, body, defEnv) = env(call.sym): @unchecked
        if ps.size != args.size then fail("Local def called with a different number of arguments", t)
        inlineDepth += 1
        if inlineDepth > 64 then fail("Recursive local defs are not supported", t)
        try te(
            body,
            defEnv ++ env.filter((k, _) => !defEnv.contains(k)) ++ ps.zip(args.map(a => Binding.Value(te(a, env))))
          )
        finally inlineDepth -= 1
      case _ =>
        constructorCall(call, t, env)
          .orElse(dslCall(call, t, env))
          .orElse(staticCall(call, t, env))
          .orElse(call.recv.flatMap(r => memberCall(r, call, t, env)))
          .getOrElse(unsupported(call, t))

  /** `Account(...)`, `new Account(...)`, `(a, b)`: a row built field by field. */
  private def constructorCall(call: Call, t: Term, env: Env): Option[Shape] =
    val isCtor = call.name == "<init>" ||
      (call.name == "apply" && call.recv.exists(r => r.symbol.flags.is(Flags.Module)))
    if !isCtor || optionArg(t.tpe).isDefined || !isRowType(t.tpe) then None
    else
      val args = call.argss.headOption.getOrElse(Nil)
      val fields = rowFields(t.tpe)
      if fields.size != args.size then None
      else Some(Row(normalize(t.tpe), fields.zip(args).map { case ((_, n, ft), a) => n -> coerce(te(a, env), ft, a) }))

  private def unsupported(call: Call, t: Term): Nothing =
    call.recv match
      case None if call.argss.isEmpty && !(call.sym.isDefDef && call.sym.paramSymss.exists(_.nonEmpty)) =>
        if mode == Mode.Server then
          fail(
            s"`${call.name}` is defined outside the database function. A dbFunction runs in PostgreSQL and can only use its parameters, " +
              "literal constants (inline val / final val) and values computed in its body.",
            t
          )
        else fail(s"`${call.name}` can not be sent to the database (type ${t.tpe.widen.show})", t)
      case _ =>
        val where = if call.sym.isNoSymbol then call.name else s"${call.sym.owner.name}.${call.name}"
        fail(
          s"`$where` can not be translated to SQL. Supported operations are listed in the plscala documentation; " +
            "for your own helpers use `inline def`, and for other SQL functions use call[T](\"name\")(args).",
          t
        )

  /** plscala DSL calls that produce values. */
  private def dslCall(call: Call, t: Term, env: Env): Option[Shape] =
    if !isDslSymbol(call.sym) then None
    else
      val args = call.argss.flatten
      (call.recv, call.name) match
        case (Some(r), "call") if normalize(r.tpe) <:< TypeRepr.of[PgFunction[?]] =>
          Some(dbFunctionCallShape(r, args, t, env))
        case (Some(r), "apply") if normalize(r.tpe) <:< TypeRepr.of[PgFunction[?]] =>
          fail(
            s"Inside db { ... } and dbFunction { ... } call database functions with .call(...): f(...) builds a client statement",
            t
          )
        case (_, "call") =>
          val fnName = args.headOption.map(stripTyped) match
            case Some(Literal(StringConstant(n))) => n
            case _ => fail("call needs a literal function name", t)
          val callArgs = args.drop(1).flatMap(varargs).map(a => sexpr(a, env))
          volatile = true
          val info = infoOf(t)
          Some(Scalar(sx(functionName(fnName), "(", commaSep(callArgs), ")::", info.sqlType), info))
        case (_, "like") | (_, "ilike") =>
          val (s, p) = call.recv match
            case Some(r) if args.size == 1 => (stripConversion(r), args.head)
            case _ => (args.head, args(1))
          val op = if call.name == "like" then " LIKE " else " ILIKE "
          Some(Scalar(sx("(", sexpr(s, env), op, sexpr(p, env), ")"), boolInfo))
        case (Some(r), _) if isQueryType(r.tpe) => Some(queryValue(r, call, t, env))
        case (_, "raise") | (_, "notice") =>
          fail(s"${call.name} can only be used as a statement in a dbFunction body", t)
        case _ => None

  /** Quotes a possibly schema-qualified function name. */
  def functionName(n: String): String =
    if n.matches("[a-z_][a-z0-9_]*(\\.[a-z_][a-z0-9_]*)?") then n
    else n.split('.').map(SqlIdent.quote).mkString(".")

  /** The SQL name of a [[PgFunction]] value, read from its `Name` type member. */
  def dbFunctionName(recv: Term): String =
    val tpe = recv.tpe.widenTermRefByName
    def fromRefinement(t: TypeRepr): Option[String] = t match
      case Refinement(parent, "Name", TypeBounds(lo, hi)) =>
        hi.dealias match
          case ConstantType(StringConstant(n)) => Some(n)
          case _ => fromRefinement(parent)
      case Refinement(parent, _, _) => fromRefinement(parent)
      case AndType(a, b) => fromRefinement(a).orElse(fromRefinement(b))
      case _ => None
    def viaSelect(t: TypeRepr): Option[String] =
      val sym = TypeRepr.of[PgFunction[?]].typeSymbol.typeMember("Name")
      t.select(sym).dealias.simplified match
        case ConstantType(StringConstant(n)) => Some(n)
        case _ => None
    fromRefinement(tpe.widen)
      .orElse(fromRefinement(tpe))
      .orElse(viaSelect(tpe.widen))
      .getOrElse(
        fail(
          "Can not find the SQL name of this database function. Define it as `val f = dbFunction { ... }` without a type " +
            "ascription, so that its type keeps the name.",
          recv
        )
      )

  private def splitQualified(n: String): String = n.split('.').map(SqlIdent.quote).mkString(".")

  def dbFunctionCall(recv: Term, args: List[Term], env: Env): SExpr =
    volatile = true
    val name = splitQualified(dbFunctionName(recv))
    val argExprs = args.map { a =>
      val (e, info) = scalar(te(a, env), a)
      castTo(e, info.sqlType)
    }
    sx(name, "(", commaSep(argExprs), ")")

  private def dbFunctionCallShape(recv: Term, args: List[Term], t: Term, env: Env): Shape =
    val callE = dbFunctionCall(recv, args, env)
    scalarInfo(t.tpe) match
      case Some(info) => Scalar(callE, info)
      case None =>
        fail(
          "Database functions returning rows can be used as a query source (flatMap/for) or bound with val in a dbFunction",
          t
        )

  /** Removes implicit conversions such as `intWrapper`, `augmentString`, `int2bigDecimal`. */
  def stripConversion(t: Term): Term = stripTyped(t) match
    case Apply(fn, List(arg)) if isWrapper(fn.symbol) => stripConversion(arg)
    case Apply(Apply(fn, List(arg)), _) if isWrapper(fn.symbol) => stripConversion(arg)
    case Apply(TypeApply(fn, _), List(arg)) if isWrapper(fn.symbol) => stripConversion(arg)
    case Apply(Apply(TypeApply(fn, _), List(arg)), _) if isWrapper(fn.symbol) => stripConversion(arg)
    case other => other

  private val wrapperNames = Set(
    "scala.Predef$.intWrapper",
    "scala.LowPriorityImplicits.intWrapper",
    "scala.LowPriorityImplicits.longWrapper",
    "scala.LowPriorityImplicits.doubleWrapper",
    "scala.LowPriorityImplicits.floatWrapper",
    "scala.LowPriorityImplicits.shortWrapper",
    "scala.LowPriorityImplicits.booleanWrapper",
    "scala.Predef.augmentString",
    "scala.Predef$.augmentString",
    "scala.math.Ordered$.orderingToOrdered",
    "scala.math.Ordering.Implicits$.infixOrderingOps",
    "scala.math.Ordering.ops",
    "scala.math.Numeric.Implicits$.infixNumericOps",
    "scala.math.Integral.Implicits$.infixIntegralOps",
    "scala.math.Fractional.Implicits$.infixFractionalOps",
    "scala.math.Ordering.mkOrderingOps",
    "scala.math.Numeric.mkNumericOps",
    "scala.math.Integral.mkNumericOps",
    "scala.math.Integral.mkOrderingOps",
    "scala.math.Fractional.mkNumericOps"
  )

  private def isWrapper(sym: Symbol): Boolean =
    val n = sym.fullName
    wrapperNames.contains(n) || n.endsWith("Wrapper") && n.startsWith("scala.") ||
    n.endsWith(".augmentString") || n.endsWith(".orderingToOrdered") || n.endsWith(".infixOrderingOps") ||
    n.endsWith(".infixNumericOps") || n.endsWith(".mkOrderingOps") || n.endsWith(".mkNumericOps") ||
    n.endsWith(".infixIntegralOps") || n.endsWith(".infixFractionalOps")

  private val numericKinds =
    Set(ScalarKind.Int2, ScalarKind.Int4, ScalarKind.Int8, ScalarKind.Float4, ScalarKind.Float8, ScalarKind.Numeric)
  private val integralKinds = Set(ScalarKind.Int2, ScalarKind.Int4, ScalarKind.Int8)

  private def bin(op: String, a: SExpr, b: SExpr): SExpr = sx("(", a, s" $op ", b, ")")

  private def cast(e: SExpr, info: ScalarInfo): SExpr = castTo(e, info.sqlType)

  /** `(e)::tpe`, unless `e` already ends with that cast. */
  def castTo(e: SExpr, tpe: String): SExpr =
    val text = render(e).text
    if text.endsWith(s"::$tpe)") || text.endsWith(s"::$tpe") || text == s"CAST(NULL AS $tpe)" then e
    else sx("(", e, ")::", tpe)

  /** Calls on objects: math, BigDecimal, Option, java.time factories, StringContext, ... */
  private def staticCall(call: Call, t: Term, env: Env): Option[Shape] =
    val owner = ownerName(call.sym)
    val args = call.argss.flatten
    def a(i: Int): SExpr = sexpr(args(i), env)
    def result(e: SExpr): Shape = Scalar(e, infoOf(t))
    def fn(name: String): Shape = result(sx(name, "(", commaSep(args.map(x => sexpr(x, env))), ")"))
    def resultCast(e: SExpr): Shape =
      val info = infoOf(t)
      Scalar(cast(e, info), info)
    (owner, call.name) match
      case ("scala.Some$" | "scala.Option$", "apply") =>
        Some(te(args.head, env) match
          case Scalar(e, info) => Scalar(e, info.asNullable)
          case Row(rt, fs) => OptRow(TrueE, Row(rt, fs), rt)
          case NullValue => NullValue
          case other => fail(s"Can not wrap ${shapeDesc(other)} in Some", t))
      case ("scala.Option$", "empty") => Some(NullValue)
      case ("scala.math.BigDecimal$", "apply") if args.size == 1 => Some(resultCast(a(0)))
      case ("scala.math.BigDecimal$", n) if n.endsWith("2bigDecimal") => Some(resultCast(a(0)))
      case ("scala.math.BigInt$", _) => None
      case ("scala.math.package$" | "java.lang.Math", n) =>
        val info = infoOf(t)
        n match
          case "abs" => Some(fn("abs"))
          case "max" => Some(fn("GREATEST"))
          case "min" => Some(fn("LEAST"))
          case "pow" => Some(fn("power"))
          case "sqrt" | "cbrt" | "exp" | "floor" | "ceil" | "sin" | "cos" | "tan" | "asin" | "acos" | "atan" | "atan2" | "sign" =>
            Some(resultCast(sx(n, "(", commaSep(args.map(x => sexpr(x, env))), ")")))
          case "signum" => Some(resultCast(sx("sign(", a(0), ")")))
          case "log" => Some(fn("ln"))
          case "log10" => Some(fn("log"))
          case "toRadians" => Some(fn("radians"))
          case "toDegrees" => Some(fn("degrees"))
          case "round" => Some(Scalar(cast(sx("floor(", a(0), " + 0.5)"), info), info))
          case "rint" => Some(fn("round"))
          case "floorDiv" => Some(Scalar(floorDiv(a(0), a(1)), info))
          case "floorMod" => Some(Scalar(sx("(((", a(0), " % ", a(1), ") + ", a(1), ") % ", a(1), ")"), info))
          case _ => None
      case ("scala.StringContext$", _) => None
      case ("scala.StringContext", "s" | "raw") =>
        call.recv.map(stripTyped) match
          case Some(Apply(_, List(partsArg))) =>
            val parts = varargs(partsArg).map {
              case Literal(StringConstant(s)) => s
              case other => fail("Unsupported string interpolation", other)
            }
            val values = args.flatMap(varargs).map(v => toText(te(v, env), v))
            val pieces = parts.zipAll(values, "", Text("''")).flatMap { (p, v) =>
              val processed = if call.name == "s" then StringContext.processEscapes(p) else p
              List(Text(quoteString(processed)), v)
            }
            val nonEmpty = pieces.dropRight(1).filterNot(_ == Text("''"))
            Some(Scalar(
              sx(
                "(",
                Cat(nonEmpty.zipWithIndex.flatMap((e, i) => if i == 0 then List(e) else List(Text(" || "), e))),
                ")"
              ),
              textInfo
            ))
          case _ => None
      case ("java.time.LocalDate$", "now") => stable = true; Some(result(Text("CURRENT_DATE")))
      case ("java.time.LocalDateTime$", "now") => stable = true; Some(result(Text("LOCALTIMESTAMP")))
      case ("java.time.LocalTime$", "now") => stable = true; Some(result(Text("LOCALTIME")))
      case ("java.time.OffsetDateTime$" | "java.time.Instant$", "now") => stable = true; Some(result(Text("now()")))
      case ("java.time.LocalDate$", "of") => Some(fn("make_date"))
      case ("java.time.LocalTime$", "of") if args.size <= 3 =>
        Some(result(sx(
          "make_time(",
          commaSep(args.map(x => sexpr(x, env)) ++ List.fill(3 - args.size)(Text("0"))),
          ")"
        )))
      case ("java.time.LocalDateTime$", "of")
          if args.size >= 5 && args.size <= 6 && normalize(args.head.tpe) =:= TypeRepr.of[Int] =>
        Some(result(sx(
          "make_timestamp(",
          commaSep(args.map(x => sexpr(x, env)) ++ List.fill(6 - args.size)(Text("0"))),
          ")"
        )))
      case ("java.time.Instant$", "ofEpochSecond") if args.size == 1 => Some(result(sx("to_timestamp(", a(0), ")")))
      case ("java.time.Instant$", "ofEpochMilli") => Some(result(sx("to_timestamp(", a(0), " / 1000.0)")))
      case ("java.util.UUID", "randomUUID") => volatile = true; Some(result(Text("gen_random_uuid()")))
      case ("java.util.UUID", "fromString") => Some(resultCast(a(0)))
      case ("java.lang.String", "valueOf") if args.size == 1 =>
        Some(Scalar(toText(te(args.head, env), args.head), textInfo))
      case ("java.lang.Integer" | "java.lang.Long" | "java.lang.Double", "parseInt" | "parseLong" | "parseDouble") =>
        Some(resultCast(a(0)))
      case _ if call.recv.isEmpty || call.recv.exists(r => r.symbol.flags.is(Flags.Module)) => None
      case _ => None

  private def floorDiv(a: SExpr, b: SExpr): SExpr =
    sx(
      "((",
      a,
      " / ",
      b,
      ") - (CASE WHEN (",
      a,
      " % ",
      b,
      ") <> 0 AND ((",
      a,
      " < 0) <> (",
      b,
      " < 0)) THEN 1 ELSE 0 END))"
    )

  /** Converts a value to text like Scala's `toString` (close, not identical for floats). */
  def toText(s: Shape, at: Tree): SExpr = s match
    case Scalar(e, info) if info.kind == ScalarKind.Text && !info.nullable => e
    case Scalar(e, info) if info.nullable =>
      sx("COALESCE((", e, ")::text, 'None')")
    case Scalar(e, _) => sx("(", e, ")::text")
    case other => fail(s"Can not convert ${shapeDesc(other)} to a string in SQL", at)

  /** Calls on a value: operators, methods of String, Option, java.time, rows, ... */
  private def memberCall(recv0: Term, call: Call, t: Term, env: Env): Option[Shape] =
    val recv = stripConversion(recv0)
    val name = call.name
    val args = call.argss.flatten
    if isQueryType(recv.tpe) then Some(queryValue(recv, call, t, env))
    else
      val rs = te(recv, env)
      rs match
        case Row(rt, fields) => rowMember(rt, fields, recv, call, t, env)
        case o: OptRow => optRowMember(o, call, t, env)
        case Group(src, elem) => Some(groupValue(src, elem, Nil, None, distinct = false, call, t, env))
        case NullValue =>
          name match
            case "isEmpty" => Some(Scalar(TrueE, boolInfo))
            case "isDefined" | "nonEmpty" => Some(Scalar(FalseE, boolInfo))
            case "getOrElse" | "orElse" => Some(te(args.head, env))
            case "==" | "equals" => Some(Scalar(equality(NullValue, te(args.head, env), false, t), boolInfo))
            case "!=" => Some(Scalar(equality(NullValue, te(args.head, env), true, t), boolInfo))
            case _ => None
        case Scalar(e, info) => scalarMember(e, info, recv, call, t, env)
        case UnitValue => None
        case other => fail(s"Unsupported call ${name} on ${shapeDesc(other)}", t)

  private def rowMember(
      rt: TypeRepr,
      fields: List[(String, Shape)],
      recv: Term,
      call: Call,
      t: Term,
      env: Env
  ): Option[Shape] =
    val args = call.argss.flatten
    fields.find(_._1 == call.name) match
      case Some((_, s)) if args.isEmpty => Some(s)
      case _ =>
        call.name match
          case "copy" =>
            val named = args.collect { case NamedArg(n, v) => n -> v }.toMap
            val positional = args.filter {
              case NamedArg(_, _) => false
              case _ => true
            }
            Some(Row(
              rt,
              fields.zipWithIndex.map { case ((n, orig), i) =>
                named.get(n) match
                  case Some(v) => n -> coerce(te(v, env), rowFields(rt)(i)._3, v)
                  case None if i < positional.size =>
                    n -> coerce(te(positional(i), env), rowFields(rt)(i)._3, positional(i))
                  case None => n -> orig
              }
            ))
          case n if n.startsWith("copy$default$") =>
            val i = n.stripPrefix("copy$default$").toInt - 1
            Some(fields(i)._2)
          case "==" | "equals" => Some(Scalar(equality(Row(rt, fields), te(args.head, env), false, t), boolInfo))
          case "!=" => Some(Scalar(equality(Row(rt, fields), te(args.head, env), true, t), boolInfo))
          case _ => None

  private def optRowMember(o: OptRow, call: Call, t: Term, env: Env): Option[Shape] =
    val args = call.argss.flatten
    val present = presentExpr(o.present)
    call.name match
      case "isDefined" | "nonEmpty" => Some(Scalar(present, boolInfo))
      case "isEmpty" => Some(Scalar(sx("(NOT ", present, ")"), boolInfo))
      case "get" => Some(o.inner)
      case "map" =>
        applyLambda(args.head, List(o.inner), env) match
          case Scalar(e, info) => Some(Scalar(sx("(CASE WHEN ", present, " THEN ", e, " END)"), info.asNullable))
          case r: Row => Some(OptRow(o.present, r, r.tpe))
          case OptRow(p2, inner, rt) => Some(OptRow(sx("(", present, " AND ", presentExpr(p2), ")"), inner, rt))
          case NullValue => Some(NullValue)
          case other => fail(s"Unsupported result ${shapeDesc(other)}", t)
      case "flatMap" =>
        applyLambda(args.head, List(o.inner), env) match
          case Scalar(e, info) => Some(Scalar(sx("(CASE WHEN ", present, " THEN ", e, " END)"), info.asNullable))
          case OptRow(p2, inner, rt) => Some(OptRow(sx("(", present, " AND ", presentExpr(p2), ")"), inner, rt))
          case NullValue => Some(NullValue)
          case other => fail(s"Unsupported result ${shapeDesc(other)}", t)
      case "exists" =>
        Some(Scalar(
          sx(
            "(CASE WHEN ",
            present,
            " THEN ",
            scalar(applyLambda(args.head, List(o.inner), env), t)._1,
            " ELSE FALSE END)"
          ),
          boolInfo
        ))
      case "forall" =>
        Some(Scalar(
          sx(
            "(CASE WHEN ",
            present,
            " THEN ",
            scalar(applyLambda(args.head, List(o.inner), env), t)._1,
            " ELSE TRUE END)"
          ),
          boolInfo
        ))
      case "fold" =>
        val ifEmpty = te(call.argss.head.head, env)
        val f = applyLambda(call.argss(1).head, List(o.inner), env)
        Some(conditionalShape(List(present -> f), Some(ifEmpty), t))
      case "getOrElse" =>
        Some(conditionalShape(List(present -> o.inner), Some(te(args.head, env)), t))
      case "==" | "equals" => Some(Scalar(equality(o, te(args.head, env), false, t), boolInfo))
      case "!=" => Some(Scalar(equality(o, te(args.head, env), true, t), boolInfo))
      case _ => None

  private def scalarMember(e: SExpr, info: ScalarInfo, recv: Term, call: Call, t: Term, env: Env): Option[Shape] =
    val name = call.name
    val args = call.argss.flatten
    def arg(i: Int): SExpr = sexpr(args(i), env)
    def resultInfo: ScalarInfo = infoOf(t)
    def res(x: SExpr): Shape = Scalar(x, resultInfo)
    def resCast(x: SExpr): Shape =
      val ri = resultInfo
      Scalar(cast(x, ri), ri)
    val kind = info.kind
    if info.nullable then optionMember(e, info, call, t, env)
    else
      name match
        // Equality and ordering on any scalar type
        case "==" | "equals" | "eq" if args.size == 1 =>
          Some(Scalar(equality(Scalar(e, info), te(args.head, env), negate = false, t), boolInfo))
        case "!=" | "ne" if args.size == 1 =>
          Some(Scalar(equality(Scalar(e, info), te(args.head, env), negate = true, t), boolInfo))
        case "<" | "<=" | ">" | ">=" if args.size == 1 => Some(Scalar(bin(name, e, arg(0)), boolInfo))
        case "isBefore" => Some(Scalar(bin("<", e, arg(0)), boolInfo))
        case "isAfter" => Some(Scalar(bin(">", e, arg(0)), boolInfo))
        case "isEqual" => Some(Scalar(bin("=", e, arg(0)), boolInfo))
        case "compare" | "compareTo" if args.size == 1 =>
          Some(Scalar(
            sx("(CASE WHEN ", e, " < ", arg(0), " THEN -1 WHEN ", e, " > ", arg(0), " THEN 1 ELSE 0 END)"),
            intInfo
          ))
        case "toString" if args.isEmpty => Some(Scalar(toText(Scalar(e, info), t), textInfo))
        case "hashCode" => None
        case _ if kind == ScalarKind.Bool => boolMember(e, call, t, env)
        case _ if numericKinds(kind) => numericMember(e, info, call, t, env)
        case _ if kind == ScalarKind.Text => stringMember(e, call, t, env)
        case _ if Set(ScalarKind.Date, ScalarKind.Timestamp, ScalarKind.Timestamptz, ScalarKind.Time)(kind) =>
          temporalMember(e, info, call, t, env)
        case _ => None

  private def boolMember(e: SExpr, call: Call, t: Term, env: Env): Option[Shape] =
    val args = call.argss.flatten
    def arg(i: Int) = sexpr(args(i), env)
    call.name match
      case "&&" | "&" => Some(Scalar(bin("AND", e, arg(0)), boolInfo))
      case "||" | "|" => Some(Scalar(bin("OR", e, arg(0)), boolInfo))
      case "^" => Some(Scalar(bin("<>", e, arg(0)), boolInfo))
      case "unary_!" => Some(Scalar(sx("(NOT ", e, ")"), boolInfo))
      case _ => None

  private def numericMember(e: SExpr, info: ScalarInfo, call: Call, t: Term, env: Env): Option[Shape] =
    val args = call.argss.flatten
    def arg(i: Int) = sexpr(args(i), env)
    lazy val ri = infoOf(t)
    def res(x: SExpr) = Scalar(x, ri)
    def resCast(x: SExpr) = Scalar(cast(x, ri), ri)
    def isIntegral(tr: TypeRepr) = scalarInfo(tr).exists(i => integralKinds(i.kind))
    call.name match
      case "+" | "-" | "*" if args.size == 1 =>
        if normalize(args.head.tpe) =:= TypeRepr.of[String] then
          Some(Scalar(sx("(", toText(Scalar(e, info), t), " || ", arg(0), ")"), textInfo))
        else Some(resCast(bin(call.name, e, arg(0))))
      case "/" if args.size == 1 =>
        if isIntegral(t.tpe) then Some(resCast(bin("/", e, arg(0))))
        else Some(resCast(bin("/", cast(e, ri), arg(0))))
      case "%" if args.size == 1 => Some(resCast(bin("%", e, arg(0))))
      case "unary_-" => Some(res(sx("(-", e, ")")))
      case "unary_+" => Some(res(e))
      case "unary_~" => Some(res(sx("(~", e, ")")))
      case "&" => Some(res(bin("&", e, arg(0))))
      case "|" => Some(res(bin("|", e, arg(0))))
      case "^" => Some(res(bin("#", e, arg(0))))
      case "<<" => Some(res(bin("<<", e, arg(0))))
      case ">>" => Some(res(bin(">>", e, arg(0))))
      case "abs" => Some(res(sx("abs(", e, ")")))
      case "max" if args.size == 1 => Some(resCast(sx("GREATEST(", e, ", ", arg(0), ")")))
      case "min" if args.size == 1 => Some(resCast(sx("LEAST(", e, ", ", arg(0), ")")))
      case "sign" | "signum" => Some(resCast(sx("sign(", e, ")")))
      case "toInt" | "toLong" | "toShort" =>
        if integralKinds(info.kind) then Some(resCast(e))
        else Some(resCast(sx("trunc(", e, ")")))
      case "toDouble" | "toFloat" => Some(resCast(e))
      case "toChar" | "toByte" => None
      case "setScale" =>
        Some(resCast(sx("round(", e, ", ", arg(0), ")")))
      case "rounded" => Some(res(e))
      case "round" if args.isEmpty => Some(resCast(sx("round(", e, ")")))
      case "floor" => Some(resCast(sx("floor(", e, ")")))
      case "ceil" => Some(resCast(sx("ceil(", e, ")")))
      case "isWhole" => Some(Scalar(sx("(", e, " = trunc(", e, "))"), boolInfo))
      case "isNaN" => Some(Scalar(sx("(", e, " = 'NaN'::float8)"), boolInfo))
      case "pow" => Some(resCast(sx("power(", e, ", ", arg(0), ")")))
      case "toBigDecimal" => Some(resCast(e))
      case _ => None

  private def stringMember(e: SExpr, call: Call, t: Term, env: Env): Option[Shape] =
    val args = call.argss.flatten
    def arg(i: Int) = sexpr(args(i), env)
    lazy val ri = infoOf(t)
    def res(x: SExpr) = Scalar(x, ri)
    def resCast(x: SExpr) = Scalar(cast(x, ri), ri)
    def b(x: SExpr) = Scalar(x, boolInfo)
    call.name match
      case "+" | "concat" if args.size == 1 =>
        Some(Scalar(sx("(", e, " || ", toText(te(args.head, env), args.head), ")"), textInfo))
      case "length" | "size" => Some(Scalar(sx("char_length(", e, ")"), intInfo))
      case "isEmpty" => Some(b(sx("(char_length(", e, ") = 0)")))
      case "nonEmpty" => Some(b(sx("(char_length(", e, ") > 0)")))
      case "isBlank" => Some(b(sx("(char_length(btrim(", e, ")) = 0)")))
      case "toUpperCase" if args.isEmpty => Some(res(sx("upper(", e, ")")))
      case "toLowerCase" if args.isEmpty => Some(res(sx("lower(", e, ")")))
      case "trim" | "strip" => Some(res(sx("btrim(", e, ")")))
      case "stripLeading" => Some(res(sx("ltrim(", e, ")")))
      case "stripTrailing" => Some(res(sx("rtrim(", e, ")")))
      case "startsWith" if args.size == 1 => Some(b(sx("starts_with(", e, ", ", arg(0), ")")))
      case "endsWith" if args.size == 1 =>
        Some(b(sx("(right(", e, ", char_length(", arg(0), ")) = ", arg(0), ")")))
      case "contains" if args.size == 1 && normalize(args.head.tpe) <:< TypeRepr.of[CharSequence] =>
        Some(b(sx("(strpos(", e, ", ", arg(0), ") > 0)")))
      case "indexOf" if args.size == 1 && normalize(args.head.tpe) =:= TypeRepr.of[String] =>
        Some(Scalar(sx("(strpos(", e, ", ", arg(0), ") - 1)"), intInfo))
      case "substring" if args.size == 1 => Some(res(sx("substr(", e, ", ", arg(0), " + 1)")))
      case "substring" if args.size == 2 =>
        Some(res(sx("substr(", e, ", ", arg(0), " + 1, ", arg(1), " - ", arg(0), ")")))
      case "take" => Some(res(sx("left(", e, ", GREATEST(", arg(0), ", 0))")))
      case "drop" => Some(res(sx("substr(", e, ", GREATEST(", arg(0), ", 0) + 1)")))
      case "takeRight" => Some(res(sx("right(", e, ", GREATEST(", arg(0), ", 0))")))
      case "dropRight" => Some(res(sx("left(", e, ", GREATEST(char_length(", e, ") - ", arg(0), ", 0))")))
      case "reverse" => Some(res(sx("reverse(", e, ")")))
      case "replace" if args.size == 2 && normalize(args.head.tpe) <:< TypeRepr.of[CharSequence] =>
        Some(res(sx("replace(", e, ", ", arg(0), ", ", arg(1), ")")))
      case "replaceAll" if args.size == 2 => Some(res(sx("regexp_replace(", e, ", ", arg(0), ", ", arg(1), ", 'g')")))
      case "replaceFirst" if args.size == 2 => Some(res(sx("regexp_replace(", e, ", ", arg(0), ", ", arg(1), ")")))
      case "matches" if args.size == 1 => Some(b(sx("(", e, " ~ ('^(?:' || ", arg(0), " || ')$'))")))
      case "*" if args.size == 1 => Some(res(sx("repeat(", e, ", GREATEST(", arg(0), ", 0))")))
      case "capitalize" => Some(res(sx("(upper(left(", e, ", 1)) || substr(", e, ", 2))")))
      case "equalsIgnoreCase" => Some(b(sx("(lower(", e, ") = lower(", arg(0), "))")))
      case "toInt" | "toLong" | "toShort" | "toDouble" | "toFloat" | "toBoolean" => Some(resCast(e))
      case "repeat" if args.size == 1 => Some(res(sx("repeat(", e, ", ", arg(0), ")")))
      case "padTo" => None
      case _ => None

  private def temporalMember(e: SExpr, info: ScalarInfo, call: Call, t: Term, env: Env): Option[Shape] =
    val args = call.argss.flatten
    def arg(i: Int) = sexpr(args(i), env)
    lazy val ri = infoOf(t)
    def res(x: SExpr) = Scalar(x, ri)
    def resCast(x: SExpr) = Scalar(cast(x, ri), ri)
    def interval(unit: String, n: SExpr, negate: Boolean): Shape =
      val sign = if negate then "-" else ""
      val amount = if unit == "secs" then sx("(", n, ")::float8") else sx("(", n, ")::int4")
      resCast(sx("(", e, " + make_interval(", unit, " => ", sign, amount, "))"))
    val units = Map(
      "Years" -> "years",
      "Months" -> "months",
      "Weeks" -> "weeks",
      "Days" -> "days",
      "Hours" -> "hours",
      "Minutes" -> "mins",
      "Seconds" -> "secs"
    )
    def extract(field: String) = Scalar(sx("(extract(", field, " FROM ", e, "))::int4"), infoOf(t))
    call.name match
      case n if (n.startsWith("plus") || n.startsWith("minus")) && args.size == 1 =>
        val negate = n.startsWith("minus")
        val unitName = n.stripPrefix("plus").stripPrefix("minus")
        unitName match
          case "Millis" => Some(interval("secs", sx("(", arg(0), ")::float8 / 1000.0"), negate))
          case "Nanos" => None
          case u => units.get(u).map(interval(_, arg(0), negate))
      case "getYear" => Some(extract("YEAR"))
      case "getMonthValue" => Some(extract("MONTH"))
      case "getDayOfMonth" => Some(extract("DAY"))
      case "getDayOfYear" => Some(extract("DOY"))
      case "getHour" => Some(extract("HOUR"))
      case "getMinute" => Some(extract("MINUTE"))
      case "getSecond" => Some(Scalar(sx("(floor(extract(SECOND FROM ", e, ")))::int4"), infoOf(t)))
      case "toLocalDate" => Some(resCast(e))
      case "toLocalTime" => Some(resCast(e))
      case "toLocalDateTime" => Some(resCast(e))
      case "atStartOfDay" if args.isEmpty => Some(resCast(e))
      case "toInstant" | "toOffsetDateTime" => Some(res(e))
      case "getEpochSecond" => Some(Scalar(sx("(floor(extract(EPOCH FROM ", e, ")))::int8"), longInfo))
      case "toEpochMilli" => Some(Scalar(sx("(floor(extract(EPOCH FROM ", e, ") * 1000))::int8"), longInfo))
      case "toEpochDay" => Some(Scalar(sx("((", e, ") - DATE '1970-01-01')::int8"), longInfo))
      case _ => None

  private def optionMember(e: SExpr, info: ScalarInfo, call: Call, t: Term, env: Env): Option[Shape] =
    val args = call.argss.flatten
    val inner = Scalar(e, info.nonNull)
    def b(x: SExpr) = Scalar(x, boolInfo)
    call.name match
      case "isDefined" | "nonEmpty" => Some(b(sx("(", e, " IS NOT NULL)")))
      case "isEmpty" => Some(b(sx("(", e, " IS NULL)")))
      case "get" => Some(inner)
      case "getOrElse" | "orElse" =>
        val (d, _) = scalar(te(args.head, env), args.head)
        Some(Scalar(sx("COALESCE(", e, ", ", d, ")"), infoOf(t)))
      case "contains" =>
        Some(b(sx("COALESCE(", e, " = ", sexpr(args.head, env), ", FALSE)")))
      case "map" | "flatMap" =>
        val (r, ri) = scalar(applyLambda(args.head, List(inner), env), t)
        Some(Scalar(sx("(CASE WHEN ", e, " IS NOT NULL THEN ", r, " END)"), ri.asNullable))
      case "filter" | "filterNot" =>
        val (r, _) = scalar(applyLambda(args.head, List(inner), env), t)
        val cond = if call.name == "filter" then r else sx("(NOT ", r, ")")
        Some(Scalar(sx("(CASE WHEN ", e, " IS NOT NULL AND ", cond, " THEN ", e, " END)"), info))
      case "exists" =>
        val (r, _) = scalar(applyLambda(args.head, List(inner), env), t)
        Some(b(sx("(CASE WHEN ", e, " IS NOT NULL THEN ", r, " ELSE FALSE END)")))
      case "forall" =>
        val (r, _) = scalar(applyLambda(args.head, List(inner), env), t)
        Some(b(sx("(CASE WHEN ", e, " IS NOT NULL THEN ", r, " ELSE TRUE END)")))
      case "fold" =>
        val ifEmpty = te(call.argss.head.head, env)
        val f = applyLambda(call.argss(1).head, List(inner), env)
        Some(conditionalShape(List(sx("(", e, " IS NULL)") -> ifEmpty), Some(f), t))
      case "==" | "equals" => Some(b(equality(Scalar(e, info), te(args.head, env), false, t)))
      case "!=" => Some(b(equality(Scalar(e, info), te(args.head, env), true, t)))
      case "toString" => Some(Scalar(toText(Scalar(e, info), t), textInfo))
      case _ => None

  // ---------------------------------------------------------------------------------------------
  // Queries

  def tableSelect(tpe: TypeRepr, at: Tree): SelectQ = tableSelectOf(tableMeta(tpe, at))

  def tableSelectOf(meta: TableMeta): SelectQ =
    readsTables = true
    val alias = fresh("t")
    SelectQ(from = List(From.Tbl(meta, alias)), shape = tableShape(meta, alias))

  def tableShape(meta: TableMeta, alias: String): Shape =
    Row(meta.tpe, meta.columns.map(c => c.field -> Scalar(Text(s"$alias.${SqlIdent.quote(c.name)}"), c.info)))

  /** Translates a query. */
  def tq(t: Term, env: Env): SelectQ = t match
    case Inlined(_, bindings, expansion) =>
      inlineDepth += 1
      if inlineDepth > 64 then fail("Inlining too deep", t)
      try tq(expansion, bindDefinitions(bindings, env))
      finally inlineDepth -= 1
    case Typed(e, _) => tq(e, env)
    case Block(Nil, e) => tq(e, env)
    case Block(stats, e) => tq(e, bindDefinitions(stats, env))
    case i: Ident if env.contains(i.symbol) =>
      env(i.symbol) match
        case Binding.Lazy(rhs, e) => tq(rhs, e)
        case Binding.Value(Q(sel)) => sel
        case Binding.Value(Group(_, _)) =>
          fail("Only aggregates (size, sum, max, ...) can be computed on the rows of a group", t)
        case _ => fail("Not a query", t)
    case If(c, a, b) =>
      val cond = bool(c, env)
      val left = tq(a, env)
      val right = tq(b, env)
      val l = (if left.isSimple then left else wrap(left, t))
      val r = (if right.isSimple then right else wrap(right, t))
      wrap(Compound("UNION ALL", l.copy(where = l.where :+ cond), r.copy(where = r.where :+ sx("(NOT ", cond, ")"))), t)
    case _ if expandInline(t, env).isDefined =>
      withInline(t, env)(tq).get
    case CallOf(call) if call.name == "table" && isDslSymbol(call.sym) && call.targs.size == 1 =>
      tableSelect(call.targs.head, t)
    case CallOf(call)
        if call.name == "call" && call.recv.exists(r => normalize(r.tpe) <:< TypeRepr.of[PgFunction[?]]) =>
      val callE = dbFunctionCall(call.recv.get, call.argss.flatten, env)
      val elem = queryElem(t.tpe)
      val alias = fresh("f")
      var i = 0
      val shape = remapShape(
        protoShape(elem, t),
        () =>
          i += 1;
          Text(s"$alias._r$i")
        ,
        t
      )
      SelectQ(from = List(From.Fn(callE, alias)), shape = shape)
    case CallOf(call) if call.recv.exists(r => isQueryType(r.tpe)) =>
      querySelect(call.recv.get, call, t, env)
    case _ if fieldOf(t, env).isDefined =>
      fieldOf(t, env).get match
        case Q(sel) => sel
        case Group(_, _) => fail("Only aggregates (size, sum, max, ...) can be computed on the rows of a group", t)
        case other => fail(s"Expected a query, found ${shapeDesc(other)}", t)
    case other => fail(s"Unsupported query: ${show(other)}", other)

  /** `row.field` where `row` is a translated value (for example `pair._2`). */
  def fieldOf(t: Term, env: Env): Option[Shape] = stripTyped(t) match
    case sel @ Select(qual, name) if !isDslSymbol(sel.symbol) && !isQueryType(qual.tpe) && isRowType(qual.tpe) =>
      te(qual, env) match
        case Row(_, fields) => fields.find(_._1 == name).map(_._2)
        case _ => None
    case _ => None

  /** The table of a query that must be a plain `table[...]` (for inserts). */
  def plainTable(t: Term, env: Env): TableMeta =
    tq(t, env) match
      case SelectQ(List(From.Tbl(meta, _)), Nil, None, Nil, _, Nil, None, None, false, false) => meta
      case _ => fail("insert works on table[...] directly", t)

  /** A shape of type `t` with placeholder expressions, to be remapped. */
  def protoShape(t: TypeRepr, at: Tree): Shape =
    scalarInfo(t) match
      case Some(info) => Scalar(Text("?"), info)
      case None if isRowType(t) => Row(normalize(t), rowFields(t).map((_, n, ft) => n -> protoShape(ft, at)))
      case None =>
        optionArg(t) match
          case Some(inner) if isRowType(inner) => OptRow(Text("?"), protoShape(inner, at), normalize(inner))
          case _ if normalize(t) =:= TypeRepr.of[Unit] => UnitValue
          case _ => fail(s"Unsupported result type ${t.show}", at)

  private def simplify(s: SelectQ, at: Tree): SelectQ = if s.isSimple && !s.pendingGroup then s else wrap(s, at)

  /** Query operations returning a query. */
  def querySelect(recv: Term, call: Call, t: Term, env: Env): SelectQ =
    val args = call.argss.flatten
    def s0 = tq(recv, env)
    call.name match
      case "filter" | "withFilter" | "filterNot" =>
        val s = s0
        val negate = call.name == "filterNot"
        if s.pendingGroup then
          val c = scalar(applyLambda(args.head, List(s.shape), env), t)._1
          s.copy(having = s.having :+ (if negate then sx("(NOT ", c, ")") else c))
        else
          val base = if s.isSimple then s else wrap(s, t)
          val c = scalar(applyLambda(args.head, List(base.shape), env), t)._1
          base.copy(where = base.where :+ (if negate then sx("(NOT ", c, ")") else c))
      case "map" =>
        val s = s0
        val base = if s.distinct then wrap(s, t) else s
        val shape = applyLambda(args.head, List(base.shape), env)
        base.copy(shape = coerce(shape, queryElem(t.tpe), t), pendingGroup = false)
      case "flatMap" =>
        val outer = simplify(s0, t)
        val inner = applyLambdaQuery(args.head, List(outer.shape), env)
        if inner.isSimple && !inner.pendingGroup && inner.from.nonEmpty then
          SelectQ(
            from = outer.from ++ inner.from,
            where = outer.where ++ inner.where,
            shape = inner.shape,
            orderBy = outer.orderBy ++ inner.orderBy
          )
        else
          val (item, shape, order) = asFromItem(inner, lateral = true, t)
          SelectQ(from = outer.from :+ item, where = outer.where, shape = shape, orderBy = outer.orderBy ++ order)
      case "sortBy" =>
        val s0v = s0
        val s = if s0v.limit.isDefined || s0v.offset.isDefined || s0v.pendingGroup then wrap(s0v, t) else s0v
        val keyShape = applyLambda(call.argss.head.head, List(s.shape), env)
        val keys = flatten(keyShape, t)
        val ordArg = call.argss.lift(1).flatMap(_.headOption)
        val dirs = ordArg.map(orderingDirections(_, keys.size)).getOrElse(List.fill(keys.size)(false))
        val newKeys = keys.zip(dirs).map { case ((e, info), desc) =>
          OrderKey(e, desc, if info.nullable then Some(!desc) else None)
        }
        if s.distinct then
          val projected = flatten(s.shape, t).map(c => render(c._1).text)
          if !newKeys.forall(k => projected.contains(render(k.e).text)) then
            fail(
              "A distinct query can only be sorted by values it returns: map to the sort key first, or sort before distinct",
              t
            )
        s.copy(orderBy = newKeys ++ s.orderBy)
      case "take" =>
        val s = noPendingGroup(s0, t)
        val n = nonNegative(args.head, env)
        s.copy(limit = Some(s.limit.fold(n)(l => sx("LEAST(", l, ", ", n, ")"))))
      case "drop" =>
        val s = noPendingGroup(s0, t)
        val n = nonNegative(args.head, env)
        s.copy(
          offset = Some(s.offset.fold(n)(o => sx("(", o, " + ", n, ")"))),
          limit = s.limit.map(l => sx("GREATEST(", l, " - ", n, ", 0)"))
        )
      case "slice" =>
        val s = noPendingGroup(s0, t)
        val from = nonNegative(args.head, env)
        val until = sexpr(args(1), env)
        val count = sx("GREATEST(", until, " - ", from, ", 0)")
        val withOffset = s.copy(
          offset = Some(s.offset.fold(from)(o => sx("(", o, " + ", from, ")"))),
          limit = s.limit.map(l => sx("GREATEST(", l, " - ", from, ", 0)"))
        )
        withOffset.copy(limit = Some(withOffset.limit.fold(count)(l => sx("LEAST(", l, ", ", count, ")"))))
      case "distinct" =>
        val s = s0
        val base = if s.limit.isDefined || s.offset.isDefined || s.pendingGroup then wrap(s, t) else s
        val projected = flatten(base.shape, t).map(c => render(c._1).text)
        val keptOrder =
          if base.orderBy.forall(k => projected.contains(render(k.e).text)) then base.orderBy
          else fail("distinct after sortBy on a key that is not returned: sort after distinct", t)
        base.copy(distinct = true, orderBy = keptOrder)
      case "groupBy" =>
        val s = simplify(s0, t)
        val key = applyLambda(args.head, List(s.shape), env)
        val keyExprs = flatten(key, t).map(_._1)
        val pairType = queryElem(t.tpe)
        SelectQ(
          from = s.from,
          where = s.where,
          groupBy = Some(keyExprs),
          shape = Row(pairType, List("_1" -> key, "_2" -> Group(s, s.shape))),
          pendingGroup = true
        )
      case "join" | "leftJoin" =>
        val left = simplify(s0, t)
        val right = tq(call.argss.head.head, env)
        val onFn = call.argss(1).head
        val pairType = queryElem(t.tpe)
        if call.name == "join" then
          right.from match
            case List(tbl: From.Tbl) if right.isSimple && right.orderBy.isEmpty =>
              val on = scalar(applyLambda(onFn, List(left.shape, right.shape), env), t)._1
              left.copy(
                from = left.from :+ From.Join("JOIN", tbl, and(right.where :+ on)),
                shape = Row(pairType, List("_1" -> left.shape, "_2" -> right.shape))
              )
            case _ =>
              val (item, rshape, _) = asFromItem(right.copy(orderBy = Nil), lateral = false, t)
              val on = scalar(applyLambda(onFn, List(left.shape, rshape), env), t)._1
              left.copy(
                from = left.from :+ From.Join("JOIN", item, on),
                shape = Row(pairType, List("_1" -> left.shape, "_2" -> rshape))
              )
        else
          val flagged = right.copy(
            orderBy = Nil,
            shape = Row(TypeRepr.of[Unit], List("p" -> Scalar(TrueE, boolInfo), "v" -> right.shape))
          )
          val (item, flaggedShape, _) = asFromItem(flagged, lateral = false, t)
          val (present, rshape) = flaggedShape match
            case Row(_, List(("p", Scalar(p, _)), ("v", v))) => (p, v)
            case _ => fail("internal error in leftJoin", t)
          val on = scalar(applyLambda(onFn, List(left.shape, rshape), env), t)._1
          val rowType = normalize(queryElem(call.argss.head.head.tpe))
          val optional = optionalOf(present, rshape, rowType, t)
          left.copy(
            from = left.from :+ From.Join("LEFT JOIN", item, on),
            shape = Row(pairType, List("_1" -> left.shape, "_2" -> optional))
          )
      case "++" | "concat" | "intersect" | "diff" =>
        val op = call.name match
          case "intersect" => "INTERSECT ALL"
          case "diff" => "EXCEPT ALL"
          case _ => "UNION ALL"
        val l = s0
        val r = tq(args.head, env)
        wrap(
          Compound(
            op,
            l.copy(orderBy = if l.limit.isDefined then l.orderBy else Nil),
            r.copy(orderBy = if r.limit.isDefined then r.orderBy else Nil)
          ),
          t
        )
      case "maxBy" | "minBy" | "maxByOption" | "minByOption" | "head" | "headOption" | "max" | "min" | "maxOption" | "minOption" =>
        fail(s"${call.name} returns a single value, not a query", t)
      case other => fail(s"Query.$other is not supported here", t)

  /** Wraps a row (or scalar) shape coming from the nullable side of a left join. */
  private def optionalOf(present: SExpr, s: Shape, rowType: TypeRepr, at: Tree): Shape = s match
    case Scalar(e, info) => Scalar(e, info.asNullable)
    case r: Row => OptRow(present, r, rowType)
    case other => fail(s"leftJoin on ${shapeDesc(other)} is not supported", at)

  private def noPendingGroup(s: SelectQ, at: Tree): SelectQ =
    if s.pendingGroup then fail("groupBy must be followed by map", at) else s

  private def nonNegative(t: Term, env: Env): SExpr = stripTyped(t) match
    case Literal(IntConstant(v)) if v >= 0 => Text(v.toString)
    case _ => sx("GREATEST(", sexpr(t, env), ", 0)")

  /** Directions (true = descending) of an `Ordering` argument for `n` keys. */
  def orderingDirections(ord: Term, n: Int): List[Boolean] =
    def go(o: Term): List[Boolean] = stripTyped(o) match
      case Inlined(_, _, e) => go(e)
      case Select(inner, "reverse") => go(inner).map(!_)
      case Apply(Select(inner, "reverse"), Nil) => go(inner).map(!_)
      case CallOf(c)
          if c.name.startsWith("Tuple") && c.sym.maybeOwner.fullName.startsWith("scala.math.Ordering") &&
            c.argss.nonEmpty =>
        c.argss.last.flatMap(go)
      case CallOf(c) if c.name == "Tuple" + n => c.argss.lastOption.toList.flatten.flatMap(go)
      case _ => List(false)
    val dirs = go(ord)
    if dirs.size == n then dirs
    else if dirs.size == 1 then List.fill(n)(dirs.head)
    else List.fill(n)(false)

  // ---------------------------------------------------------------------------------------------
  // Query values: aggregates and single elements

  private def aggregateBase(s: SelectQ, at: Tree): SelectQ =
    val base = if s.isSimple && !s.pendingGroup then s else wrap(s, at)
    base.copy(orderBy = Nil)

  def subquery(sel: SelectQ): SExpr = SExpr.Sub(sel)

  def queryValue(recv: Term, call: Call, t: Term, env: Env): Shape =
    val args = call.argss.flatten
    // Aggregates over the rows of a group
    groupOf(recv, env) match
      case Some((src, elem, filters, mapped, distinct)) =>
        return groupValue(src, elem, filters, mapped, distinct, call, t, env)
      case None => ()
    def s = tq(recv, env)
    def single(sel: SelectQ): Shape =
      val limited = sel.copy(limit = Some(sel.limit.fold[SExpr](Text("1"))(l => sx("LEAST(", l, ", 1)"))))
      flatten(limited.shape, t) match
        case List((_, info)) =>
          val withCol = limited
          Scalar(subquery(withCol), info)
        case _ =>
          fail(
            s"${call.name} of a query returning several columns can only be used at the top level of db { ... } or in a val of a dbFunction",
            t
          )
    call.name match
      case "size" | "length" =>
        val b = aggregateBase(s, t)
        Scalar(subquery(b.copy(shape = Scalar(Text("count(*)::int4"), intInfo))), intInfo)
      case "count" =>
        val b = aggregateBase(s, t)
        val c = scalar(applyLambda(args.head, List(b.shape), env), t)._1
        Scalar(subquery(b.copy(where = b.where :+ c, shape = Scalar(Text("count(*)::int4"), intInfo))), intInfo)
      case "isEmpty" | "nonEmpty" =>
        val b = aggregateBase(s, t)
        val ex = sx("EXISTS ", subquery(b.copy(shape = Scalar(Text("1"), intInfo))))
        Scalar(if call.name == "isEmpty" then sx("(NOT ", ex, ")") else ex, boolInfo)
      case "exists" | "forall" =>
        val b = aggregateBase(s, t)
        val c = scalar(applyLambda(args.head, List(b.shape), env), t)._1
        if call.name == "exists" then
          Scalar(sx("EXISTS ", subquery(b.copy(where = b.where :+ c, shape = Scalar(Text("1"), intInfo)))), boolInfo)
        else
          Scalar(
            sx(
              "(NOT EXISTS ",
              subquery(b.copy(where = b.where :+ sx("(NOT ", c, ")"), shape = Scalar(Text("1"), intInfo))),
              ")"
            ),
            boolInfo
          )
      case "contains" =>
        val b = aggregateBase(s, t)
        val c = equality(b.shape, te(args.head, env), negate = false, t)
        Scalar(sx("EXISTS ", subquery(b.copy(where = b.where :+ c, shape = Scalar(Text("1"), intInfo)))), boolInfo)
      case "sum" =>
        val b = aggregateBase(s, t)
        val (e, info) = scalar(b.shape, t)
        Scalar(
          subquery(b.copy(shape = Scalar(castTo(sx("COALESCE(sum(", e, "), 0)"), info.sqlType), info))),
          info.nonNull
        )
      case "max" | "min" | "maxOption" | "minOption" =>
        val b = aggregateBase(s, t)
        b.shape match
          case Scalar(e, info) =>
            val fn = if call.name.startsWith("max") then "max" else "min"
            val ri = if call.name.endsWith("Option") then info.asNullable else info
            Scalar(subquery(b.copy(shape = Scalar(sx(fn, "(", e, ")"), ri))), ri)
          case _ =>
            fail(s"${call.name} of rows: use maxBy/minBy, or use it at the top level of db { ... }", t)
      case "average" =>
        val b = aggregateBase(s, t)
        val (e, _) = scalar(b.shape, t)
        val ri = doubleInfo.asNullable
        Scalar(subquery(b.copy(shape = Scalar(sx("(avg(", e, "))::float8"), ri))), ri)
      case "head" | "headOption" =>
        val sel = s
        val r = single(sel)
        if call.name == "headOption" then
          r match
            case Scalar(e, info) => Scalar(e, info.asNullable)
            case other => other
        else r
      case "maxBy" | "minBy" | "maxByOption" | "minByOption" =>
        val sorted = sortedForBy(recv, call, t, env)
        val r = single(sorted)
        if call.name.endsWith("Option") then
          r match
            case Scalar(e, info) => Scalar(e, info.asNullable)
            case other => other
        else r
      case "update" | "delete" =>
        fail(s"${call.name} is a statement: use it at the top level of db { ... } or as a statement in a dbFunction", t)
      case "foreach" => fail("foreach is only supported as a loop in a dbFunction body", t)
      case _ => Q(querySelect(recv, call, t, env))

  /** `maxBy(f)` is `sortBy(f).reverse.head`. */
  def sortedForBy(recv: Term, call: Call, t: Term, env: Env): SelectQ =
    val s0 = tq(recv, env)
    val s = if s0.isSimple then s0 else wrap(s0, t)
    val keys = flatten(applyLambda(call.argss.head.head, List(s.shape), env), t)
    val ordArg = call.argss.lift(1).flatMap(_.headOption)
    val base = ordArg.map(orderingDirections(_, keys.size)).getOrElse(List.fill(keys.size)(false))
    val desc = if call.name.startsWith("max") then base.map(!_) else base
    s.copy(orderBy = keys.zip(desc).map { case ((e, info), d) =>
      OrderKey(e, d, if info.nullable then Some(!d) else None)
    })

  /** Recognizes `g`, `g.filter(...)`, `g.map(...)`, `g.distinct` over a group. */
  private def groupOf(t: Term, env: Env): Option[(SelectQ, Shape, List[SExpr], Option[Shape], Boolean)] =
    stripTyped(t) match
      case i: Ident if env.contains(i.symbol) =>
        env(i.symbol) match
          case Binding.Value(Group(src, elem)) => Some((src, elem, Nil, None, false))
          case Binding.Lazy(rhs, e) => groupOf(rhs, e)
          case _ => None
      case other if fieldOf(other, env).isDefined =>
        fieldOf(other, env) match
          case Some(Group(src, elem)) => Some((src, elem, Nil, None, false))
          case _ => None
      case CallOf(c) if c.recv.isDefined && isDslSymbol(c.sym) =>
        groupOf(c.recv.get, env).map { (src, elem, filters, mapped, distinct) =>
          val current = mapped.getOrElse(elem)
          c.name match
            case "filter" | "withFilter" =>
              if mapped.isDefined then fail("filter after map on a group is not supported: filter first", t)
              (src, elem, filters :+ scalar(applyLambda(c.argss.head.head, List(elem), env), t)._1, None, distinct)
            case "filterNot" =>
              (
                src,
                elem,
                filters :+ sx("(NOT ", scalar(applyLambda(c.argss.head.head, List(elem), env), t)._1, ")"),
                None,
                distinct
              )
            case "map" => (src, elem, filters, Some(applyLambda(c.argss.head.head, List(current), env)), distinct)
            case "distinct" => (src, elem, filters, mapped, true)
            case other => fail(s"$other is not supported on the rows of a group", t)
        }
      case _ => None

  def groupValue(
      src: SelectQ,
      elem: Shape,
      filters: List[SExpr],
      mapped: Option[Shape],
      distinct: Boolean,
      call: Call,
      t: Term,
      env: Env
  ): Shape =
    val args = call.argss.flatten
    val current = mapped.getOrElse(elem)
    val filterClause = if filters.isEmpty then Text("") else sx(" FILTER (WHERE ", and(filters), ")")
    val dist = if distinct then "DISTINCT " else ""
    def valueExpr: (SExpr, ScalarInfo) = scalar(current, t)
    def agg(fn: String, e: SExpr): SExpr = sx(fn, "(", dist, e, ")", filterClause)
    call.name match
      case "size" | "length" =>
        if distinct then Scalar(sx("(", agg("count", valueExpr._1), ")::int4"), intInfo)
        else Scalar(sx("(count(*)", filterClause, ")::int4"), intInfo)
      case "count" =>
        val c = scalar(applyLambda(args.head, List(elem), env), t)._1
        Scalar(sx("(count(*) FILTER (WHERE ", and(filters :+ c), "))::int4"), intInfo)
      case "sum" =>
        val (e, info) = valueExpr
        Scalar(sx("(COALESCE(", agg("sum", e), ", 0))::", info.sqlType), info.nonNull)
      case "max" | "min" | "maxOption" | "minOption" =>
        val (e, info) = valueExpr
        val fn = if call.name.startsWith("max") then "max" else "min"
        Scalar(agg(fn, e), if call.name.endsWith("Option") then info.asNullable else info)
      case "average" =>
        val (e, _) = valueExpr
        Scalar(sx("(", agg("avg", e), ")::float8"), doubleInfo.asNullable)
      case "exists" =>
        val c = scalar(applyLambda(args.head, List(current), env), t)._1
        Scalar(sx("COALESCE(", agg("bool_or", c), ", FALSE)"), boolInfo)
      case "forall" =>
        val c = scalar(applyLambda(args.head, List(current), env), t)._1
        Scalar(sx("COALESCE(", agg("bool_and", c), ", TRUE)"), boolInfo)
      case "isEmpty" => Scalar(sx("(count(*)", filterClause, " = 0)"), boolInfo)
      case "nonEmpty" => Scalar(sx("(count(*)", filterClause, " > 0)"), boolInfo)
      case "contains" =>
        val c = equality(current, te(args.head, env), negate = false, t)
        Scalar(sx("COALESCE(", agg("bool_or", c), ", FALSE)"), boolInfo)
      case other => fail(
          s"$other is not supported on the rows of a group (use size, sum, max, min, average, exists, forall, count)",
          t
        )
