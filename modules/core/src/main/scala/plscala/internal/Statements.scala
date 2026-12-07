package plscala.internal

import plscala.*

import scala.collection.mutable.ListBuffer

/** DML statements, top-level `db` statements and PL/pgSQL function bodies. */
private[plscala] trait Statements extends Translate:
  import q.reflect.*
  import SExpr.*
  import Shape.*

  // ---------------------------------------------------------------------------------------------
  // DML

  final case class Dml(sql: SExpr, returning: Option[Shape], optional: Boolean)

  private def isTableType(t: TypeRepr): Boolean = normalize(t) <:< TypeRepr.of[Table[?]]
  private def isInsertType(t: TypeRepr): Boolean = normalize(t) <:< TypeRepr.of[Insert[?]]

  private final case class InsertParts(meta: TableMeta, alias: String, row: Shape, ignore: Boolean, partial: Boolean)

  private def insertParts(t: Term, env: Env): InsertParts = stripTyped(t) match
    case Inlined(_, bindings, e) => insertParts(e, bindDefinitions(bindings, env))
    case CallOf(c) if c.name == "onConflictIgnore" => insertParts(c.recv.get, env).copy(ignore = true)
    case CallOf(c) if (c.name == "insert" || c.name == "insertPartial") && c.recv.exists(r => isTableType(r.tpe)) =>
      val meta = plainTable(c.recv.get, env)
      val row = te(c.argss.head.head, env)
      val partial = c.name == "insertPartial"
      InsertParts(meta, fresh("t"), row, ignore = false, partial)
    case other => fail(s"Unsupported insert: ${show(other)}", other)

  private def renderInsert(p: InsertParts, at: Tree): SExpr =
    writes = true
    val fields = p.row match
      case Row(_, fs) => fs
      case other => fail(s"insert needs a ${p.meta.tpe.show} value, found ${shapeDesc(other)}", at)
    val cols =
      if p.partial then namedColumns(p.meta, fields, "insertPartial", at)
      else p.meta.columns.zip(fields).filterNot(_._1.generated)
    val names = cols.map(c => Text(SqlIdent.quote(c._1.name)))
    val values = cols.map((c, f) => castTo(scalar(f._2, at)._1, c.info.sqlType))
    sx(
      s"INSERT INTO ${p.meta.qualified} AS ${p.alias} (",
      commaSep(names),
      ") VALUES (",
      commaSep(values),
      ")",
      if p.ignore then " ON CONFLICT DO NOTHING" else ""
    )

  /** Matches the fields of a named tuple to the columns of `meta`, by field name. */
  private def namedColumns(
      meta: TableMeta,
      fields: List[(String, Shape)],
      op: String,
      at: Tree
  ): List[(ColMeta, (String, Shape))] =
    if fields.isEmpty then fail(s"$op needs at least one field", at)
    fields.map { (name, shape) =>
      meta.columns.find(_.field == name) match
        case None =>
          fail(
            s"$op: ${meta.qualified} has no field '$name' (fields: ${meta.columns.map(_.field).mkString(", ")}). Use a named tuple like (field = value)",
            at
          )
        case Some(col) =>
          shape match
            case Scalar(_, info) if info.kind != col.info.kind =>
              fail(
                s"$op: field '$name' has type ${info.scalaType.show} but column ${col.name} is ${col.info.sqlType}",
                at
              )
            case Scalar(_, info) if info.nullable && !col.info.nullable =>
              fail(s"$op: field '$name' is optional but column ${col.name} is NOT NULL", at)
            case _ => ()
          col -> (name, shape)
    }

  private def tableTarget(s: SelectQ, op: String, at: Tree): (TableMeta, String) = s.from match
    case List(From.Tbl(meta, alias)) if s.isSimple && !s.pendingGroup =>
      val expected = flatten(tableShape(meta, alias), at).map(c => render(c._1).text)
      val actual = flatten(s.shape, at).map(c => render(c._1).text)
      if expected != actual then fail(s"$op works on table rows: call it before map", at)
      (meta, alias)
    case _ => fail(
        s"$op works on a table filtered with filter/withFilter (no joins, sortBy, take, drop, distinct or groupBy)",
        at
      )

  /** Recognizes insert, update, delete (optionally with returning). */
  def dml(t: Term, env: Env): Option[Dml] = stripTyped(t) match
    case _ if expandInline(t, env).isDefined =>
      withInline(t, env)(dml).flatten
    case Inlined(_, bindings, e) if bindings.nonEmpty || true => dml(e, bindDefinitions(bindings, env))
    case Block(stats, e) if stats.forall(isDefinition) && dmlLike(e) => dml(e, bindDefinitions(stats, env))
    case CallOf(c) if c.name == "returning" && c.recv.exists(r => isInsertType(r.tpe)) =>
      val p = insertParts(c.recv.get, env)
      val shape = applyLambda(c.argss.head.head, List(tableShape(p.meta, p.alias)), env)
      val cols = flatten(shape, t).map(_._1)
      Some(Dml(sx(renderInsert(p, t), " RETURNING ", commaSep(cols)), Some(shape), p.ignore))
    case CallOf(c)
        if (c.name == "insert" || c.name == "insertPartial" || c.name == "onConflictIgnore") && isInsertType(t.tpe) =>
      Some(Dml(renderInsert(insertParts(t, env), t), None, false))
    case CallOf(c) if c.name == "update" && c.recv.exists(r => isQueryType(r.tpe)) && isDslSymbol(c.sym) =>
      val s = tq(c.recv.get, env)
      val (meta, alias) = tableTarget(s, "update", t)
      val updated = applyLambda(c.argss.head.head, List(s.shape), env)
      val newFields = updated match
        case Row(_, fs) => fs
        case other =>
          fail(s"update must return a ${meta.tpe.show}, for example row => row.copy(...); found ${shapeDesc(other)}", t)
      val sets = meta.columns.zip(newFields).flatMap { (c, f) =>
        val e = scalar(f._2, t)._1
        val original = s"$alias.${SqlIdent.quote(c.name)}"
        if render(e).text == original then Nil
        else List(sx(SqlIdent.quote(c.name), " = ", castTo(e, c.info.sqlType)))
      }
      val setClause = if sets.isEmpty then
        List(Text(s"${SqlIdent.quote(meta.columns.head.name)} = $alias.${SqlIdent.quote(meta.columns.head.name)}"))
      else sets
      writes = true
      val where = if s.where.isEmpty then Text("") else sx(" WHERE ", and(s.where))
      Some(Dml(sx(s"UPDATE ${meta.qualified} AS $alias SET ", commaSep(setClause), where), None, false))
    case CallOf(c) if c.name == "set" && c.recv.exists(r => isQueryType(r.tpe)) && isDslSymbol(c.sym) =>
      val s = tq(c.recv.get, env)
      val (meta, alias) = tableTarget(s, "set", t)
      val fields = applyLambda(c.argss.head.head, List(s.shape), env) match
        case Row(_, fs) => fs
        case other => fail(s"set must return a named tuple, like row => (field = value); found ${shapeDesc(other)}", t)
      val sets = namedColumns(meta, fields, "set", t).map { (col, f) =>
        sx(SqlIdent.quote(col.name), " = ", castTo(scalar(f._2, t)._1, col.info.sqlType))
      }
      writes = true
      val where = if s.where.isEmpty then Text("") else sx(" WHERE ", and(s.where))
      Some(Dml(sx(s"UPDATE ${meta.qualified} AS $alias SET ", commaSep(sets), where), None, false))
    case CallOf(c) if c.name == "delete" && c.recv.exists(r => isQueryType(r.tpe)) && isDslSymbol(c.sym) =>
      val s = tq(c.recv.get, env)
      val (meta, alias) = tableTarget(s, "delete", t)
      writes = true
      val where = if s.where.isEmpty then Text("") else sx(" WHERE ", and(s.where))
      Some(Dml(sx(s"DELETE FROM ${meta.qualified} AS $alias", where), None, false))
    case _ => None

  private def dmlLike(t: Term): Boolean = stripTyped(t) match
    case CallOf(c) =>
      Set("returning", "insert", "insertPartial", "onConflictIgnore", "update", "set", "delete").contains(c.name) &&
      isDslSymbol(c.sym)
    case _ => false

  // ---------------------------------------------------------------------------------------------
  // Top-level db { ... }

  enum Top:
    case Rows(sel: SelectQ)
    case One(sel: SelectQ, optional: Boolean)
    case Count(sql: SExpr)
    case Returning(sql: SExpr, shape: Shape, optional: Boolean)

  def topLevel(t: Term, env: Env): Top =
    dml(t, env) match
      case Some(Dml(sql, None, _)) => Top.Count(sql)
      case Some(Dml(sql, Some(s), opt)) => Top.Returning(sql, s, opt)
      case None =>
        stripTyped(t) match
          case Inlined(_, bindings, e) => topLevel(e, bindDefinitions(bindings, env))
          case Block(stats, e) =>
            if !stats.forall(isDefinition) then
              fail("db { ... } compiles to a single statement. Use dbFunction for several statements.", t)
            topLevel(e, bindDefinitions(stats, env))
          case _ if isQueryType(t.tpe) => Top.Rows(tq(t, env))
          case CallOf(c) if c.recv.exists(r => isQueryType(r.tpe)) && isDslSymbol(c.sym) && singleOps(c.name) =>
            val recv = c.recv.get
            val sel = c.name match
              case "head" | "headOption" => tq(recv, env)
              case _ => sortedForBy(recv, c, t, env)
            val limited = sel.copy(limit = Some(sel.limit.fold[SExpr](Text("1"))(l => sx("LEAST(", l, ", 1)"))))
            Top.One(limited, optional = c.name.endsWith("Option"))
          case _ =>
            te(t, env) match
              case Scalar(SExpr.Sub(sel: SelectQ), info) if sel.from.nonEmpty =>
                sel.shape match
                  case Scalar(e, _) => Top.One(sel.copy(shape = Scalar(e, info)), optional = false)
                  case _ => Top.One(SelectQ(shape = Scalar(SExpr.Sub(sel), info)), optional = false)
              case s => Top.One(SelectQ(shape = s), optional = false)

  private val singleOps = Set("head", "headOption", "maxBy", "minBy", "maxByOption", "minByOption")

  // ---------------------------------------------------------------------------------------------
  // PL/pgSQL

  sealed trait Stmt
  final case class Line(e: SExpr) extends Stmt
  final case class IfS(branches: List[(SExpr, List[Stmt])], otherwise: List[Stmt]) extends Stmt
  final case class WhileS(cond: SExpr, body: List[Stmt]) extends Stmt
  final case class ForQueryS(vars: List[String], src: Source, body: List[Stmt]) extends Stmt
  final case class ForRangeS(v: String, from: SExpr, to: SExpr, step: Option[SExpr], body: List[Stmt]) extends Stmt
  final case class TryS(body: List[Stmt], handler: List[Stmt]) extends Stmt

  val declarations = ListBuffer.empty[(String, String)]
  private var statementDepth = 0

  def declare(name: String, info: ScalarInfo): String =
    val clean = name.toLowerCase.replaceAll("[^a-z0-9_]", "")
    val v = s"_v${declarations.size + 1}_${clean.take(40)}"
    declarations += v -> info.sqlType
    v

  /** Declares one variable per column of `proto` and returns the shape over them. */
  def declareShape(proto: Shape, name: String, at: Tree): (Shape, List[String]) =
    val vars = ListBuffer.empty[String]
    def go(s: Shape, n: String): Shape = s match
      case Scalar(_, info) =>
        val v = declare(n, info)
        vars += v
        Scalar(Text(v), info)
      case Row(t, fs) => Row(t, fs.map((fn, f) => fn -> go(f, s"${n}_$fn")))
      case OptRow(_, inner, t) =>
        val p = declare(s"${n}_present", boolInfo)
        vars += p
        OptRow(Text(p), go(inner, n), t)
      case UnitValue => UnitValue
      case other => fail(s"Can not store ${shapeDesc(other)} in a variable", at)
    (go(proto, name), vars.toList)

  def assignAll(vars: List[String], values: List[SExpr]): List[Stmt] =
    vars.zip(values).map((v, e) => Line(sx(v, " := ", e)))

  private def isNothing(t: TypeRepr): Boolean = normalize(t) =:= TypeRepr.of[Nothing]

  /** True when translating `t` needs PL/pgSQL statements (it can not be a plain SQL expression). */
  def needsStatements(t: Tree): Boolean =
    var found = false
    val acc = new TreeTraverser:
      override def traverseTree(tree: Tree)(owner: Symbol): Unit =
        if !found then
          tree match
            case term: Term if isLambda(term) =>
              () // lambdas of queries are pure; errors are reported when translating them
            case _: While | _: Assign | _: Try | _: Return => found = true
            case term: Term if isNothing(term.tpe) => found = true
            case v: ValDef if v.symbol.flags.is(Flags.Mutable) => found = true
            case term: Term =>
              stripTyped(term) match
                case CallOf(c)
                    if isDslSymbol(c.sym) && Set(
                      "raise",
                      "notice",
                      "update",
                      "delete",
                      "insert",
                      "returning",
                      "onConflictIgnore",
                      "foreach"
                    ).contains(c.name) =>
                  found = true
                case CallOf(c)
                    if Set("println", "require", "assert").contains(c.name) &&
                      c.sym.maybeOwner.fullName.startsWith("scala.") =>
                  found = true
                case CallOf(c) if c.name == "foreach" => found = true
                case CallOf(c)
                    if c.name == "call" && c.recv.exists(r => normalize(r.tpe) <:< TypeRepr.of[PgFunction[?]]) &&
                      normalize(term.tpe) =:= TypeRepr.of[Unit] =>
                  found = true
                case _ => super.traverseTree(tree)(owner)
            case _ => super.traverseTree(tree)(owner)
    acc.traverseTree(t)(Symbol.spliceOwner)
    found

  def isDefinition(t: Tree): Boolean = t match
    case _: Definition => true
    case _ => false

  private def isLambda(t: Term): Boolean = t match
    case Lambda(_, _) => true
    case _ => false

  /** A value in a PL/pgSQL body: statements to run first, then the value. */
  def pv(t: Term, env: Env, name: String = "tmp"): (List[Stmt], Shape) =
    if !needsStatements(t) then
      dml(t, env) match
        case Some(d) => plDml(d, t, name)
        case None => (Nil, te(t, env))
    else
      t match
        case Inlined(_, bindings, e) =>
          val (s1, env2) = psAll(bindings, env)
          val (s2, v) = pv(e, env2, name)
          (s1 ++ s2, v)
        case Typed(e, _) => pv(e, env, name)
        case Block(stats, e) =>
          val (s1, env2) = psAll(stats, env)
          val (s2, v) = pv(e, env2, name)
          (s1 ++ s2, v)
        case If(c, a, b) =>
          val (sc, cond) = pv(c, env)
          val cs = scalar(cond, c)._1
          conditional(List((sc, cs, a, env)), b, env, t, name)
        case Match(sel, cases) =>
          val (ss, selShape) = pv(sel, env)
          val (materialize, stable) = materialized(selShape, "match", sel)
          val branches = cases.map { cd =>
            val (cond, binds) = pattern(cd.pattern, stable, sel.tpe, env)
            val env2 = env ++ binds
            val guard = cd.guard.map(g => bool(g, env2))
            val full = and(cond.toList ++ guard.toList)
            (Nil, full, cd.rhs, env2)
          }
          val (s2, v) = conditionalMany(branches, t, name)
          (ss ++ materialize ++ s2, v)
        case dmlTerm if dml(dmlTerm, env).isDefined => plDml(dml(dmlTerm, env).get, t, name)
        case CallOf(c) if c.name == "getOrElse" && c.recv.isDefined && isNothing(c.argss.flatten.head.tpe) =>
          val (s1, v) = pv(c.recv.get, env, name)
          val (mat, stableV) = materialized(v, name, t)
          val (raiseStmts, _) = pv(c.argss.flatten.head, env)
          stableV match
            case Scalar(e, info) =>
              (s1 ++ mat :+ IfS(List(sx("(", e, " IS NULL)") -> raiseStmts), Nil), Scalar(e, info.nonNull))
            case OptRow(p, inner, _) =>
              (s1 ++ mat :+ IfS(List(sx("(NOT ", presentExpr(p), ")") -> raiseStmts), Nil), inner)
            case other => fail(s"getOrElse on ${shapeDesc(other)}", t)
        case _ =>
          statementDepth += 1
          if statementDepth > 200 then fail(s"Unsupported statement: ${show(t)}", t)
          try (stmt(t, env), if isNothing(t.tpe) then NullValue else UnitValue)
          finally statementDepth -= 1

  /** A DML statement in a PL/pgSQL body. Without RETURNING its value is the affected row count. */
  private def plDml(d: Dml, t: Term, name: String): (List[Stmt], Shape) = d.returning match
    case None =>
      val v = declare(name, intInfo)
      (List(Line(d.sql), Line(Text(s"GET DIAGNOSTICS $v = ROW_COUNT"))), Scalar(Text(v), intInfo))
    case Some(shape) =>
      val (vars, varNames) = declareShape(shape, name, t)
      val strict = if d.optional then "" else "STRICT "
      (List(Line(sx(d.sql, s" INTO $strict${varNames.mkString(", ")}"))), vars)

  /** Evaluates a shape once into variables, unless it only reads variables already. */
  def materialized(s: Shape, name: String, at: Tree): (List[Stmt], Shape) =
    val cols = s match
      case NullValue | UnitValue => Nil
      case _ => flatten(s, at)
    val simple = cols.forall { (e, _) =>
      e match
        case Text(x) => x.matches("[A-Za-z_][A-Za-z0-9_]*") || x.matches("-?[0-9]+")
        case _ => false
    }
    if simple then (Nil, s)
    else
      val (vars, names) = declareShape(s, name, at)
      (assignAll(names, cols.map(_._1)), vars)

  private def conditional(
      first: List[(List[Stmt], SExpr, Term, Env)],
      otherwise: Term,
      env: Env,
      t: Term,
      name: String
  ): (List[Stmt], Shape) =
    conditionalMany(first :+ ((Nil, TrueE, otherwise, env)), t, name)

  /** IF/ELSIF/ELSE assigning the result of each branch to the same variables. */
  private def conditionalMany(
      branches: List[(List[Stmt], SExpr, Term, Env)],
      t: Term,
      name: String
  ): (List[Stmt], Shape) =
    val unitResult = normalize(t.tpe) =:= TypeRepr.of[Unit] || isNothing(t.tpe)
    val pure = branches.forall((pre, _, rhs, _) => pre.isEmpty && !needsStatements(rhs))
    if pure && !unitResult then
      val translated = branches.map((_, c, rhs, e) => c -> te(rhs, e))
      translated.lastOption match
        case Some((TrueE, last)) => (Nil, conditionalShape(translated.init, Some(last), t))
        case _ => (Nil, conditionalShape(translated, None, t))
    else
      val target =
        if unitResult then None
        else Some(declareShape(protoShape(t.tpe, t), name, t))
      val translatedBranches = branches.map { (pre, c, rhs, e) =>
        val (stmts, v) = pv(rhs, e, name)
        val assign = target match
          case Some((_, vars)) if !isNothing(rhs.tpe) =>
            val values = coerce(v, t.tpe, rhs) match
              case NullValue => List.fill(vars.size)(Text("NULL"))
              case other => flatten(other, rhs).map(_._1)
            assignAll(vars, values)
          case _ => Nil
        (pre, c, stmts ++ assign)
      }
      // Conditions with their own statements must run in order: nest them.
      def build(bs: List[(List[Stmt], SExpr, List[Stmt])]): List[Stmt] = bs match
        case Nil => Nil
        case (pre, TrueE, body) :: _ => pre ++ body
        case (pre, c, body) :: rest =>
          val restStmts = build(rest)
          pre :+ IfS(List(c -> body), restStmts)
      (build(translatedBranches), target.map(_._1).getOrElse(UnitValue))

  def psAll(stats: List[Tree], env: Env): (List[Stmt], Env) =
    stats.foldLeft((List.empty[Stmt], env)) { case ((acc, e), stat) =>
      val (s, e2) = ps(stat, e)
      (acc ++ s, e2)
    }

  /** A statement of a PL/pgSQL body. Returns the statements and the environment after it. */
  def ps(t: Tree, env: Env): (List[Stmt], Env) = t match
    case v: ValDef =>
      localSymbols += v.symbol
      val rhs = v.rhs.getOrElse(fail("Uninitialized val", v))
      if isQueryType(rhs.tpe) then (Nil, env + (v.symbol -> Binding.Lazy(rhs, env)))
      else
        val (pre, value) = valueForVal(rhs, env, v.name)
        if v.symbol.flags.is(Flags.Mutable) then
          val proto = coerce(value, v.tpt.tpe, v) match
            case NullValue => protoShape(v.tpt.tpe, v)
            case other => other
          val (vars, names) = declareShape(proto, v.name, v)
          val values = coerce(value, v.tpt.tpe, v) match
            case NullValue => List.fill(names.size)(Text("NULL"))
            case other => flatten(other, v).map(_._1)
          (pre ++ assignAll(names, values), env + (v.symbol -> Binding.Value(vars)))
        else
          val (mat, stableV) = materialized(coerce(value, v.tpt.tpe, v), v.name, v)
          (pre ++ mat, env + (v.symbol -> Binding.Value(stableV)))
    case d: DefDef =>
      localSymbols += d.symbol
      (Nil, bindDefinitions(List(d), env))
    case _: Import | _: TypeDef => (Nil, env)
    case term: Term => (stmt(term, env), env)
    case other => fail(s"Unsupported statement: ${show(other)}", other)

  /** The value of a `val`: single rows from queries are read with SELECT INTO. */
  def valueForVal(rhs: Term, env: Env, name: String): (List[Stmt], Shape) =
    stripTyped(rhs) match
      case CallOf(c) if c.recv.exists(r => isQueryType(r.tpe)) && isDslSymbol(c.sym) && singleOps(c.name) =>
        val recv = c.recv.get
        val sel = c.name match
          case "head" | "headOption" => tq(recv, env)
          case _ => sortedForBy(recv, c, rhs, env)
        val limited = sel.copy(limit = Some(sel.limit.fold[SExpr](Text("1"))(l => sx("LEAST(", l, ", 1)"))))
        val optional = c.name.endsWith("Option")
        selectInto(limited, optional, rhs, name)
      case CallOf(c)
          if c.name == "call" && c.recv.exists(r => normalize(r.tpe) <:< TypeRepr.of[PgFunction[?]]) &&
            scalarInfo(rhs.tpe).isEmpty && !isQueryType(rhs.tpe) && !(normalize(rhs.tpe) =:= TypeRepr.of[Unit]) =>
        val callE = dbFunctionCall(c.recv.get, c.argss.flatten, env)
        val optional = optionArg(rhs.tpe).isDefined
        val rowType = optionArg(rhs.tpe).getOrElse(rhs.tpe)
        val alias = fresh("f")
        var i = 0
        val shape = remapShape(
          protoShape(rowType, rhs),
          () =>
            i += 1;
            Text(s"$alias._r$i")
          ,
          rhs
        )
        selectInto(SelectQ(from = List(From.Fn(callE, alias)), shape = shape), optional, rhs, name)
      case _ => pv(rhs, env, name)

  private def selectInto(sel: SelectQ, optional: Boolean, at: Term, name: String): (List[Stmt], Shape) =
    if optional then
      val rowType = optionArg(at.tpe).getOrElse(at.tpe)
      sel.shape match
        case Scalar(_, info) =>
          val (vars, names) = declareShape(Scalar(Text("?"), info.asNullable), name, at)
          (List(Line(sx(renderSelectExpr(sel), s" INTO ${names.mkString(", ")}"))), vars)
        case other =>
          val withFlag = sel.copy(shape = OptRow(TrueE, other, normalize(rowType)))
          val (vars, names) = declareShape(OptRow(TrueE, other, normalize(rowType)), name, at)
          (List(Line(sx(renderSelectExpr(withFlag), s" INTO ${names.mkString(", ")}"))), vars)
    else
      val (vars, names) = declareShape(sel.shape, name, at)
      (List(Line(sx(renderSelectExpr(sel), s" INTO STRICT ${names.mkString(", ")}"))), vars)

  /** A select rendered without surrounding parentheses. */
  private def renderSelectExpr(sel: SelectQ): SExpr = Text(renderSql(sel, null).text)

  /** A statement. */
  def stmt(t: Term, env: Env): List[Stmt] = t match
    case Inlined(_, bindings, e) =>
      val (s1, env2) = psAll(bindings, env)
      s1 ++ stmt(e, env2)
    case Typed(e, _) => stmt(e, env)
    case Block(stats, e) =>
      val (s1, env2) = psAll(stats, env)
      s1 ++ stmt(e, env2)
    case Literal(UnitConstant()) => Nil
    case If(c, a, b) =>
      val (sc, cond) = pv(c, env)
      sc :+ IfS(List(scalar(cond, c)._1 -> stmt(a, env)), stmt(b, env))
    case Match(sel, cases) =>
      val (ss, selShape) = pv(sel, env)
      val (materialize, stableSel) = materialized(selShape, "match", sel)
      val branches = cases.map { cd =>
        val (cond, binds) = pattern(cd.pattern, stableSel, sel.tpe, env)
        val env2 = env ++ binds
        val guard = cd.guard.map(g => bool(g, env2))
        and(cond.toList ++ guard.toList) -> stmt(cd.rhs, env2)
      }
      def build(bs: List[(SExpr, List[Stmt])]): List[Stmt] = bs match
        case Nil => Nil
        case (TrueE, body) :: _ => body
        case (c, body) :: rest => List(IfS(List(c -> body), build(rest)))
      ss ++ materialize ++ build(branches)
    case While(c, body) =>
      if needsStatements(c) then fail("while conditions must be plain expressions", c)
      List(WhileS(bool(c, env), stmt(body, env)))
    case Assign(lhs, rhs) =>
      env.get(lhs.symbol) match
        case Some(Binding.Value(target)) =>
          val (pre, value) = pv(rhs, env)
          val names = flatten(target, lhs).map(_._1)
          val values = coerce(value, lhs.tpe, rhs) match
            case NullValue => List.fill(names.size)(Text("NULL"))
            case other => flatten(other, rhs).map(_._1)
          pre ++ names.zip(values).map((n, v) => Line(sx(n, " := ", v)))
        case _ => fail("Only local vars of the database function can be assigned", t)
    case Try(body, cases, finalizer) =>
      if finalizer.isDefined then fail("finally is not supported in database functions", t)
      val handler = cases match
        case List(cd) if cd.guard.isEmpty =>
          val binds = cd.pattern match
            case b @ Bind(_, _) =>
              localSymbols += b.symbol
              List(b.symbol ->
                Binding.Value(Row(TypeRepr.of[Throwable], List("getMessage" -> Scalar(Text("SQLERRM"), textInfo)))))
            case _ => Nil
          stmt(cd.rhs, env ++ binds)
        case _ => fail(
            "try/catch in a database function supports a single case catching every error, like `case e: Exception =>`",
            t
          )
      List(TryS(stmt(body, env), handler))
    case Return(_, _) => fail("return is not supported; use if/else", t)
    case _ if dml(t, env).isDefined =>
      val d = dml(t, env).get
      if d.returning.isEmpty then List(Line(d.sql)) else plDml(d, t, "row")._1
    case CallOf(c) if isDslSymbol(c.sym) && c.name == "raise" =>
      val args = c.argss.flatten
      if args.size == 1 then List(raise(sexpr(args.head, env), Text("'P0001'")))
      else List(raise(sexpr(args(1), env), sexpr(args.head, env)))
    case CallOf(c)
        if (isDslSymbol(c.sym) && c.name == "notice") ||
          (c.name == "println" && c.sym.maybeOwner.fullName.startsWith("scala.Predef")) =>
      val arg = c.argss.flatten.headOption.map(a => toText(te(a, env), a)).getOrElse(Text("''"))
      List(Line(sx("RAISE NOTICE '%', ", arg)))
    case CallOf(c)
        if (c.name == "require" || c.name == "assert") && c.sym.maybeOwner.fullName.startsWith("scala.Predef") =>
      val args = c.argss.flatten
      val cond = bool(args.head, env)
      val prefix = if c.name == "require" then "requirement failed" else "assertion failed"
      val msg = args.lift(1) match
        case Some(m) => sx(quoteString(prefix + ": "), " || ", toText(te(m, env), m))
        case None => Text(quoteString(prefix))
      List(IfS(List(sx("(NOT ", cond, ")") -> List(raise(msg, Text("'P0001'")))), Nil))
    case CallOf(c) if c.name == "foreach" => foreach(c, t, env)
    case CallOf(c) if c.name == "call" && c.recv.exists(r => normalize(r.tpe) <:< TypeRepr.of[PgFunction[?]]) =>
      List(Line(sx("PERFORM ", dbFunctionCall(c.recv.get, c.argss.flatten, env))))
    case _ if isThrow(t) => List(throwStmt(t, env))
    case _ =>
      if needsStatements(t) then pv(t, env)._1
      else
        te(t, env) match
          case UnitValue | NullValue => Nil
          case s =>
            val cols = flatten(s, t).map(_._1)
            if cols.exists(hasSubqueryOrCall) then List(Line(sx("PERFORM ", commaSep(cols))))
            else Nil

  private def hasSubqueryOrCall(e: SExpr): Boolean = e match
    case SExpr.Sub(_) => true
    case Cat(items) => items.exists(hasSubqueryOrCall)
    case Text(s) => s.contains("(")
    case _ => false

  private def raise(msg: SExpr, code: SExpr): Stmt =
    Line(sx("RAISE EXCEPTION USING MESSAGE = ", msg, ", ERRCODE = ", code))

  /** Scala 3 represents `throw e` as an application of the synthetic `throw` method. */
  private def isThrow(t: Term): Boolean = t match
    case Apply(fn, List(_)) => fn.symbol.name == "throw"
    case _ => false

  private def throwStmt(t: Term, env: Env): Stmt =
    def message(ex: Term): SExpr = stripTyped(ex) match
      case Apply(Select(New(_), _), m :: _) if normalize(m.tpe) =:= TypeRepr.of[String] => sexpr(m, env)
      case Apply(Select(New(tpt), _), Nil) => Text(quoteString(tpt.tpe.typeSymbol.name))
      case other =>
        fail(s"Only `throw new SomeException(\"message\")` is supported in database functions: ${show(other)}", other)
    t match
      case Apply(_, List(ex)) => raise(message(ex), Text("'P0001'"))
      case other => fail(s"Unsupported throw: ${show(other)}", other)

  private def foreach(c: Call, t: Term, env: Env): List[Stmt] =
    val recv = c.recv.get
    val fn = c.argss.head.head
    if isQueryType(recv.tpe) then
      val sel = tq(recv, env)
      val (syms, body) = lambda(fn, 1)
      localSymbols ++= syms
      val (vars, names) = declareShape(sel.shape, syms.head.name, fn)
      List(ForQueryS(names, sel, stmt(body, env + (syms.head -> Binding.Value(vars)))))
    else
      rangeOf(recv, env) match
        case Some((from, to, step)) =>
          val (syms, body) = lambda(fn, 1)
          localSymbols ++= syms
          val v = s"_i${declarations.size + 1}_${syms.head.name.toLowerCase.replaceAll("[^a-z0-9_]", "")}"
          List(ForRangeS(v, from, to, step, stmt(body, env + (syms.head -> Binding.Value(Scalar(Text(v), intInfo))))))
        case None => fail("foreach is supported on queries and integer ranges (a to b, a until b)", t)

  /** `a to b`, `a until b`, optionally `by step` (positive literal). */
  private def rangeOf(t: Term, env: Env): Option[(SExpr, SExpr, Option[SExpr])] = stripTyped(t) match
    case CallOf(c) => rangeCall(normalizeExtension(c), env)
    case _ => None

  private def rangeCall(c: Call, env: Env): Option[(SExpr, SExpr, Option[SExpr])] = c match
    case c if c.name == "by" =>
      rangeOf(c.recv.get, env).map { case (f, to, _) =>
        stripTyped(c.argss.head.head) match
          case Literal(IntConstant(s)) if s > 0 => (f, to, Some(Text(s.toString)))
          case other => fail("Range step must be a positive literal", other)
      }
    case c if (c.name == "to" || c.name == "until") && c.recv.isDefined =>
      val from = sexpr(stripConversion(c.recv.get), env)
      val to = sexpr(c.argss.head.head, env)
      Some((from, if c.name == "until" then sx("(", to, " - 1)") else to, None))
    case _ => None

  // ---------------------------------------------------------------------------------------------
  // Rendering PL/pgSQL

  def renderStmts(stmts: List[Stmt], indent: String): String =
    val sb = new StringBuilder
    def line(s: String): Unit = sb.append(indent).append(s).append('\n')
    def text(e: SExpr): String =
      render(e).text
    stmts.foreach {
      case Line(e) => line(text(e) + ";")
      case IfS(branches, otherwise) =>
        branches.zipWithIndex.foreach { case ((c, body), i) =>
          line((if i == 0 then "IF " else "ELSIF ") + text(c) + " THEN")
          sb.append(renderStmts(body, indent + "  "))
        }
        if otherwise.nonEmpty then
          line("ELSE")
          sb.append(renderStmts(otherwise, indent + "  "))
        line("END IF;")
      case WhileS(c, body) =>
        line("WHILE " + text(c) + " LOOP")
        sb.append(renderStmts(body, indent + "  "))
        line("END LOOP;")
      case ForQueryS(vars, src, body) =>
        val r = renderSql(src, null)
        line(s"FOR ${vars.mkString(", ")} IN ${r.text} LOOP")
        sb.append(renderStmts(body, indent + "  "))
        line("END LOOP;")
      case ForRangeS(v, from, to, step, body) =>
        line(s"FOR $v IN ${text(from)}..${text(to)}${step.map(s => " BY " + text(s)).getOrElse("")} LOOP")
        sb.append(renderStmts(body, indent + "  "))
        line("END LOOP;")
      case TryS(body, handler) =>
        line("BEGIN")
        sb.append(renderStmts(body, indent + "  "))
        line("EXCEPTION WHEN OTHERS THEN")
        sb.append(renderStmts(if handler.isEmpty then List(Line(Text("NULL"))) else handler, indent + "  "))
        line("END;")
    }
    sb.toString
