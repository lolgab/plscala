package plscala.internal

import plscala.*

import scala.deriving.Mirror
import scala.quoted.*

private[plscala] object Macros:

  def db[A: Type](body: Expr[A])(using Quotes): Expr[Sql[?]] =
    val tr = new Translator(quotes, client = true)
    tr.guard(tr.compileDb(body.asInstanceOf[Expr[Any]]))

  def dbFunction[F: Type](f: Expr[F], name: Expr[String])(using Quotes): Expr[PgFunction[?]] =
    val tr = new Translator(quotes, client = false)
    tr.guard(tr.compileFunction(f.asInstanceOf[Expr[Any]], name))

  def tableDef[A: Type](using Quotes): Expr[TableDef[A]] =
    val tr = new Translator(quotes, client = true)
    tr.guard(tr.tableDefExpr[A])

private[plscala] final class Translator(val q: Quotes, client: Boolean) extends Statements:
  import q.reflect.*
  import SExpr.*
  import Shape.*

  val mode: Mode = if client then Mode.Client else Mode.Server

  /** Reports translation errors as compile errors at the right position. */
  def guard[T](body: => T): T =
    try body
    catch
      case e: TranslationError =>
        e.pos match
          case Some(p) => report.errorAndAbort(e.msg, p)
          case None => report.errorAndAbort(e.msg)

  private def collectLocals(t: Tree): Unit =
    val acc = new TreeTraverser:
      override def traverseTree(tree: Tree)(owner: Symbol): Unit =
        tree match
          case d: Definition => localSymbols += d.symbol
          case b: Bind => localSymbols += b.symbol
          case _ => ()
        super.traverseTree(tree)(owner)
    acc.traverseTree(t)(Symbol.spliceOwner)

  // ---------------------------------------------------------------------------------------------
  // Runtime values

  def kindExpr(k: ScalarKind): Expr[ScalarKind] = '{ ScalarKind.fromOrdinal(${ Expr(k.ordinal) }) }

  private def baseTypeOf(m: Term): TypeRepr =
    m.tpe.widen.baseType(TypeRepr.of[Mapped[Any, Any]].typeSymbol).typeArgs(1)

  def paramExpr(v: Term, info: ScalarInfo): Expr[Param] =
    val kind = kindExpr(info.kind)
    info.mapped match
      case None =>
        if info.nullable then '{ Param.nullable(${ v.asExprOf[Option[Any]] }, $kind) }
        else '{ Param(${ v.asExprOf[Any] }, $kind) }
      case Some(m) =>
        info.valueType.asType match
          case '[t] =>
            baseTypeOf(m).asType match
              case '[b] =>
                val mapped = m.asExprOf[Mapped[t, b]]
                if info.nullable then '{ Param.nullable(${ v.asExprOf[Option[t]] }.map(x => $mapped.to(x)), $kind) }
                else '{ Param($mapped.to(${ v.asExprOf[t] }), $kind) }

  def fromDbExpr(info: ScalarInfo): Expr[(Any => Any) | Null] =
    info.mapped match
      case None => '{ null }
      case Some(m) =>
        info.valueType.asType match
          case '[t] =>
            baseTypeOf(m).asType match
              case '[b] =>
                val mapped = m.asExprOf[Mapped[t, b]]
                '{ ((x: Any) => $mapped.from(x.asInstanceOf[b])): (Any => Any) }

  def planExpr(s: Shape, next: () => Int, at: Tree): Expr[RowPlan] = s match
    case Scalar(_, info) =>
      val i = next()
      '{ RowPlan.Value(${ Expr(i) }, ${ Expr(info.nullable) }, ${ fromDbExpr(info) }) }
    case Row(t, fields) if isTupleType(t) || isNamedTupleType(t) =>
      val fs = fields.map(f => planExpr(f._2, next, at))
      '{ RowPlan.Tuple(IArray(${ Varargs(fs) }*)) }
    case Row(t, fields) =>
      val mirror = t.asType match
        case '[tt] =>
          Expr.summon[Mirror.ProductOf[tt]].getOrElse(fail(s"No Mirror for ${t.show}", at))
      val fs = fields.map(f => planExpr(f._2, next, at))
      '{ RowPlan.Product($mirror, IArray(${ Varargs(fs) }*)) }
    case OptRow(_, inner, _) =>
      val flag = next()
      '{ RowPlan.OptionalRow(${ Expr(flag) }, ${ planExpr(inner, next, at) }) }
    case UnitValue => '{ RowPlan.UnitValue }
    case other => flatten(other, at); '{ RowPlan.UnitValue }

  def codecExpr[A: Type](s: Shape, at: Tree): Expr[RowCodec[A]] =
    val cols = flatten(s, at).map((_, info) => '{ Column(${ kindExpr(info.kind) }, true) })
    var i = -1
    val plan = planExpr(
      s,
      () =>
        i += 1; i
      ,
      at
    )
    '{ RowCodec[A](IArray(${ Varargs(cols) }*), $plan) }

  /** Binds lifted values to local vals and builds the fragment from them. */
  def fragmentExpr(r: Rendered, roots: Int => Term): Expr[Fragment] =
    val paramExprs = r.params.map { i =>
      val (root, path, info) = params(i)
      val (value, _) = path.foldLeft((roots(root), liftedRoots(root).tpe.widen)) { case ((acc, tpe), field) =>
        if field.startsWith("#") then
          // Named tuples have no field members: read the element of the underlying tuple.
          val index = field.drop(1).toInt
          val elemType = rowFields(tpe)(index)._3
          elemType.asType match
            case '[e] =>
              (
                '{
                  ${ acc.asExprOf[Any] }.asInstanceOf[Product].productElement(${ Expr(index) }).asInstanceOf[e]
                }.asTerm,
                elemType
              )
        else
          val selected = Select.unique(acc, field)
          (selected, selected.tpe.widen)
      }
      paramExpr(value, info)
    }
    '{ Fragment(IArray(${ Varargs(r.parts.map(Expr(_))) }*), IArray(${ Varargs(paramExprs) }*)) }

  def withRoots[T: Type](build: (Int => Term) => Expr[T]): Expr[T] =
    if liftedRoots.isEmpty then build(_ => failNoPos("internal error: no lifted value"))
    else
      val syms = liftedRoots.toList.zipWithIndex.map { (r, i) =>
        Symbol.newVal(Symbol.spliceOwner, s"plscala$$arg$i", r.tpe.widen, Flags.EmptyFlags, Symbol.noSymbol)
      }
      val defs = liftedRoots.toList.zip(syms).map((r, s) => ValDef(s, Some(r.changeOwner(s))))
      val body = build(i => Ref(syms(i)))
      Block(defs, body.asTerm).asExprOf[T]

  // ---------------------------------------------------------------------------------------------
  // db { ... }

  def compileDb(bodyExpr: Expr[Any]): Expr[Sql[?]] =
    val body = bodyExpr.asTerm
    collectLocals(body)
    topLevel(body, Map.empty) match
      case Top.Rows(sel) =>
        val r = renderTopSql(sel, body)
        queryElem(body.tpe).asType match
          case '[a] =>
            withRoots[Sql[List[a]]](roots =>
              '{ Sql.Many[a](${ fragmentExpr(r, roots) }, ${ codecExpr[a](sel.shape, body) }) }
            )
      case Top.One(sel, optional) =>
        val r = renderTopSql(sel, body)
        val tpe = if optional then optionArg(body.tpe).getOrElse(body.tpe) else body.tpe
        val shape = if optional then
          sel.shape match
            case Scalar(e, info) => Scalar(e, info.nonNull)
            case other => other
        else sel.shape
        normalize(tpe).asType match
          case '[a] =>
            if optional then
              withRoots[Sql[Option[a]]](roots =>
                '{ Sql.Optional[a](${ fragmentExpr(r, roots) }, ${ codecExpr[a](shape, body) }) }
              )
            else
              withRoots[Sql[a]](roots =>
                '{ Sql.Unique[a](${ fragmentExpr(r, roots) }, ${ codecExpr[a](shape, body) }) }
              )
      case Top.Count(sql) =>
        val r = render(sql)
        withRoots[Sql[Int]](roots => '{ Sql.Count(${ fragmentExpr(r, roots) }) })
      case Top.Returning(sql, shape, optional) =>
        val r = render(sql)
        normalize(body.tpe).asType match
          case '[a] =>
            if optional then
              withRoots[Sql[Option[a]]](roots =>
                '{ Sql.Optional[a](${ fragmentExpr(r, roots) }, ${ codecExpr[a](shape, body) }) }
              )
            else
              withRoots[Sql[a]](roots =>
                '{ Sql.Unique[a](${ fragmentExpr(r, roots) }, ${ codecExpr[a](shape, body) }) }
              )

  // ---------------------------------------------------------------------------------------------
  // tableDef[A]

  def tableDefExpr[A: Type]: Expr[TableDef[A]] = tableDefOf[A](tableMeta(TypeRepr.of[A], TypeTree.of[Any]))

  private def tableDefOf[A: Type](meta: TableMeta): Expr[TableDef[A]] =
    val cols = meta.columns.map { c =>
      '{
        ColumnDef(
          ${ Expr(c.name) },
          ${ kindExpr(c.info.kind) },
          ${ Expr(c.info.nullable) },
          ${ Expr(c.primaryKey) },
          ${ Expr(c.unique) },
          ${ Expr(c.generated) }
        )
      }
    }
    '{ TableDef[A](${ Expr(meta.schema) }, ${ Expr(meta.name) }, List(${ Varargs(cols) }*)) }

  // ---------------------------------------------------------------------------------------------
  // dbFunction { ... }

  private def functionNameFromOwner(at: Tree): String =
    var s = Symbol.spliceOwner
    // Only names are read: the type of the enclosing val is being inferred, so its flags and
    // info can not be accessed without a cyclic reference.
    while !s.isNoSymbol && (s.name.contains("$") || s.name == "macro" || s.name.startsWith("<")) do
      s = s.maybeOwner
    if s.isNoSymbol || s.isClassDef || s.isPackageDef then
      fail(
        "Can not infer the function name: define it as `val name = dbFunction { ... }` or use dbFunction.named(\"name\")",
        at
      )
    snakeCase(s.name)

  def compileFunction(fExpr: Expr[Any], nameExpr: Expr[String]): Expr[PgFunction[?]] =
    val f = fExpr.asTerm
    val nameArg = nameExpr.asTerm
    val explicitName = stripTyped(nameArg) match
      case Literal(StringConstant(n)) => n
      case other => fail("dbFunction.named needs a literal name", other)
    val qualified = if explicitName.nonEmpty then explicitName else functionNameFromOwner(f)
    val (schema, name) = qualified.split('.').toList match
      case List(n) => (None, n)
      case List(s, n) => (Some(s), n)
      case _ => fail(s"Invalid function name '$qualified'", f)

    val (paramDefs, body) = stripTyped(f) match
      case Lambda(ps, b) => (ps, b)
      case Block(List(DefDef(_, List(TermParamClause(ps)), _, Some(b))), Closure(_, _)) => (ps, b)
      case other => fail("dbFunction needs a function literal, like (a: Long, b: String) => ...", other)
    if paramDefs.size > 12 then fail("Database functions support at most 12 parameters", f)
    collectLocals(body)
    localSymbols ++= paramDefs.map(_.symbol)

    val paramInfos = paramDefs.map(p => scalarInfoOrFail(p.tpt.tpe, p))
    val paramNames = paramDefs.zipWithIndex.map { (p, i) =>
      val clean = snakeCase(p.name).toLowerCase.replaceAll("[^a-z0-9_]", "")
      s"_p${i + 1}_${clean.take(40)}"
    }
    val env: Env = paramDefs.zip(paramNames).zip(paramInfos).map { case ((p, n), info) =>
      p.symbol -> Binding.Value(Scalar(Text(n), info))
    }.toMap

    val resultType = normalize(body.tpe)
    val isUnit = resultType =:= TypeRepr.of[Unit] || resultType =:= TypeRepr.of[Nothing]
    val isQuery = isQueryType(resultType)
    val rowElem: Option[TypeRepr] =
      if isQuery then Some(queryElem(resultType))
      else if isRowType(resultType) then Some(resultType)
      else optionArg(resultType).filter(isRowType)
    val optionalRow = !isQuery && rowElem.isDefined && optionArg(resultType).isDefined

    // Split the body into statements and the final expression.
    def split(t: Term, env: Env): (List[Stmt], Env, Term) = t match
      case Inlined(_, bindings, e) =>
        val (s1, e1) = psAll(bindings, env)
        val (s2, e2, last) = split(e, e1)
        (s1 ++ s2, e2, last)
      case Typed(e, _) => split(e, env)
      case Block(stats, e) =>
        val (s1, e1) = psAll(stats, env)
        val (s2, e2, last) = split(e, e1)
        (s1 ++ s2, e2, last)
      case other => (Nil, env, other)

    val (pre, env2, last) = split(body, env)

    enum Result:
      case Void(stmts: List[Stmt])
      case Value(stmts: List[Stmt], value: SExpr, info: ScalarInfo)
      case Rows(stmts: List[Stmt], src: Source, shape: Shape)
      case OptionalRow(stmts: List[Stmt], present: SExpr, inner: Shape)

    val result: Result =
      if isUnit then Result.Void(pre ++ stmt(last, env2))
      else if isQuery then
        val sel = tq(last, env2)
        Result.Rows(pre, sel, sel.shape)
      else
        val (s, v) = valueForVal(last, env2, "result")
        coerce(v, resultType, last) match
          case Scalar(e, info) =>
            Result.Value(pre ++ s, e, scalarInfo(resultType).getOrElse(info))
          case r: Row => Result.Rows(pre ++ s, SelectQ(shape = r), r)
          case OptRow(p, inner, _) => Result.OptionalRow(pre ++ s, p, inner)
          case other => fail(s"Unsupported function result ${shapeDesc(other)}", last)

    val shapeForColumns: Option[Shape] = result match
      case Result.Rows(_, _, s) => Some(s)
      case Result.OptionalRow(_, _, s) => Some(s)
      case _ => None
    val tableColumns = shapeForColumns.map(s => flatten(s, last).map(_._2))

    val (returns, returnsFormatted, callStyle) = result match
      case Result.Void(_) => ("void", "void", PgFunction.CallStyle.Void)
      case Result.Value(_, _, info) => (info.sqlType, info.kind.formatTypeName, PgFunction.CallStyle.Scalar)
      case _ =>
        val cols = tableColumns.get.zipWithIndex
        (
          cols.map((info, i) => s"_r${i + 1} ${info.sqlType}").mkString("TABLE(", ", ", ")"),
          cols.map((info, i) => s"_r${i + 1} ${info.kind.formatTypeName}").mkString("TABLE(", ", ", ")"),
          PgFunction.CallStyle.Table
        )

    def selectText(src: Source): String = renderTopSql(src, last).text

    val (language, bodyText) = result match
      case Result.Value(Nil, e, _) if declarations.isEmpty =>
        ("sql", "\n  SELECT " + render(e).text + "\n")
      case Result.Rows(Nil, src, _) if declarations.isEmpty =>
        ("sql", "\n  " + selectText(src) + "\n")
      case _ =>
        val stmts: List[Stmt] = result match
          case Result.Void(s) => s
          case Result.Value(s, e, _) => s :+ Line(sx("RETURN ", e))
          case Result.Rows(s, src, _) => s :+ Line(sx("RETURN QUERY ", Text(selectText(src))))
          case Result.OptionalRow(s, present, inner) =>
            val cols = flatten(inner, last).map(_._1)
            s :+ IfS(List(presentExpr(present) -> List(Line(sx("RETURN QUERY SELECT ", commaSep(cols))))), Nil)
        val decl =
          if declarations.isEmpty then ""
          else declarations.map((n, tpe) => s"  $n $tpe;").mkString("DECLARE\n", "\n", "\n")
        ("plpgsql", s"\n${decl}BEGIN\n${renderStmts(stmts, "  ")}END;\n")

    val volatility =
      if writes || volatile then "VOLATILE"
      else if readsTables || stable then "STABLE"
      else "IMMUTABLE"

    // Captured values are written as literals when the function value is created.
    def bodyExpr(roots: Int => Term): Expr[String] =
      val rendered = splitMarkers(bodyText)
      if rendered.params.isEmpty then Expr(bodyText)
      else '{ ${ fragmentExpr(rendered, roots) }.inlined }

    def infoExpr(roots: Int => Term) = '{
      PgFunction.Info(
        ${ Expr(schema) },
        ${ Expr(name) },
        List(${ Varargs(paramNames.map(Expr(_))) }*),
        List(${ Varargs(paramInfos.map(i => kindExpr(i.kind))) }*),
        ${ Expr(returns) },
        ${ Expr(returnsFormatted) },
        ${ Expr(language) },
        ${ Expr(volatility) },
        ${ bodyExpr(roots) },
        PgFunction.CallStyle.fromOrdinal(${ Expr(callStyle.ordinal) })
      )
    }

    val encoders = paramDefs.zip(paramInfos).map { (p, info) =>
      p.tpt.tpe.asType match
        case '[t] =>
          '{ (x: Any) => ${ paramExpr('{ x.asInstanceOf[t] }.asTerm, info) } }
    }
    val encodersExpr = '{ IArray[Any => Param](${ Varargs(encoders) }*) }

    val clientType =
      if isUnit then TypeRepr.of[Unit]
      else if isQuery then TypeRepr.of[List].appliedTo(rowElem.get)
      else resultType
    val (resultFactory, rType) = clientType.asType match
      case '[r] =>
        val factory0: Expr[Fragment => Sql[?]] = result match
          case Result.Void(_) =>
            '{ (f: Fragment) => Sql.Mapped(Sql.Unique[Int](f, RowCodec.single[Int](ScalarKind.Int4)), (_: Int) => ()) }
          case Result.Value(_, _, info) =>
            '{ (f: Fragment) => Sql.Unique[r](f, ${ codecExpr[r](Scalar(Text("?"), info), last) }) }
          case Result.Rows(_, _, shape) =>
            val elem = rowElem.get
            elem.asType match
              case '[e] =>
                if isQuery then '{ (f: Fragment) => Sql.Many[e](f, ${ codecExpr[e](shape, last) }) }
                else '{ (f: Fragment) => Sql.Unique[e](f, ${ codecExpr[e](shape, last) }) }
          case Result.OptionalRow(_, _, inner) =>
            rowElem.get.asType match
              case '[e] => '{ (f: Fragment) => Sql.Optional[e](f, ${ codecExpr[e](inner, last) }) }
        ('{ $factory0.asInstanceOf[Fragment => Sql[r]] }.asTerm, TypeRepr.of[r])

    val arity = paramDefs.size
    val cls = Symbol.requiredClass(s"plscala.PgFunction$arity")
    val typeArgs = paramDefs.map(p => p.tpt.tpe) :+ (if isUnit then TypeRepr.of[Unit] else resultType) :+ rType
    val appliedCls = cls.typeRef.appliedTo(typeArgs)
    def newTerm(roots: Int => Term) = New(Inferred(appliedCls))
      .select(cls.primaryConstructor)
      .appliedToTypes(typeArgs)
      .appliedToArgs(List(infoExpr(roots).asTerm, encodersExpr.asTerm, resultFactory))
    val nameType = ConstantType(StringConstant(qualified))
    val refined = Refinement(appliedCls, "Name", TypeBounds(nameType, nameType))
    refined.asType match
      case '[rt] => withRoots[rt](roots => '{ ${ newTerm(roots).asExpr }.asInstanceOf[rt] }).asExprOf[PgFunction[?]]
