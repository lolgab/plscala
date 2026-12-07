package plscala.internal

import plscala.*

import scala.collection.mutable.ListBuffer

/** The SQL intermediate representation built by the translator, and its rendering. */
private[plscala] trait Ir extends Base:
  import q.reflect.*

  // ---------------------------------------------------------------------------------------------
  // Expressions

  sealed trait SExpr
  object SExpr:
    final case class Text(s: String) extends SExpr
    final case class P(index: Int) extends SExpr
    final case class Cat(items: List[SExpr]) extends SExpr
    final case class Sub(src: Source) extends SExpr

  import SExpr.*

  def sx(items: (String | SExpr)*): SExpr =
    Cat(items.toList.map {
      case s: String => Text(s)
      case e: SExpr => e
    })

  def commaSep(items: List[SExpr]): SExpr =
    Cat(items.zipWithIndex.flatMap((e, i) => if i == 0 then List(e) else List(Text(", "), e)))

  val TrueE: SExpr = Text("TRUE")
  val FalseE: SExpr = Text("FALSE")

  def and(es: List[SExpr]): SExpr = es match
    case Nil => TrueE
    case e :: Nil => e
    case _ => Cat(Text("(") :: es.zipWithIndex.flatMap((e, i) => if i == 0 then List(e) else List(Text(" AND "), e)) :::
        List(Text(")")))

  // ---------------------------------------------------------------------------------------------
  // Queries

  final case class OrderKey(e: SExpr, desc: Boolean, nullsFirst: Option[Boolean])

  enum From:
    case Tbl(meta: TableMeta, alias: String)
    case Sub(src: Source, alias: String, lateral: Boolean)
    case Fn(call: SExpr, alias: String)
    case Join(kind: String, item: From, on: SExpr)

  sealed trait Source

  /** `groupBy` is `Some(keys)` once grouped. `pendingGroup` is true between `groupBy` and the `map` that defines the
    * projection.
    */
  final case class SelectQ(
      from: List[From] = Nil,
      where: List[SExpr] = Nil,
      groupBy: Option[List[SExpr]] = None,
      having: List[SExpr] = Nil,
      shape: Shape,
      orderBy: List[OrderKey] = Nil,
      limit: Option[SExpr] = None,
      offset: Option[SExpr] = None,
      distinct: Boolean = false,
      pendingGroup: Boolean = false
  ) extends Source:
    def isSimple: Boolean =
      groupBy.isEmpty && limit.isEmpty && offset.isEmpty && !distinct && having.isEmpty

  final case class Compound(op: String, left: Source, right: Source) extends Source

  def sourceShape(src: Source): Shape = src match
    case s: SelectQ => s.shape
    case Compound(_, l, _) => sourceShape(l)
    case HiddenSelect(s, _) => s.shape

  // ---------------------------------------------------------------------------------------------
  // Shapes: how a Scala value maps to SQL expressions

  enum Shape:
    case Scalar(e: SExpr, info: ScalarInfo)
    case Row(tpe: TypeRepr, fields: List[(String, Shape)])

    /** `Option` of a row: `present` is a boolean expression (NULL counts as false). */
    case OptRow(present: SExpr, inner: Shape, tpe: TypeRepr)

    /** A query used as a value (for example the `g` of `groupBy(...).map((k, g) => ...)`). */
    case Q(sel: SelectQ)

    /** The rows of one group, inside `groupBy(...).map`. Only aggregates can be computed on it. */
    case Group(src: SelectQ, elem: Shape)
    case NullValue
    case UnitValue

  import Shape.*

  def shapeDesc(s: Shape): String = s match
    case Scalar(_, i) => i.scalaType.show
    case Row(t, _) => t.show
    case OptRow(_, _, t) => s"Option[${t.show}]"
    case Q(_) => "Query"
    case Group(_, _) => "group"
    case NullValue => "None"
    case UnitValue => "Unit"

  /** The scalar columns of a shape, in a fixed order (see [[remapShape]]). */
  def flatten(s: Shape, at: Tree | Null): List[(SExpr, ScalarInfo)] = s match
    case Scalar(e, info) => List(e -> info)
    case Row(_, fields) => fields.flatMap((_, f) => flatten(f, at))
    case OptRow(p, inner, _) => (presentExpr(p) -> boolInfo) :: flatten(inner, at).map((e, i) => e -> i)
    case UnitValue => Nil
    case NullValue => fail("Can not infer the type of None here; add a type ascription", at)
    case Q(_) | Group(_, _) =>
      fail(
        "A query can not be used as a column value. Use an aggregate (size, sum, max, ...), head/headOption, or flatMap/join",
        at
      )

  /** Rebuilds `s` with fresh column expressions, in the order of [[flatten]]. */
  def remapShape(s: Shape, next: () => SExpr, at: Tree | Null): Shape = s match
    case Scalar(_, info) => Scalar(next(), info)
    case Row(t, fields) => Row(t, fields.map((n, f) => n -> remapShape(f, next, at)))
    case OptRow(_, inner, t) =>
      val p = next()
      OptRow(p, remapShape(inner, next, at), t)
    case UnitValue => UnitValue
    case other => flatten(other, at); other

  def presentExpr(p: SExpr): SExpr = sx("(", p, " IS TRUE)")

  lazy val boolInfo: ScalarInfo = ScalarInfo(ScalarKind.Bool, false, TypeRepr.of[Boolean], None)

  // ---------------------------------------------------------------------------------------------
  // Naming

  private var counter = 0
  def fresh(prefix: String): String =
    counter += 1
    s"$prefix$counter"

  // ---------------------------------------------------------------------------------------------
  // Subqueries

  /** Turns `src` into a FROM item. Ordering is kept by projecting the ORDER BY keys as hidden columns and returning
    * them as the outer ORDER BY.
    */
  def asFromItem(src: Source, lateral: Boolean, at: Tree | Null): (From, Shape, List[OrderKey]) =
    val alias = fresh("s")
    val shape = sourceShape(src)
    var i = 0
    val newShape = remapShape(
      shape,
      () =>
        i += 1; Text(s"$alias.c$i")
      ,
      at
    )
    val (finalSrc, order) = src match
      case sel: SelectQ if sel.orderBy.nonEmpty =>
        val projected = flatten(sel.shape, at).map(_._1).map(render(_).text)
        var hidden = List.empty[SExpr]
        val outerKeys = sel.orderBy.map { k =>
          val idx = projected.indexOf(render(k.e).text)
          if idx >= 0 then k.copy(e = Text(s"$alias.c${idx + 1}"))
          else if sel.distinct then
            fail(
              "sortBy on a key that is not part of a distinct query's result: sort after distinct, or include the key in the result",
              at
            )
          else
            hidden = hidden :+ k.e
            k.copy(e = Text(s"$alias.o${hidden.size}"))
        }
        (HiddenSelect(sel, hidden), outerKeys)
      case other => (other, Nil)
    (From.Sub(finalSrc, alias, lateral), newShape, order)

  /** A select with extra ORDER BY columns `o1..on` appended to the projection. */
  final case class HiddenSelect(sel: SelectQ, hidden: List[SExpr]) extends Source

  /** Wraps `sel` as a subquery and returns a fresh select over it. */
  def wrap(src: Source, at: Tree | Null): SelectQ =
    val (item, shape, order) = asFromItem(src, lateral = false, at)
    SelectQ(from = List(item), shape = shape, orderBy = order)

  // ---------------------------------------------------------------------------------------------
  // Rendering

  /** Marks parameter `i` inside rendered text; see [[splitMarkers]]. */
  def paramMarker(i: Int): String = s"\u0001$i\u0001"

  /** Splits text containing [[paramMarker]]s into parts and parameter indices. */
  def splitMarkers(text: String): Rendered =
    val pieces = text.split("\u0001", -1).toList
    val parts = pieces.zipWithIndex.collect { case (p, i) if i % 2 == 0 => p }
    val params = pieces.zipWithIndex.collect { case (p, i) if i % 2 == 1 => p.toInt }
    Rendered(parts, params)

  final case class Rendered(parts: List[String], params: List[Int]):
    /** The SQL with parameters as markers. */
    def text: String =
      val sb = new StringBuilder(parts.head)
      params.zip(parts.tail).foreach((p, s) => sb.append(paramMarker(p)).append(s))
      sb.toString

  final class Out:
    private val sb = new StringBuilder
    private val parts = ListBuffer.empty[String]
    private val params = ListBuffer.empty[Int]
    def text(s: String): Unit = sb.append(s)
    def param(i: Int): Unit =
      parts += sb.toString
      sb.clear()
      params += i
    def result: Rendered = Rendered((parts :+ sb.toString).toList, params.toList)

  def render(e: SExpr): Rendered =
    val out = Out()
    renderExpr(e, out)
    out.result

  def renderSql(src: Source, at: Tree | Null): Rendered =
    val out = Out()
    renderSource(src, out, at)
    out.result

  /** Renders the outermost select of a statement. Every column is cast to its base type (`varchar(20)` to `text`,
    * `numeric(10, 2)` to `numeric`, ...), so that libraries checking result types strictly (skunk) and `RETURNS TABLE`
    * functions accept any column definition.
    */
  def renderTopSql(src: Source, at: Tree | Null): Rendered =
    val out = Out()
    src match
      case sel: SelectQ if !sel.distinct => renderSelect(sel, Nil, out, at, castColumns = true)
      case sel: SelectQ => renderSelect(wrap(sel, at), Nil, out, at, castColumns = true)
      case other => renderSource(other, out, at)
    out.result

  def renderExpr(e: SExpr, out: Out): Unit = e match
    case Text(s) => out.text(s)
    case P(i) => out.param(i)
    case Cat(es) => es.foreach(renderExpr(_, out))
    case SExpr.Sub(src) =>
      out.text("(")
      renderSource(src, out, null)
      out.text(")")

  def renderSource(src: Source, out: Out, at: Tree | Null): Unit = src match
    case sel: SelectQ => renderSelect(sel, Nil, out, at)
    case HiddenSelect(s, h) => renderSelect(s, h, out, at)
    case Compound(op, l, r) =>
      out.text("(")
      renderSource(l, out, at)
      out.text(s") $op (")
      renderSource(r, out, at)
      out.text(")")

  private def renderSelect(
      sel: SelectQ,
      hidden: List[SExpr],
      out: Out,
      at: Tree | Null,
      castColumns: Boolean = false
  ): Unit =
    if sel.pendingGroup then
      fail("groupBy must be followed by map, for example .groupBy(_.k).map((k, rows) => (k, rows.size))", at)
    out.text(if sel.distinct then "SELECT DISTINCT " else "SELECT ")
    val cols = flatten(sel.shape, at).map { (e, info) =>
      if !castColumns then e
      else
        val tpe = info.sqlType
        val text = render(e).text
        if text.endsWith(s"::$tpe") || text.endsWith(s"::$tpe)") || text == "TRUE" || text == "FALSE" then e
        else sx("(", e, ")::", tpe)
    }
    val all = cols.zipWithIndex.map((c, i) => sx(c, s" AS c${i + 1}")) ++
      hidden.zipWithIndex.map((h, i) => sx(h, s" AS o${i + 1}"))
    renderExpr(commaSep(all), out)
    if sel.from.nonEmpty then
      out.text(" FROM ")
      sel.from.zipWithIndex.foreach { (item, i) =>
        item match
          case From.Join(kind, inner, on) =>
            out.text(s" $kind ")
            renderFromItem(inner, out, at)
            out.text(" ON ")
            renderExpr(on, out)
          case other =>
            if i > 0 then
              other match
                case From.Sub(_, _, true) => out.text(" CROSS JOIN LATERAL ")
                case _ => out.text(" CROSS JOIN ")
            renderFromItem(other, out, at)
      }
    if sel.where.nonEmpty then
      out.text(" WHERE ")
      renderExpr(and(sel.where), out)
    sel.groupBy.foreach { keys =>
      if keys.nonEmpty then
        out.text(" GROUP BY ")
        renderExpr(commaSep(keys), out)
    }
    if sel.having.nonEmpty then
      out.text(" HAVING ")
      renderExpr(and(sel.having), out)
    if sel.orderBy.nonEmpty then
      out.text(" ORDER BY ")
      renderExpr(
        commaSep(sel.orderBy.map { k =>
          val dir = if k.desc then " DESC" else " ASC"
          val nulls = k.nullsFirst match
            case Some(true) => " NULLS FIRST"
            case Some(false) => " NULLS LAST"
            case None => ""
          sx(k.e, dir + nulls)
        }),
        out
      )
    sel.limit.foreach { l =>
      out.text(" LIMIT ")
      renderExpr(l, out)
    }
    sel.offset.foreach { o =>
      out.text(" OFFSET ")
      renderExpr(o, out)
    }

  private def renderFromItem(item: From, out: Out, at: Tree | Null): Unit = item match
    case From.Tbl(meta, alias) => out.text(s"${meta.qualified} AS $alias")
    case From.Sub(src, alias, _) =>
      out.text("(")
      renderSource(src, out, at)
      out.text(s") AS $alias")
    case From.Fn(call, alias) =>
      renderExpr(call, out)
      out.text(s" AS $alias")
    case From.Join(_, inner, _) => renderFromItem(inner, out, at)

  // ---------------------------------------------------------------------------------------------
  // Literals

  def quoteString(s: String): String =
    if s.contains('\u0000') then failNoPos("PostgreSQL text can not contain the NUL character")
    "'" + s.replace("'", "''") + "'"
