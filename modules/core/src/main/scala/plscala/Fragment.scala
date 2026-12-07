package plscala

/** A bound parameter. `value` uses the JVM representation of `kind` (see [[ScalarKind]]), or is `null` for SQL `NULL`.
  */
final case class Param(value: Any, kind: ScalarKind):
  override def toString: String =
    val shown = value match
      case null => "NULL"
      case b: Array[Byte] => s"bytea(${b.length} bytes)"
      case s: String => "'" + s + "'"
      case v => v.toString
    s"$shown::${kind.sqlName}"

object Param:
  /** Used by generated code for optional values. */
  def nullable(value: Option[Any], kind: ScalarKind): Param = Param(value.orNull, kind)

  /** The parameter as a SQL literal, used to bake captured values into database functions. */
  def literal(p: Param): String =
    def quoted(s: String): String =
      if s.contains('\u0000') then
        throw new IllegalArgumentException("PostgreSQL text can not contain the NUL character")
      "'" + s.replace("'", "''") + "'"
    val typeName = p.kind.sqlName
    p.value match
      case null => s"CAST(NULL AS $typeName)"
      case b: Boolean => if b then "TRUE" else "FALSE"
      case b: Array[Byte] =>
        s"'\\x${b.map(x => f"${x & 0xff}%02x").mkString}'::bytea"
      case v => s"${quoted(v.toString)}::$typeName"

/** SQL text interleaved with parameters: `parts.length == params.length + 1`. */
final class Fragment(val parts: IArray[String], val params: IArray[Param]):
  require(parts.length == params.length + 1, "Fragment parts and params are misaligned")

  /** Renders the SQL, writing each parameter with `placeholder(index)` (1-based). */
  def render(placeholder: Int => String): String =
    val sb = new StringBuilder(parts(0))
    var i = 0
    while i < params.length do
      sb.append(placeholder(i + 1))
      sb.append(parts(i + 1))
      i += 1
    sb.toString

  /** SQL with PostgreSQL native placeholders (`$1`, `$2`, ...). Used by skunk. */
  def sqlDollar: String = render(i => "$" + i)

  /** SQL with JDBC placeholders (`?`). Used by JDBC, doobie and Slick. */
  def sqlJdbc: String = render(_ => "?")

  /** SQL with every parameter written as a literal. */
  def inlined: String = render(i => Param.literal(params(i - 1)))

  override def equals(other: Any): Boolean = other match
    case f: Fragment => parts.sameElements(f.parts) && params.sameElements(f.params)
    case _ => false

  override def hashCode: Int = (parts.toSeq, params.toSeq).hashCode

  override def toString: String =
    if params.isEmpty then sqlDollar
    else s"$sqlDollar -- ${params.zipWithIndex.map((p, i) => s"$$${i + 1} = $p").mkString(", ")}"

object Fragment:
  def apply(sql: String): Fragment = new Fragment(IArray(sql), IArray.empty)
  def apply(parts: IArray[String], params: IArray[Param]): Fragment = new Fragment(parts, params)

  /** Builds a fragment from text and parameters in the given order. */
  def build(items: (String | Param)*): Fragment =
    val parts = Array.newBuilder[String]
    val params = Array.newBuilder[Param]
    val current = new StringBuilder
    items.foreach {
      case s: String => current.append(s)
      case p: Param =>
        parts += current.toString
        current.clear()
        params += p
    }
    parts += current.toString
    new Fragment(IArray.unsafeFromArray(parts.result()), IArray.unsafeFromArray(params.result()))
