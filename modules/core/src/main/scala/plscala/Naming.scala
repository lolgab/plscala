package plscala

/** The naming conventions between Scala and SQL. */
object Naming:

  /** `createdAt` → `created_at`, `HTTPServer` → `http_server`: the default table and column names. */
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

  private def words(name: String): List[String] =
    name.split("[^A-Za-z0-9]+").toList.filter(_.nonEmpty)

  /** `created_at` → `createdAt`, `Display Name` → `displayName`. */
  def camelCase(name: String): String =
    words(name) match
      case Nil => name
      case head :: tail => head.toLowerCase + tail.map(w => w.head.toUpper.toString + w.tail.toLowerCase).mkString

  /** `order_items` → `OrderItems`. */
  def pascalCase(name: String): String =
    words(name).map(w => w.head.toUpper.toString + w.tail).mkString match
      case "" => name
      case n => n
