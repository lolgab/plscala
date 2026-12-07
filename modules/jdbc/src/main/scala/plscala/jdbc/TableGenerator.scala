package plscala.jdbc

import plscala.{Naming, ScalarKind, Schema}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.sql.{Connection, DriverManager}

/** Generates the case classes of the tables of a database, ready for `table[...]`.
  *
  * {{{
  * sbt "runMain plscala.jdbc.TableGenerator --url jdbc:postgresql://localhost/app --user app \
  *   --package myapp.db --output src/main/scala/myapp/db/Tables.scala"
  * }}}
  *
  * Options:
  *   - `--schemas public,billing`: the schemas to read (default: every non-system schema);
  *   - `--class products=Product`: the class name of a table (default: the table name in PascalCase);
  *   - `--type products.id=myapp.ProductId`: the Scala type of a column, for opaque types or types with a `Mapped`
  *     instance (`Option[...]` is added for nullable columns);
  *   - `--check`: exit with status 1 when the file is missing or outdated, without writing it.
  *
  * Options can be repeated. The password can also come from the `PGPASSWORD` environment variable.
  */
object TableGenerator:

  /** How to generate the classes. Table and column keys are `table`, `schema.table`, `table.column` or
    * `schema.table.column`.
    */
  final case class Config(
      packageName: String,
      schemas: Option[Set[String]] = None,
      classNames: Map[String, String] = Map.empty,
      columnTypes: Map[String, String] = Map.empty
  )

  final case class Column(name: String, udtName: String, nullable: Boolean, generated: Boolean, primaryKey: Boolean)

  final case class Table(schema: String, name: String, columns: List[Column])

  /** Reads the tables of the database behind `conn`. */
  def read(conn: Connection, schemas: Option[Set[String]] = None): List[Table] =
    val keys = Jdbc.run(Schema.catalogQueries.primaryKeys, conn).map(k => (k.schema, k.table, k.column)).toSet
    Jdbc
      .run(Schema.catalogQueries.columns, conn)
      .filter(c => schemas.forall(_.contains(c.schema)))
      .groupBy(c => (c.schema, c.table))
      .toList
      .sortBy(_._1)
      .map { case ((schema, table), cols) =>
        Table(
          schema,
          table,
          cols.map(c => Column(c.column, c.udtName, c.nullable, c.generated, keys((schema, table, c.column))))
        )
      }

  private val keywords = Set(
    "abstract",
    "case",
    "catch",
    "class",
    "def",
    "do",
    "else",
    "enum",
    "export",
    "extends",
    "false",
    "final",
    "finally",
    "for",
    "given",
    "if",
    "implicit",
    "import",
    "lazy",
    "match",
    "new",
    "null",
    "object",
    "override",
    "package",
    "private",
    "protected",
    "return",
    "sealed",
    "super",
    "then",
    "throw",
    "trait",
    "true",
    "try",
    "type",
    "val",
    "var",
    "while",
    "with",
    "yield"
  )

  /** A Scala identifier, backticked when needed. */
  private def ident(name: String): String =
    if name.matches("[A-Za-z][A-Za-z0-9_]*") && !keywords(name) then name
    else if name.contains('`') then throw new IllegalArgumentException(s"Unsupported identifier '$name'")
    else s"`$name`"

  private def quoted(s: String): String = "\"" + s.replace("\\", "\\\\").replace("\"", "\\\"") + "\""

  private def scalaType(kind: ScalarKind): String = kind match
    case ScalarKind.Int2 => "Short"
    case ScalarKind.Int4 => "Int"
    case ScalarKind.Int8 => "Long"
    case ScalarKind.Float4 => "Float"
    case ScalarKind.Float8 => "Double"
    case ScalarKind.Numeric => "BigDecimal"
    case ScalarKind.Bool => "Boolean"
    case ScalarKind.Text => "String"
    case ScalarKind.Uuid => "java.util.UUID"
    case ScalarKind.Date => "java.time.LocalDate"
    case ScalarKind.Time => "java.time.LocalTime"
    case ScalarKind.Timestamp => "java.time.LocalDateTime"
    case ScalarKind.Timestamptz => "java.time.OffsetDateTime"
    case ScalarKind.Bytea => "Array[Byte]"

  private def lookup[A](map: Map[String, A], t: Table, column: Option[String]): Option[A] =
    val suffix = column.fold("")("." + _)
    map.get(s"${t.schema}.${t.name}$suffix").orElse(map.get(s"${t.name}$suffix"))

  /** The class of one table, or `None` when no column has a supported type. */
  def renderClass(t: Table, config: Config, indent: String): Option[String] =
    val (supported, unsupported) = t.columns.partition(c => ScalarKind.fromUdtName(c.udtName).isDefined)
    if supported.isEmpty then None
    else
      val className = lookup(config.classNames, t, None).getOrElse(Naming.pascalCase(t.name))
      val defaultTable = Naming.snakeCase(className)
      val tableAnnotation =
        if t.schema != "public" then Some(s"@tableName(${quoted(t.name)}, schema = ${quoted(t.schema)})")
        else if defaultTable != t.name then Some(s"@tableName(${quoted(t.name)})")
        else None
      val fields = supported.map { c =>
        val field = Naming.camelCase(c.name)
        val base =
          lookup(config.columnTypes, t, Some(c.name)).getOrElse(scalaType(ScalarKind.fromUdtName(c.udtName).get))
        val annotations = List(
          Option.when(c.primaryKey)("@primaryKey"),
          Option.when(c.generated)("@generated"),
          Option.when(Naming.snakeCase(field) != c.name)(s"@columnName(${quoted(c.name)})")
        ).flatten
        val tpe = if c.nullable then s"Option[$base]" else base
        s"$indent    ${(annotations :+ s"${ident(field)}: $tpe").mkString(" ")}"
      }
      val notMapped =
        if unsupported.isEmpty then ""
        else unsupported.map(c => s"${c.name} (${c.udtName})").mkString(" Not mapped: ", ", ", ".")
      val doc = s"$indent/** Table `${t.schema}.${t.name}`.$notMapped */"
      Some(
        (List(doc) ++ tableAnnotation.map(indent + _) ++
          List(s"${indent}final case class ${ident(className)}(", fields.mkString(",\n"), s"$indent)")).mkString("\n")
      )

  /** The source file with the classes of `tables`. Tables of `public` are at the top level, other schemas in an object
    * named after the schema (`billing.Invoices`).
    */
  def render(tables: List[Table], config: Config): String =
    val sorted = tables.sortBy(t => (t.schema, t.name))
    val publicClasses = sorted.filter(_.schema == "public").flatMap(renderClass(_, config, ""))
    val schemaObjects =
      sorted.filter(_.schema != "public").groupBy(_.schema).toList.sortBy(_._1).flatMap { (schema, ts) =>
        val classes = ts.flatMap(renderClass(_, config, "  "))
        Option.when(classes.nonEmpty)(s"object ${ident(schema)}:\n\n${classes.mkString("\n\n")}")
      }
    val pkg = if config.packageName.isEmpty then "" else s"package ${config.packageName}\n\n"
    s"""|// Generated by plscala from the PostgreSQL schema. Do not edit: regenerate it with
        |// plscala.jdbc.TableGenerator.
        |${pkg}import plscala.*
        |
        |${(publicClasses ++ schemaObjects).mkString("\n\n")}
        |""".stripMargin

  /** The source file for the database behind `conn`. */
  def generate(conn: Connection, config: Config): String = render(read(conn, config.schemas), config)

  /** Columns left out of the classes because plscala can not read their type. */
  def unsupportedColumns(conn: Connection, schemas: Option[Set[String]] = None): List[String] =
    read(conn, schemas).flatMap(t =>
      t.columns.filter(c => ScalarKind.fromUdtName(c.udtName).isEmpty).map(c =>
        s"${t.schema}.${t.name}.${c.name} (${c.udtName})"
      )
    )

  /** Writes the file; returns true when it changed. */
  def write(conn: Connection, output: Path, config: Config): Boolean =
    val source = generate(conn, config)
    val current = if Files.exists(output) then Some(Files.readString(output, StandardCharsets.UTF_8)) else None
    if current.contains(source) then false
    else
      Option(output.getParent).foreach(Files.createDirectories(_))
      Files.writeString(output, source, StandardCharsets.UTF_8)
      true

  /** True when `output` contains the classes of the database behind `conn`. Use it in a test. */
  def isUpToDate(conn: Connection, output: Path, config: Config): Boolean =
    Files.exists(output) && Files.readString(output, StandardCharsets.UTF_8) == generate(conn, config)

  def main(args: Array[String]): Unit =
    val options = parse(args.toList)
    def single(name: String): Option[String] = options.get(name).flatMap(_.lastOption)
    def required(name: String): String = single(name).getOrElse(usage(s"missing --$name"))
    def pairs(name: String): Map[String, String] =
      options.getOrElse(name, Nil).map { s =>
        s.split("=", 2) match
          case Array(k, v) => k -> v
          case _ => usage(s"--$name expects key=value, found '$s'")
      }.toMap
    val config = Config(
      packageName = required("package"),
      schemas = single("schemas").map(_.split(',').map(_.trim).filter(_.nonEmpty).toSet),
      classNames = pairs("class"),
      columnTypes = pairs("type")
    )
    val output = Paths.get(required("output"))
    val password = single("password").orElse(sys.env.get("PGPASSWORD")).getOrElse("")
    val conn = DriverManager.getConnection(required("url"), single("user").getOrElse("postgres"), password)
    try
      unsupportedColumns(conn, config.schemas).foreach(c =>
        System.err.println(s"plscala: not mapped: $c (unsupported type)")
      )
      if options.contains("check") then
        if isUpToDate(conn, output, config) then println(s"$output is up to date")
        else
          System.err.println(s"$output is outdated: regenerate it")
          sys.exit(1)
      else if write(conn, output, config) then println(s"Wrote $output")
      else println(s"$output is up to date")
    finally conn.close()

  private def parse(args: List[String]): Map[String, List[String]] = args match
    case Nil => Map.empty
    case "--check" :: rest => parse(rest) + ("check" -> Nil)
    case flag :: value :: rest if flag.startsWith("--") =>
      val tail = parse(rest)
      val key = flag.drop(2)
      tail + (key -> (value :: tail.getOrElse(key, Nil)))
    case other :: _ => usage(s"unexpected argument '$other'")

  private def usage(error: String): Nothing =
    System.err.println(
      s"""plscala: $error
         |usage: TableGenerator --url <jdbc url> [--user <user>] [--password <password>] --package <package>
         |         --output <file.scala> [--schemas a,b] [--class table=Name]... [--type table.column=Type]... [--check]""".stripMargin
    )
    sys.exit(2)
