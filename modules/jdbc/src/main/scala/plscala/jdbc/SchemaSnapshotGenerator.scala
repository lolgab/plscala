package plscala.jdbc

import plscala.{Schema, SchemaSnapshot}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.sql.{Connection, DriverManager}

/** Writes a [[SchemaSnapshot]] source file from a database.
  *
  * {{{
  * sbt "runMain plscala.jdbc.SchemaSnapshotGenerator --url jdbc:postgresql://localhost/app --user app \
  *   --password secret --package myapp.db --output src/main/scala/myapp/db/PlscalaSchema.scala"
  * }}}
  *
  * Options: `--schemas public,billing` (default: every non-system schema), `--object PlscalaSchema`, `--check` (exit
  * with status 1 if the file is missing or outdated, without writing it). The password can also come from the
  * `PGPASSWORD` environment variable.
  */
object SchemaSnapshotGenerator:

  /** The source of the snapshot of the database behind `conn`. */
  def generate(
      conn: Connection,
      packageName: String,
      objectName: String = "PlscalaSchema",
      schemas: Option[Set[String]] = None
  ): String =
    val columns = Jdbc.run(Schema.catalogQueries.columns, conn)
    SchemaSnapshot.render(SchemaSnapshot.tables(columns, schemas), packageName, objectName)

  /** Columns left out of the row types because plscala can not read their type. */
  def unsupportedColumns(conn: Connection, schemas: Option[Set[String]] = None): List[String] =
    Jdbc
      .run(Schema.catalogQueries.columns, conn)
      .filter(c => schemas.forall(_.contains(c.schema)) && SchemaSnapshot.kindOf(c.udtName).isEmpty)
      .map(c => s"${c.schema}.${c.table}.${c.column} (${c.udtName})")

  /** Writes the snapshot to `output`; returns true when the file changed. */
  def write(
      conn: Connection,
      output: Path,
      packageName: String,
      objectName: String = "PlscalaSchema",
      schemas: Option[Set[String]] = None
  ): Boolean =
    val source = generate(conn, packageName, objectName, schemas)
    val current = if Files.exists(output) then Some(Files.readString(output, StandardCharsets.UTF_8)) else None
    if current.contains(source) then false
    else
      Option(output.getParent).foreach(Files.createDirectories(_))
      Files.writeString(output, source, StandardCharsets.UTF_8)
      true

  /** True when `output` contains the snapshot of the database behind `conn`. Use it in a test. */
  def isUpToDate(
      conn: Connection,
      output: Path,
      packageName: String,
      objectName: String = "PlscalaSchema",
      schemas: Option[Set[String]] = None
  ): Boolean =
    Files.exists(output) &&
      Files.readString(output, StandardCharsets.UTF_8) == generate(conn, packageName, objectName, schemas)

  def main(args: Array[String]): Unit =
    val options = parse(args.toList)
    def required(name: String): String =
      options.getOrElse(name, usage(s"missing --$name"))
    val url = required("url")
    val user = options.getOrElse("user", "postgres")
    val password = options.get("password").orElse(sys.env.get("PGPASSWORD")).getOrElse("")
    val output = Paths.get(required("output"))
    val packageName = required("package")
    val objectName = options.getOrElse("object", "PlscalaSchema")
    val schemas = options.get("schemas").map(_.split(',').map(_.trim).filter(_.nonEmpty).toSet)
    val conn = DriverManager.getConnection(url, user, password)
    try
      unsupportedColumns(conn, schemas).foreach(c =>
        System.err.println(s"plscala: skipping column $c: unsupported type")
      )
      if options.contains("check") then
        if isUpToDate(conn, output, packageName, objectName, schemas) then println(s"$output is up to date")
        else
          System.err.println(s"$output is outdated: regenerate it")
          sys.exit(1)
      else if write(conn, output, packageName, objectName, schemas) then println(s"Wrote $output")
      else println(s"$output is up to date")
    finally conn.close()

  private def parse(args: List[String]): Map[String, String] = args match
    case Nil => Map.empty
    case "--check" :: rest => parse(rest) + ("check" -> "true")
    case flag :: value :: rest if flag.startsWith("--") => parse(rest) + (flag.drop(2) -> value)
    case other :: _ => usage(s"unexpected argument '$other'")

  private def usage(error: String): Nothing =
    System.err.println(
      s"""plscala: $error
         |usage: SchemaSnapshotGenerator --url <jdbc url> [--user <user>] [--password <password>]
         |         --package <package> --output <file.scala> [--object <name>] [--schemas a,b] [--check]""".stripMargin
    )
    sys.exit(2)
