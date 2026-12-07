package plscala

import scala.deriving.Mirror

/** The tables and database functions an application expects.
  *
  * Integrations offer two operations on a schema:
  *   - `verify`: compares it with the database catalog and returns the differences.
  *   - `migrate`: in one transaction, creates missing tables, installs new or changed functions (dropping a previous
  *     version whose signature changed), then verifies and fails if differences remain. Columns are never altered or
  *     dropped automatically.
  *
  * [[migrationScript]] gives the same DDL as text, for tools such as Flyway or Liquibase.
  */
final case class Schema(tables: List[TableDef[?]], functions: List[PgFunction[?]]):
  def ++(other: Schema): Schema = Schema(tables ++ other.tables, functions ++ other.functions)

  /** Every statement needed to create the schema in an empty database. */
  def createStatements: List[String] = tables.map(_.createDdl) ++ functions.map(_.createDdl)

  def migrationScript: String = createStatements.map(_ + ";").mkString("", "\n\n", "\n")

  /** Statements that bring the database described by `catalog` in line with this schema. */
  def migrationPlan(catalog: Schema.Catalog): List[String] =
    val tableStatements = tables.filter(t => catalog.findTable(t.schema, t.name).isEmpty).map(_.createDdl)
    val functionStatements = functions.flatMap { f =>
      val i = f.info
      catalog.findFunction(i.schema, i.name, i.identityArgs) match
        case None => List(i.createDdl)
        case Some(existing) if existing.result != i.returnsFormatted => List(i.dropDdl, i.createDdl)
        case Some(existing) if existing.source != i.body => List(i.createDdl)
        case Some(_) => Nil
    }
    tableStatements ++ functionStatements

  /** Differences between this schema and the database described by `catalog`. */
  def verify(catalog: Schema.Catalog): List[SchemaProblem] =
    val tableProblems = tables.flatMap { t =>
      val display = t.qualifiedName
      catalog.findTable(t.schema, t.name) match
        case None => List(SchemaProblem.MissingTable(display))
        case Some(actual) =>
          val expectedNames = t.columns.map(_.name).toSet
          val columnProblems = t.columns.flatMap { c =>
            actual.find(_.column == c.name) match
              case None => List(SchemaProblem.MissingColumn(display, c.name, c.kind.sqlName))
              case Some(a) =>
                val typeProblem =
                  if Schema.compatible(c.kind, a.udtName) then Nil
                  else List(SchemaProblem.WrongColumnType(display, c.name, c.kind.sqlName, a.udtName))
                val nullProblem =
                  if !c.nullable && a.nullable then List(SchemaProblem.NullableColumn(display, c.name))
                  else Nil
                typeProblem ++ nullProblem
          }
          val unmapped = actual
            .filter(a => !expectedNames(a.column) && !a.nullable && !a.hasDefault)
            .map(a => SchemaProblem.UnmappedRequiredColumn(display, a.column))
          columnProblems ++ unmapped
    }
    val functionProblems = functions.flatMap { f =>
      val i = f.info
      catalog.findFunction(i.schema, i.name, i.identityArgs) match
        case None => List(SchemaProblem.MissingFunction(i.qualifiedName, i.identityArgs))
        case Some(existing) if existing.result != i.returnsFormatted =>
          List(
            SchemaProblem.OutdatedFunction(
              i.qualifiedName,
              i.identityArgs,
              s"returns ${existing.result}, expected ${i.returnsFormatted}"
            )
          )
        case Some(existing) if existing.source != i.body =>
          List(SchemaProblem.OutdatedFunction(i.qualifiedName, i.identityArgs, "the body differs"))
        case Some(_) => Nil
    }
    tableProblems ++ functionProblems

object Schema:
  def apply(items: (TableDef[?] | PgFunction[?])*): Schema =
    Schema(
      items.collect { case t: TableDef[?] => t }.toList,
      items.collect { case f: PgFunction[?] => f }.toList
    )

  val empty: Schema = Schema(Nil, Nil)

  private val textLike = Set("text", "varchar", "bpchar")

  private def compatible(kind: ScalarKind, udtName: String): Boolean =
    if kind == ScalarKind.Text then textLike(udtName) else kind.sqlName == udtName

  final case class CatalogColumn(
      schema: String,
      table: String,
      column: String,
      udtName: String,
      nullable: Boolean,
      hasDefault: Boolean,
      /** Identity, serial (`nextval` default) or computed column: inserts leave it to the database. */
      generated: Boolean
  )

  /** A primary key column of a table, read with [[catalogQueries.primaryKeys]]. */
  final case class CatalogPrimaryKey(schema: String, table: String, column: String)

  final case class CatalogFunction(schema: String, name: String, identityArgs: String, result: String, source: String)

  /** The parts of the database catalog plscala needs. Read it with [[catalogQueries]]. */
  final case class Catalog(searchPath: List[String], columns: List[CatalogColumn], functions: List[CatalogFunction]):
    private def schemasFor(schema: Option[String]): List[String] = schema.fold(searchPath)(List(_))

    def findTable(schema: Option[String], name: String): Option[List[CatalogColumn]] =
      schemasFor(schema).iterator
        .map(s => columns.filter(c => c.schema == s && c.table == name))
        .find(_.nonEmpty)

    def findFunction(schema: Option[String], name: String, identityArgs: String): Option[CatalogFunction] =
      schemasFor(schema).iterator
        .flatMap(s => functions.find(f => f.schema == s && f.name == name && f.identityArgs == identityArgs))
        .nextOption()

  /** The statements that read a [[Catalog]]; integrations run them and call [[Catalog.apply]]. */
  object catalogQueries:
    val searchPath: Sql[List[String]] =
      Sql.Many(
        Fragment("SELECT s::text FROM unnest(pg_catalog.current_schemas(false)) AS s"),
        RowCodec.single[String](ScalarKind.Text)
      )

    val columns: Sql[List[CatalogColumn]] =
      Sql.Many(
        Fragment(
          """SELECT c.table_schema::text, c.table_name::text, c.column_name::text, c.udt_name::text,
            |       c.is_nullable = 'YES',
            |       (c.column_default IS NOT NULL OR c.is_identity = 'YES' OR c.is_generated = 'ALWAYS'),
            |       (c.is_identity = 'YES' OR c.is_generated = 'ALWAYS' OR COALESCE(c.column_default LIKE 'nextval(%', FALSE))
            |FROM information_schema.columns c
            |WHERE c.table_schema NOT IN ('pg_catalog', 'information_schema')
            |  AND c.table_schema NOT LIKE 'pg\_%'
            |ORDER BY c.table_schema, c.table_name, c.ordinal_position""".stripMargin
        ),
        product[CatalogColumn](List(
          ScalarKind.Text,
          ScalarKind.Text,
          ScalarKind.Text,
          ScalarKind.Text,
          ScalarKind.Bool,
          ScalarKind.Bool,
          ScalarKind.Bool
        ))
      )

    val primaryKeys: Sql[List[CatalogPrimaryKey]] =
      Sql.Many(
        Fragment(
          """SELECT n.nspname::text, c.relname::text, a.attname::text
            |FROM pg_catalog.pg_index i
            |JOIN pg_catalog.pg_class c ON c.oid = i.indrelid
            |JOIN pg_catalog.pg_namespace n ON n.oid = c.relnamespace
            |JOIN pg_catalog.pg_attribute a ON a.attrelid = c.oid AND a.attnum = ANY(i.indkey)
            |WHERE i.indisprimary AND n.nspname NOT IN ('pg_catalog', 'information_schema')
            |ORDER BY 1, 2, a.attnum""".stripMargin
        ),
        product[CatalogPrimaryKey](List(ScalarKind.Text, ScalarKind.Text, ScalarKind.Text))
      )

    val functions: Sql[List[CatalogFunction]] =
      Sql.Many(
        Fragment(
          """SELECT n.nspname::text, p.proname::text, pg_catalog.oidvectortypes(p.proargtypes),
            |       pg_catalog.pg_get_function_result(p.oid), p.prosrc
            |FROM pg_catalog.pg_proc p
            |JOIN pg_catalog.pg_namespace n ON n.oid = p.pronamespace
            |WHERE n.nspname NOT IN ('pg_catalog', 'information_schema') AND p.prokind = 'f'""".stripMargin
        ),
        product[CatalogFunction](List.fill(5)(ScalarKind.Text))
      )

    private def product[A](kinds: List[ScalarKind])(using m: Mirror.ProductOf[A]): RowCodec[A] =
      RowCodec(
        IArray.from(kinds.map(Column(_, nullable = false))),
        RowPlan.Product(m, IArray.from(kinds.indices.map(i => RowPlan.Value(i, nullable = false, null))))
      )

/** A difference between a [[Schema]] and the database. */
enum SchemaProblem:
  case MissingTable(table: String)
  case MissingColumn(table: String, column: String, expectedType: String)
  case WrongColumnType(table: String, column: String, expectedType: String, actualType: String)

  /** The column accepts NULL but the Scala field is not an `Option`. */
  case NullableColumn(table: String, column: String)

  /** A NOT NULL column without default that the case class does not map: inserts would fail. */
  case UnmappedRequiredColumn(table: String, column: String)
  case MissingFunction(function: String, arguments: String)
  case OutdatedFunction(function: String, arguments: String, reason: String)

  def message: String = this match
    case MissingTable(t) => s"Table $t does not exist"
    case MissingColumn(t, c, e) => s"Column $t.$c ($e) does not exist"
    case WrongColumnType(t, c, e, a) => s"Column $t.$c has type $a, expected $e"
    case NullableColumn(t, c) => s"Column $t.$c is nullable but its Scala field is not an Option"
    case UnmappedRequiredColumn(t, c) => s"Column $t.$c is NOT NULL without default and not mapped by the case class"
    case MissingFunction(f, args) => s"Function $f($args) does not exist"
    case OutdatedFunction(f, args, why) => s"Function $f($args) is outdated: $why"

/** Thrown by `migrate` when the database still differs from the schema after migrating. */
final class SchemaMismatchException(val problems: List[SchemaProblem])
    extends RuntimeException(problems.map(_.message).mkString("Database schema mismatch:\n  ", "\n  ", ""))
