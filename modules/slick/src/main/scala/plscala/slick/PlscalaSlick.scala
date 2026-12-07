package plscala.slick

import _root_.slick.dbio.DBIO
import _root_.slick.jdbc.{GetResult, PositionedParameters, PositionedResult, SQLActionBuilder, SetParameter}
import plscala.*
import plscala.jdbc.Jdbc

import scala.concurrent.ExecutionContext

/** Slick integration: plscala statements become plain SQL actions. */
object PlscalaSlick:
  private given ExecutionContext = ExecutionContext.parasitic

  private def setParameter(params: IArray[Param]): SetParameter[Unit] =
    (_: Unit, pp: PositionedParameters) =>
      params.foreach { p =>
        pp.pos += 1
        Jdbc.setParam(pp.ps, pp.pos, p)
      }

  def getResult[A](codec: RowCodec[A]): GetResult[A] =
    GetResult.apply(using
      { (r: PositionedResult) =>
        val first = r.currentPos + 1
        val a = Jdbc.decode(r.rs, codec, first)
        codec.columns.foreach(_ => r.skip)
        a
      }
    )

  def builder(f: plscala.Fragment): SQLActionBuilder = SQLActionBuilder(f.sqlJdbc, setParameter(f.params))

  def action[R](sql: Sql[R]): DBIO[R] = sql match
    case Sql.Many(f, codec) =>
      builder(f).as(using getResult(codec)).map(_.toList).asInstanceOf[DBIO[R]]
    case Sql.Unique(f, codec) =>
      builder(f).as(using getResult(codec)).flatMap { rows =>
        if rows.size == 1 then DBIO.successful(rows.head)
        else DBIO.failed(new Sql.UnexpectedRowCount("exactly one row", rows.size, f.sqlDollar))
      }.asInstanceOf[DBIO[R]]
    case Sql.Optional(f, codec) =>
      builder(f).as(using getResult(codec)).flatMap { rows =>
        if rows.size <= 1 then DBIO.successful(rows.headOption)
        else DBIO.failed(new Sql.UnexpectedRowCount("at most one row", rows.size, f.sqlDollar))
      }.asInstanceOf[DBIO[R]]
    case Sql.Count(f) => builder(f).asUpdate.asInstanceOf[DBIO[R]]
    case Sql.Execute(f) => builder(f).asUpdate.map(_ => ()).asInstanceOf[DBIO[R]]
    case Sql.Mapped(u, fn) => action(u).map(fn)

  def catalog: DBIO[Schema.Catalog] =
    for
      path <- action(Schema.catalogQueries.searchPath)
      columns <- action(Schema.catalogQueries.columns)
      functions <- action(Schema.catalogQueries.functions)
    yield Schema.Catalog(path, columns, functions)

  def verify(schema: Schema): DBIO[List[SchemaProblem]] = catalog.map(schema.verify)

  /** Migrates; run it with `.transactionally`. Fails with [[SchemaMismatchException]] if differences remain. */
  def migrate(schema: Schema): DBIO[List[String]] =
    for
      plan <- catalog.map(schema.migrationPlan)
      _ <- DBIO.sequence(plan.map(s => action(Sql.execute(s))))
      problems <- verify(schema)
      _ <- if problems.isEmpty then DBIO.successful(()) else DBIO.failed(new SchemaMismatchException(problems))
    yield plan

extension [R](sql: Sql[R])
  /** The statement as a Slick action. */
  def dbio: DBIO[R] = PlscalaSlick.action(sql)

extension (schema: Schema)
  def verifyDbio: DBIO[List[SchemaProblem]] = PlscalaSlick.verify(schema)
  def migrateDbio: DBIO[List[String]] = PlscalaSlick.migrate(schema)
