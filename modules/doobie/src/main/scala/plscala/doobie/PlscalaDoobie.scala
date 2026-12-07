package plscala.doobie

import _root_.doobie.{ConnectionIO, FC, Get, Put, Read}
import _root_.doobie.enumerated.JdbcType
import _root_.doobie.enumerated.Nullability.NullabilityKnown
import _root_.doobie.implicits.*
import _root_.doobie.util.fragment.{Elem, Fragment as DFragment}
import cats.syntax.all.*
import fs2.Stream
import plscala.{RowCodec, Schema, SchemaMismatchException, SchemaProblem, Sql, Param}
import plscala.jdbc.Jdbc

import java.sql.ResultSet

/** doobie integration: plscala statements become doobie fragments, queries and updates. */
object PlscalaDoobie:

  private given paramPut: Put[Param] =
    Put.Basic.one[Param](
      JdbcType.Other,
      (ps, i, p) => Jdbc.setParam(ps, i, p),
      (_, _, _) => throw new UnsupportedOperationException("plscala parameters can not update result sets"),
      None
    )

  /** A doobie `Read` for a plscala row codec. */
  def read[A](codec: RowCodec[A]): Read[A] = new Read[A]:
    def unsafeGet(rs: ResultSet, startIdx: Int): A = Jdbc.decode(rs, codec, startIdx)
    def gets: List[(Get[?], NullabilityKnown)] = Nil
    def length: Int = codec.columns.length
    def toOpt: Read[Option[A]] = new Read[Option[A]]:
      def unsafeGet(rs: ResultSet, startIdx: Int): Option[A] =
        val values = Jdbc.readRow(rs, codec.columns, startIdx)
        if values.forall(_ == null) then None else Some(codec.decode(values))
      def gets: List[(Get[?], NullabilityKnown)] = Nil
      def length: Int = codec.columns.length
      def toOpt: Read[Option[Option[A]]] = this.map(Some(_))

  /** The statement as a doobie fragment. */
  def fragment(f: plscala.Fragment): DFragment =
    DFragment(f.sqlJdbc, f.params.toList.map(p => Elem.Arg(p, paramPut)), None)

  def connectionIO[R](sql: Sql[R]): ConnectionIO[R] = sql match
    case m: Sql.Many[a] => fragment(m.fragment).query[a](using read(m.row)).to[List].asInstanceOf[ConnectionIO[R]]
    case Sql.Unique(f, codec) => fragment(f).query(using read(codec)).unique.asInstanceOf[ConnectionIO[R]]
    case Sql.Optional(f, codec) => fragment(f).query(using read(codec)).option.asInstanceOf[ConnectionIO[R]]
    case Sql.Count(f) => fragment(f).update.run.asInstanceOf[ConnectionIO[R]]
    case Sql.Execute(f) => fragment(f).update.run.void.asInstanceOf[ConnectionIO[R]]
    case Sql.Mapped(u, fn) => connectionIO(u).map(fn)

  def stream[A](sql: Sql.Many[A], chunkSize: Int = 512): Stream[ConnectionIO, A] =
    fragment(sql.fragment).query(using read(sql.row)).streamWithChunkSize(chunkSize)

  def catalog: ConnectionIO[Schema.Catalog] =
    (
      connectionIO(Schema.catalogQueries.searchPath),
      connectionIO(Schema.catalogQueries.columns),
      connectionIO(Schema.catalogQueries.functions)
    ).mapN(Schema.Catalog.apply)

  def verify(schema: Schema): ConnectionIO[List[SchemaProblem]] = catalog.map(schema.verify)

  /** Migrates in the current transaction; fails with [[SchemaMismatchException]] if differences remain. */
  def migrate(schema: Schema): ConnectionIO[List[String]] =
    for
      plan <- catalog.map(schema.migrationPlan)
      _ <- plan.traverse_(s => connectionIO(Sql.execute(s)))
      problems <- verify(schema)
      _ <- if problems.isEmpty then ().pure[ConnectionIO] else FC.raiseError(new SchemaMismatchException(problems))
    yield plan

extension [R](sql: Sql[R])
  /** The statement as a doobie program. */
  def cio: ConnectionIO[R] = PlscalaDoobie.connectionIO(sql)

  /** The statement as a doobie fragment, to compose with other doobie code. */
  def toFragment: DFragment = PlscalaDoobie.fragment(sql.fragment)

extension [A](sql: Sql[List[A]])
  /** Streams the rows of a query. */
  def stream: Stream[ConnectionIO, A] = sql match
    case m: Sql.Many[A @unchecked] => PlscalaDoobie.stream(m)
    case other => Stream.evals(PlscalaDoobie.connectionIO(other))

extension (schema: Schema)
  def verifyCio: ConnectionIO[List[SchemaProblem]] = PlscalaDoobie.verify(schema)
  def migrateCio: ConnectionIO[List[String]] = PlscalaDoobie.migrate(schema)
