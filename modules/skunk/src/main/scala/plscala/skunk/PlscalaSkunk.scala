package plscala.skunk

import _root_.skunk.{Codec, Command, Decoder, Encoder, Query, Session, Void}
import _root_.skunk.codec.all as codecs
import _root_.skunk.data.Completion
import _root_.skunk.util.Origin
import cats.MonadThrow
import cats.effect.MonadCancelThrow
import cats.syntax.all.*
import fs2.Stream
import plscala.*

/** skunk integration: plscala statements become skunk queries and commands. */
object PlscalaSkunk:

  private def codec(kind: ScalarKind): Codec[Any] =
    (kind match
      case ScalarKind.Int2 => codecs.int2
      case ScalarKind.Int4 => codecs.int4
      case ScalarKind.Int8 => codecs.int8
      case ScalarKind.Float4 => codecs.float4
      case ScalarKind.Float8 => codecs.float8
      case ScalarKind.Numeric => codecs.numeric
      case ScalarKind.Bool => codecs.bool
      case ScalarKind.Text => codecs.text
      case ScalarKind.Uuid => codecs.uuid
      case ScalarKind.Date => codecs.date
      case ScalarKind.Time => codecs.time
      case ScalarKind.Timestamp => codecs.timestamp
      case ScalarKind.Timestamptz => codecs.timestamptz
      case ScalarKind.Bytea => codecs.bytea
    ).asInstanceOf[Codec[Any]]

  /** Encodes the parameter values, in order. */
  def encoder(kinds: List[ScalarKind]): Encoder[List[Any]] = kinds match
    case Nil => Void.codec.contramap(_ => Void)
    case k :: rest =>
      codec(k).opt.product(encoder(rest)).contramap {
        case v :: vs => (Option(v), vs)
        case Nil => throw new IllegalArgumentException("plscala: missing parameter")
      }

  private def columnsDecoder(cols: List[Column]): Decoder[List[Any]] = cols match
    case Nil => Void.codec.map(_ => Nil)
    case c :: Nil => codec(c.kind).opt.map(v => List(v.orNull))
    case c :: rest => codec(c.kind).opt.product(columnsDecoder(rest)).map((v, vs) => v.orNull :: vs)

  def decoder[A](row: RowCodec[A]): Decoder[A] =
    columnsDecoder(row.columns.toList).map(values => row.decode(IArray.from(values)))

  private def args(f: plscala.Fragment): List[Any] = f.params.toList.map(_.value)

  def query[A](f: plscala.Fragment, row: RowCodec[A]): Query[List[Any], A] =
    Query(f.sqlDollar, Origin.unknown, encoder(f.params.toList.map(_.kind)), decoder(row))

  def command(f: plscala.Fragment): Command[List[Any]] =
    Command(f.sqlDollar, Origin.unknown, encoder(f.params.toList.map(_.kind)))

  private def count(c: Completion): Int = c match
    case Completion.Insert(n) => n
    case Completion.Update(n) => n
    case Completion.Delete(n) => n
    case Completion.Select(n) => n
    case Completion.Merge(n) => n
    case Completion.Copy(n) => n
    case _ => 0

  def run[F[_]: MonadThrow, R](sql: Sql[R], s: Session[F]): F[R] = sql match
    case Sql.Many(f, row) => s.execute(query(f, row))(args(f)).asInstanceOf[F[R]]
    case Sql.Unique(f, row) => s.unique(query(f, row))(args(f)).asInstanceOf[F[R]]
    case Sql.Optional(f, row) => s.option(query(f, row))(args(f)).asInstanceOf[F[R]]
    case Sql.Count(f) => s.execute(command(f))(args(f)).map(count).asInstanceOf[F[R]]
    case Sql.Execute(f) =>
      (if f.params.isEmpty then s.execute(Command(f.sqlDollar, Origin.unknown, Void.codec)).void
       else s.execute(command(f))(args(f)).void).asInstanceOf[F[R]]
    case Sql.Mapped(u, fn) => run(u, s).map(fn)

  def stream[F[_], A](sql: Sql.Many[A], s: Session[F], chunkSize: Int): Stream[F, A] =
    s.stream(query(sql.fragment, sql.row))(args(sql.fragment), chunkSize)

  def catalog[F[_]: MonadThrow](s: Session[F]): F[Schema.Catalog] =
    (
      run(Schema.catalogQueries.searchPath, s),
      run(Schema.catalogQueries.columns, s),
      run(Schema.catalogQueries.functions, s)
    ).mapN(Schema.Catalog.apply)

  def verify[F[_]: MonadThrow](schema: Schema, s: Session[F]): F[List[SchemaProblem]] =
    catalog(s).map(schema.verify)

  /** Migrates in a transaction; fails with [[SchemaMismatchException]] if differences remain. */
  def migrate[F[_]: MonadCancelThrow](schema: Schema, s: Session[F]): F[List[String]] =
    s.transaction.use { _ =>
      for
        plan <- catalog(s).map(schema.migrationPlan)
        _ <- plan.traverse_(stmt => run(Sql.execute(stmt), s))
        problems <- verify(schema, s)
        _ <- if problems.isEmpty then MonadThrow[F].unit
        else MonadThrow[F].raiseError(new SchemaMismatchException(problems))
      yield plan
    }

extension [R](sql: Sql[R])
  /** Runs the statement on a skunk session. */
  def run[F[_]: MonadThrow](session: Session[F]): F[R] = PlscalaSkunk.run(sql, session)

extension [A](sql: Sql[List[A]])
  /** Streams the rows of a query. */
  def stream[F[_]: MonadThrow](session: Session[F], chunkSize: Int = 512): Stream[F, A] = sql match
    case m: Sql.Many[A @unchecked] => PlscalaSkunk.stream(m, session, chunkSize)
    case other => Stream.evals(PlscalaSkunk.run(other, session))

extension (schema: Schema)
  def verify[F[_]: MonadThrow](session: Session[F]): F[List[SchemaProblem]] = PlscalaSkunk.verify(schema, session)
  def migrate[F[_]: MonadCancelThrow](session: Session[F]): F[List[String]] = PlscalaSkunk.migrate(schema, session)
