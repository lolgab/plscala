package plscala.tests

import org.testcontainers.postgresql.PostgreSQLContainer
import plscala.*
import plscala.jdbc.Jdbc

import java.sql.{Connection, DriverManager}

/** One PostgreSQL for the whole test run.
  *
  * Set `PLSCALA_PG_URL` (with `PLSCALA_PG_USER` and `PLSCALA_PG_PASSWORD`) to use an existing server, otherwise a
  * container is started with the image `PLSCALA_PG_IMAGE` (default `postgres:17`).
  */
object Pg:
  final case class Conn(url: String, user: String, password: String)

  lazy val conn: Conn = sys.env.get("PLSCALA_PG_URL") match
    case Some(url) =>
      Conn(url, sys.env.getOrElse("PLSCALA_PG_USER", "postgres"), sys.env.getOrElse("PLSCALA_PG_PASSWORD", "postgres"))
    case None =>
      val image = sys.env.getOrElse("PLSCALA_PG_IMAGE", "postgres:17")
      val c = new PostgreSQLContainer(image)
      c.start()
      sys.addShutdownHook(c.stop())
      Conn(c.getJdbcUrl, c.getUsername, c.getPassword)

  /** `host:port/database` for skunk. */
  lazy val hostPortDb: (String, Int, String) =
    val rest = conn.url.stripPrefix("jdbc:postgresql://")
    val (hostPort, db) = rest.span(_ != '/')
    val (host, port) = hostPort.span(_ != ':')
    (host, port.drop(1).toInt, db.drop(1).takeWhile(_ != '?'))

  def connect(): Connection = DriverManager.getConnection(conn.url, conn.user, conn.password)

  def withConnection[A](f: Connection => A): A =
    val c = connect()
    try f(c)
    finally c.close()

  /** Drops everything created by previous suites. */
  def resetSchema(): Unit = withConnection { c =>
    Jdbc.run(Sql.execute("DROP SCHEMA IF EXISTS public CASCADE"), c)
    Jdbc.run(Sql.execute("DROP SCHEMA IF EXISTS billing CASCADE"), c)
    Jdbc.run(Sql.execute("CREATE SCHEMA public"), c)
  }

  lazy val serverVersion: Int = withConnection { c =>
    Jdbc.run(
      Sql.Unique(Fragment("SELECT current_setting('server_version_num')::int4"), RowCodec.single[Int](ScalarKind.Int4)),
      c
    )
  }

/** A test suite with a JDBC connection to a clean database. */
abstract class PgSuite extends munit.FunSuite:
  private var current: Connection | Null = null

  def connection: Connection = current.nn

  def setup(c: Connection): Unit = ()

  override def beforeAll(): Unit =
    Pg.resetSchema()
    current = Pg.connect()
    setup(connection)

  override def afterAll(): Unit = if current != null then current.nn.close()

  def run[R](sql: Sql[R]): R = Jdbc.run(sql, connection)

  def exec(sql: String): Unit = Jdbc.run(Sql.execute(sql), connection)

  /** Runs `body` in a transaction that is rolled back, so tests do not see each other's writes. */
  def rollback[A](body: => A): A =
    connection.setAutoCommit(false)
    try body
    finally
      connection.rollback()
      connection.setAutoCommit(true)
