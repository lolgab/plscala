package plscala.tests

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import plscala.*
import plscala.tests.Ids.*

import java.time.*
import java.util.UUID
import scala.concurrent.Await
import scala.concurrent.duration.*

/** Values of every supported type, written and read through each library. */
object Rows:
  def row(i: Int): AllTypes = AllTypes(
    id = i,
    s = (i * 3).toShort,
    l = 10000000000L * i,
    f = 1.5f * i,
    d = 0.1 * i,
    n = BigDecimal("12345678901234567890.123456789") * i,
    b = i % 2 == 0,
    t = s"text 'quoted' ünï $i",
    u = UUID.nameUUIDFromBytes(Array(i.toByte)),
    date = LocalDate.of(2020, 2, 29).plusDays(i),
    time = LocalTime.of(13, 14, 15, 123456000),
    ts = LocalDateTime.of(2021, 3, 4, 5, 6, 7, 891011000).plusHours(i),
    tstz = OffsetDateTime.of(2022, 1, 2, 3, 4, 5, 678901000, ZoneOffset.ofHours(2)),
    bytes = Array[Byte](0, 1, -1, i.toByte),
    instant = Instant.parse("2023-05-06T07:08:09.123456Z").plusSeconds(i),
    optInt = if i % 2 == 0 then Some(i) else None,
    optText = if i % 2 == 0 then None else Some(s"opt $i"),
    user = UserId(i.toLong),
    email = Email(s"u$i@example.com"),
    optEmail = if i == 1 then Some(Email("x@y")) else None,
    status = if i % 2 == 0 then Status.Active else Status.Suspended
  )

  val rows: List[AllTypes] = (1 to 4).map(row).toList

  /** Arrays and offsets need custom comparison. */
  def normalized(r: AllTypes): Product =
    r.copy(bytes = Array.emptyByteArray, tstz = r.tstz.withOffsetSameInstant(ZoneOffset.UTC)) -> r.bytes.toSeq

  val schema: Schema = Schema(tableDef[AllTypes]) ++ Schema(Functions.add, Functions.accountsOf) ++
    Schema(tableDef[Account])

  val byParity = dbFunction { (even: Boolean) => table[AllTypes].filter(_.b == even).sortBy(_.id) }

  def insertRow(r: AllTypes) = db { table[AllTypes].insert(r) }
  def all = db { table[AllTypes].sortBy(_.id) }
  def evenIds = db { table[AllTypes].filter(r => r.optInt.isDefined && r.status == Status.Active).map(_.id) }
  def optional(id: Int) = db { table[AllTypes].filter(_.id == id).headOption }
  def countAll = db { table[AllTypes].size }

class JdbcLibrarySuite extends PgSuite:
  import Rows.*

  test("JDBC round-trips every type") {
    plscala.jdbc.Jdbc.migrate(schema ++ Schema(byParity), connection)
    rows.foreach(r => assertEquals(run(insertRow(r)), 1))
    assertEquals(run(all).map(normalized), rows.map(normalized))
    assertEquals(run(evenIds), List(2, 4))
    assertEquals(run(optional(3)).map(normalized), Some(normalized(rows(2))))
    assertEquals(run(optional(30)), None)
    assertEquals(run(byParity(true)).map(_.id), List(2, 4))
  }

class DoobieSuite extends munit.CatsEffectSuite:
  import Rows.*
  import _root_.doobie.*
  import _root_.doobie.implicits.*
  import plscala.doobie.*

  val xa: Transactor[IO] = Transactor.fromDriverManager[IO](
    driver = "org.postgresql.Driver",
    url = Pg.conn.url,
    user = Pg.conn.user,
    password = Pg.conn.password,
    logHandler = None
  )

  override def beforeAll(): Unit = Pg.resetSchema()

  test("doobie round-trips every type, streams and calls functions") {
    val program =
      for
        _ <- (schema ++ Schema(byParity)).migrateCio
        counts <- rows.traverse(r => insertRow(r).cio)
        read <- all.cio
        streamed <- all.stream.compile.toList
        even <- evenIds.cio
        one <- optional(3).cio
        none <- optional(30).cio
        size <- countAll.cio
        fromFunction <- byParity(false).cio
        problems <- (schema ++ Schema(byParity)).verifyCio
      yield
        assertEquals(counts, List(1, 1, 1, 1))
        assertEquals(read.map(normalized), rows.map(normalized))
        assertEquals(streamed.map(normalized), rows.map(normalized))
        assertEquals(even, List(2, 4))
        assertEquals(one.map(normalized), Some(normalized(rows(2))))
        assertEquals(none, None)
        assertEquals(size, 4)
        assertEquals(fromFunction.map(_.id), List(1, 3))
        assertEquals(problems, Nil)
    program.transact(xa)
  }

  test("doobie fragments compose with doobie code") {
    val fr = optional(1).toFragment
    assert(fr.internals.sql.startsWith("SELECT"), fr.internals.sql)
  }

class SlickSuite extends munit.FunSuite:
  import Rows.*
  import _root_.slick.jdbc.JdbcBackend.Database
  import _root_.slick.dbio.DBIO
  import plscala.slick.*

  given scala.concurrent.ExecutionContext = scala.concurrent.ExecutionContext.global

  lazy val database = Database.forURL(Pg.conn.url, Pg.conn.user, Pg.conn.password, driver = "org.postgresql.Driver")

  override def beforeAll(): Unit = Pg.resetSchema()
  override def afterAll(): Unit = database.close()

  test("Slick round-trips every type and calls functions") {
    val action =
      for
        _ <- (schema ++ Schema(byParity)).migrateDbio
        counts <- DBIO.sequence(rows.map(r => insertRow(r).dbio))
        read <- all.dbio
        even <- evenIds.dbio
        one <- optional(3).dbio
        none <- optional(30).dbio
        fromFunction <- byParity(true).dbio
      yield (counts, read, even, one, none, fromFunction)
    import _root_.slick.jdbc.PostgresProfile.api.*
    val (counts, read, even, one, none, fromFunction) = Await.result(database.run(action.transactionally), 60.seconds)
    assertEquals(counts, List(1, 1, 1, 1))
    assertEquals(read.map(normalized), rows.map(normalized))
    assertEquals(even, List(2, 4))
    assertEquals(one.map(normalized), Some(normalized(rows(2))))
    assertEquals(none, None)
    assertEquals(fromFunction.map(_.id), List(2, 4))
  }

class SkunkSuite extends munit.CatsEffectSuite:
  import Rows.*
  import _root_.skunk.Session
  import org.typelevel.otel4s.metrics.Meter.Implicits.noop
  import org.typelevel.otel4s.trace.Tracer.Implicits.noop
  import plscala.skunk.*

  val session: Resource[IO, Session[IO]] =
    val (host, port, database) = Pg.hostPortDb
    Session.Builder[IO]
      .withHost(host)
      .withPort(port)
      .withUserAndPassword(Pg.conn.user, Pg.conn.password)
      .withDatabase(database)
      .single

  override def beforeAll(): Unit = Pg.resetSchema()

  test("skunk round-trips every type, streams and calls functions") {
    session.use { s =>
      for
        _ <- (schema ++ Schema(byParity)).migrate(s)
        counts <- rows.traverse(r => insertRow(r).run(s))
        read <- all.run(s)
        streamed <- all.stream(s).compile.toList
        even <- evenIds.run(s)
        one <- optional(3).run(s)
        none <- optional(30).run(s)
        size <- countAll.run(s)
        fromFunction <- byParity(false).run(s)
        added <- Functions.add(2, 2).run(s)
        problems <- (schema ++ Schema(byParity)).verify(s)
      yield
        assertEquals(counts, List(1, 1, 1, 1))
        assertEquals(read.map(normalized), rows.map(normalized))
        assertEquals(streamed.map(normalized), rows.map(normalized))
        assertEquals(even, List(2, 4))
        assertEquals(one.map(normalized), Some(normalized(rows(2))))
        assertEquals(none, None)
        assertEquals(size, 4)
        assertEquals(fromFunction.map(_.id), List(1, 3))
        assertEquals(added, 4)
        assertEquals(problems, Nil)
    }
  }
