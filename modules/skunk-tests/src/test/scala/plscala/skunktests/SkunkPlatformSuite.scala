package plscala.skunktests

import _root_.skunk.Session
import cats.effect.{IO, Resource}
import cats.syntax.all.*
import org.typelevel.otel4s.metrics.Meter.Implicits.noop
import org.typelevel.otel4s.trace.Tracer.Implicits.noop
import plscala.*
import plscala.skunk.*

import java.time.*
import java.util.UUID

object Ids:
  opaque type ItemId = Long
  object ItemId:
    def apply(l: Long): ItemId = l
    given Ordering[ItemId] = Ordering.Long

import Ids.ItemId

object Model:
  enum Color:
    case Red, Green

  object Color:
    given Mapped[Color, String] = Mapped.enumByName[Color]

  final case class Item(
      @primaryKey id: ItemId,
      name: String,
      price: BigDecimal,
      quantity: Int,
      small: Short,
      big: Long,
      ratio: Double,
      factor: Float,
      active: Boolean,
      code: UUID,
      day: LocalDate,
      time: LocalTime,
      at: LocalDateTime,
      atZone: OffsetDateTime,
      instant: Instant,
      bytes: Array[Byte],
      note: Option[String],
      color: Color
  )

  @tableName("movements")
  final case class Movement(@primaryKey @generated id: Long, itemId: ItemId, delta: Int)

  val restock = dbFunction { (id: ItemId, amount: Int) =>
    require(amount > 0, "amount must be positive")
    table[Movement].insert(Movement(0, id, amount))
    table[Item].filter(_.id == id).set(i => (quantity = i.quantity + amount))
    table[Item].filter(_.id == id).map(_.quantity).head
  }

  val itemsOf = dbFunction { (color: Color) => table[Item].filter(_.color == color).sortBy(_.id) }

  val schema: Schema = Schema(tableDef[Item], tableDef[Movement], restock, itemsOf)

  def item(i: Int): Item = Item(
    id = ItemId(i.toLong),
    name = s"item 'ünï' $i",
    price = BigDecimal("1234567890.12") * i,
    quantity = i,
    small = (i * 2).toShort,
    big = 10000000000L * i,
    ratio = 0.25 * i,
    factor = 1.5f * i,
    active = i % 2 == 0,
    code = new UUID(i.toLong, 42L),
    day = LocalDate.of(2024, 2, 28).plusDays(i.toLong),
    time = LocalTime.of(12, 30, 15, 123456000),
    at = LocalDateTime.of(2025, 1, 2, 3, 4, 5, 678901000),
    atZone = OffsetDateTime.of(2025, 1, 2, 3, 4, 5, 0, ZoneOffset.UTC),
    instant = Instant.ofEpochSecond(1700000000L + i, 123456000L),
    bytes = Array[Byte](0, -1, i.toByte),
    note = if i % 2 == 0 then None else Some(s"note $i"),
    color = if i % 2 == 0 then Color.Red else Color.Green
  )

/** skunk on Scala.js (Node.js) and Scala Native: the same plscala code, compiled for each platform. */
class SkunkPlatformSuite extends munit.CatsEffectSuite:
  import Model.*

  private val host = Env.get("PLSCALA_PG_HOST")

  private def session: Resource[IO, Session[IO]] =
    Session.Builder[IO]
      .withHost(host.getOrElse("localhost"))
      .withPort(Env.get("PLSCALA_PG_PORT").fold(5432)(_.toInt))
      .withUserAndPassword(
        Env.get("PLSCALA_PG_USER").getOrElse("postgres"),
        Env.get("PLSCALA_PG_PASSWORD").getOrElse("postgres")
      )
      .withDatabase(Env.get("PLSCALA_PG_DATABASE").getOrElse("postgres"))
      .single

  private def comparable(i: Item) = (i.copy(bytes = Array.emptyByteArray), i.bytes.toSeq)

  private val items = (1 to 4).map(item).toList

  test("queries, statements, functions and every type round-trip through skunk") {
    assume(host.isDefined, "set PLSCALA_PG_HOST to run the skunk platform tests")
    session.use { s =>
      for
        _ <- Sql.execute("DROP SCHEMA IF EXISTS public CASCADE").run(s)
        _ <- Sql.execute("CREATE SCHEMA public").run(s)
        plan <- schema.migrate(s)
        inserted <- items.traverse(i => db { table[Item].insert(i) }.run(s))
        all <- db { table[Item].sortBy(_.id) }.run(s)
        streamed <- db { table[Item].sortBy(_.id) }.stream(s).compile.toList
        reds <- db {
          table[Item].filter(i => i.color == Color.Red && i.note.isEmpty).map(i => (i.id, i.name.toUpperCase))
        }.run(s)
        totals <- db { table[Item].groupBy(_.active).map((a, g) => (a, g.size, g.map(_.price).sum)) }.run(s)
        newQuantity <- restock(ItemId(1), 5).run(s)
        movements <- db { table[Movement].map(m => (m.itemId, m.delta)) }.run(s)
        green <- itemsOf(Color.Green).run(s)
        missing <- db { table[Item].filter(_.id == ItemId(99)).headOption }.run(s)
        error <- restock(ItemId(1), -1).run(s).attempt
        problems <- schema.verify(s)
      yield
        assertEquals(plan.size, 4)
        assertEquals(inserted, List(1, 1, 1, 1))
        assertEquals(all.map(comparable), items.map(comparable))
        assertEquals(streamed.map(comparable), items.map(comparable))
        assertEquals(
          reds.sortBy(_._1.toString),
          items.filter(i => i.color == Color.Red && i.note.isEmpty).map(i => (i.id, i.name.toUpperCase))
        )
        assertEquals(
          totals.sortBy(_._1),
          items.groupBy(_.active).map((a, g) => (a, g.size, g.map(_.price).sum)).toList.sortBy(_._1)
        )
        assertEquals(newQuantity, 6)
        assertEquals(movements, List((ItemId(1), 5)))
        assertEquals(green.map(_.id), items.filter(_.color == Color.Green).map(_.id))
        assertEquals(missing, None)
        assert(error.left.exists(_.getMessage.contains("amount must be positive")), error.toString)
        assertEquals(problems, Nil)
    }
  }
