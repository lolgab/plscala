package plscala.tests

import cats.effect.unsafe.implicits.global
import plscala.*
import plscala.jdbc.{Jdbc, SchemaSnapshotGenerator}
import plscala.tests.snapshot.PlscalaSchema.*
import plscala.tests.snapshot.PlscalaSchema.billing.invoices

import java.nio.file.Paths
import java.time.LocalDate
import java.util.UUID
import scala.io.Source

object SnapshotFunctions:
  val totalStock = dbFunction { () => table[products].map(_.stock).sum }

  val restock = dbFunction { (productId: Long, amount: Int) =>
    val current = table[products].filter(_.id == productId).map(_.stock).head
    table[products].filter(_.id == productId).set(p => (stock = current + amount))
    current + amount
  }

  val invoiceTotal = dbFunction { (orderId: UUID) =>
    table[invoices].filter(_.order_id == orderId).map(_.total).sum
  }

/** Tables typed from a generated schema snapshot: rows are named tuples. */
class SnapshotSuite extends PgSuite:
  import SnapshotFunctions.*

  inline def cheap = table[products].filter(_.price < BigDecimal(2))

  override def setup(c: java.sql.Connection): Unit =
    val ddl = Source.fromResource("snapshot-schema.sql").mkString
    ddl.split(";").map(_.trim).filter(_.nonEmpty).foreach(s => Jdbc.run(Sql.execute(s), c))
    Jdbc.migrate(Schema(totalStock, restock, invoiceTotal), c)

  test("the committed snapshot matches the database") {
    val file = Paths.get(sys.props("plscala.tests.base"), "src/test/scala/plscala/tests/snapshot/PlscalaSchema.scala")
    assert(
      SchemaSnapshotGenerator.isUpToDate(connection, file, "plscala.tests.snapshot"),
      SchemaSnapshotGenerator.generate(connection, "plscala.tests.snapshot")
    )
    assertEquals(SchemaSnapshotGenerator.unsupportedColumns(connection), List("public.products.metadata (jsonb)"))
  }

  test("verify accepts snapshot tables (varchar, numeric(10, 2), unmapped jsonb)") {
    assertEquals(
      Jdbc.verify(Schema(tableDef[products], tableDef[customers], tableDef[orders], tableDef[invoices]), connection),
      Nil
    )
  }

  test("insertPartial, generated columns, defaults and returning") {
    rollback {
      val pen = run(db {
        table[products].insertPartial((name = "pen", price = BigDecimal("1.50"))).returning(p => (p.id, p.stock))
      })
      assertEquals(pen._2, 0)
      val book = run(db {
        table[products].insertPartial((name = "book", price = BigDecimal(12), tags = Some("paper"))).returning(_.id)
      })
      assert(book > pen._1)
      val names = run(db { table[products].sortBy(_.id).map(p => (p.name, p.price, p.tags)) })
      assertEquals(names, List(("pen", BigDecimal("1.50"), None), ("book", BigDecimal("12.00"), Some("paper"))))
    }
  }

  test("named tuple rows: filter, map, set, keyword and quoted column names") {
    rollback {
      val c = run(db { table[customers].insertPartial((email = "ann@example.com", `type` = "vip")).returning(_.id) })
      run(db { table[customers].insertPartial((email = "bob@example.com", `Display Name` = Some("Bob"))) })
      val rows = run(db { table[customers].sortBy(_.id).map(c => (c.email, c.`type`, c.`Display Name`)) })
      assertEquals(rows, List(("ann@example.com", "vip", None), ("bob@example.com", "regular", Some("Bob"))))
      assertEquals(
        run(db {
          table[customers].filter(_.id == c).set(c => (`type` = c.`type` + "!", `Display Name` = Some("Ann")))
        }),
        1
      )
      assertEquals(
        run(db { table[customers].filter(_.id == c).head }),
        (id = c, email = "ann@example.com", `type` = "vip!", `Display Name` = Some("Ann"))
      )
    }
  }

  test("joins across snapshot tables, other schemas, full inserts and pattern matching") {
    rollback {
      val customer = run(db { table[customers].insertPartial((email = "c@example.com")).returning(_.id) })
      val product = run(db { table[products].insertPartial((name = "mug", price = BigDecimal(8))).returning(_.id) })
      val orderId = UUID.randomUUID()
      val order = (
        id = orderId,
        customer_id = customer,
        product_id = product,
        quantity = 3.toShort,
        ordered_on = LocalDate.of(2026, 1, 2)
      )
      assertEquals(run(db { table[orders].insert(order) }), 1)
      run(db { table[invoices].insertPartial((order_id = orderId, total = BigDecimal(24))) })

      val report = run(db {
        for
          o <- table[orders]
          p <- table[products] if p.id == o.product_id
          c <- table[customers] if c.id == o.customer_id
        yield (c.email, p.name, p.price * BigDecimal(o.quantity.toInt))
      })
      assertEquals(report, List(("c@example.com", "mug", BigDecimal("24.00"))))

      val unpaid = run(db {
        table[orders].leftJoin(table[invoices])((o, i) => o.id == i.order_id).map { case (o, i) =>
          o match
            case (quantity = q, ordered_on = d) => (q, d, i.map(_.paid))
        }
      })
      assertEquals(unpaid, List((3.toShort, LocalDate.of(2026, 1, 2), Some(false))))
      assertEquals(run(invoiceTotal(orderId)), BigDecimal(24))
      assertEquals(
        run(db { table[orders].groupBy(_.customer_id).map((c, os) => (c, os.map(_.quantity.toInt).sum)) }),
        List((customer, 3))
      )
    }
  }

  test("database functions and inline helpers use snapshot tables") {
    rollback {
      val id =
        run(db { table[products].insertPartial((name = "pen", price = BigDecimal(1), stock = 2)).returning(_.id) })
      assertEquals(run(restock(id, 5)), 7)
      assertEquals(run(totalStock()), 7)
      assertEquals(run(db { cheap.map(_.name) }), List("pen"))
      assert(invoiceTotal.createDdl.contains("\"billing\".\"invoices\""), invoiceTotal.createDdl)
    }
  }

  test("skunk decodes varchar and numeric(10, 2) columns") {
    import _root_.skunk.Session
    import cats.effect.IO
    import org.typelevel.otel4s.metrics.Meter.Implicits.noop
    import org.typelevel.otel4s.trace.Tracer.Implicits.noop
    import plscala.skunk.*
    val (host, port, database) = Pg.hostPortDb
    val session = Session.Builder[IO]
      .withHost(host)
      .withPort(port)
      .withUserAndPassword(Pg.conn.user, Pg.conn.password)
      .withDatabase(database)
      .single
    val result = session.use { s =>
      for
        _ <- db { table[products].insertPartial((name = "lamp", price = BigDecimal(30))) }.run(s)
        rows <- db { table[products].map(p => (p.name, p.price, p.created_at)) }.run(s)
        _ <- db { table[products].delete }.run(s)
      yield rows
    }.unsafeRunSync()
    assertEquals(result.map(r => (r._1, r._2)), List(("lamp", BigDecimal("30.00"))))
  }
