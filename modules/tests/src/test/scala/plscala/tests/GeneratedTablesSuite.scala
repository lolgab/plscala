package plscala.tests

import cats.effect.unsafe.implicits.global
import plscala.*
import plscala.jdbc.{Jdbc, TableGenerator}
import plscala.tests.generated.*
import plscala.tests.generated.billing.Invoices

import java.nio.file.Paths
import java.time.LocalDate
import java.util.UUID
import scala.io.Source

object GeneratedFunctions:
  val totalStock = dbFunction { () => table[Product].map(_.stock).sum }

  val restock = dbFunction { (id: ProductId, amount: Int) =>
    val current = table[Product].filter(_.id == id).map(_.stock).head
    table[Product].filter(_.id == id).set(p => (stock = current + amount))
    current + amount
  }

  val invoiceTotal = dbFunction { (orderId: UUID) =>
    table[Invoices].filter(_.orderId == orderId).map(_.total).sum
  }

/** Case classes generated from the database by TableGenerator (see generated/Tables.scala). */
class GeneratedTablesSuite extends PgSuite:
  import GeneratedFunctions.*

  val config = TableGenerator.Config(
    packageName = "plscala.tests.generated",
    classNames = Map("products" -> "Product"),
    columnTypes = Map("products.id" -> "ProductId", "orders.product_id" -> "ProductId")
  )

  inline def cheap = table[Product].filter(_.price < BigDecimal(2))

  override def setup(c: java.sql.Connection): Unit =
    val ddl = Source.fromResource("generated-schema.sql").mkString
    ddl.split(";").map(_.trim).filter(_.nonEmpty).foreach(s => Jdbc.run(Sql.execute(s), c))
    Jdbc.migrate(Schema(totalStock, restock, invoiceTotal), c)

  test("the committed classes match the database") {
    val file = Paths.get(sys.props("plscala.tests.base"), "src/test/scala/plscala/tests/generated/Tables.scala")
    assert(TableGenerator.isUpToDate(connection, file, config), TableGenerator.generate(connection, config))
    assertEquals(TableGenerator.unsupportedColumns(connection), List("public.products.metadata (jsonb)"))
  }

  test("verify accepts the generated classes (varchar, numeric(10, 2), unmapped jsonb)") {
    assertEquals(
      Jdbc.verify(Schema(tableDef[Product], tableDef[Customers], tableDef[Orders], tableDef[Invoices]), connection),
      Nil
    )
  }

  test("insert full rows, insertPartial, generated columns, defaults and returning") {
    rollback {
      val pen = run(db {
        table[Product].insertPartial((name = "pen", price = BigDecimal("1.50"))).returning(p => (p.id, p.stock))
      })
      assertEquals(pen._2, 0)
      val now = java.time.OffsetDateTime.now()
      val book = run(db {
        table[Product].insert(Product(ProductId(0), "book", BigDecimal(12), Some("paper"), 3, now)).returning(_.id)
      })
      assert(book.value > pen._1.value)
      val rows = run(db { table[Product].sortBy(_.id).map(p => (p.name, p.price, p.tags, p.stock)) })
      assertEquals(rows, List(("pen", BigDecimal("1.50"), None, 0), ("book", BigDecimal("12.00"), Some("paper"), 3)))
    }
  }

  test("keyword and quoted column names, update with copy and set") {
    rollback {
      val c = run(db { table[Customers].insertPartial((email = "ann@example.com", `type` = "vip")).returning(_.id) })
      run(db { table[Customers].insertPartial((email = "bob@example.com", displayName = Some("Bob"))) })
      val rows = run(db { table[Customers].sortBy(_.id).map(c => (c.email, c.`type`, c.displayName)) })
      assertEquals(rows, List(("ann@example.com", "vip", None), ("bob@example.com", "regular", Some("Bob"))))
      assertEquals(run(db { table[Customers].filter(_.id == c).set(c => (`type` = c.`type` + "!")) }), 1)
      assertEquals(run(db { table[Customers].filter(_.id == c).update(_.copy(displayName = Some("Ann"))) }), 1)
      assertEquals(
        run(db { table[Customers].filter(_.id == c).head }),
        Customers(c, "ann@example.com", "vip!", Some("Ann"))
      )
    }
  }

  test("joins across tables and schemas, domain types and pattern matching") {
    rollback {
      val customer = run(db { table[Customers].insertPartial((email = "c@example.com")).returning(_.id) })
      val product = run(db { table[Product].insertPartial((name = "mug", price = BigDecimal(8))).returning(_.id) })
      val orderId = UUID.randomUUID()
      assertEquals(
        run(db { table[Orders].insert(Orders(orderId, customer, product, 3.toShort, LocalDate.of(2026, 1, 2))) }),
        1
      )
      run(db { table[Invoices].insertPartial((orderId = orderId, total = BigDecimal(24))) })

      val report = run(db {
        for
          o <- table[Orders]
          p <- table[Product] if p.id == o.productId
          c <- table[Customers] if c.id == o.customerId
        yield (c.email, p.name, p.price * BigDecimal(o.quantity.toInt))
      })
      assertEquals(report, List(("c@example.com", "mug", BigDecimal("24.00"))))

      val invoiced = run(db {
        table[Orders].leftJoin(table[Invoices])((o, i) => o.id == i.orderId).map { case (Orders(_, _, _, q, d), i) =>
          (q, d, i.map(_.paid))
        }
      })
      assertEquals(invoiced, List((3.toShort, LocalDate.of(2026, 1, 2), Some(false))))
      assertEquals(run(invoiceTotal(orderId)), BigDecimal(24))
      assertEquals(
        run(db { table[Orders].groupBy(_.customerId).map((c, os) => (c, os.map(_.quantity.toInt).sum)) }),
        List((customer, 3))
      )
    }
  }

  test("database functions and inline helpers use generated classes") {
    rollback {
      val id =
        run(db { table[Product].insertPartial((name = "pen", price = BigDecimal(1), stock = 2)).returning(_.id) })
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
        _ <- db { table[Product].insertPartial((name = "lamp", price = BigDecimal(30))) }.run(s)
        rows <- db { table[Product] }.run(s)
        _ <- db { table[Product].delete }.run(s)
      yield rows
    }.unsafeRunSync()
    assertEquals(result.map(r => (r.name, r.price)), List(("lamp", BigDecimal("30.00"))))
  }

  test("generator options and naming") {
    val tables = List(
      TableGenerator.Table(
        "public",
        "order_items",
        List(
          TableGenerator.Column("item_id", "int8", nullable = false, generated = true, primaryKey = true),
          TableGenerator.Column("Unit Price", "numeric", nullable = true, generated = false, primaryKey = false),
          TableGenerator.Column("class", "text", nullable = false, generated = false, primaryKey = false),
          TableGenerator.Column("tags", "_text", nullable = true, generated = false, primaryKey = false)
        )
      )
    )
    val source =
      TableGenerator.render(tables, TableGenerator.Config("app", columnTypes = Map("order_items.item_id" -> "ItemId")))
    assert(source.contains("final case class OrderItems("), source)
    assert(source.contains("@primaryKey @generated itemId: ItemId"), source)
    assert(source.contains("@columnName(\"Unit Price\") unitPrice: Option[BigDecimal]"), source)
    assert(source.contains("`class`: String"), source)
    assert(source.contains("Not mapped: tags (_text)."), source)
    assert(!source.contains("@tableName"), source)
  }
