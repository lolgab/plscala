package plscala

import scala.compiletime.testing

final case class Item(@primaryKey id: Long, name: String, price: BigDecimal, tag: Option[String])

object ItemFunctions:
  val priceOf = dbFunction { (id: Long) => table[Item].filter(_.id == id).map(_.price).head }
  val discount = dbFunction { (p: BigDecimal) => p * BigDecimal("0.9") }
  final val Threshold = 100
  val expensive = dbFunction { (p: BigDecimal) => p > BigDecimal(Threshold) }

/** The generated SQL, checked without a database. */
class SqlSuite extends munit.FunSuite:

  test("queries render to parameterized SQL") {
    val min = BigDecimal(10)
    val q = db { table[Item].filter(i => i.price > min && i.tag.isDefined).sortBy(_.name).map(i => (i.id, i.name)) }
    assertEquals(
      q.sql,
      """SELECT (t1."id")::int8 AS c1, (t1."name")::text AS c2 FROM "item" AS t1 WHERE ((t1."price" > ($1::numeric)) AND (t1."tag" IS NOT NULL)) ORDER BY t1."name" ASC"""
    )
    assertEquals(q.fragment.params.toList, List(Param(min, ScalarKind.Numeric)))
  }

  test("statements") {
    val item = Item(1, "a", BigDecimal(2), None)
    assertEquals(
      db { table[Item].insert(item) }.sql,
      """INSERT INTO "item" AS t2 ("id", "name", "price", "tag") VALUES (($1::int8), ($2::text), ($3::numeric), ($4::text))"""
    )
    assertEquals(
      db { table[Item].filter(_.id == 1L).update(i => i.copy(price = i.price * 2)) }.sql,
      """UPDATE "item" AS t1 SET "price" = (t1."price" * (2)::numeric) WHERE (t1."id" = (1::int8))"""
    )
    assertEquals(
      db { table[Item].filter(_.tag.isEmpty).delete }.sql,
      """DELETE FROM "item" AS t1 WHERE (t1."tag" IS NULL)"""
    )
  }

  test("functions") {
    assertEquals(ItemFunctions.discount.info.language, "sql")
    assertEquals(ItemFunctions.discount.info.volatility, "IMMUTABLE")
    assertEquals(ItemFunctions.priceOf.info.volatility, "STABLE")
    assertEquals(ItemFunctions.priceOf.name, "price_of")
    assert(ItemFunctions.expensive.info.body.contains("100"), ItemFunctions.expensive.info.body)
    assertEquals(ItemFunctions.discount(BigDecimal(5)).sql, "SELECT \"discount\"($1::numeric)")
  }

  test("tables") {
    assertEquals(tableDef[Item].columns.map(_.name), List("id", "name", "price", "tag"))
    assertEquals(tableDef[Item].columns.map(_.nullable), List(false, false, false, true))
  }

  test("unsupported code is a compile error with a clear message") {
    val errors = testing.typeCheckErrors("db { table[Item].map(i => i.name.split(\",\")) }")
    assert(errors.exists(_.message.contains("split")), errors.map(_.message).mkString("\n"))

    val capture = testing.typeCheckErrors("""
      def f(limit: Int) = dbFunction { (p: BigDecimal) => p > BigDecimal(limit) }
    """)
    assert(
      capture.exists(_.message.contains("defined outside the database function")),
      capture.map(_.message).mkString("\n")
    )

    val clientCall = testing.typeCheckErrors("db { table[Item].map(i => ItemFunctions.discount(i.price)) }")
    assert(clientCall.exists(_.message.contains(".call(")), clientCall.map(_.message).mkString("\n"))

    val group = testing.typeCheckErrors("db { table[Item].groupBy(_.name) }")
    assert(group.exists(_.message.contains("groupBy must be followed by map")), group.map(_.message).mkString("\n"))
  }
