package plscala.tests

import plscala.*
import plscala.tests.Ids.*

import java.sql.SQLException
import java.time.Instant

object Functions:
  val add = dbFunction { (a: Int, b: Int) => a + b }

  val accountCount = dbFunction { () => table[Account].size }

  val transfer = dbFunction { (from: Long, to: Long, amount: BigDecimal) =>
    require(amount > BigDecimal(0), "amount must be positive")
    val balance = table[Account].filter(_.id == from).map(_.balance).head
    if balance < amount then raise("insufficient funds")
    table[Account].filter(_.id == from).update(a => a.copy(balance = a.balance - amount))
    table[Account].filter(_.id == to).update(a => a.copy(balance = a.balance + amount))
    table[Transfer].insert(Transfer(0, from, to, amount, None)).returning(_.id)
  }

  val failWithState = dbFunction { (code: String) => raise("P0042", s"custom failure $code") }

  val sumTo = dbFunction { (n: Int) =>
    var i = 1
    var total = 0L
    while i <= n do
      total = total + i
      i = i + 1
    total
  }

  val sumRange = dbFunction { (n: Int) =>
    var total = 0
    for i <- 1 to n do total += i
    for i <- 0 until n by 2 do total += i
    total
  }

  val totalBalance = dbFunction { (owner: String) =>
    var sum = BigDecimal(0)
    for a <- table[Account] if a.owner == owner do sum = sum + a.balance
    sum
  }

  val classify = dbFunction { (n: Int) =>
    def big(x: Int) = x > 100
    n match
      case 0 => "zero"
      case 1 | 2 | 3 => "small"
      case x if big(x) => "big"
      case x if x < 0 => "negative"
      case _ => "medium"
  }

  val safeDivide = dbFunction { (a: Int, b: Int) =>
    var result = -1
    try result = a / b
    catch case e: Exception => notice(e.getMessage)
    result
  }

  val accountById = dbFunction { (id: Long) => table[Account].filter(_.id == id).head }

  val findAccount = dbFunction { (id: Long) => table[Account].filter(_.id == id).headOption }

  val accountsOf = dbFunction { (owner: String) => table[Account].filter(_.owner == owner).sortBy(_.id) }

  val ownerSummary = dbFunction { (id: Long) =>
    val a = table[Account].filter(_.id == id).head
    (a.owner, a.balance * 2, a.email.isDefined)
  }

  val doubleAdd = dbFunction { (a: Int) => add.call(a, a) + 1 }

  val emailDomain = dbFunction { (e: Option[String]) =>
    e match
      case Some(v) if v.contains("@") => Some(v.substring(v.indexOf("@") + 1))
      case _ => None
  }

  val userCreatedBefore = dbFunction { (id: UserId, t: Instant) =>
    table[User].filter(u => u.id == id && u.createdAt.isBefore(t)).nonEmpty
  }

  val upsertUser = dbFunction { (id: UserId, email: Email) =>
    val existing = table[User].filter(_.id == id).headOption
    existing match
      case Some(u) => table[User].filter(_.id == id).update(_.copy(email = email))
      case None => table[User].insert(User(id, email, Status.Active, Instant.now()))
    ()
  }

  val doubled = dbFunction { (n: Int) =>
    if n < 0 then throw new IllegalArgumentException(s"negative: $n")
    n * 2
  }

  inline def isRich(a: Account): Boolean = a.balance > BigDecimal(50)

  val richCount = dbFunction { () => table[Account].count(a => isRich(a)) }

  val schema: Schema = Schema(
    add,
    accountCount,
    transfer,
    failWithState,
    sumTo,
    sumRange,
    totalBalance,
    classify,
    safeDivide,
    accountById,
    findAccount,
    accountsOf,
    ownerSummary,
    doubleAdd,
    emailDomain,
    userCreatedBefore,
    upsertUser,
    richCount,
    doubled
  )

class FunctionSuite extends PgSuite:
  import Functions.*

  override def setup(c: java.sql.Connection): Unit =
    plscala.jdbc.Jdbc.migrate(Data.schema ++ Functions.schema, c)
    Data.accounts.foreach(a => run(db { table[Account].insert(a) }))

  test("pure functions become LANGUAGE sql IMMUTABLE functions") {
    assertEquals(add.info.language, "sql")
    assertEquals(add.info.volatility, "IMMUTABLE")
    assertEquals(run(add(2, 3)), 5)
  }

  test("read-only functions are STABLE, writing functions VOLATILE") {
    assertEquals(accountCount.info.volatility, "STABLE")
    assertEquals(transfer.info.volatility, "VOLATILE")
    assertEquals(run(accountCount()), Data.accounts.size)
  }

  test("transfer: statements, require, raise and returning") {
    rollback {
      val id = run(transfer(1, 2, BigDecimal(10)))
      assert(id > 0)
      assertEquals(run(db { table[Account].filter(_.id == 1L).map(_.balance).head }), BigDecimal("90.50"))
      assertEquals(run(db { table[Account].filter(_.id == 2L).map(_.balance).head }), BigDecimal("30.00"))
    }
    val insufficient = intercept[SQLException](rollback(run(transfer(3, 1, BigDecimal(1)))))
    assert(insufficient.getMessage.contains("insufficient funds"), insufficient.getMessage)
    assertEquals(insufficient.getSQLState, "P0001")
    val negative = intercept[SQLException](rollback(run(transfer(1, 2, BigDecimal(-1)))))
    assert(negative.getMessage.contains("requirement failed: amount must be positive"), negative.getMessage)
    val missing = intercept[SQLException](rollback(run(transfer(99, 2, BigDecimal(1)))))
    assertEquals(missing.getSQLState, "P0002") // no_data_found: head of an empty query
  }

  test("raise with a custom SQLSTATE") {
    val e = intercept[SQLException](run(failWithState("x")))
    assertEquals(e.getSQLState, "P0042")
    assert(e.getMessage.contains("custom failure x"))
  }

  test("while loops and vars") {
    assertEquals(run(sumTo(100)), 5050L)
    assertEquals(run(sumTo(0)), 0L)
  }

  test("for loops over ranges") {
    def scala(n: Int) =
      var total = 0
      for i <- 1 to n do total += i
      for i <- 0 until n by 2 do total += i
      total
    List(0, 1, 5, 10).foreach(n => assertEquals(run(sumRange(n)), scala(n)))
  }

  test("for loops over queries") {
    assertEquals(run(totalBalance("alice")), Data.accounts.filter(_.owner == "alice").map(_.balance).sum)
  }

  test("match with alternatives, guards and local defs") {
    def scala(n: Int) =
      def big(x: Int) = x > 100
      n match
        case 0 => "zero"
        case 1 | 2 | 3 => "small"
        case x if big(x) => "big"
        case x if x < 0 => "negative"
        case _ => "medium"
    List(0, 2, 50, 101, -5).foreach(n => assertEquals(run(classify(n)), scala(n)))
  }

  test("throw") {
    assertEquals(run(doubled(4)), 8)
    val e = intercept[SQLException](run(doubled(-1)))
    assert(e.getMessage.contains("negative: -1"), e.getMessage)
  }

  test("try/catch") {
    assertEquals(run(safeDivide(10, 2)), 5)
    assertEquals(run(safeDivide(10, 0)), -1)
  }

  test("functions returning rows, optional rows and queries") {
    assertEquals(run(accountById(2)), Data.accounts.find(_.id == 2).get)
    assertEquals(run(findAccount(3)), Data.accounts.find(_.id == 3))
    assertEquals(run(findAccount(42)), None)
    assertEquals(run(accountsOf("alice")), Data.accounts.filter(_.owner == "alice").sortBy(_.id))
    val a = Data.accounts.find(_.id == 1).get
    assertEquals(run(ownerSummary(1)), (a.owner, a.balance * 2, a.email.isDefined))
  }

  test("database functions call each other and are usable in db { ... }") {
    assertEquals(run(doubleAdd(4)), 9)
    assertEquals(run(db { table[Account].filter(_.id == 1L).map(a => add.call(a.id.toInt, 10)).head }), 11)
    val fromFunction = run(db { accountsOf.call("alice").map(_.id) })
    assertEquals(fromFunction.sorted, Data.accounts.filter(_.owner == "alice").map(_.id).sorted)
  }

  test("Option parameters and results") {
    assertEquals(run(emailDomain(Some("a@b.com"))), Some("b.com"))
    assertEquals(run(emailDomain(Some("nope"))), None)
    assertEquals(run(emailDomain(None)), None)
  }

  test("opaque types, Mapped types and Instant") {
    rollback {
      run(upsertUser(UserId(7), Email("x@y.z")))
      run(upsertUser(UserId(7), Email("new@y.z")))
      assertEquals(run(db { table[User].filter(_.id == UserId(7)).map(_.email).head }), Email("new@y.z"))
      assertEquals(run(userCreatedBefore(UserId(7), Instant.now().plusSeconds(60))), true)
      assertEquals(run(userCreatedBefore(UserId(8), Instant.now())), false)
    }
  }

  test("inline def helpers are expanded") {
    assertEquals(run(richCount()), Data.accounts.count(_.balance > BigDecimal(50)))
  }

  test("migration is idempotent") {
    assertEquals(plscala.jdbc.Jdbc.migrate(Data.schema ++ Functions.schema, connection), Nil)
  }
