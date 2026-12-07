package plscala.tests

import plscala.*

/** `db { ... }` queries: each result is compared with the same operation on Scala collections. */
class QuerySuite extends PgSuite:
  import Data.*

  override def setup(c: java.sql.Connection): Unit =
    plscala.jdbc.Jdbc.migrate(schema, c)
    accounts.foreach(a => run(db { table[Account].insert(a) }))
    transfers.foreach(t => run(db { table[Transfer].insert(t) }))

  lazy val storedTransfers: List[Transfer] = run(db { table[Transfer].sortBy(_.id) })

  test("select all rows") {
    assertEquals(run(db { table[Account] }).sortBy(_.id), accounts)
  }

  test("filter with lifted values and string functions") {
    val min = BigDecimal(10)
    val prefix = "a"
    val result = run(db { table[Account].filter(a => a.balance > min && a.owner.startsWith(prefix)) })
    assertEquals(result.sortBy(_.id), accounts.filter(a => a.balance > min && a.owner.startsWith(prefix)))
  }

  test("filterNot, map to tuples and case classes") {
    val r = run(db { table[Account].filterNot(_.owner == "alice").map(a => (a.id, a.owner.toUpperCase)) })
    assertEquals(r.sortBy(_._1), accounts.filterNot(_.owner == "alice").map(a => (a.id, a.owner.toUpperCase)))
  }

  test("sortBy, reverse ordering, take and drop") {
    val r = run(db {
      table[Account].sortBy(a => (a.owner, a.id))(using Ordering[(String, Long)].reverse).drop(1).take(3).map(_.id)
    })
    val expected =
      accounts.sortBy(a => (a.owner, a.id))(using Ordering[(String, Long)].reverse).drop(1).take(3).map(_.id)
    assertEquals(r, expected)
  }

  test("sortBy with per-key directions and Option keys (None first)") {
    val r = run(db {
      table[Account].sortBy(a => (a.email, a.id))(using
        Ordering.Tuple2(using Ordering[Option[String]], Ordering[Long].reverse)
      ).map(_.id)
    })
    val expected = accounts.sortBy(a => (a.email, a.id))(using
      Ordering.Tuple2(using Ordering[Option[String]], Ordering[Long].reverse)
    ).map(_.id)
    assertEquals(r, expected)
  }

  test("successive sortBy calls are stable like Scala") {
    val r = run(db { table[Account].sortBy(_.id).sortBy(_.owner).map(_.id) })
    assertEquals(r, accounts.sortBy(_.id).sortBy(_.owner).map(_.id))
  }

  test("take then filter wraps a subquery") {
    val r = run(db { table[Account].sortBy(_.id).take(3).filter(_.balance > BigDecimal(1)).map(_.id) })
    assertEquals(r, accounts.sortBy(_.id).take(3).filter(_.balance > BigDecimal(1)).map(_.id))
  }

  test("slice") {
    val r = run(db { table[Account].sortBy(_.id).slice(1, 3).map(_.id) })
    assertEquals(r, accounts.sortBy(_.id).slice(1, 3).map(_.id))
  }

  test("distinct") {
    val r = run(db { table[Account].map(_.owner).distinct })
    assertEquals(r.sorted, accounts.map(_.owner).distinct.sorted)
  }

  test("for comprehension join") {
    val r = run(db {
      for
        a <- table[Account]
        t <- table[Transfer] if t.from == a.id
      yield (a.owner, t.amount)
    })
    val expected =
      for
        a <- accounts
        t <- storedTransfers if t.from == a.id
      yield (a.owner, t.amount)
    assertEquals(r.sorted, expected.sorted)
  }

  test("join and leftJoin") {
    val inner = run(db { table[Account].join(table[Transfer])((a, t) => a.id == t.to).map((a, t) => (a.id, t.id)) })
    assertEquals(inner.sorted, (for a <- accounts; t <- storedTransfers if a.id == t.to yield (a.id, t.id)).sorted)

    val left = run(db {
      table[Account].leftJoin(table[Transfer])((a, t) => a.id == t.to).map((a, t) => (a.id, t.map(_.amount)))
    })
    val expectedLeft = accounts.flatMap { a =>
      val ts = storedTransfers.filter(_.to == a.id)
      if ts.isEmpty then List((a.id, None)) else ts.map(t => (a.id, Some(t.amount)))
    }
    assertEquals(left.sortBy(x => (x._1, x._2)), expectedLeft.sortBy(x => (x._1, x._2)))
  }

  test("leftJoin returning optional rows") {
    val r =
      run(db { table[Account].leftJoin(table[Transfer].filter(_.amount > BigDecimal(5)))((a, t) => a.id == t.from) })
    val expected = accounts.flatMap { a =>
      val ts = storedTransfers.filter(t => t.amount > BigDecimal(5) && t.from == a.id)
      if ts.isEmpty then List((a, None)) else ts.map(t => (a, Some(t)))
    }
    assertEquals(r.sortBy(x => (x._1.id, x._2.map(_.id))), expected.sortBy(x => (x._1.id, x._2.map(_.id))))
  }

  test("groupBy with aggregates and having") {
    val r = run(db {
      table[Account]
        .groupBy(_.owner)
        .filter((_, g) => g.size >= 1)
        .map((owner, g) => (owner, g.size, g.map(_.balance).sum, g.map(_.balance).max, g.count(_.email.isDefined)))
    })
    val expected = accounts
      .groupBy(_.owner)
      .map((owner, g) => (owner, g.size, g.map(_.balance).sum, g.map(_.balance).max, g.count(_.email.isDefined)))
      .toList
    assertEquals(r.sortBy(_._1), expected.sortBy(_._1))
  }

  test("groupBy then filter on the aggregate") {
    val r = run(db { table[Account].groupBy(_.owner).map((o, g) => (o, g.size)).filter(_._2 > 1) })
    assertEquals(r, accounts.groupBy(_.owner).map((o, g) => (o, g.size)).filter(_._2 > 1).toList)
  }

  test("aggregates") {
    assertEquals(run(db { table[Account].size }), accounts.size)
    assertEquals(run(db { table[Account].map(_.balance).sum }), accounts.map(_.balance).sum)
    assertEquals(run(db { table[Account].map(_.balance).max }), accounts.map(_.balance).max)
    assertEquals(run(db { table[Account].map(_.id).min }), accounts.map(_.id).min)
    assertEquals(run(db { table[Account].filter(_.id > 100L).map(_.balance).maxOption }), None)
    assertEquals(run(db { table[Account].filter(_.id > 100L).map(_.balance).sum }), BigDecimal(0))
    assertEqualsDouble(
      run(db { table[Account].map(_.id).average }).get,
      accounts.map(_.id).sum.toDouble / accounts.size,
      1e-9
    )
    assertEquals(run(db { table[Account].count(_.email.isEmpty) }), accounts.count(_.email.isEmpty))
  }

  test("exists, forall, contains, isEmpty, nonEmpty") {
    assertEquals(run(db { table[Account].exists(_.owner == "bob") }), true)
    assertEquals(run(db { table[Account].forall(_.balance >= BigDecimal(0)) }), true)
    assertEquals(run(db { table[Account].forall(_.balance > BigDecimal(0)) }), false)
    assertEquals(run(db { table[Account].map(_.owner).contains("dave") }), true)
    assertEquals(run(db { table[Account].filter(_.id < 0L).isEmpty }), true)
    assertEquals(run(db { table[Account].nonEmpty }), true)
  }

  test("correlated subqueries") {
    val r = run(db {
      table[Account].map(a =>
        (a.id, table[Transfer].count(_.from == a.id), table[Transfer].filter(_.to == a.id).map(_.amount).sum)
      )
    })
    val expected = accounts.map(a =>
      (a.id, storedTransfers.count(_.from == a.id), storedTransfers.filter(_.to == a.id).map(_.amount).sum)
    )
    assertEquals(r.sortBy(_._1), expected)
  }

  test("head, headOption, maxBy, minByOption") {
    assertEquals(run(db { table[Account].sortBy(_.id).head }), accounts.minBy(_.id))
    assertEquals(run(db { table[Account].filter(_.id == 3L).headOption }), accounts.find(_.id == 3))
    assertEquals(run(db { table[Account].filter(_.id == 30L).headOption }), None)
    assertEquals(run(db { table[Account].maxBy(_.balance) }), accounts.maxBy(_.balance))
    assertEquals(run(db { table[Account].filter(_.id > 99L).minByOption(_.balance) }), None)
  }

  test("set operations have multiset semantics") {
    val a = run(db { (table[Account].map(_.owner) ++ table[Account].map(_.owner)) })
    assertEquals(a.sorted, (accounts.map(_.owner) ++ accounts.map(_.owner)).sorted)
    val i = run(db { table[Account].map(_.owner).intersect(table[Account].filter(_.id > 2L).map(_.owner)) })
    assertEquals(i.sorted, accounts.map(_.owner).intersect(accounts.filter(_.id > 2).map(_.owner)).sorted)
    val d = run(db { table[Account].map(_.owner).diff(table[Account].filter(_.id == 1L).map(_.owner)) })
    assertEquals(d.sorted, accounts.map(_.owner).diff(accounts.filter(_.id == 1).map(_.owner)).sorted)
  }

  test("Option operations") {
    val r = run(db {
      table[Account].map(a =>
        (a.id, a.email.getOrElse("none"), a.email.map(_.length), a.email.exists(_.endsWith(".com")), a.email.isDefined)
      )
    })
    val expected = accounts.map(a =>
      (a.id, a.email.getOrElse("none"), a.email.map(_.length), a.email.exists(_.endsWith(".com")), a.email.isDefined)
    )
    assertEquals(r.sortBy(_._1), expected)
  }

  test("if and match expressions") {
    val r = run(db {
      table[Account].map { a =>
        val tier = if a.balance > BigDecimal(50) then "gold" else if a.balance > BigDecimal(0) then "silver" else "none"
        val mail = a.email match
          case Some(e) if e.startsWith("alice") => "alice-mail"
          case Some(_) => "mail"
          case None => "no-mail"
        (a.id, tier, mail)
      }
    })
    val expected = accounts.map { a =>
      val tier = if a.balance > BigDecimal(50) then "gold" else if a.balance > BigDecimal(0) then "silver" else "none"
      val mail = a.email match
        case Some(e) if e.startsWith("alice") => "alice-mail"
        case Some(_) => "mail"
        case None => "no-mail"
      (a.id, tier, mail)
    }
    assertEquals(r.sortBy(_._1), expected)
  }

  test("string interpolation and concatenation") {
    val r = run(db { table[Account].map(a => s"${a.owner}#${a.id}: " + a.balance) })
    assertEquals(r.sorted, accounts.map(a => s"${a.owner}#${a.id}: " + a.balance).sorted)
  }

  inline def richAccounts(inline min: BigDecimal) = table[Account].filter(_.balance >= min)

  test("inline def helpers compose") {
    val r = run(db { richAccounts(BigDecimal(20)).map(_.id) })
    assertEquals(r.sorted, accounts.filter(_.balance >= BigDecimal(20)).map(_.id).sorted)
  }

  test("local vals and defs inside db") {
    val r = run(db {
      val rich = table[Account].filter(_.balance > BigDecimal(50))
      def label(a: Account) = a.owner + "!"
      rich.map(label)
    })
    assertEquals(r.sorted, accounts.filter(_.balance > BigDecimal(50)).map(_.owner + "!").sorted)
  }

  test("insert, update, delete counts and returning") {
    rollback {
      val id = run(db { table[Transfer].insert(Transfer(0, 3, 4, BigDecimal(1), None)).returning(_.id) })
      assert(id > storedTransfers.map(_.id).max)
      assertEquals(
        run(db { table[Account].filter(_.owner == "alice").update(a => a.copy(balance = a.balance * 2)) }),
        2
      )
      assertEquals(
        run(db { table[Account].filter(_.owner == "alice").map(_.balance) }).sorted,
        accounts.filter(_.owner == "alice").map(_.balance * 2).sorted
      )
      assertEquals(run(db { table[Transfer].filter(_.id == id).delete }), 1)
      assertEquals(run(db { table[Account].insert(accounts.head).onConflictIgnore }), 0)
    }
  }

  test("parameters are bound, not concatenated") {
    val evil = "x'; DROP TABLE account; --"
    assertEquals(run(db { table[Account].filter(_.owner == evil) }), Nil)
    assertEquals(run(db { table[Account].size }), accounts.size)
  }

  test("like and ilike") {
    assertEquals(run(db { table[Account].filter(_.owner.like("a%")).map(_.id) }).sorted, List(1L, 5L))
    assertEquals(run(db { table[Account].filter(_.owner.ilike("A%")).map(_.id) }).sorted, List(1L, 5L))
  }

  test("call any SQL function") {
    assertEquals(
      run(db { table[Account].filter(_.id == 1L).map(a => call[String]("md5")(a.owner)).head }),
      "6384e2b2184bcbf58eccf10ca7a6563c"
    )
  }
