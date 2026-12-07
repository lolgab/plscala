package plscala

/** Compiles `body` to one SQL statement run from the client.
  *
  * Values computed outside the database (anything that does not depend on rows) are evaluated in Scala and sent as
  * parameters. The result type depends on `body`:
  *   - `Query[A]` gives `Sql[List[A]]`
  *   - `query.head` or a scalar expression gives `Sql[A]`
  *   - `query.headOption` gives `Sql[Option[A]]`
  *   - `insert`, `update`, `delete` give `Sql[Int]` (affected rows)
  *   - `insert(...).returning(f)` gives `Sql[B]`
  */
transparent inline def db[A](inline body: A): Sql[?] = ${ internal.Macros.db('body) }

/** Compiles a Scala function to a PostgreSQL function (`LANGUAGE sql` when the body is a single expression,
  * `LANGUAGE plpgsql` otherwise).
  *
  * {{{
  * val transfer = dbFunction { (from: Long, to: Long, amount: BigDecimal) =>
  *   val balance = table[Account].filter(_.id == from).map(_.balance).head
  *   if balance < amount then raise("insufficient funds")
  *   table[Account].filter(_.id == from).update(a => a.copy(balance = a.balance - amount))
  *   table[Account].filter(_.id == to).update(a => a.copy(balance = a.balance + amount))
  * }
  * }}}
  *
  * The SQL name is the name of the enclosing `val` in snake_case (`transfer`); use [[dbFunction.named]] to choose it.
  * The function body runs in the database: it can not capture values from the enclosing Scala scope, except literal
  * constants (`inline val`, `final val`).
  */
object dbFunction:
  transparent inline def apply[F](inline f: F): PgFunction[?] = ${ internal.Macros.dbFunction('f, '{ "" }) }

  /** Like `dbFunction { ... }`, with an explicit SQL name, optionally schema-qualified (`"billing.transfer"`). `name`
    * must be a literal.
    */
  transparent inline def named[F](inline name: String)(inline f: F): PgFunction[?] =
    ${ internal.Macros.dbFunction('f, 'name) }

/** The table definition (name, columns, keys) of a case class or of a snapshot table type. */
inline def tableDef[A]: TableDef[A] = ${ internal.Macros.tableDef[A] }
