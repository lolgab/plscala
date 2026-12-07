# plscala

Write PostgreSQL queries **and server-side functions** in plain Scala 3. Macros translate your
Scala code to SQL and PL/pgSQL at compile time, and the result runs with the library you already
use: **skunk**, **doobie**, **Slick** or plain **JDBC**.

```scala
import plscala.*

final case class Account(@primaryKey id: Long, owner: String, balance: BigDecimal, email: Option[String])

// A query, run from the client. `min` is sent as a bind parameter.
def richAccounts(min: BigDecimal) =
  db { table[Account].filter(_.balance >= min).sortBy(_.owner).map(a => (a.id, a.owner)) }
// Sql[List[(Long, String)]]

// A PostgreSQL function, written in Scala and installed in the database.
val transfer = dbFunction { (from: Long, to: Long, amount: BigDecimal) =>
  require(amount > BigDecimal(0), "amount must be positive")
  val balance = table[Account].filter(_.id == from).map(_.balance).head
  if balance < amount then raise("insufficient funds")
  table[Account].filter(_.id == from).update(a => a.copy(balance = a.balance - amount))
  table[Account].filter(_.id == to).update(a => a.copy(balance = a.balance + amount))
}

val schema = Schema(tableDef[Account], transfer)
```

The function above becomes:

```sql
CREATE OR REPLACE FUNCTION "transfer"(_p1_from int8, _p2_to int8, _p3_amount numeric)
RETURNS int4
LANGUAGE plpgsql
VOLATILE
AS $plscala$
DECLARE
  _v1_balance numeric;
  _v2_result int4;
BEGIN
  IF (NOT (_p3_amount > (0)::numeric)) THEN
    RAISE EXCEPTION USING MESSAGE = 'requirement failed: ' || 'amount must be positive'::text, ERRCODE = 'P0001';
  END IF;
  SELECT t1."balance" AS c1 FROM "account" AS t1 WHERE (t1."id" = _p1_from) LIMIT 1 INTO STRICT _v1_balance;
  IF (_v1_balance < _p3_amount) THEN
    RAISE EXCEPTION USING MESSAGE = 'insufficient funds'::text, ERRCODE = 'P0001';
  END IF;
  UPDATE "account" AS t3 SET "balance" = ((t3."balance" - _p3_amount))::numeric WHERE (t3."id" = _p1_from);
  UPDATE "account" AS t5 SET "balance" = ((t5."balance" + _p3_amount))::numeric WHERE (t5."id" = _p2_to);
  GET DIAGNOSTICS _v2_result = ROW_COUNT;
  RETURN _v2_result;
END;
$plscala$
```

As in Scala, the last expression is the result: here the number of rows changed by the last
`update`, so `transfer(1L, 2L, BigDecimal(5))` is a `Sql[Int]`. End the body with `()` for a
`void` function.

Business logic runs next to the data, in one round trip and one transaction, while you keep
writing, type-checking and refactoring ordinary Scala. The idea is close to
[Acadia](https://news.ycombinator.com/item?id=49342530): the database becomes a typed API.

## Contents

- [Installation](#installation)
- [Tables](#tables)
- [Generating the case classes from the database](#generating-the-case-classes-from-the-database)
- [Queries: `db { ... }`](#queries-db--)
- [Database functions: `dbFunction { ... }`](#database-functions-dbfunction--)
- [Schemas and migrations](#schemas-and-migrations)
- [Running statements: skunk, doobie, Slick, JDBC](#running-statements)
- [Platforms](#platforms)
- [Types](#types)
- [Supported Scala](#supported-scala)
- [Semantics: where PostgreSQL differs from the JVM](#semantics-where-postgresql-differs-from-the-jvm)
- [Limitations](#limitations)
- [How it works](#how-it-works)
- [Development](#development)

## Installation

Requirements: Scala 3.9 or newer (the library is built with the 3.9 LTS), PostgreSQL 13+, and
Java 17+, Scala.js 1.23+ (Node.js) or Scala Native 0.5 (see [Platforms](#platforms)).

```scala
// sbt
libraryDependencies += "com.github.lolgab" %% "plscala-skunk"  % "<version>" // or
libraryDependencies += "com.github.lolgab" %% "plscala-doobie" % "<version>" // or
libraryDependencies += "com.github.lolgab" %% "plscala-slick"  % "<version>" // or
libraryDependencies += "com.github.lolgab" %% "plscala-jdbc"   % "<version>"
```

| Module           | Depends on                    | Gives you                                         | Platforms              |
| ---------------- | ----------------------------- | ------------------------------------------------- | ---------------------- |
| `plscala-core`   | nothing                       | `db`, `dbFunction`, `tableDef`, `Schema`, `Sql`   | JVM, Scala.js, Native  |
| `plscala-skunk`  | core, skunk 1.0               | `sql.run(session)`, `sql.stream(session)`         | JVM, Scala.js, Native  |
| `plscala-jdbc`   | core (PostgreSQL JDBC driver) | `sql.run(using connection)`, table generator      | JVM                    |
| `plscala-doobie` | core, jdbc, doobie 1.0        | `sql.cio`, `sql.stream`, `sql.toFragment`         | JVM                    |
| `plscala-slick`  | core, jdbc, Slick 3.6         | `sql.dbio`                                        | JVM                    |

With sbt 2, `%%` picks the artifact of the current platform; with sbt 1 use `%%%` for Scala.js and
Scala Native.

## Tables

A table is a case class. Names default to snake_case; annotations change them.

```scala
@tableName("transfers")                // optional; also @tableName("transfers", schema = "billing")
final case class Transfer(
    @primaryKey @generated id: Long,   // identity column; inserts skip it
    @columnName("from_account") from: Long,
    @columnName("to_account") to: Long,
    amount: BigDecimal,
    note: Option[String]               // Option = nullable column
)

tableDef[Transfer].createDdl
```

`@unique` adds a unique constraint. `@generated` on a `UUID` field uses `DEFAULT gen_random_uuid()`.

## Generating the case classes from the database

When the database schema comes first (managed with Flyway, Liquibase, or by another team), generate
the case classes instead of writing them:

```bash
sbt "runMain plscala.jdbc.TableGenerator --url jdbc:postgresql://localhost/app --user app \
  --package myapp.db --output src/main/scala/myapp/db/Tables.scala"
```

```scala
// src/main/scala/myapp/db/Tables.scala (generated, committed)
package myapp.db

import plscala.*

/** Table `public.products`. Not mapped: metadata (jsonb). */
final case class Products(
    @primaryKey @generated id: Long,
    name: String,
    price: BigDecimal,
    tags: Option[String],
    createdAt: java.time.OffsetDateTime
)

/** Table `public.customers`. */
final case class Customers(
    @primaryKey @generated id: Int,
    email: String,
    `type`: String,
    @columnName("Display Name") displayName: Option[String]
)

object billing:

  /** Table `billing.invoices`. */
  @tableName("invoices", schema = "billing")
  final case class Invoices(@primaryKey @generated id: Long, orderId: java.util.UUID, total: BigDecimal, paid: Boolean)
```

They are ordinary case classes with the annotations above, so everything in this README applies.

- Class names are the table names in PascalCase, fields the column names in camelCase
  (`@columnName` when the default snake_case mapping would not give the column back). Tables of
  other schemas are in an object named after the schema.
- Identity, `serial` and generated columns are `@generated`: inserting a full row skips them.
- `--class products=Product` renames a class. `--type products.id=myapp.ProductId` gives a column
  a domain type: an opaque type or a type with a `Mapped` instance (`Option` is added for nullable
  columns). Both options can be repeated.
- Columns of unsupported types (json, arrays, enums, ...) are left out and listed in the class
  documentation and by the generator.
- The compiler reads the committed file, never the database, so builds stay reproducible and need
  no database. Keep it fresh with a test,
  `TableGenerator.isUpToDate(connection, path, TableGenerator.Config("myapp.db"))`, or with
  `--check` in CI. Exclude the file from formatters so that it stays identical to the generator
  output.

## Queries: `db { ... }`

`table[A]` is a `Query[A]`, which behaves like an immutable Scala collection. `db { ... }` compiles
the block to **one** SQL statement and returns a `Sql[R]`:

| Body                                      | Result               |
| ----------------------------------------- | -------------------- |
| a `Query[A]`                              | `Sql[List[A]]`       |
| `q.head`, `q.maxBy(f)`, any single value  | `Sql[A]`             |
| `q.headOption`, `q.minByOption(f)`        | `Sql[Option[A]]`     |
| `insert`, `update`, `delete`              | `Sql[Int]` (rows)    |
| `insert(row).returning(f)`                | `Sql[B]`             |

```scala
// Joins with for-comprehensions
db {
  for
    a <- table[Account]
    t <- table[Transfer] if t.from == a.id && t.amount > BigDecimal(100)
  yield (a.owner, t.amount)
}

// Explicit joins; leftJoin gives an Option
db { table[Account].leftJoin(table[Transfer])((a, t) => a.id == t.to).map((a, t) => (a.id, t.map(_.amount))) }

// Grouping and aggregates (HAVING when you filter before map)
db {
  table[Account]
    .groupBy(_.owner)
    .filter((_, rows) => rows.size > 1)
    .map((owner, rows) => (owner, rows.size, rows.map(_.balance).sum, rows.count(_.email.isDefined)))
}

// Correlated subqueries
db { table[Account].map(a => (a.id, table[Transfer].filter(_.from == a.id).map(_.amount).sum)) }

// Writes
db { table[Account].insert(account) }
db { table[Transfer].insert(transfer).returning(_.id) }
db { table[Account].insert(account).onConflictIgnore }
db { table[Transfer].insertPartial((from = 1L, to = 2L, amount = BigDecimal(5))) }   // other columns: defaults
db { table[Account].filter(_.owner == "bob").update(a => a.copy(balance = a.balance * 2)) }
db { table[Account].filter(_.owner == "bob").set(a => (balance = a.balance * 2)) }      // only these columns
db { table[Account].filter(_.balance == BigDecimal(0)).delete }
```

**Lifting.** Inside `db`, any expression that does not depend on the rows is evaluated by Scala
and sent as a bind parameter (`$1`, `$2`, ...), so you can use any Scala code there and SQL
injection is impossible. Literals are written inline.

**Reusing code.** Helpers written as `inline def` are expanded into the query:

```scala
inline def active(a: Account): Boolean = a.balance > BigDecimal(0) && a.email.isDefined
db { table[Account].filter(a => active(a)) }
```

Local `val`s and `def`s inside the block work too. Escape hatches: `call[T]("fn")(args*)` calls any
SQL function, `like`/`ilike` are available on strings, and `Sql.execute(sql)` runs raw SQL.

## Database functions: `dbFunction { ... }`

`dbFunction` turns a Scala function literal into a PostgreSQL function. A body that is a single
expression becomes a `LANGUAGE sql` function (the planner can inline it); otherwise it becomes
`LANGUAGE plpgsql`. Volatility is inferred: `IMMUTABLE` for pure code, `STABLE` when it reads
tables or the clock, `VOLATILE` when it writes or calls other functions.

```scala
val ownerSummary = dbFunction { (id: Long) =>
  val a = table[Account].filter(_.id == id).head          // SELECT ... INTO STRICT
  (a.owner, a.balance * 2, a.email.isDefined)             // RETURNS TABLE(...)
}

val accountsOf = dbFunction { (owner: String) => table[Account].filter(_.owner == owner) }   // returns rows

val classify = dbFunction { (n: Int) =>
  n match
    case 0           => "zero"
    case 1 | 2 | 3   => "small"
    case x if x < 0  => "negative"
    case _           => "other"
}
```

- **Name**: the enclosing `val` in snake_case (`ownerSummary` → `owner_summary`), or
  `dbFunction.named("billing.owner_summary") { ... }`.
- **Calling from the client**: `ownerSummary(1L)` is a `Sql[(String, BigDecimal, Boolean)]`;
  query-returning functions give `Sql[List[A]]`.
- **Calling from the database**: inside `db { ... }` or another `dbFunction`, use `.call`:
  `db { accountsOf.call("alice").map(_.id) }`, `dbFunction { (a: Int) => add.call(a, a) + 1 }`.
- **Captures**: the body runs in PostgreSQL, so it can only use its parameters, what it computes,
  and *stable* values (object `val`s, enum cases, constants). Stable values are written into the
  function body as literals when the `val` holding the function is initialized.

Statements available in function bodies: `val`, `var` and assignment (`+=` too), `if`/`else`,
`match`, `while`, `for` over integer ranges (`to`, `until`, `by`) and over queries, `try`/`catch`,
`throw new SomeException(msg)`, `require`, `assert`, `raise(msg)`, `raise(sqlState, msg)`,
`notice(msg)` / `println`, local `def`s, `inline def` helpers, inserts/updates/deletes, and calls
to other database functions.

## Schemas and migrations

```scala
val schema = Schema(tableDef[Account], tableDef[Transfer], transfer, ownerSummary, accountsOf)

schema.migrationScript   // DDL text, for Flyway, Liquibase, or review
```

Every integration offers:

- **`verify`**: compares the schema with the database catalog and returns `List[SchemaProblem]`
  (missing tables or columns, wrong types, nullable columns mapped to non-`Option` fields,
  unmapped `NOT NULL` columns, missing or outdated functions). Run it at startup or in a test.
- **`migrate`**: in one transaction, creates missing tables, installs new or changed functions
  (dropping the previous version when the signature changed), then verifies and fails with
  `SchemaMismatchException` if differences remain. It never alters or drops columns.

Because function bodies are compared with `pg_proc.prosrc`, `verify` detects a database whose
functions were installed by an older version of your application.

## Running statements

### skunk

```scala
import plscala.skunk.*

session.use { s =>
  for
    _        <- schema.migrate(s)
    accounts <- richAccounts(BigDecimal(10)).run(s)
    _        <- transfer(1L, 2L, BigDecimal(5)).run(s)
    all      <- db { table[Account] }.stream(s).compile.toList
  yield accounts
}
```

### doobie

```scala
import plscala.doobie.*

val program: ConnectionIO[List[(Long, String)]] =
  for
    _ <- schema.migrateCio
    _ <- transfer(1L, 2L, BigDecimal(5)).cio
    r <- richAccounts(BigDecimal(10)).cio
  yield r

program.transact(xa)
richAccounts(BigDecimal(10)).stream            // Stream[ConnectionIO, (Long, String)]
richAccounts(BigDecimal(10)).toFragment        // compose with your own doobie fragments
```

### Slick

```scala
import plscala.slick.*
import slick.jdbc.PostgresProfile.api.*

database.run((schema.migrateDbio >> transfer(1L, 2L, BigDecimal(5)).dbio >> richAccounts(BigDecimal(10)).dbio).transactionally)
```

### JDBC

```scala
import plscala.jdbc.*

given java.sql.Connection = dataSource.getConnection()
Jdbc.migrate(schema, summon[java.sql.Connection])
val accounts = richAccounts(BigDecimal(10)).run
```

`Sql` values are plain data: `sql.sql` is the text with `$n` placeholders, `sql.fragment.params`
the bound values, so they are easy to log and test.

## Platforms

`plscala-core` and `plscala-skunk` are published for the JVM, Scala.js and Scala Native. The
macros run inside the compiler, so `db`, `dbFunction` and schemas behave the same on
every platform; the same test suite runs on all three against a real PostgreSQL.

- **Scala.js**: Node.js only. Browsers can not open TCP connections to PostgreSQL. Link tests and
  applications as CommonJS or ES modules (fs2 uses Node.js modules).
- **Scala Native**: skunk links OpenSSL's `libcrypto` and `utf8proc` (password authentication and
  SASLprep): install `libssl-dev libutf8proc-dev` (Debian/Ubuntu) or `openssl utf8proc` (Homebrew).
  TLS connections also need `s2n-tls`.
- **java.time** comes from [scala-java-time](https://github.com/cquiroz/scala-java-time) on Scala.js
  and Scala Native, as for skunk.
- The table generator uses JDBC, so it runs on the JVM; the classes it generates compile everywhere.

## Types

| Scala                                   | PostgreSQL     |
| --------------------------------------- | -------------- |
| `Short`, `Int`, `Long`                  | `int2`, `int4`, `int8` |
| `Float`, `Double`                       | `float4`, `float8` |
| `BigDecimal`                            | `numeric`      |
| `Boolean`                               | `bool`         |
| `String`                                | `text` (`varchar` columns are accepted) |
| `java.util.UUID`                        | `uuid`         |
| `LocalDate`, `LocalTime`, `LocalDateTime` | `date`, `time`, `timestamp` |
| `OffsetDateTime`, `Instant`             | `timestamptz`  |
| `Array[Byte]`                           | `bytea`        |
| `Option[T]`                             | nullable `T`   |
| opaque types over the above             | the underlying type, with no extra code |
| anything with a `given Mapped[T, Base]` | `Base`         |

```scala
final case class Email(value: String)
given Mapped[Email, String] = Mapped(Email(_), _.value)

enum Status { case Active, Suspended }
given Mapped[Status, String] = Mapped.enumByName[Status]
```

Declare `Mapped` instances with both type arguments: the macros read `Base` at compile time.

## Supported Scala

Everything below is translated; anything else is a **compile error** that points at the
unsupported expression and suggests an alternative.

- **Values**: literals, `val`/`def` in blocks, `inline def` helpers, tuples, named tuples, case
  class construction, `copy`, field access, pattern matching (literals, alternatives, guards, binders,
  `Some`/`None`, tuples and case classes), `if`/`else`, string interpolation (`s`, `raw`).
- **Numbers**: `+ - * / %`, unary `-`, comparisons, `abs`, `max`, `min`, `sign`, conversions
  (`toInt`, `toLong`, `toDouble`, ...), bitwise operators, `setScale`, `math.{abs, max, min, pow,
  sqrt, cbrt, exp, log, log10, floor, ceil, round, floorDiv, floorMod, signum, sin, cos, tan, ...}`.
- **Strings**: `+`, `length`, `isEmpty`, `nonEmpty`, `isBlank`, `toUpperCase`, `toLowerCase`, `trim`,
  `strip`, `startsWith`, `endsWith`, `contains`, `indexOf`, `substring`, `take`, `drop`,
  `takeRight`, `dropRight`, `reverse`, `replace`, `replaceAll`, `replaceFirst`, `matches`, `*`,
  `repeat`, `capitalize`, `equalsIgnoreCase`, `toInt`/`toLong`/`toDouble`/..., `like`, `ilike`.
- **Booleans**: `&&`, `||`, `!`, `^`, `&`, `|`.
- **Options**: `isDefined`, `isEmpty`, `nonEmpty`, `get`, `getOrElse`, `orElse`, `contains`, `map`,
  `flatMap`, `filter`, `filterNot`, `exists`, `forall`, `fold`, `==` (NULL-safe).
- **Dates and times**: `plusDays`/`minusMonths`/... (all units down to seconds and millis),
  `isBefore`, `isAfter`, `isEqual`, `getYear`, `getMonthValue`, `getDayOfMonth`, `getDayOfYear`,
  `getHour`, `getMinute`, `getSecond`, `toLocalDate`, `toLocalTime`, `atStartOfDay`, `toEpochDay`,
  `getEpochSecond`, `toEpochMilli`, `LocalDate.of`, `Instant.ofEpochSecond`, `now()`.
- **Queries**: `filter`, `filterNot`, `withFilter`, `map`, `flatMap`, for-comprehensions,
  `sortBy` (with `Ordering.reverse`, tuple orderings, `None` first like Scala), `take`, `drop`,
  `slice`, `distinct`, `groupBy` + `map`, `join`, `leftJoin`, `++`/`concat` (UNION ALL),
  `intersect`/`diff` (multiset, like Scala), `size`, `length`, `count`, `isEmpty`, `nonEmpty`,
  `exists`, `forall`, `contains`, `sum`, `max`, `min`, `maxOption`, `minOption`, `average`,
  `head`, `headOption`, `maxBy`, `minBy`, `maxByOption`, `minByOption`.
- **Statements** (in `dbFunction`): see [above](#database-functions-dbfunction--).

## Semantics: where PostgreSQL differs from the JVM

The test suite runs the same Scala code on the JVM and in PostgreSQL and compares results. These
are the known, deliberate differences:

- **Overflow** of `Int`/`Long` arithmetic raises an error in PostgreSQL instead of wrapping.
- **Division by zero** raises an error, also for `Double` (Scala returns `Infinity`).
- **`BigDecimal`**: PostgreSQL `numeric` is exact; Scala rounds results to 34 significant digits
  (`MathContext.DECIMAL128`). Division scales differ.
- **String ordering** (`sortBy`, `<`, `max`) follows the database collation, not `String.compareTo`.
- **`trim`** removes spaces only; `toUpperCase`/`toLowerCase` follow the database locale; regular
  expressions (`matches`, `replaceAll`) use POSIX syntax (`\1` instead of `$1` in replacements).
- **`toString`** of `Double`/`Float` uses PostgreSQL formatting (`1` rather than `1.0`).
- **`Option.get` on `None`** is `NULL` instead of throwing; reading it into a non-`Option` type fails.
- **`head` inside an expression** (not at the top of `db` or in a `val` of a function) is a scalar
  subquery: it is `NULL` instead of throwing when the query is empty.
- **Result order** of queries without `sortBy` is unspecified, as in SQL. `++` keeps the left rows
  before the right ones in practice, but this is not guaranteed.

## Limitations

- Scala 3.9+. JDBC, doobie and Slick integrations are JVM-only; on Scala.js only Node.js.
- No compile-time check against a live database: use `verify` at startup or in tests.
- Migrations create tables and replace functions; they never alter columns. Use a migration tool
  for column changes (`migrationScript` helps).
- Arrays, JSON, ranges and PostgreSQL enums are not built in (use `Mapped` or `call`).
- No window functions or CTEs yet. No batch insert of a collection in one statement.
- Database functions can not call themselves (recursion) and have at most 12 parameters.
- `Mapped` types are stored as their base type; methods of the custom type itself are not
  translated, only comparisons.

## How it works

`db` and `dbFunction` are `transparent inline` macros. They receive the typed Scala tree of their
argument and translate it with the Quotes reflection API:

1. Values are mapped to *shapes*: a scalar SQL expression, or a row of shapes for tuples and case
   classes. Field access, `copy` and pattern matching work on shapes at compile time.
2. Queries become a small relational IR (`SELECT` with joins, filters, grouping, ordering, limits),
   with subqueries introduced only when Scala semantics need them (for example `take` before
   `filter`). Ordering survives subqueries through hidden sort columns.
3. Function bodies become PL/pgSQL statements; every `val` is evaluated once into a variable.
4. The SQL text is produced at compile time. At runtime only the parameters are bound, and rows
   are decoded with a precomputed plan (`RowCodec`).

## Development

```bash
sbt jvm/test                                 # uses Testcontainers: needs Docker
PLSCALA_PG_HOST=localhost PLSCALA_PG_PASSWORD=pw sbt "js/test; native/test"   # Scala.js and Native, against a running PostgreSQL
PLSCALA_PG_IMAGE=postgres:13-alpine sbt jvm/test # another PostgreSQL version
PLSCALA_PG_URL=jdbc:postgresql://localhost/db PLSCALA_PG_USER=u PLSCALA_PG_PASSWORD=p sbt jvm/test
sbt "++3.10.1; jvm/test"                     # newest Scala 3
sbt scalafmtAll
```

sbt 2 caches test results; use `testFull` to force a full run. CI runs `sbt --server --batch`, a single foreground JVM, instead of the default thin client.

### Releasing

Pushing a tag `vX.Y.Z` runs the release workflow, which signs and publishes every module to Maven
Central through the Sonatype Central Portal with [sbt-ci-release](https://github.com/sbt/sbt-ci-release).
The repository needs these secrets:

| Secret              | Value                                                          |
| ------------------- | -------------------------------------------------------------- |
| `SONATYPE_USERNAME` | Central Portal user token name                                 |
| `SONATYPE_PASSWORD` | Central Portal user token password                             |
| `PGP_SECRET`        | `gpg --armor --export-secret-keys <KEY_ID> \| base64` (one line) |
| `PGP_PASSPHRASE`    | passphrase of that key                                         |

The `com.github.lolgab` namespace must be verified in the Central Portal account. After the first
release, MiMa checks binary compatibility against the previous version automatically.

## License

Apache License 2.0.
