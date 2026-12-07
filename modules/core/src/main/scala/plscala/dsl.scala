package plscala

import scala.annotation.compileTimeOnly

/** The rows of a table. `A` is either
  *   - a case class mapped to the table (see [[tableName]], [[columnName]], [[primaryKey]]): `table[Account]`;
  *   - a table type of a generated [[SchemaSnapshot]]: `table[PlscalaSchema.account]`, whose rows are named tuples like
  *     `(id: Long, owner: String, ...)`.
  */
@compileTimeOnly("table[A] can only be used inside db { ... } or dbFunction { ... }")
def table[A]: Table[A] = throw new NotImplementedError

/** Aborts the current statement with `RAISE EXCEPTION` (SQLSTATE P0001). */
@compileTimeOnly("raise can only be used inside db { ... } or dbFunction { ... }")
def raise(message: String): Nothing = throw new NotImplementedError

/** Aborts the current statement with `RAISE EXCEPTION` and the given five-character SQLSTATE. */
@compileTimeOnly("raise can only be used inside db { ... } or dbFunction { ... }")
def raise(sqlState: String, message: String): Nothing = throw new NotImplementedError

/** Emits `RAISE NOTICE`. `println` inside a database function does the same. */
@compileTimeOnly("notice can only be used inside dbFunction { ... }")
def notice(message: String): Unit = throw new NotImplementedError

/** Calls any SQL function by name, for functionality plscala does not translate itself. `name` must be a literal. The
  * result type `A` must be given explicitly.
  * {{{
  * call[Double]("random")()
  * call[String]("md5")(user.email)
  * }}}
  */
@compileTimeOnly("call can only be used inside db { ... } or dbFunction { ... }")
def call[A](name: String)(args: Any*): A = throw new NotImplementedError

extension (s: String)
  /** SQL `LIKE`. */
  @compileTimeOnly("like can only be used inside db { ... } or dbFunction { ... }")
  def like(pattern: String): Boolean = throw new NotImplementedError

  /** SQL `ILIKE` (case-insensitive `LIKE`). */
  @compileTimeOnly("ilike can only be used inside db { ... } or dbFunction { ... }")
  def ilike(pattern: String): Boolean = throw new NotImplementedError

/** A database query. It behaves like an immutable Scala collection: the macros translate the operations to SQL. It can
  * not be evaluated outside `db { ... }` or `dbFunction { ... }`.
  */
sealed trait Query[A]:
  private inline val Msg = "Query operations can only be used inside db { ... } or dbFunction { ... }"

  @compileTimeOnly(Msg) def filter(p: A => Boolean): Query[A]
  @compileTimeOnly(Msg) def filterNot(p: A => Boolean): Query[A]
  @compileTimeOnly(Msg) def withFilter(p: A => Boolean): Query[A]
  @compileTimeOnly(Msg) def map[B](f: A => B): Query[B]
  @compileTimeOnly(Msg) def flatMap[B](f: A => Query[B]): Query[B]
  @compileTimeOnly(Msg) def foreach[U](f: A => U): Unit
  @compileTimeOnly(Msg) def sortBy[B](f: A => B)(using ord: Ordering[B]): Query[A]
  @compileTimeOnly(Msg) def take(n: Int): Query[A]
  @compileTimeOnly(Msg) def drop(n: Int): Query[A]
  @compileTimeOnly(Msg) def slice(from: Int, until: Int): Query[A]
  @compileTimeOnly(Msg) def distinct: Query[A]

  @compileTimeOnly(Msg) def size: Int
  @compileTimeOnly(Msg) def length: Int
  @compileTimeOnly(Msg) def count(p: A => Boolean): Int
  @compileTimeOnly(Msg) def isEmpty: Boolean
  @compileTimeOnly(Msg) def nonEmpty: Boolean
  @compileTimeOnly(Msg) def exists(p: A => Boolean): Boolean
  @compileTimeOnly(Msg) def forall(p: A => Boolean): Boolean
  @compileTimeOnly(Msg) def contains(elem: A): Boolean
  @compileTimeOnly(Msg) def head: A
  @compileTimeOnly(Msg) def headOption: Option[A]
  @compileTimeOnly(Msg) def sum[B >: A](using num: Numeric[B]): B
  @compileTimeOnly(Msg) def max[B >: A](using ord: Ordering[B]): A
  @compileTimeOnly(Msg) def min[B >: A](using ord: Ordering[B]): A
  @compileTimeOnly(Msg) def maxOption[B >: A](using ord: Ordering[B]): Option[A]
  @compileTimeOnly(Msg) def minOption[B >: A](using ord: Ordering[B]): Option[A]
  @compileTimeOnly(Msg) def maxBy[B](f: A => B)(using ord: Ordering[B]): A
  @compileTimeOnly(Msg) def minBy[B](f: A => B)(using ord: Ordering[B]): A
  @compileTimeOnly(Msg) def maxByOption[B](f: A => B)(using ord: Ordering[B]): Option[A]
  @compileTimeOnly(Msg) def minByOption[B](f: A => B)(using ord: Ordering[B]): Option[A]

  /** The arithmetic mean, `None` for an empty query. */
  @compileTimeOnly(Msg) def average[B >: A](using num: Numeric[B]): Option[Double]

  @compileTimeOnly(Msg) def groupBy[K](f: A => K): Query[(K, Query[A])]
  @compileTimeOnly(Msg) def join[B](other: Query[B])(on: (A, B) => Boolean): Query[(A, B)]
  @compileTimeOnly(Msg) def leftJoin[B](other: Query[B])(on: (A, B) => Boolean): Query[(A, Option[B])]

  /** `UNION ALL` */
  @compileTimeOnly(Msg) def ++(other: Query[A]): Query[A]

  /** `UNION ALL` */
  @compileTimeOnly(Msg) def concat(other: Query[A]): Query[A]

  /** `INTERSECT ALL` (multiset semantics, like Scala collections). */
  @compileTimeOnly(Msg) def intersect(other: Query[A]): Query[A]

  /** `EXCEPT ALL` (multiset semantics, like Scala collections). */
  @compileTimeOnly(Msg) def diff(other: Query[A]): Query[A]

  /** Updates the rows of a filtered table. `f` must be `row => row.copy(field = ..., ...)`. Returns the number of
    * updated rows.
    */
  @compileTimeOnly(Msg) def update(f: A => A): Int

  /** Updates some columns of the rows of a filtered table. `f` returns a named tuple of the new values:
    * `table[Account].filter(_.id == 1L).set(a => (balance = a.balance + 1))`. Returns the number of updated rows.
    */
  @compileTimeOnly(Msg) def set[F](f: A => F): Int

  /** Deletes the rows of a filtered table. Returns the number of deleted rows. */
  @compileTimeOnly(Msg) def delete: Int

/** The rows of a table. */
sealed trait Table[A] extends Query[A]:
  private inline val Msg = "Table operations can only be used inside db { ... } or dbFunction { ... }"

  @compileTimeOnly(Msg) def insert(row: A): Insert[A]

  /** Inserts a row giving only some columns, as a named tuple; the others get their database default:
    * `table["account"].insertPartial((owner = "bob", balance = BigDecimal(0)))`.
    */
  @compileTimeOnly(Msg) def insertPartial[F](fields: F): Insert[A]

/** An `INSERT` statement. Used as a statement it returns the number of inserted rows. */
sealed trait Insert[A]:
  private inline val Msg = "Insert operations can only be used inside db { ... } or dbFunction { ... }"

  /** `ON CONFLICT DO NOTHING` */
  @compileTimeOnly(Msg) def onConflictIgnore: Insert[A]

  /** `RETURNING ...`: the value computed from the inserted row, including generated columns. */
  @compileTimeOnly(Msg) def returning[B](f: A => B): B
