package plscala

/** A compiled statement, ready to be run by an integration (skunk, doobie, Slick, JDBC).
  *
  * `R` is the Scala result of running it: `List[A]` for queries, `A` for single values, `Option[A]` for optional
  * values, `Int` (affected rows) for inserts, updates and deletes.
  */
sealed trait Sql[R]:
  def fragment: Fragment

  /** The SQL text with `$n` placeholders. */
  def sql: String = fragment.sqlDollar

  def map[B](f: R => B): Sql[B] = Sql.Mapped(this, f)

  override def toString: String = fragment.toString

object Sql:
  /** Returns every row. */
  final case class Many[A](fragment: Fragment, row: RowCodec[A]) extends Sql[List[A]]

  /** Returns exactly one row; running it fails if the statement returns zero or several rows. */
  final case class Unique[A](fragment: Fragment, row: RowCodec[A]) extends Sql[A]

  /** Returns zero or one row; running it fails if the statement returns several rows. */
  final case class Optional[A](fragment: Fragment, row: RowCodec[A]) extends Sql[Option[A]]

  /** Returns the number of affected rows. */
  final case class Count(fragment: Fragment) extends Sql[Int]

  /** Returns nothing (DDL and other utility statements). */
  final case class Execute(fragment: Fragment) extends Sql[Unit]

  final case class Mapped[A, B](underlying: Sql[A], f: A => B) extends Sql[B]:
    def fragment: Fragment = underlying.fragment

  /** Runs `sql` as is. Use it for DDL or for statements plscala can not express. */
  def execute(sql: String): Sql[Unit] = Execute(Fragment(sql))

  /** Thrown by integrations when a [[Unique]] statement returns no row or several rows. */
  final class UnexpectedRowCount(val expected: String, val actual: Int, val sql: String)
      extends RuntimeException(s"Expected $expected but the statement returned $actual rows: $sql")
