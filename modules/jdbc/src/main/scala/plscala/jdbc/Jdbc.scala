package plscala.jdbc

import plscala.*

import java.sql.{Connection, PreparedStatement, ResultSet, Types}
import java.time.{LocalDate, LocalDateTime, LocalTime, OffsetDateTime}
import java.util.UUID
import scala.collection.mutable.ListBuffer
import scala.util.Using

/** Runs plscala statements on a plain JDBC connection (PostgreSQL driver). Also used by the doobie and Slick
  * integrations to bind parameters and read columns.
  */
object Jdbc:

  /** Binds `p` to parameter `index` (1-based). */
  def setParam(ps: PreparedStatement, index: Int, p: Param): Unit =
    if p.value == null then ps.setNull(index, sqlType(p.kind))
    else
      p.kind match
        case ScalarKind.Int2 => ps.setShort(index, p.value.asInstanceOf[Short])
        case ScalarKind.Int4 => ps.setInt(index, p.value.asInstanceOf[Int])
        case ScalarKind.Int8 => ps.setLong(index, p.value.asInstanceOf[Long])
        case ScalarKind.Float4 => ps.setFloat(index, p.value.asInstanceOf[Float])
        case ScalarKind.Float8 => ps.setDouble(index, p.value.asInstanceOf[Double])
        case ScalarKind.Numeric => ps.setBigDecimal(index, p.value.asInstanceOf[BigDecimal].bigDecimal)
        case ScalarKind.Bool => ps.setBoolean(index, p.value.asInstanceOf[Boolean])
        case ScalarKind.Text => ps.setString(index, p.value.asInstanceOf[String])
        case ScalarKind.Uuid => ps.setObject(index, p.value.asInstanceOf[UUID])
        case ScalarKind.Date => ps.setObject(index, p.value.asInstanceOf[LocalDate])
        case ScalarKind.Time => ps.setObject(index, p.value.asInstanceOf[LocalTime])
        case ScalarKind.Timestamp => ps.setObject(index, p.value.asInstanceOf[LocalDateTime])
        case ScalarKind.Timestamptz => ps.setObject(index, p.value.asInstanceOf[OffsetDateTime])
        case ScalarKind.Bytea => ps.setBytes(index, p.value.asInstanceOf[Array[Byte]])

  def setParams(ps: PreparedStatement, params: IArray[Param], firstIndex: Int = 1): Unit =
    var i = 0
    while i < params.length do
      setParam(ps, firstIndex + i, params(i))
      i += 1

  private def sqlType(kind: ScalarKind): Int = kind match
    case ScalarKind.Int2 => Types.SMALLINT
    case ScalarKind.Int4 => Types.INTEGER
    case ScalarKind.Int8 => Types.BIGINT
    case ScalarKind.Float4 => Types.REAL
    case ScalarKind.Float8 => Types.DOUBLE
    case ScalarKind.Numeric => Types.NUMERIC
    case ScalarKind.Bool => Types.BOOLEAN
    case ScalarKind.Text => Types.VARCHAR
    case ScalarKind.Uuid => Types.OTHER
    case ScalarKind.Date => Types.DATE
    case ScalarKind.Time => Types.TIME
    case ScalarKind.Timestamp => Types.TIMESTAMP
    case ScalarKind.Timestamptz => Types.TIMESTAMP_WITH_TIMEZONE
    case ScalarKind.Bytea => Types.BINARY

  /** Reads column `index` (1-based); `null` for SQL `NULL`. */
  def readValue(rs: ResultSet, index: Int, kind: ScalarKind): Any =
    def orNull[A](a: A): Any = if rs.wasNull then null else a
    kind match
      case ScalarKind.Int2 => orNull(rs.getShort(index))
      case ScalarKind.Int4 => orNull(rs.getInt(index))
      case ScalarKind.Int8 => orNull(rs.getLong(index))
      case ScalarKind.Float4 => orNull(rs.getFloat(index))
      case ScalarKind.Float8 => orNull(rs.getDouble(index))
      case ScalarKind.Numeric =>
        val v = rs.getBigDecimal(index)
        if v == null then null else BigDecimal(v)
      case ScalarKind.Bool => orNull(rs.getBoolean(index))
      case ScalarKind.Text => rs.getString(index)
      case ScalarKind.Uuid => rs.getObject(index, classOf[UUID])
      case ScalarKind.Date => rs.getObject(index, classOf[LocalDate])
      case ScalarKind.Time => rs.getObject(index, classOf[LocalTime])
      case ScalarKind.Timestamp => rs.getObject(index, classOf[LocalDateTime])
      case ScalarKind.Timestamptz => rs.getObject(index, classOf[OffsetDateTime])
      case ScalarKind.Bytea => rs.getBytes(index)

  /** Reads `columns.length` columns starting at `firstIndex` (1-based). */
  def readRow(rs: ResultSet, columns: IArray[Column], firstIndex: Int = 1): IArray[Any] =
    val values = new Array[Any](columns.length)
    var i = 0
    while i < columns.length do
      values(i) = readValue(rs, firstIndex + i, columns(i).kind)
      i += 1
    IArray.unsafeFromArray(values)

  def decode[A](rs: ResultSet, codec: RowCodec[A], firstIndex: Int = 1): A =
    codec.decode(readRow(rs, codec.columns, firstIndex))

  private def query[A](conn: Connection, fragment: Fragment, codec: RowCodec[A]): List[A] =
    Using.resource(conn.prepareStatement(fragment.sqlJdbc)) { ps =>
      setParams(ps, fragment.params)
      Using.resource(ps.executeQuery()) { rs =>
        val buf = ListBuffer.empty[A]
        while rs.next() do buf += decode(rs, codec)
        buf.toList
      }
    }

  /** Runs a statement on `conn`. It does not commit: transaction handling is up to the caller. */
  def run[R](sql: Sql[R], conn: Connection): R = sql match
    case Sql.Many(f, codec) => query(conn, f, codec)
    case Sql.Unique(f, codec) =>
      query(conn, f, codec) match
        case List(a) => a
        case rows => throw new Sql.UnexpectedRowCount("exactly one row", rows.size, f.sqlDollar)
    case Sql.Optional(f, codec) =>
      query(conn, f, codec) match
        case Nil => None
        case List(a) => Some(a)
        case rows => throw new Sql.UnexpectedRowCount("at most one row", rows.size, f.sqlDollar)
    case Sql.Count(f) =>
      Using.resource(conn.prepareStatement(f.sqlJdbc)) { ps =>
        setParams(ps, f.params)
        ps.executeUpdate()
      }
    case Sql.Execute(f) =>
      Using.resource(conn.prepareStatement(f.sqlJdbc)) { ps =>
        setParams(ps, f.params)
        ps.execute()
        ()
      }
    case Sql.Mapped(underlying, fn) => fn(run(underlying, conn))

  /** Runs `body` in a transaction when `conn` is in auto-commit mode. */
  def transaction[A](conn: Connection)(body: => A): A =
    if !conn.getAutoCommit then body
    else
      conn.setAutoCommit(false)
      var committed = false
      try
        val result = body
        conn.commit()
        committed = true
        result
      finally
        if !committed then conn.rollback()
        conn.setAutoCommit(true)

  def catalog(conn: Connection): Schema.Catalog =
    Schema.Catalog(
      run(Schema.catalogQueries.searchPath, conn),
      run(Schema.catalogQueries.columns, conn),
      run(Schema.catalogQueries.functions, conn)
    )

  def verify(schema: Schema, conn: Connection): List[SchemaProblem] = schema.verify(catalog(conn))

  /** Applies [[Schema.migrationPlan]] in a transaction, then verifies; throws [[SchemaMismatchException]] when
    * differences remain. Returns the statements it ran.
    */
  def migrate(schema: Schema, conn: Connection): List[String] =
    transaction(conn) {
      val plan = schema.migrationPlan(catalog(conn))
      plan.foreach(s => run(Sql.execute(s), conn))
      val problems = verify(schema, conn)
      if problems.nonEmpty then throw new SchemaMismatchException(problems)
      plan
    }

/** `sql.run(using connection)` */
extension [R](sql: Sql[R]) def run(using conn: Connection): R = Jdbc.run(sql, conn)
