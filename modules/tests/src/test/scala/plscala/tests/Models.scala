package plscala.tests

import plscala.*

import java.time.{Instant, LocalDate, LocalDateTime, LocalTime, OffsetDateTime}
import java.util.UUID

final case class Account(@primaryKey id: Long, owner: String, balance: BigDecimal, email: Option[String])

@tableName("transfers")
final case class Transfer(
    @primaryKey @generated id: Long,
    @columnName("from_account") from: Long,
    @columnName("to_account") to: Long,
    amount: BigDecimal,
    note: Option[String]
)

object Ids:
  opaque type UserId = Long
  object UserId:
    def apply(l: Long): UserId = l
  extension (u: UserId) inline def value: Long = u

import Ids.UserId

final case class Email(value: String)
object Email:
  given Mapped[Email, String] = Mapped(Email(_), _.value)

enum Status:
  case Active, Suspended

object Status:
  given Mapped[Status, String] = Mapped.enumByName[Status]

final case class User(@primaryKey id: UserId, email: Email, status: Status, createdAt: Instant)

final case class AllTypes(
    @primaryKey id: Int,
    s: Short,
    l: Long,
    f: Float,
    d: Double,
    n: BigDecimal,
    b: Boolean,
    t: String,
    u: UUID,
    date: LocalDate,
    time: LocalTime,
    ts: LocalDateTime,
    tstz: OffsetDateTime,
    bytes: Array[Byte],
    instant: Instant,
    optInt: Option[Int],
    optText: Option[String],
    user: UserId,
    email: Email,
    optEmail: Option[Email],
    status: Status
)

/** Test data shared by the suites. */
object Data:
  val accounts: List[Account] = List(
    Account(1, "alice", BigDecimal("100.50"), Some("alice@example.com")),
    Account(2, "bob", BigDecimal("20.00"), None),
    Account(3, "carol", BigDecimal("0"), Some("carol@example.com")),
    Account(4, "dave", BigDecimal("75.25"), None),
    Account(5, "alice", BigDecimal("5.00"), Some("alice2@example.com"))
  )

  val transfers: List[Transfer] = List(
    Transfer(0, 1, 2, BigDecimal("10.00"), Some("rent")),
    Transfer(0, 1, 3, BigDecimal("5.50"), None),
    Transfer(0, 2, 1, BigDecimal("1.00"), Some("coffee")),
    Transfer(0, 4, 1, BigDecimal("30.00"), None),
    Transfer(0, 4, 2, BigDecimal("2.25"), Some("snack"))
  )

  val schema: Schema = Schema(tableDef[Account], tableDef[Transfer], tableDef[User], tableDef[AllTypes])
