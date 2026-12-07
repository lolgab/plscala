package plscala

import java.time.{Instant, OffsetDateTime, ZoneOffset}
import scala.compiletime.{constValue, erasedValue, summonInline}
import scala.deriving.Mirror

/** Stores values of a custom Scala type `A` in a column of a supported type `B`.
  *
  * `B` must be a supported scalar (Int, Long, String, UUID, java.time types, ...), or an opaque type over one. The type
  * parameter `B` is read by the macros at compile time, so the instance must be declared with both type arguments:
  *
  * {{{
  * final case class Email(value: String)
  * given Mapped[Email, String] = Mapped(Email(_), _.value)
  * }}}
  *
  * Opaque types over supported types need no instance: they are stored as their underlying type.
  */
trait Mapped[A, B]:
  def to(a: A): B
  def from(b: B): A

object Mapped:
  def apply[A, B](fromDb: B => A, toDb: A => B): Mapped[A, B] =
    new Mapped[A, B]:
      def to(a: A): B = toDb(a)
      def from(b: B): A = fromDb(b)

  /** `java.time.Instant` is stored as `timestamptz`. */
  given instant: Mapped[Instant, OffsetDateTime] =
    Mapped(_.toInstant, _.atOffset(ZoneOffset.UTC))

  /** Stores a Scala 3 `enum` whose cases have no parameters as `text`, using the case name. */
  inline def enumByName[E](using m: Mirror.SumOf[E]): Mapped[E, String] =
    val values = enumValues[m.MirroredElemTypes, E]
    val labels = enumLabels[m.MirroredElemLabels]
    val byName = labels.zip(values).toMap
    Mapped(
      name =>
        byName.getOrElse(
          name,
          throw new IllegalArgumentException(s"Unknown value '$name' for enum with cases ${labels.mkString(", ")}")
        ),
      e => labels(m.ordinal(e))
    )

  private inline def enumValues[T <: Tuple, E]: List[E] =
    inline erasedValue[T] match
      case _: EmptyTuple => Nil
      case _: (h *: t) => summonInline[ValueOf[h]].value.asInstanceOf[E] :: enumValues[t, E]

  private inline def enumLabels[T <: Tuple]: List[String] =
    inline erasedValue[T] match
      case _: EmptyTuple => Nil
      case _: (h *: t) => constValue[h].asInstanceOf[String] :: enumLabels[t]
