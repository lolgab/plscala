package plscala

import scala.deriving.Mirror

/** A column the integrations must read: its kind and whether it may be `NULL`. */
final case class Column(kind: ScalarKind, nullable: Boolean)

/** How to assemble a Scala value from the raw column values of one row. */
enum RowPlan:
  /** Column `index` (0-based). When `nullable` the result is an `Option`. `fromDb` converts the raw value of a
    * [[Mapped]] type; it is `null` when no conversion is needed.
    */
  case Value(index: Int, nullable: Boolean, fromDb: (Any => Any) | Null)

  /** A case class or tuple. */
  case Product(mirror: Mirror.Product, fields: IArray[RowPlan])

  /** A tuple or named tuple (any arity). */
  case Tuple(fields: IArray[RowPlan])

  /** Applies `f` to the value decoded by `inner`. */
  case Transform(inner: RowPlan, f: Any => Any)

  /** An optional case class or tuple, present when the boolean column `flagIndex` is true. */
  case OptionalRow(flagIndex: Int, inner: RowPlan)

  /** The unit value; reads nothing. */
  case UnitValue

/** Decodes a row made of `columns` into an `A`. */
final case class RowCodec[A](columns: IArray[Column], plan: RowPlan):

  /** `values(i)` is the raw value of `columns(i)`, `null` for SQL `NULL`. */
  def decode(values: IArray[Any]): A = RowCodec.run(plan, values).asInstanceOf[A]

  def map[B](f: A => B): RowCodec[B] =
    RowCodec(columns, RowPlan.Transform(plan, f.asInstanceOf[Any => Any]))

object RowCodec:
  val unit: RowCodec[Unit] = RowCodec(IArray.empty, RowPlan.UnitValue)

  def single[A](kind: ScalarKind, nullable: Boolean = false): RowCodec[A] =
    RowCodec(IArray(Column(kind, nullable)), RowPlan.Value(0, nullable, null))

  private def run(plan: RowPlan, values: IArray[Any]): Any = plan match
    case RowPlan.Value(index, nullable, fromDb) =>
      val raw = values(index)
      if nullable then
        if raw == null then None
        else Some(if fromDb == null then raw else fromDb.nn(raw))
      else if raw == null then
        throw new NullPointerException(
          s"Column ${index + 1} is NULL but the Scala type is not an Option. Use Option[...] or headOption if the value can be missing."
        )
      else if fromDb == null then raw
      else fromDb.nn(raw)
    case RowPlan.Product(mirror, fields) =>
      val arr = new Array[Object](fields.length)
      var i = 0
      while i < fields.length do
        arr(i) = run(fields(i), values).asInstanceOf[Object]
        i += 1
      mirror.fromProduct(Tuple.fromArray(arr))
    case RowPlan.Transform(inner, f) => f(run(inner, values))
    case RowPlan.Tuple(fields) =>
      val arr = new Array[Object](fields.length)
      var i = 0
      while i < fields.length do
        arr(i) = run(fields(i), values).asInstanceOf[Object]
        i += 1
      scala.Tuple.fromArray(arr)
    case RowPlan.OptionalRow(flagIndex, inner) =>
      values(flagIndex) match
        case true => Some(run(inner, values))
        case _ => None
    case RowPlan.UnitValue => ()
