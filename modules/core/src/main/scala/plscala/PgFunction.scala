package plscala

import scala.annotation.compileTimeOnly

/** A PostgreSQL function written in Scala with [[dbFunction]].
  *
  * Install it with [[createDdl]] (or a [[Schema]] migration). Then:
  *   - `f(args)` builds a [[Sql]] statement that calls it from the client;
  *   - `f.call(args)` calls it inside `db { ... }` and other `dbFunction { ... }` bodies.
  *
  * `C` is the client-side result: `List[A]` for functions returning `Query[A]`, otherwise the Scala result type.
  */
sealed abstract class PgFunction[R](
    val info: PgFunction.Info,
    encoders: IArray[Any => Param],
    result: Fragment => Sql[R]
):
  /** The SQL name, as a singleton type, so that other macros can call this function. */
  type Name <: String

  def name: String = info.name
  def qualifiedName: String = info.qualifiedName
  def createDdl: String = info.createDdl
  def dropDdl: String = info.dropDdl

  protected def invoke(args: Array[Any]): Sql[R] =
    val params = IArray.tabulate(args.length)(i => encoders(i)(args(i)))
    result(Fragment(info.callFragmentParts, params))

  override def toString: String = s"PgFunction(${info.qualifiedName})"

object PgFunction:
  enum CallStyle:
    /** `SELECT f(...)`: one scalar value. */
    case Scalar

    /** `SELECT 1 FROM f(...)`: a function returning `void`. */
    case Void

    /** `SELECT * FROM f(...)`: a function returning `TABLE(...)`. */
    case Table

  /** Everything needed to install, verify and call the function. */
  final case class Info(
      schema: Option[String],
      name: String,
      argNames: List[String],
      argKinds: List[ScalarKind],
      /** The `RETURNS` clause, for example `int8`, `void` or `TABLE("_r1" int8, "_r2" text)`. */
      returns: String,
      /** `pg_get_function_result` of the installed function, used to detect signature changes. */
      returnsFormatted: String,
      language: String,
      volatility: String,
      /** The function body, exactly as stored in `pg_proc.prosrc`. */
      body: String,
      callStyle: CallStyle
  ):
    def qualifiedName: String = SqlIdent.qualified(schema, name)

    /** Argument types as `pg_catalog.oidvectortypes` prints them. */
    def identityArgs: String = argKinds.map(_.formatTypeName).mkString(", ")

    def createDdl: String =
      val args = argNames.zip(argKinds).map((n, k) => s"$n ${k.sqlName}").mkString(", ")
      val tag = dollarTag(body)
      s"CREATE OR REPLACE FUNCTION $qualifiedName($args)\nRETURNS $returns\nLANGUAGE $language\n$volatility\nAS $tag$body$tag"

    def dropDdl: String =
      s"DROP FUNCTION IF EXISTS $qualifiedName(${argKinds.map(_.sqlName).mkString(", ")})"

    private[plscala] def callFragmentParts: IArray[String] =
      val (prefix, suffix) = callStyle match
        case CallStyle.Scalar => (s"SELECT $qualifiedName(", ")")
        case CallStyle.Void => (s"SELECT 1 FROM $qualifiedName(", ")")
        case CallStyle.Table => (s"SELECT * FROM $qualifiedName(", ")")
      if argKinds.isEmpty then IArray(prefix + suffix)
      else
        val middle = argKinds.init.map(k => s"::${k.sqlName}, ")
        IArray.from((prefix :: middle) :+ s"::${argKinds.last.sqlName}$suffix")

  private def dollarTag(body: String): String =
    Iterator.from(0).map(i => if i == 0 then "$plscala$" else s"$$plscala$i$$").find(t => !body.contains(t)).get

final class PgFunction0[R, C](info: PgFunction.Info, encoders: IArray[Any => Param], result: Fragment => Sql[C])
    extends PgFunction[C](info, encoders, result):
  def apply(): Sql[C] = invoke(Array[Any]())

  @compileTimeOnly(
    "call(...) can only be used inside db { ... } or dbFunction { ... }; use apply(...) to build a client statement"
  )
  def call(): R = throw new NotImplementedError

final class PgFunction1[A1, R, C](info: PgFunction.Info, encoders: IArray[Any => Param], result: Fragment => Sql[C])
    extends PgFunction[C](info, encoders, result):
  def apply(a1: A1): Sql[C] = invoke(Array[Any](a1))

  @compileTimeOnly(
    "call(...) can only be used inside db { ... } or dbFunction { ... }; use apply(...) to build a client statement"
  )
  def call(a1: A1): R = throw new NotImplementedError

final class PgFunction2[A1, A2, R, C](info: PgFunction.Info, encoders: IArray[Any => Param], result: Fragment => Sql[C])
    extends PgFunction[C](info, encoders, result):
  def apply(a1: A1, a2: A2): Sql[C] = invoke(Array[Any](a1, a2))

  @compileTimeOnly(
    "call(...) can only be used inside db { ... } or dbFunction { ... }; use apply(...) to build a client statement"
  )
  def call(a1: A1, a2: A2): R = throw new NotImplementedError

final class PgFunction3[A1, A2, A3, R, C](
    info: PgFunction.Info,
    encoders: IArray[Any => Param],
    result: Fragment => Sql[C]
) extends PgFunction[C](info, encoders, result):
  def apply(a1: A1, a2: A2, a3: A3): Sql[C] = invoke(Array[Any](a1, a2, a3))

  @compileTimeOnly(
    "call(...) can only be used inside db { ... } or dbFunction { ... }; use apply(...) to build a client statement"
  )
  def call(a1: A1, a2: A2, a3: A3): R = throw new NotImplementedError

final class PgFunction4[A1, A2, A3, A4, R, C](
    info: PgFunction.Info,
    encoders: IArray[Any => Param],
    result: Fragment => Sql[C]
) extends PgFunction[C](info, encoders, result):
  def apply(a1: A1, a2: A2, a3: A3, a4: A4): Sql[C] = invoke(Array[Any](a1, a2, a3, a4))

  @compileTimeOnly(
    "call(...) can only be used inside db { ... } or dbFunction { ... }; use apply(...) to build a client statement"
  )
  def call(a1: A1, a2: A2, a3: A3, a4: A4): R = throw new NotImplementedError

final class PgFunction5[A1, A2, A3, A4, A5, R, C](
    info: PgFunction.Info,
    encoders: IArray[Any => Param],
    result: Fragment => Sql[C]
) extends PgFunction[C](info, encoders, result):
  def apply(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5): Sql[C] = invoke(Array[Any](a1, a2, a3, a4, a5))

  @compileTimeOnly(
    "call(...) can only be used inside db { ... } or dbFunction { ... }; use apply(...) to build a client statement"
  )
  def call(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5): R = throw new NotImplementedError

final class PgFunction6[A1, A2, A3, A4, A5, A6, R, C](
    info: PgFunction.Info,
    encoders: IArray[Any => Param],
    result: Fragment => Sql[C]
) extends PgFunction[C](info, encoders, result):
  def apply(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5, a6: A6): Sql[C] = invoke(Array[Any](a1, a2, a3, a4, a5, a6))

  @compileTimeOnly(
    "call(...) can only be used inside db { ... } or dbFunction { ... }; use apply(...) to build a client statement"
  )
  def call(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5, a6: A6): R = throw new NotImplementedError

final class PgFunction7[A1, A2, A3, A4, A5, A6, A7, R, C](
    info: PgFunction.Info,
    encoders: IArray[Any => Param],
    result: Fragment => Sql[C]
) extends PgFunction[C](info, encoders, result):
  def apply(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5, a6: A6, a7: A7): Sql[C] =
    invoke(Array[Any](a1, a2, a3, a4, a5, a6, a7))

  @compileTimeOnly(
    "call(...) can only be used inside db { ... } or dbFunction { ... }; use apply(...) to build a client statement"
  )
  def call(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5, a6: A6, a7: A7): R = throw new NotImplementedError

final class PgFunction8[A1, A2, A3, A4, A5, A6, A7, A8, R, C](
    info: PgFunction.Info,
    encoders: IArray[Any => Param],
    result: Fragment => Sql[C]
) extends PgFunction[C](info, encoders, result):
  def apply(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5, a6: A6, a7: A7, a8: A8): Sql[C] =
    invoke(Array[Any](a1, a2, a3, a4, a5, a6, a7, a8))

  @compileTimeOnly(
    "call(...) can only be used inside db { ... } or dbFunction { ... }; use apply(...) to build a client statement"
  )
  def call(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5, a6: A6, a7: A7, a8: A8): R = throw new NotImplementedError

final class PgFunction9[A1, A2, A3, A4, A5, A6, A7, A8, A9, R, C](
    info: PgFunction.Info,
    encoders: IArray[Any => Param],
    result: Fragment => Sql[C]
) extends PgFunction[C](info, encoders, result):
  def apply(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5, a6: A6, a7: A7, a8: A8, a9: A9): Sql[C] =
    invoke(Array[Any](a1, a2, a3, a4, a5, a6, a7, a8, a9))

  @compileTimeOnly(
    "call(...) can only be used inside db { ... } or dbFunction { ... }; use apply(...) to build a client statement"
  )
  def call(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5, a6: A6, a7: A7, a8: A8, a9: A9): R = throw new NotImplementedError

final class PgFunction10[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, R, C](
    info: PgFunction.Info,
    encoders: IArray[Any => Param],
    result: Fragment => Sql[C]
) extends PgFunction[C](info, encoders, result):
  def apply(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5, a6: A6, a7: A7, a8: A8, a9: A9, a10: A10): Sql[C] =
    invoke(Array[Any](a1, a2, a3, a4, a5, a6, a7, a8, a9, a10))

  @compileTimeOnly(
    "call(...) can only be used inside db { ... } or dbFunction { ... }; use apply(...) to build a client statement"
  )
  def call(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5, a6: A6, a7: A7, a8: A8, a9: A9, a10: A10): R =
    throw new NotImplementedError

final class PgFunction11[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, R, C](
    info: PgFunction.Info,
    encoders: IArray[Any => Param],
    result: Fragment => Sql[C]
) extends PgFunction[C](info, encoders, result):
  def apply(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5, a6: A6, a7: A7, a8: A8, a9: A9, a10: A10, a11: A11): Sql[C] =
    invoke(Array[Any](a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11))

  @compileTimeOnly(
    "call(...) can only be used inside db { ... } or dbFunction { ... }; use apply(...) to build a client statement"
  )
  def call(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5, a6: A6, a7: A7, a8: A8, a9: A9, a10: A10, a11: A11): R =
    throw new NotImplementedError

final class PgFunction12[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, R, C](
    info: PgFunction.Info,
    encoders: IArray[Any => Param],
    result: Fragment => Sql[C]
) extends PgFunction[C](info, encoders, result):
  def apply(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5, a6: A6, a7: A7, a8: A8, a9: A9, a10: A10, a11: A11, a12: A12)
      : Sql[C] = invoke(Array[Any](a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12))

  @compileTimeOnly(
    "call(...) can only be used inside db { ... } or dbFunction { ... }; use apply(...) to build a client statement"
  )
  def call(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5, a6: A6, a7: A7, a8: A8, a9: A9, a10: A10, a11: A11, a12: A12): R =
    throw new NotImplementedError
