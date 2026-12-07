package plscala.tests

import plscala.*

import java.time.{Instant, LocalDate, LocalDateTime}
import scala.math.BigDecimal.RoundingMode

/** Each expression is compiled to a database function and evaluated on many inputs; the result must equal the result of
  * the same Scala code running on the JVM.
  */
class ExpressionSuite extends PgSuite:

  val ints = List(-1000, -7, -1, 0, 1, 2, 3, 10, 999)
  val nonZero = ints.filter(_ != 0)
  val longs = List(-5000000000L, -3L, 0L, 7L, 123456789012L)
  val doubles = List(-2.5, -1.0, 0.0, 0.1, 1.5, 2.5, 1234.5678)
  val decimals = List(
    "-12.345",
    "0",
    "0.005",
    "1.115",
    "99.995",
    "1234567.891"
  ).map(BigDecimal(_)) // products stay within the 34 digits of Scala's default MathContext
  val strings = List("", "a", "Hello World", "  padded  ", "MiXeD case", "ünïcödé", "it's", "abcabc")
  val dates =
    List(LocalDate.of(2024, 1, 31), LocalDate.of(2023, 2, 28), LocalDate.of(2000, 12, 31), LocalDate.of(1970, 1, 1))

  // The macro expands at each call site; the cast only gives the helper a static type.
  inline def check1[A, R](inline name: String, samples: List[A])(inline f: A => R)(using munit.Location): Unit =
    agree1(dbFunction.named(name)(f).asInstanceOf[PgFunction1[A, R, R]], samples, a => f(a))

  inline def check2[A, B, R](inline name: String, samples: List[(A, B)])(inline f: (A, B) => R)(using
      munit.Location
  ): Unit =
    agree2(dbFunction.named(name)(f).asInstanceOf[PgFunction2[A, B, R, R]], samples, (a, b) => f(a, b))

  inline def checkD[A](inline name: String, samples: List[A])(inline f: A => Double)(using munit.Location): Unit =
    val fn = dbFunction.named(name)(f).asInstanceOf[PgFunction1[A, Double, Double]]
    exec(fn.createDdl)
    samples.foreach(a => assertEqualsDouble(run(fn(a)), f(a), 1e-9, s"${fn.name}($a)"))

  def agree1[A, R](fn: PgFunction1[A, R, R], samples: List[A], f: A => R)(using munit.Location): Unit =
    exec(fn.createDdl)
    samples.foreach(a => assertEquals(run(fn(a)), f(a), s"${fn.name}($a)"))

  def agree2[A, B, R](fn: PgFunction2[A, B, R, R], samples: List[(A, B)], f: (A, B) => R)(using munit.Location): Unit =
    exec(fn.createDdl)
    samples.foreach((a, b) => assertEquals(run(fn(a, b)), f(a, b), s"${fn.name}($a, $b)"))

  def pairs[A](xs: List[A], ys: List[A]): List[(A, A)] = for x <- xs; y <- ys yield (x, y)

  test("Int arithmetic") {
    check2("int_add", pairs(ints, ints))((a: Int, b: Int) => a + b)
    check2("int_sub", pairs(ints, ints))((a: Int, b: Int) => a - b)
    check2("int_mul", pairs(ints, ints))((a: Int, b: Int) => a * b)
    check2("int_div", pairs(ints, nonZero))((a: Int, b: Int) => a / b)
    check2("int_rem", pairs(ints, nonZero))((a: Int, b: Int) => a % b)
    check2("int_floordiv", pairs(ints, nonZero))((a: Int, b: Int) => math.floorDiv(a, b))
    check2("int_floormod", pairs(ints, nonZero))((a: Int, b: Int) => math.floorMod(a, b))
    check2("int_max", pairs(ints, ints))((a: Int, b: Int) => a max b)
    check2("int_min", pairs(ints, ints))((a: Int, b: Int) => math.min(a, b))
    check1("int_neg_abs", ints)((a: Int) => (-a, a.abs, math.abs(a), a.sign))
    check2("int_bits", pairs(ints, ints))((a: Int, b: Int) => (a & b, a | b, a ^ b, a << 2, a >> 1))
    check2("int_compare", pairs(ints, ints))((a: Int, b: Int) => (a == b, a != b, a < b, a <= b, a > b, a >= b))
    check1("int_widen", ints)((a: Int) => (a.toLong * 3000000000L, a.toDouble / 4))
  }

  test("Long arithmetic") {
    check2("long_ops", pairs(longs, longs.filter(_ != 0)))((a: Long, b: Long) => (a + b, a - b, a / b, a % b, a max b))
  }

  test("Double arithmetic") {
    checkD("dbl_add", doubles)((a: Double) => a + 1.25)
    checkD("dbl_mul", doubles)((a: Double) => a * a - 3)
    checkD("dbl_div", doubles)((a: Double) => a / 3)
    checkD("dbl_sqrt", doubles)((a: Double) => math.sqrt(math.abs(a)))
    checkD("dbl_pow", doubles)((a: Double) => math.pow(a, 3))
    checkD("dbl_floor_ceil", doubles)((a: Double) => math.floor(a) + math.ceil(a) * 10)
    check1("dbl_round", doubles)((a: Double) => math.round(a))
    check1("dbl_to_int", doubles)((a: Double) => a.toInt)
  }

  test("BigDecimal arithmetic and rounding") {
    check2("dec_ops", pairs(decimals, decimals))((a: BigDecimal, b: BigDecimal) =>
      (a + b, a - b, a * b, a max b, a < b)
    )
    check1("dec_round", decimals)((a: BigDecimal) => (a.setScale(2, RoundingMode.HALF_UP), a.abs, a.toLong))
  }

  test("String functions") {
    check1("str_basic", strings)((s: String) => (s.length, s.toUpperCase, s.toLowerCase, s.trim, s.isEmpty, s.nonEmpty))
    check1("str_slices", strings)((s: String) => (s.take(3), s.drop(2), s.takeRight(2), s.dropRight(2), s.reverse))
    check2("str_search", pairs(strings, List("a", "", "ab", " ")))((s: String, p: String) =>
      (s.startsWith(p), s.endsWith(p), s.contains(p), s.indexOf(p))
    )
    check1("str_transform", strings)((s: String) => (s.replace("a", "xy"), s * 2, s.capitalize, s + "!" + s.length))
    check1("str_substring", strings.filter(_.length >= 3))((s: String) => (s.substring(1), s.substring(1, 3)))
    check2("str_interp", pairs(strings, List("x")))((s: String, t: String) => s"[$s|$t|${s.length}]")
  }

  test("Boolean logic") {
    val bools = List(true, false)
    check2("bool_ops", pairs(bools, bools))((a: Boolean, b: Boolean) => (a && b, a || b, !a, a ^ b, a == b))
  }

  test("Option operations") {
    val opts = List(None, Some(-3), Some(0), Some(3), Some(10))
    check1("opt_ops", opts)((o: Option[Int]) => (o.getOrElse(0), o.map(_ + 1), o.isDefined, o.isEmpty, o.contains(3)))
    check1("opt_more", opts)((o: Option[Int]) => (o.exists(_ > 2), o.forall(_ > 2), o.fold(-1)(_ * 2), o.filter(_ > 0)))
    check2("opt_eq", pairs(opts, opts))((a: Option[Int], b: Option[Int]) => (a == b, a != b, a.orElse(b)))
  }

  test("conditionals") {
    check1("cond_if", ints)((a: Int) => if a > 5 then "big" else if a < 0 then "neg" else "small")
    check1("cond_match", ints)((a: Int) =>
      a match
        case 0 => 100
        case 1 | 2 => 200
        case x if x < 0 => -x
        case x => x * 2
    )
    check1("cond_opt_match", List(None, Some(1), Some(5)))((o: Option[Int]) =>
      o match
        case Some(x) if x > 2 => s"big $x"
        case Some(x) => s"small $x"
        case None => "none"
    )
  }

  test("dates and times") {
    check2("date_plus", pairs(dates, dates).map((d, _) => (d, 1L)).distinct)((d: LocalDate, n: Long) =>
      (d.plusDays(n), d.minusDays(n * 40), d.plusMonths(n), d.plusYears(n), d.plusWeeks(n))
    )
    check1("date_fields", dates)((d: LocalDate) =>
      (d.getYear, d.getMonthValue, d.getDayOfMonth, d.getDayOfYear, d.toEpochDay)
    )
    check2("date_compare", pairs(dates, dates))((a: LocalDate, b: LocalDate) =>
      (a.isBefore(b), a.isAfter(b), a.isEqual(b), a == b)
    )
    val times = dates.map(_.atTime(13, 45, 30))
    check1("datetime_ops", times)((t: LocalDateTime) =>
      (t.plusHours(12), t.minusMinutes(90), t.toLocalDate, t.getHour, t.getMinute, t.getSecond)
    )
    val instants = List(Instant.parse("2024-01-31T10:15:30Z"), Instant.parse("1970-01-01T00:00:00Z"))
    check1("instant_ops", instants)((i: Instant) => (i.plusSeconds(90), i.getEpochSecond, i.toEpochMilli))
  }

  test("more math functions") {
    val positives = List(0.5, 1.0, 2.0, 10.0, 1234.5678)
    checkD("math_more", positives)((a: Double) => math.cbrt(a) + math.exp(a / 1000) + math.log(a) + math.log10(a))
    checkD("math_trig", doubles)((a: Double) => math.sin(a) + math.cos(a) + math.atan(a) + math.toRadians(a))
    check1("math_signum", doubles)((a: Double) => (math.signum(a), math.abs(a), math.max(a, 1.0), math.min(a, 1.0)))
  }

  test("more string functions") {
    check1("str_more", strings)((s: String) => (s.isBlank, s.strip, s.equalsIgnoreCase("hello world"), s.repeat(2)))
    check1("str_regex", strings)((s: String) =>
      (s.matches("[a-z ]+"), s.replaceAll("[aeiou]", "_"), s.replaceFirst("a", "A"))
    )
    check1("str_parse", List("1", "-42", "007"))((s: String) => (s.toInt, s.toLong, s.toDouble))
  }

  test("more option functions") {
    val opts = List(None, Some(-3), Some(0), Some(3))
    check1("opt_extra", opts)((o: Option[Int]) =>
      (o.flatMap(x => if x > 0 then Some(x * 10) else None), o.filterNot(_ > 0), o.orElse(Some(99)))
    )
  }

  test("date factories") {
    check2("date_of", List((2024, 2), (1999, 12)))((y: Int, m: Int) => LocalDate.of(y, m, 1))
    check1("instant_of", List(0L, 1700000000L))((s: Long) => Instant.ofEpochSecond(s))
    check1("instant_millis", List(0L, 1700000000123L))((ms: Long) => Instant.ofEpochMilli(ms))
  }
