// Comparisons between integer and floating point values are exact, so `==` agrees with `##`.
import java.math.BigDecimal

object Test {
  val longs = List(0L, 1L, -1L, 16777216L, 16777217L, -16777217L, Int.MaxValue.toLong, Int.MinValue.toLong,
    (1L << 53) + 1, 1L << 53, -(1L << 53) - 1, Long.MaxValue, Long.MaxValue - 1, Long.MinValue, Long.MinValue + 1)
  val doubles = List(0.0, -0.0, 1.0, -1.0, 0.5, 16777216.0, 16777217.0, 9007199254740992.0, 9.223372036854775807e18, -9.223372036854775807e18,
    9.223372036854774784e18, Double.MaxValue, Double.MinPositiveValue, Double.PositiveInfinity, Double.NegativeInfinity, Double.NaN)

  // The exact ordering: -1, 0, 1, or None if unordered
  def cmp(l: Long, d: Double): Option[Int] =
    if (d.isNaN) None
    else if (d.isInfinite) Some(-math.signum(d).toInt)
    else Some(BigDecimal.valueOf(l).compareTo(new BigDecimal(d)))

  def check(what: String, l: Any, d: Any, expected: Option[Int], results: List[Boolean]): Unit = {
    val ex = expected match {
      case None    => List(false, true, false, false, false, false)
      case Some(c) => List(c == 0, c != 0, c < 0, c <= 0, c > 0, c >= 0)
    }
    if (results != ex.take(results.length)) println(s"$what $l $d: got $results, expected $ex")
  }

  def ops(a: Long, b: Double)  = List(a == b, a != b, a < b, a <= b, a > b, a >= b)
  def ops(a: Long, b: Float)   = List(a == b, a != b, a < b, a <= b, a > b, a >= b)
  def ops(a: Int, b: Float)    = List(a == b, a != b, a < b, a <= b, a > b, a >= b)
  def ops(a: Double, b: Long)  = List(b == a, b != a, a > b, a >= b, a < b, a <= b)
  def ops(a: Float, b: Long)   = List(b == a, b != a, a > b, a >= b, a < b, a <= b)
  def ops(a: Float, b: Int)    = List(b == a, b != a, a > b, a >= b, a < b, a <= b)
  def anyEq(a: Any, b: Any)    = List(a == b, a != b)

  def main(args: Array[String]): Unit = {
    for (l <- longs; d <- doubles) {
      val f = d.toFloat
      val i = l.toInt
      check("Long/Double", l, d, cmp(l, d), ops(l, d))
      check("Double/Long", l, d, cmp(l, d), ops(d, l))
      check("Long/Float", l, f, cmp(l, f), ops(l, f))
      check("Float/Long", l, f, cmp(l, f), ops(f, l))
      check("Int/Float", i, f, cmp(i, f), ops(i, f))
      check("Float/Int", i, f, cmp(i, f), ops(f, i))
      for ((a, b, c) <- List((l, d, cmp(l, d)), (l, f, cmp(l, f)), (i, f, cmp(i, f)))) {
        check("Any", a, b, c, anyEq(a, b))
        if (a == b && a.## != b.##) println(s"hash mismatch: $a $b")
      }
    }

    // Constant folding
    assert(!(16777217 == 16777216f))
    assert(16777217 != 16777216f)
    assert(16777217 > 16777216f)
    assert(16777216f < 16777217)
    assert(!(Long.MaxValue == 9.223372036854775807e18))
    assert(Long.MaxValue < 9.223372036854775807e18)
    assert(!(Long.MaxValue == 9.223372036854775807e18f))
    assert(Long.MinValue == -9.223372036854775807e18)
    assert(!((1L << 53) + 1 == 9007199254740992.0))
    assert(1 == 1.0f)
    assert(!(1 == Float.NaN))
    assert(1L != Double.NaN)
  }
}
