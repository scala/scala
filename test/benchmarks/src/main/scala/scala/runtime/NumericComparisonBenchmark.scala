package scala.runtime

import java.util.concurrent.TimeUnit

import org.openjdk.jmh.annotations._

import scala.collection.immutable.HashMap
import scala.util.Random

/** Comparisons between integer and floating point values. The `rounded` variants spell out
 *  the comparison that rounds the integer, `exact` ones use the operator as compiled.
 */
@BenchmarkMode(Array(Mode.AverageTime))
@Fork(2)
@Threads(1)
@Warmup(iterations = 10)
@Measurement(iterations = 10)
@OutputTimeUnit(TimeUnit.NANOSECONDS)
@State(Scope.Benchmark)
class NumericComparisonBenchmark {
  final val N = 4096

  /** `equal`: the operands are equal numbers. `distinct`: they differ. */
  @Param(Array("equal", "distinct"))
  var data: String = _

  var ints: Array[Int] = _
  var floats: Array[Float] = _
  var longs: Array[Long] = _
  var doubles: Array[Double] = _

  var anyInts: Array[Any] = _
  var anyInts2: Array[Any] = _
  var anyLongs: Array[Any] = _
  var anyDoubles: Array[Any] = _
  var anyDoubles2: Array[Any] = _
  var doubleKeyMap: HashMap[Any, Int] = _

  @Setup def setup(): Unit = {
    val r = new Random(42)
    ints = Array.fill(N)(r.nextInt(1 << 20))
    longs = Array.fill(N)(r.nextInt(1 << 20).toLong)
    if (data == "equal") {
      floats = ints.map(_.toFloat)
      doubles = longs.map(_.toDouble)
    } else {
      floats = ints.map(_ + 0.5f)
      doubles = longs.map(_ + 0.5)
    }
    anyInts = ints.map(x => x: Any)
    anyInts2 = (if (data == "equal") ints else ints.map(_ + 1)).map(x => x: Any)
    anyLongs = longs.map(x => x: Any)
    anyDoubles = doubles.map(x => x: Any)
    anyDoubles2 = (if (data == "equal") doubles else doubles.map(_ + 1)).map(x => x: Any)
    doubleKeyMap = HashMap.from(longs.iterator.map(l => (l.toDouble: Any) -> 1))
  }

  @Benchmark def intFloatEqRounded: Int = {
    var i, n = 0
    while (i < N) { if (ints(i).toFloat == floats(i)) n += 1; i += 1 }
    n
  }
  @Benchmark def intFloatEqExact: Int = {
    var i, n = 0
    while (i < N) { if (ints(i) == floats(i)) n += 1; i += 1 }
    n
  }
  @Benchmark def intFloatLtRounded: Int = {
    var i, n = 0
    while (i < N) { if (ints(i).toFloat < floats(i)) n += 1; i += 1 }
    n
  }
  @Benchmark def intFloatLtExact: Int = {
    var i, n = 0
    while (i < N) { if (ints(i) < floats(i)) n += 1; i += 1 }
    n
  }

  @Benchmark def longDoubleEqRounded: Int = {
    var i, n = 0
    while (i < N) { if (longs(i).toDouble == doubles(i)) n += 1; i += 1 }
    n
  }
  @Benchmark def longDoubleEqExact: Int = {
    var i, n = 0
    while (i < N) { if (longs(i) == doubles(i)) n += 1; i += 1 }
    n
  }
  @Benchmark def longDoubleLtRounded: Int = {
    var i, n = 0
    while (i < N) { if (longs(i).toDouble < doubles(i)) n += 1; i += 1 }
    n
  }
  @Benchmark def longDoubleLtExact: Int = {
    var i, n = 0
    while (i < N) { if (longs(i) < doubles(i)) n += 1; i += 1 }
    n
  }

  // Boxed `==`, its cost comes from the library's `BoxesRunTime`
  @Benchmark def boxedIntInt: Int = {
    var i, n = 0
    while (i < N) { if (anyInts(i) == anyInts2(i)) n += 1; i += 1 }
    n
  }
  @Benchmark def boxedDoubleDouble: Int = {
    var i, n = 0
    while (i < N) { if (anyDoubles(i) == anyDoubles2(i)) n += 1; i += 1 }
    n
  }
  @Benchmark def boxedLongDouble: Int = {
    var i, n = 0
    while (i < N) { if (anyLongs(i) == anyDoubles(i)) n += 1; i += 1 }
    n
  }
  @Benchmark def hashMapDoubleKeys: Int = {
    var i, n = 0
    while (i < N) { if (doubleKeyMap.contains(anyDoubles(i))) n += 1; i += 1 }
    n
  }
}
