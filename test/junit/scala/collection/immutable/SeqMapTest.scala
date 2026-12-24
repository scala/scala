package scala.collection.immutable

import org.junit.Test
import org.junit.Assert.assertEquals

import scala.collection.mutable

class SeqMapTest {
  private def checkClass(map: SeqMap[_, _], simpleName: String): Unit = {
    assertEquals(simpleName, map.getClass.getSimpleName.stripSuffix("$"))
  }

  @Test
  def applyFromSmallSizeSpecialization(): Unit = {
    checkClass(SeqMap(), "EmptySeqMap")
    checkClass(SeqMap(1 -> 1), "SeqMap1")
    checkClass(SeqMap(1 -> 1, 2 -> 2), "SeqMap2")
    checkClass(SeqMap(1 -> 1, 2 -> 2, 3 -> 3), "SeqMap3")
    checkClass(SeqMap(1 -> 1, 2 -> 2, 3 -> 3, 4 -> 4), "SeqMap4")
    checkClass(SeqMap(1 -> 1, 2 -> 2, 3 -> 3, 4 -> 4, 5 -> 5), "VectorMap")

    // no knownSize
    checkClass(SeqMap.from(List(1 -> 1)), "SeqMap1")
  }

  @Test
  def newBuilderSmallSizeSpecialization(): Unit = {
    type Builder = mutable.Builder[(Int, Int), SeqMap[Int, Int]]
    def build(op: Builder => Builder): SeqMap[Int, Int] =
      op(SeqMap.newBuilder[Int, Int]).result()

    checkClass(build(identity), "EmptySeqMap")
    checkClass(build(_ += 1 -> 1), "SeqMap1")
    checkClass(build(_ += 1 -> 1 += 2 -> 2), "SeqMap2")
    checkClass(build(_ += 1 -> 1 += 2 -> 2 += 3 -> 3), "SeqMap3")
    checkClass(build(_ += 1 -> 1 += 2 -> 2 += 3 -> 3 += 4 -> 4), "SeqMap4")
    checkClass(build(_ += 1 -> 1 += 2 -> 2 += 3 -> 3 += 4 -> 4 += 5 -> 5), "VectorMap")

    // `addAll`
    checkClass(build(_ ++= List(1 -> 1)), "SeqMap1")
  }

  // Differential test of the insertion-ordered immutable SeqMaps against an association vector.
  @Test
  def insertionOrderRandomized(): Unit = {
    type Model = Vector[(Int, String)]
    val impls: List[(String, SeqMap[Int, String])] = List(
      "SeqMap" -> SeqMap.empty, "VectorMap" -> VectorMap.empty, "ListMap" -> ListMap.empty, "TreeSeqMap" -> TreeSeqMap.empty)
    def update(m: Model, k: Int, v: String): Model = m.indexWhere(_._1 == k) match {
      case -1 => m :+ (k -> v)
      case i  => m.updated(i, k -> v)
    }
    for ((name, empty) <- impls; seed <- 0 until 300) {
      val rnd = new scala.util.Random(seed)
      var t = empty
      var r: Model = Vector.empty
      val log = List.newBuilder[String]
      for (_ <- 0 until 60) {
        val k = rnd.nextInt(10)
        val v = "v" + rnd.nextInt(3)
        rnd.nextInt(10) match {
          case 0 | 1 | 2 => log += s"updated($k, $v)"; t = t.updated(k, v); r = update(r, k, v)
          case 3 | 4 => log += s"removed($k)"; t = t.removed(k); r = r.filter(_._1 != k)
          case 5 =>
            val xs = List.fill(rnd.nextInt(5))(rnd.nextInt(10) -> ("c" + rnd.nextInt(2)))
            log += s"concat($xs)"
            t = t ++ xs
            xs.foreach { case (k, v) => r = update(r, k, v) }
          case 6 => if (r.nonEmpty) { log += "tail"; t = t.tail; r = r.tail }
          case 7 => if (r.nonEmpty) { log += "init"; t = t.init; r = r.init }
          case 8 =>
            val (a, b) = (rnd.nextInt(6), rnd.nextInt(6))
            log += s"slice($a, $b)"; t = t.slice(a, b); r = r.slice(a, b)
          case 9 =>
            val n = rnd.nextInt(3)
            log += s"drop($n)"; t = t.drop(n); r = r.drop(n)
        }
        def msg = s"$name seed $seed, after ${log.result().mkString("; ")}"
        assertEquals(msg, r, t.toVector)
        assertEquals(msg, r.map(_._1), t.keys.toVector)
        assertEquals(msg, r.map(_._2), t.values.toVector)
        assertEquals(msg, r.size, t.size)
        assertEquals(msg, r.toMap, t)
        assertEquals(msg, r.headOption, t.headOption)
        assertEquals(msg, r.lastOption, t.lastOption)
        r.foreach { case (k, v) => assertEquals(msg, Some(v), t.get(k)) }
      }
    }
  }
}
