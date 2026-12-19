object Test {
  def withDefault(xs: Long*)(y: Int = 0): Long = xs.sum
  def named(a: Int, xs: Long*): Long = xs.sum
  def generic[T](xs: T*)(y: Int = 0): Seq[T] = xs

  def main(args: Array[String]): Unit = {
    assert(withDefault(10, 0)() == 10L)
    assert(named(xs = 10, a = 1) == 10L)
    assert(generic[Long](10)().map(_ + 1) == List(11L))
  }
}
