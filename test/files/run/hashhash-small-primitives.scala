// `##` on a Char, Byte or Short receiver must be an Int wherever the result
// is boxed or converted to a string, not only where it is used at type Int.
object Test {
  def report(label: String, hashToString: String, concat: String, boxed: Any): Unit = {
    println(s"-- $label")
    println(s"##.toString         $hashToString")
    println(s"\"\" + ##             $concat")
    println(s"(## : Any).getClass ${boxed.getClass.getName}")
    println(s"isInstanceOf[Int]   ${boxed.isInstanceOf[Int]}")
  }

  def main(args: Array[String]): Unit = {
    val c: Char = 'a'
    val b: Byte = 3
    val s: Short = 4
    val i: Int = 5
    report("Char 'a'", c.##.toString, "" + c.##, c.##)
    report("Byte 3", b.##.toString, "" + b.##, b.##)
    report("Short 4", s.##.toString, "" + s.##, s.##)
    report("Int 5 (control)", i.##.toString, "" + i.##, i.##)
  }
}
