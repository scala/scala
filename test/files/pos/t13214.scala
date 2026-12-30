import scala.language.implicitConversions
object Repro {
  class Key[A] { def apply(): A = ??? }
  implicit def read[A](key: Key[A]): A = ???
  implicit def asC(i: Int): C = ???
  implicit def asD(i: Int): D = ???
  class C { def apply(r: Range): C = ??? }
  class D { def apply(r: Range): D = ??? }
  def test(key: Key[Vector[C]], i: Int, r: Range): C = key(i)(r)
}
