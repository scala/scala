import java.util.EnumSet
import java.util.concurrent.TimeUnit.{MINUTES, SECONDS}
import scala.annotation.varargs

object S {
  @varargs def s[B <: CharSequence](bs: B*): Int = bs.length
}

object Test {
  def t(label: String)(f: => Any): Unit =
    try println(s"$label: $f")
    catch { case e: ClassCastException => println(s"$label: $e") }

  def viaTypeParam[T <: CharSequence](c: C[T]) = c.bounded()

  def main(args: Array[String]): Unit = {
    val sb = new java.lang.StringBuilder("b")
    t("bounded()")(V.bounded())
    t("bounded[Nothing]()")(V.bounded[Nothing]())
    t("bounded(null)")(V.bounded(null))
    t("bounded(Nil: _*)")(V.bounded(Nil: _*))
    t("bounded(Seq(): _*)")(V.bounded(Seq(): _*))
    t("bounded(Seq.empty[String]: _*)")(V.bounded(Seq.empty[String]: _*))
    t("bounded(\"a\", sb)")(V.bounded("a", sb))
    t("bounded(Seq(\"a\", sb): _*)")(V.bounded(Seq("a", sb): _*))
    t("intersection(\"s\")")(V.intersection("s"))
    t("intersection(\"s\", Nil: _*)")(V.intersection("s", Nil: _*))
    t("intersection(\"s\", 1, 2)")(V.intersection("s", Int.box(1), Int.box(2)))
    t("unbounded()")(V.unbounded())
    t("unbounded(Nil: _*)")(V.unbounded(Nil: _*))
    t("primitive()")(V.primitive())
    t("primitive(Nil: _*)")(V.primitive(Nil: _*))
    t("list()")(V.list())
    t("list(Nil: _*)")(V.list(Nil: _*))
    t("enumeration()")(V.enumeration())
    t("enumeration(Nil: _*)")(V.enumeration(Nil: _*))
    t("enumeration(SECONDS)")(V.enumeration(SECONDS))
    t("enumeration(Seq(SECONDS): _*)")(V.enumeration(Seq(SECONDS): _*))
    t("EnumSet.of(SECONDS, Nil: _*)")(EnumSet.of(SECONDS, Nil: _*))
    t("EnumSet.of(SECONDS, Seq(): _*)")(EnumSet.of(SECONDS, Seq(): _*))
    t("EnumSet.of(SECONDS, Seq(MINUTES): _*)")(EnumSet.of(SECONDS, Seq(MINUTES): _*))
    t("new C[String].bounded()")(new C[String].bounded())
    t("new C[Nothing].bounded()")(new C[Nothing].bounded())
    t("new C[Nothing].bounded(Nil: _*)")(new C[Nothing].bounded(Nil: _*))
    t("viaTypeParam")(viaTypeParam(new C[String]))
    t("S.s()")(S.s())
    t("V.callScala")(V.callScala())
  }
}
