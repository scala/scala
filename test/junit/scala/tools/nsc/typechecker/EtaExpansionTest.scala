package scala.tools.nsc.typechecker

import org.junit.Assert.assertEquals
import org.junit.Test

import scala.tools.reflect.ToolBoxError
import scala.tools.testkit.RunTesting

class EtaExpansionTest extends RunTesting {

  private val defs =
    """|class C { def m(i: Int)(j: Int) = i + j }
       |object C extends C
       |object M { var n = 0; lazy val l = { n += 1; 1 } }
       |object Q { var n = 0; lazy val l = c(); def c() = { n += 1; List(1, 2) } }
       |def g(i: Int)(j: Int) = i + j
       |def g3(i: Int)(j: Int)(k: Int) = i + j + k
       |def poly[T](i: Int)(j: T) = j
       |def byName(i: => Int)(j: Int) = i + j
       |def varargs(is: Int*)(j: Int) = is.sum + j
       |def varargs2(is: Int*)(js: Int*)(k: Int) = is.sum + js.sum + k
       |def mixedVarargs(i: Int, j: Int, ks: Int*)(l: Int) = i + j + ks.sum + l
       |def byNameVarargs(i: => Int, js: Int*)(k: Int) = i + js.sum + k
       |def polyVarargs[T](ts: T*)(i: Int) = ts(i)
       |def dflt(i: Int, k: Int = 3)(j: Int) = i + j + k
       |val x = 1
       |""".stripMargin

  /** The value of the code, or the last line of the compiler's error. */
  private def run(code: String): Any =
    try runner.run[Any](defs + code)
    catch { case e: ToolBoxError => e.getMessage.linesIterator.toList.last }

  @Test
  def blockWithVal(): Unit = {
    def load() = run("val f = g({ val t = 1; t }) _; f(2)")
    assertEquals("key not found: value t", load())
  }

  @Test
  def blockWithValExpectedFunction(): Unit = {
    def load() = run("val f: Int => Int = g({ val t = 1; t }); f(2)")
    assertEquals("key not found: value t", load())
  }

  @Test
  def blockWithValExpectedSam(): Unit = {
    def load() = run("trait S { def a(i: Int): Int }; val f: S = g({ val t = 1; t }); f.a(2)")
    assertEquals("key not found: value t", load())
  }

  @Test
  def blockWithValExpectedPartialFunction(): Unit = {
    def load() = run("val f: PartialFunction[Int, Int] = g({ val t = 1; t }) _; f(2)")
    assertEquals("key not found: value t", load())
  }

  @Test
  def blockWithValPolymorphic(): Unit = {
    def load() = run("val f: Int => Int = poly({ val t = 1; t }); f(2)")
    assertEquals("key not found: value t", load())
  }

  @Test
  def blockWithValOverloaded(): Unit = {
    def load() = run(
      """|object O { def ov(f: Int => Int) = f(2); def ov(s: String) = 0 }
         |O.ov(g({ val t = 1; t }) _)
         |""".stripMargin)
    assertEquals("key not found: value t", load())
  }

  @Test
  def blockWithValThenView(): Unit = {
    def load() = run(
      """|implicit class R(f: Int => Int) { def two = f(2) }
         |(g({ val t = 1; t }) _).two
         |""".stripMargin)
    assertEquals("key not found: value t", load())
  }

  @Test
  def blockWithValInMethod(): Unit = {
    def load() = run("def h(y: Int) = List(2).map(g({ val t = y; t })); h(1).head")
    assertEquals("key not found: value y", load())
  }

  @Test
  def blockWithValInField(): Unit = {
    def load() = run("class K { val f = g({ val t = 1; t }) _ }; (new K).f(2)")
    assertEquals("key not found: value t", load())
  }

  @Test
  def blockWithValInSuperclassArgument(): Unit = {
    def load() = run("class B(val f: Int => Int); class D extends B(g({ val t = 1; t })); (new D).f(2)")
    assertEquals("key not found: value t", load())
  }

  @Test
  def blockWithNestedVal(): Unit = {
    def load() = run("val f = g({ val t = { val u = 1; u }; t }) _; f(2)")
    assertEquals("key not found: value t", load())
  }

  @Test
  def blockWithValTyped(): Unit = {
    def load() = run("val f = g({ val t = 1; t }: Int) _; f(2)")
    assertEquals("key not found: value t", load())
  }

  @Test
  def blockWithLazyVal(): Unit = {
    def load() = run("val f = g({ lazy val t = 1; t }) _; f(2)")
    assertEquals("key not found: lazy value t$lzy", load())
  }

  @Test
  def blockWithValTwoClausesLeft(): Unit = {
    def load() = run("val f = g3({ val t = 1; t }) _; f(2)(3)")
    assertEquals("key not found: value t", load())
  }

  @Test
  def blockWithValInSecondClause(): Unit = {
    def load() = run("val f = g3(1)({ val t = 1; t }) _; f(3)")
    assertEquals("key not found: value t", load())
  }

  @Test
  def blockWithValVarargs(): Unit = {
    def load() = run("val f = varargs({ val t = 1; t }, { val u = 2; u }) _; f(3)")
    assertEquals("key not found: value t", load())
  }

  @Test
  def blockWithValAsQualifier(): Unit = {
    def load() = run("val f = { val c = C; c }.m(1) _; f(2)")
    assertEquals("key not found: value c", load())
  }

  @Test
  def blockWithValInSelectionAsQualifier(): Unit = {
    def load() = run("object D { val sub: C = C }; val f = { val d = D; d }.sub.m(1) _; f(2)")
    assertEquals(3, load())
  }

  @Test
  def blockWithValOfLazyPath(): Unit = {
    def load() = run("val f = g({ val t = M.l; t }) _; val n = M.n; f(2); (n, M.n)")
    assertEquals("key not found: value t", load())
  }

  @Test
  def blockWithValOfLazyPathByName(): Unit = {
    def load() = run("val f = byName({ val t = M.l; t }) _; val n = M.n; f(2); (n, M.n)")
    assertEquals("key not found: value t", load())
  }

  @Test
  def blockWithDefThenLazyPath(): Unit = {
    def load() = run("val f = g({ def t = 1; M.l }) _; val n = M.n; f(2); (n, M.n)")
    assertEquals((0, 1), load())
  }

  @Test
  def blockWithImportThenLazyPath(): Unit = {
    def load() = run("val f = g({ import M._; l }) _; val n = M.n; f(2); (n, M.n)")
    assertEquals((0, 1), load())
  }

  @Test
  def lazyPath(): Unit = {
    def load() = run("val f = g(M.l) _; val n = M.n; f(2); (n, M.n)")
    assertEquals((0, 1), load())
  }

  @Test
  def blockWithUnusedVal(): Unit = {
    def load() = run("val f = g({ val t = 1; x }) _; f(2)")
    assertEquals(3, load())
  }

  @Test
  def blockWithUnusedDef(): Unit = {
    def load() = run("val f = g({ def t = 1; x }) _; f(2)")
    assertEquals(3, load())
  }

  @Test
  def blockWithUnusedDefExpectedPartialFunction(): Unit = {
    def load() = run("val f: PartialFunction[Int, Int] = g({ def t = 1; x }) _; f(2)")
    assertEquals(3, load())
  }

  @Test
  def blockWithUnusedClass(): Unit = {
    def load() = run("val f = g({ class T; x }) _; f(2)")
    assertEquals(3, load())
  }

  @Test
  def blockWithTypeAlias(): Unit = {
    def load() = run("val f = g({ type T = Int; x: T }) _; f(2)")
    assertEquals(3, load())
  }

  @Test
  def blockWithValNamedArguments(): Unit = {
    def load() = run("val f = dflt(k = { val t = x; t }, i = { val u = x; u }) _; f(2)")
    assertEquals(4, load())
  }

  @Test
  def impureBlock(): Unit = {
    def load() = run("val f = g({ M.n += 1; val t = M.n; t }) _; val n = M.n; f(2); (n, M.n)")
    assertEquals((1, 1), load())
  }

  @Test
  def impureBlockByName(): Unit = {
    def load() = run("val f = byName({ M.n += 1; val t = M.n; t }) _; val n = M.n; f(2); (n, M.n)")
    assertEquals((0, 1), load())
  }

  @Test
  def blockWithObject(): Unit = {
    def load() = run("val f = g({ object o { def v = x }; o.v }) _; f(2)")
    assertEquals(3, load())
  }

  @Test
  def blockWithObjectByName(): Unit = {
    def load() = run("val f = byName({ object o { def v = x }; o.v }) _; f(2)")
    assertEquals(3, load())
  }

  @Test
  def blockWithCaseClass(): Unit = {
    def load() = run("val f = g({ case class P(i: Int); P(x) match { case P(i) => i } }) _; f(2)")
    assertEquals(3, load())
  }

  @Test
  def anonymousClassWithLambdaAsQualifier(): Unit = {
    def load() = run(
      """|def use(c: C, i: Int) = c.m(i)(0)
         |val f = new C { var n = 0; List(x).foreach(i => n += use(this, i)) }.m(1) _
         |f(2)
         |""".stripMargin)
    assertEquals(3, load())
  }

  @Test
  def sequenceArgumentLazyPath(): Unit = {
    def load() = run("val f = varargs(Q.l: _*) _; (Q.n, f(3), f(3), Q.n)")
    assertEquals((0, 6, 6, 1), load())
  }

  @Test
  def sequenceArgumentCall(): Unit = {
    def load() = run("val f = varargs(Q.c(): _*) _; (Q.n, f(3), f(3), Q.n)")
    assertEquals("such annotations are only allowed in arguments to *-parameters", load())
  }

  @Test
  def sequenceArgumentCallExpectedFunction(): Unit = {
    def load() = run("val f: Int => Int = varargs(Q.c(): _*); (Q.n, f(3), f(3), Q.n)")
    assertEquals("such annotations are only allowed in arguments to *-parameters", load())
  }

  @Test
  def sequenceArgumentCallPolymorphic(): Unit = {
    def load() = run("val f = polyVarargs(Q.c(): _*) _; f(1)")
    assertEquals("such annotations are only allowed in arguments to *-parameters", load())
  }

  @Test
  def sequenceArgumentCallInMethod(): Unit = {
    def load() = run("def h(y: Int) = List(3).map(varargs(List(1, 2).map(i => i + y): _*)); h(1).head")
    assertEquals("such annotations are only allowed in arguments to *-parameters", load())
  }

  @Test
  def sequenceArgumentArray(): Unit = {
    def load() = run("val f = varargs(Array(1, 2): _*) _; f(3)")
    assertEquals("such annotations are only allowed in arguments to *-parameters", load())
  }

  @Test
  def sequenceArgumentVar(): Unit = {
    def load() = run("var xs = List(1, 2); val f = varargs(xs: _*) _; xs = Nil; f(3)")
    assertEquals(6, load())
  }

  @Test
  def sequenceArgumentView(): Unit = {
    def load() = run("val f = polyVarargs(\"ab\": _*) _; f(1)")
    assertEquals('b', load())
  }

  @Test
  def sequenceArgumentInTwoClauses(): Unit = {
    def load() = run("val f = varargs2(Q.c(): _*)(Q.c(): _*) _; (Q.n, f(3), f(3), Q.n)")
    assertEquals("such annotations are only allowed in arguments to *-parameters", load())
  }

  @Test
  def sequenceArgumentVarargsClauseLeft(): Unit = {
    def load() = run("val f = varargs2(Q.c(): _*) _; f(Seq(4, 5))(3)")
    assertEquals("such annotations are only allowed in arguments to *-parameters", load())
  }

  @Test
  def sequenceArgumentAfterArguments(): Unit = {
    def load() = run("val f = mixedVarargs({ M.n += 1; 1 }, { M.n *= 5; 2 }, { M.n += 2; List(3) }: _*) _; (M.n, f(4), M.n)")
    assertEquals("such annotations are only allowed in arguments to *-parameters", load())
  }

  @Test
  def sequenceArgumentAfterByName(): Unit = {
    def load() = run("val f = byNameVarargs({ M.n += 1; 1 }, { M.n += 2; List(2) }: _*) _; (M.n, f(3), M.n)")
    assertEquals("such annotations are only allowed in arguments to *-parameters", load())
  }

  @Test
  def sequenceArgumentNamed(): Unit = {
    def load() = run("val f = mixedVarargs(ks = Q.c(): _*, j = 2, i = 1) _; (Q.n, f(3), f(3), Q.n)")
    assertEquals((1, 9, 9, 1), load())
  }

  @Test
  def sequenceArgumentInQualifier(): Unit = {
    def load() = run("val f = java.util.Arrays.asList(Q.c(): _*).get _; (Q.n, f(0), f(1), Q.n)")
    assertEquals((1, 1, 2, 1), load())
  }

  @Test
  def sequenceArgumentBlockWithVal(): Unit = {
    def load() = run("val f = varargs({ val t = Q.l; t }: _*) _; (Q.n, f(3), f(3), Q.n)")
    assertEquals("key not found: value t", load())
  }

  @Test
  def sequenceArgumentBlockWithValOfCall(): Unit = {
    def load() = run("val f = varargs({ val t = Q.c(); t }: _*) _; (Q.n, f(3), f(3), Q.n)")
    assertEquals("such annotations are only allowed in arguments to *-parameters", load())
  }

  @Test
  def sequenceArgumentBlockWithDef(): Unit = {
    def load() = run("val f = varargs({ def t = 1; Q.l }: _*) _; (Q.n, f(3), f(3), Q.n)")
    assertEquals((0, 6, 6, 1), load())
  }

  @Test
  def sequenceArgumentBlockWithTypeAlias(): Unit = {
    def load() = run("val f = varargs({ type T = Int; Q.l }: _*) _; (Q.n, f(3), f(3), Q.n)")
    assertEquals((0, 6, 6, 1), load())
  }

  @Test
  def sequenceArgumentBlockWithImport(): Unit = {
    def load() = run("val f = varargs({ import Q._; l }: _*) _; (Q.n, f(3), f(3), Q.n)")
    assertEquals((0, 6, 6, 1), load())
  }

}
