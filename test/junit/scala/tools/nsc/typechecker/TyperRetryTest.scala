package scala.tools.nsc.typechecker

import org.junit.Assert.assertEquals
import org.junit.Test

import scala.tools.reflect.ToolBoxError
import scala.tools.testkit.RunTesting

class TyperRetryTest extends RunTesting {

  private val defs =
    """|class A { def ov(s: String) = 0 }
       |implicit class AX(a: A) { def ov(f: Int => Int) = f(2) }
       |class E { def ov(f: Int => String) = 0 }
       |implicit class EX(e: E) { def ov(f: Int => Int) = f(2) }
       |class L { def ov(s: String) = 0 }
       |implicit class LX(l: L) { def ov(is: List[Int]) = is.sum }
       |class C { def m(i: Int)(j: Int) = i + j }
       |object C extends C
       |class D { def h(x: Int, y: Int): Int => Int = j => x + y + j }
       |def g(i: Int)(j: Int) = i + j
       |def byName(i: => Int)(j: Int) = i + j
       |def h(x: Int, y: Int): Int => Int = j => x + y + j
       |def hb(x: Int, y: => Int): Int => Int = j => x + y + j
       |def hd(x: Int, y: Int = 0): Int => Int = j => x + y + j
       |def hd2(x: Int)(y: Int = 0): Int => Int = j => x + y + j
       |val o = Option(1)
       |val os = List(Option(1))
       |class B { def ov(s: String, i: Int = 0) = 0 }
       |implicit class BX(b: B) { def ov(f: Int => Int) = f(2) }
       |trait Bar { def bar(right: Unit) = () }
       |trait Task {
       |  def run(x: Int = 0): Bar = new Bar {}
       |  def run2(x: Int)(y: Int = 0): Bar = new Bar {}
       |  def named(x: Int, y: Int): Bar = new Bar {}
       |  def num(x: Int = 0) = x
       |  def runB(x: Int = 0) = new B
       |}
       |class Foo { def foo(): Task = new Task {} }
       |def in(body: => Any) = body
       |def k(x: Any)(u: Unit) = x
       |def kb(x: => Any)(u: Unit) = x
       |def hn(x: Int, y: Int) = x + y
       |""".stripMargin

  /** The value of the code, or the last line of the compiler's error. */
  private def run(code: String): Any =
    try runner.run[Any](defs + code)
    catch {
      case e: ToolBoxError => e.getMessage.linesIterator.toList.last
      // the rest of the message includes the name of the wrapper that the toolbox generates
      case e: IllegalArgumentException => e.getMessage.takeWhile(_ != ':')
    }

  @Test
  def etaExpansionWithBlock(): Unit = {
    def load() = run("""List(new A).map(a => a.ov(g({ print(""); val t = 1; t }) _)).head""")
    assertEquals("key not found: value t", load())
  }

  @Test
  def etaExpansionWithBlockOutsideLambda(): Unit = {
    def load() = run("""(new A).ov(g({ print(""); val t = 1; t }) _)""")
    assertEquals(3, load())
  }

  @Test
  def etaExpansionWithBlockByName(): Unit = {
    def load() = run("""(new A).ov(byName({ print(""); val t = 1; t }) _)""")
    assertEquals("key not found: value t", load())
  }

  @Test
  def etaExpansionWithBlockExpectedFunction(): Unit = {
    def load() = run("""List(new E).map(e => e.ov(g({ print(""); val t = 1; t }) _)).head""")
    assertEquals("key not found: value t", load())
  }

  @Test
  def etaExpansionWithMatch(): Unit = {
    def load() = run("List(new A).map(a => a.ov(g(o match { case s @ Some(v) => v; case _ => 0 }) _)).head")
    assertEquals("Could not find proxy for val x2", load())
  }

  @Test
  def etaExpansionWithMatchByName(): Unit = {
    def load() = run("(new A).ov(byName(o match { case s @ Some(v) => v; case _ => 0 }) _)")
    assertEquals("Could not find proxy for val x2", load())
  }

  @Test
  def etaExpansionWithWhile(): Unit = {
    def load() = run("List(new A).map(a => a.ov(g({ var i = 0; while (i < 1) i += 1; i }) _)).head")
    assertEquals("key not found: variable i", load())
  }

  @Test
  def etaExpansionWithTryCatch(): Unit = {
    def load() = run("List(new A).map(a => a.ov(g(try 1 catch { case e: Exception => 0 }) _)).head")
    assertEquals(3, load())
  }

  @Test
  def etaExpansionWithObject(): Unit = {
    def load() = run("""List(new A).map(a => a.ov(g({ print(""); object k { def v = 1 }; k.v }) _)).head""")
    assertEquals("key not found: lazy value k$module", load())
  }

  @Test
  def etaExpansionWithMatchAsQualifier(): Unit = {
    def load() = run("List(new A).map(a => a.ov((Option(C) match { case Some(c) => c; case _ => C }).m(1) _)).head")
    assertEquals("Could not find proxy for val x2", load())
  }

  @Test
  def etaExpansionWithAnonymousClassWithLambdaAsQualifier(): Unit = {
    def load() = run(
      """|def use(c: C, i: Int) = c.m(i)(0)
         |List(new A).map(a => a.ov(new C { List(1).foreach(i => use(this, i)) }.m(1) _)).head
         |""".stripMargin)
    assertEquals(3, load())
  }

  @Test
  def namedArgumentWithVal(): Unit = {
    def load() = run("List(new A).map(a => a.ov(h(y = { val t = 1; t }, x = 1))).head")
    assertEquals("key not found: value t", load())
  }

  @Test
  def namedArgumentWithValOutsideLambda(): Unit = {
    def load() = run("(new A).ov(h(y = { val t = 1; t }, x = 1))")
    assertEquals(4, load())
  }

  @Test
  def namedArgumentWithMatch(): Unit = {
    def load() = run("List(new A).map(a => a.ov(h(y = o match { case Some(v) => v; case _ => 0 }, x = 1))).head")
    assertEquals("Could not find proxy for val x2", load())
  }

  @Test
  def namedArgumentWithMatchOutsideLambda(): Unit = {
    def load() = run("(new A).ov(h(y = o match { case Some(v) => v; case _ => 0 }, x = 1))")
    assertEquals(4, load())
  }

  @Test
  def namedArgumentWithValByName(): Unit = {
    def load() = run("(new A).ov(hb(y = { val t = 1; t }, x = 1))")
    assertEquals("key not found: value t", load())
  }

  @Test
  def namedArgumentsWithMatchAsQualifier(): Unit = {
    def load() = run("List(new A).map(a => a.ov((Option(new D) match { case Some(d) => d; case _ => new D }).h(y = 1, x = 2))).head")
    assertEquals("Could not find proxy for val x2", load())
  }

  @Test
  def defaultInLaterClause(): Unit = {
    def load() = run("List(new A).map(a => a.ov(hd2({ val t = 1; t })())).head")
    assertEquals("key not found: value t", load())
  }

  @Test
  def defaultInSameClause(): Unit = {
    def load() = run("List(new A).map(a => a.ov(hd({ val t = 1; t }))).head")
    assertEquals(3, load())
  }

  @Test
  def partialFunction(): Unit = {
    def load() = run("List(new L).map(l => l.ov(os.collect { case Some(v) => v })).head")
    assertEquals("Could not find proxy for val x2", load())
  }

  @Test
  def partialFunctionOutsideLambda(): Unit = {
    def load() = run("(new L).ov(os.collect { case Some(v) => v })")
    assertEquals("Could not find proxy for val x2", load())
  }

  @Test
  def partialFunctionCaseWithVal(): Unit = {
    def load() = run("List(new L).map(l => l.ov(os.collect { case Some(v) => val w = v + 1; w })).head")
    assertEquals("Could not find proxy for val x2", load())
  }

  @Test
  def partialFunctionCaseWithLambda(): Unit = {
    def load() = run("List(new L).map(l => l.ov(os.collect { case Some(v) => List(1).map(_ + v).sum })).head")
    assertEquals("Could not find proxy for val x2", load())
  }

  @Test
  def partialFunctionInEtaExpansion(): Unit = {
    def load() = run("List(new A).map(a => a.ov(g(os.collect { case Some(v) => v }.sum) _)).head")
    assertEquals("Could not find proxy for val x2", load())
  }

  @Test
  def lambdaAsPartialFunction(): Unit = {
    def load() = run("(new L).ov(os.collect(p => p match { case Some(v) => v }))")
    assertEquals("Could not find proxy for val x2", load())
  }

  @Test
  def lambdaAsPartialFunctionCaseReadsParameter(): Unit = {
    def load() = run("(new L).ov(os.collect(p => p match { case Some(v) => v + p.size }))")
    assertEquals("Could not find proxy for val x2", load())
  }

  @Test
  def lambdaAsPartialFunctionWithoutMatch(): Unit = {
    def load() = run("(new L).ov(os.collect(p => p.get))")
    assertEquals("Could not find proxy for p", load())
  }

  @Test
  def functionOfCases(): Unit = {
    def load() = run("(new L).ov(os.map { case Some(v) => v; case _ => 0 })")
    assertEquals(1, load())
  }

  @Test
  def tupledAfterDefaultsInQualifier(): Unit = {
    def load() = run("in { val f = new Foo; f.foo().run().bar() }")
    assertEquals("Could not find proxy for val f", load())
  }

  @Test
  def tupledAfterDefaultsInQualifierInLambda(): Unit = {
    def load() = run("List(1).map { _ => val f = new Foo; f.foo().run().bar() }.head")
    assertEquals("Could not find proxy for val f", load())
  }

  @Test
  def tupledAfterDefaultsInQualifierOutsideByName(): Unit = {
    def load() = run("val f = new Foo; f.foo().run().bar()")
    assertEquals((), load())
  }

  @Test
  def tupledAfterNamesInQualifier(): Unit = {
    def load() = run("in { val f = new Foo; f.foo().named(y = 1, x = 2).bar() }")
    assertEquals("Could not find proxy for val f", load())
  }

  @Test
  def tupledAfterDefaultInLaterClauseOfQualifier(): Unit = {
    def load() = run("in { val f = new Foo; f.foo().run2(1)().bar() }")
    assertEquals("Could not find proxy for val f", load())
  }

  @Test
  def tupledAfterDefaultsInBlockQualifier(): Unit = {
    def load() = run("in { val f = new Foo; { val t = f.foo(); t }.run().bar() }")
    assertEquals("Could not find proxy for val f", load())
  }

  @Test
  def tupledWithoutDefaultsInQualifier(): Unit = {
    def load() = run("in { val f = new Foo; f.foo().run(1).bar() }")
    assertEquals((), load())
  }

  @Test
  def tupledAfterNamesInEarlierArgument(): Unit = {
    def load() = run("""in { k(hn(y = { print(""); 1 }, x = 2))() }""")
    assertEquals("key not found: value x$1", load())
  }

  @Test
  def tupledAfterNamesInEarlierArgumentInLambda(): Unit = {
    def load() = run("""List(1).map(_ => k(hn(y = { print(""); 1 }, x = 2))()).head""")
    assertEquals("key not found: value x$1", load())
  }

  @Test
  def tupledAfterDefaultsInEarlierArgument(): Unit = {
    def load() = run("in { val f = new Foo; k(f.foo().num())() }")
    assertEquals("Could not find proxy for val f", load())
  }

  @Test
  def tupledWithBlockInEarlierArgument(): Unit = {
    def load() = run("""in { k({ print(""); val t = 1; t })() }""")
    assertEquals(1, load())
  }

  @Test
  def tupledWithBlockInEarlierByNameArgument(): Unit = {
    def load() = run("""in { kb({ print(""); val t = 1; t })() }""")
    assertEquals(1, load())
  }

  @Test
  def viewAfterDefaultsWithMatchQualifier(): Unit = {
    def load() = run("List(1).map(_ => (Option(new B) match { case Some(b) => b; case _ => new B }).ov((x: Int) => x + 1)).head")
    assertEquals("Could not find proxy for val x2", load())
  }

  @Test
  def viewAfterDefaultsWithBlockQualifier(): Unit = {
    def load() = run("""List(1).map(_ => { print(""); val b = new B; b }.ov((x: Int) => x + 1)).head""")
    assertEquals("key not found: value b", load())
  }

  @Test
  def viewAfterDefaultsWithBlockQualifierOutsideLambda(): Unit = {
    def load() = run("""({ print(""); val b = new B; b }).ov((x: Int) => x + 1)""")
    assertEquals(3, load())
  }

  @Test
  def viewAfterDefaultsInQualifierChain(): Unit = {
    def load() = run("in { val f = new Foo; f.foo().runB().ov((x: Int) => x + 1) }")
    assertEquals("Could not find proxy for val f", load())
  }

  @Test
  def defaultsWithBlockQualifier(): Unit = {
    def load() = run("""List(1).map(_ => { print(""); val b = new B; b }.ov("s")).head""")
    assertEquals(0, load())
  }

}
