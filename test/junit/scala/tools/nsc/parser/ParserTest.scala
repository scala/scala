package scala.tools.nsc.parser

import org.junit.Test
import org.junit.runner.RunWith
import org.junit.runners.JUnit4
import org.junit.Assert._

import scala.reflect.internal.util.Position
import scala.tools.testkit.{BytecodeTesting, Compiler}

@RunWith(classOf[JUnit4])
class ParserTest extends BytecodeTesting {
  override def compilerArgs: String = "-Ystop-after:parser -Yvalidate-pos:parser -Yrangepos"
  @Test
  def crlfRangePositionXml_t10321(): Unit = {
    val code =
      """
        |object Test {
        |  Nil.map { _ =>
        |    <X />
        |    <Y />
        |  }
        |}
      """.stripMargin
    val crlfCode = code.linesIterator.map(_ + "\r\n").mkString
    val lfCode = code.linesIterator.map(_ + "\n").mkString
    assertNotEquals(crlfCode, lfCode)
    import compiler._, global._
    val run = new Run
    run.compileSources(newSourceFile(lfCode) :: Nil)
    assertFalse(reporter.hasErrors)
    run.compileSources(newSourceFile(crlfCode) :: Nil)
  }

  @Test
  def rangePosOfDefaultInitializer_t12213(): Unit = {
    val code =
      """object Other { var x: Int = _; var y: Int = 42 }"""
    import compiler._, global._
    val run = new Run
    run.compileSources(newSourceFile(code) :: Nil)
    assertFalse(reporter.hasErrors)
    val unit = run.units.toList.head
    def codeOf(pos: Position) = new String(pos.source.content.slice(pos.start, pos.end))
    val List(x, y) = unit.body.collect { case vd : ValDef => vd }.takeRight(2)
    assertEquals("var y: Int = 42", codeOf(y.pos))
    assertEquals("var x: Int = _", codeOf(x.pos))
  }

  @Test
  def `t11572 range pos of use case`: Unit = {
    val code =
      """|/** This is a lengthy comment.
         | *  @usecase f()
         | *  @inheritDoc
         | */""".stripMargin
    import compiler._, global._
    val run = new Run     // DocComment requires run.reporting to deprecate @usecase
    val src = newSourceFile(code)
    val unit = new CompilationUnit(src)
    val codePos = rangePos(src, 0, 0, code.length)
    val doc = DocComment(code, pos = codePos)
    for (docCommentsSupport.UseCase(DocComment(_,p2,_),_,p1) <- doc.useCases)
      List(p1, p2).foreach(p => assertTrue(s"$codePos must include $p", codePos.includes(p)))
    assertTrue(run.reporting.allConditionalWarnings.isEmpty)
    run.reporting.reportSuspendedMessages(unit)
    assertFalse(run.reporting.allConditionalWarnings.isEmpty)
  }

  /** The kind and the position of each tree of the calls in `code`. */
  private def calls(compiler: Compiler, code: String): List[(String, Position)] = {
    import compiler.global._
    val run = new Run
    run.compileSources(newSourceFile(code) :: Nil)
    assertFalse(reporter.hasErrors)
    run.units.toList.head.body.collect {
      case t @ (_: Apply | _: New | Select(_, nme.CONSTRUCTOR) | Ident(nme.CONSTRUCTOR))
          if t.pos.isDefined =>
        (t.productPrefix, t.pos)
    }
  }

  private def checkApplications(code: String, expected: String*): Unit =
    assertEquals(expected.toList, calls(compiler, code).collect {
      case ("Apply", pos) => code.substring(pos.start, pos.end)
    })

  private def checkConstructors(code: String, expected: String*): Unit =
    assertEquals(expected.toList, calls(compiler, code).collect {
      case (kind, pos) if kind != "Apply" => s"$kind(${code.substring(pos.start, pos.end)})"
    })

  @Test
  def rangePosOfNew(): Unit = {
    checkApplications("object O { val v = new B(1) }",
      "new B(1)")
    checkApplications("object O { val v = new B(1)(2) }",
      "new B(1)(2)", "new B(1)")
    checkApplications("object O { val v = new B(1)(2)(3) }",
      "new B(1)(2)(3)", "new B(1)(2)", "new B(1)")
    checkApplications("object O { val v = new B[Int](1)(2) }",
      "new B[Int](1)(2)", "new B[Int](1)")
    checkApplications("object O { val v = new B(1)(using 2) }",
      "new B(1)(using 2)", "new B(1)")
  }

  @Test
  def rangePosOfNewWithEmptyClause(): Unit = {
    checkApplications("object O { val v = new B() }",
      "new B()")
    checkApplications("object O { val v = new B()(1) }",
      "new B()(1)", "new B()")
    checkApplications("object O { val v = new B(1)() }",
      "new B(1)()", "new B(1)")
    checkApplications("object O { val v = new B()() }",
      "new B()()", "new B()")
  }

  @Test
  def rangePosOfNewAsFunction(): Unit = {
    checkApplications("object O { val v = (new B(1))(2) }",
      "(new B(1))(2)", "new B(1)")
    checkApplications("object O { val v = new B(1).apply(2) }",
      "new B(1).apply(2)", "new B(1)")
  }

  @Test
  def rangePosOfMethodCall(): Unit = {
    checkApplications("object O { val v = f(1)(2) }",
      "f(1)(2)", "f(1)")
    checkApplications("object O { val v = f()(1) }",
      "f()(1)", "f()")
    checkApplications("object O { val v = f(1)() }",
      "f(1)()", "f(1)")
  }

  @Test
  def rangePosOfParent(): Unit = {
    checkApplications("class C extends B(1)",
      "B(1)")
    checkApplications("class C extends B(1)(2)",
      "B(1)(2)", "B(1)")
    checkApplications("class C extends B(1)(2) with T",
      "B(1)(2)", "B(1)")
    checkApplications("class C extends B()(1)",
      "B()(1)", "B()")
    checkApplications("class C extends B(1)()",
      "B(1)()", "B(1)")
  }

  @Test
  def rangePosOfParentAfterEarlyDefinitions(): Unit =
    checkApplications("class C extends { val x = 1 } with B(1)(2)",
      "B(1)(2)", "B(1)")

  @Test
  def rangePosOfAnonymousClassParent(): Unit = {
    checkApplications("object O { val v = new B(1)(2) { } }",
      "B(1)(2)", "B(1)", "new")
    checkApplications("object O { val v = new B(1)(2) with T }",
      "B(1)(2)", "B(1)", "new")
  }

  @Test
  def rangePosOfAnnotation(): Unit = {
    checkApplications("object O { @B(1) val v = 1 }",
      "B(1)")
    checkApplications("object O { @B(1)(2) val v = 1 }",
      "B(1)(2)", "B(1)")
    checkApplications("object O { val v: Int @B(1)(2) = 1 }",
      "B(1)(2)", "B(1)")
    checkApplications("object O { @B()(1) val v = 1 }",
      "B()(1)", "B()")
    checkApplications("object O { @B(1)() val v = 1 }",
      "B(1)()", "B(1)")
    checkApplications("class C @B(1) (x: Int)",
      "B(1)")
  }

  @Test
  def rangePosOfSelfInvocation(): Unit = {
    checkApplications("class B(i: Int)(j: Int) { def this(s: String) = this(1) }",
      "this(1)")
    checkApplications("class B(i: Int)(j: Int) { def this(s: String) = this(1)(2) }",
      "this(1)(2)", "this(1)")
    checkApplications("class B(i: Int)(j: Int) { def this(s: String) = { this(1)(2) } }",
      "this(1)(2)", "this(1)")
    checkApplications("class B(i: Int)(j: Int) { def this(s: String) = this()(1) }",
      "this()(1)", "this()")
    checkApplications("class B(i: Int)(j: Int) { def this(s: String) = this(1)() }",
      "this(1)()", "this(1)")
  }

  @Test
  def rangePosOfSelfInvocationWithBlock(): Unit = {
    checkApplications("class B(i: Int)(j: Int) { def this(s: String) = this { 1 } }",
      "this { 1 }")
    checkApplications("class B(i: Int)(j: Int) { def this(s: String) = this(1) { 2 } { 3 } }",
      "this(1) { 2 } { 3 }", "this(1) { 2 }", "this(1)")
    checkApplications("class B(i: Int)(j: Int) { def this(s: String) = this(1)\n{ 2 } }",
      "this(1)\n{ 2 }", "this(1)")
    checkApplications("class B(i: Int)(j: Int) { def this(s: String) = this\n{ 1 }\n{ 2 } }",
      "this\n{ 1 }\n{ 2 }", "this\n{ 1 }")
  }

  @Test
  def rangePosOfConstructor(): Unit = {
    checkConstructors("object O { val v = new B() }",
      "Select(new B())", "New(new B())")
    checkConstructors("object O { val v = new B(1)(2) }",
      "Select(new B)", "New(new B)")
    checkConstructors("object O { val v = new B()(1) }",
      "Select(new B())", "New(new B())")
    checkConstructors("object O { val v = new B(1)() }",
      "Select(new B)", "New(new B)")
    checkConstructors("object O { val v = new B()() }",
      "Select(new B())", "New(new B())")
    checkConstructors("object O { @B(1)(2) val v = 1 }",
      "Select(B)", "New(B)")
    checkConstructors("object O { @B()(1) val v = 1 }",
      "Select(B())", "New(B())")
    checkConstructors("class B(i: Int)(j: Int) { def this(s: String) = this() }",
      "Ident(this())")
    checkConstructors("class B(i: Int)(j: Int) { def this(s: String) = this(1)(2) }",
      "Ident()")
    checkConstructors("class B(i: Int)(j: Int) { def this(s: String) = this()(1) }",
      "Ident(this())")
    checkConstructors("class B(i: Int)(j: Int) { def this(s: String) = this()() }",
      "Ident(this())")
  }

  private val pointCases = List(
    "object O { val v = new p.B(1)(2) }" -> "new",
    "object O { val v = new p.B()(1) }" -> "new",
    "object O { val v = new p.B(1)() }" -> "new",
    "class C extends p.B(1)(2)" -> "p.B",
    "object O { @p.B(1)(2) val v = 1 }" -> "p.B",
    "object O { @p.B()(1) val v = 1 }" -> "p.B",
    "class B(i: Int)(j: Int) { def this(s: String) = this(1)(2) }" -> "this(1",
    "class B(i: Int)(j: Int) { def this(s: String) = this()(1) }" -> "this()",
    "class B(i: Int)(j: Int) { def this(s: String) = this(1) { 2 } }" -> "this(1",
  )

  @Test
  def pointOfCalls(): Unit =
    for ((code, pointText) <- pointCases) {
      assertEquals(code, List(code.indexOf(pointText)),
        calls(compiler, code).map(_._2.point).distinct)
    }

  @Test
  def offsetPosOfCalls(): Unit = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos:false")
    for ((code, pointText) <- pointCases) {
      val positions = calls(compiler, code).map(_._2)
      assertFalse(code, positions.exists(_.isRange))
      assertEquals(code, List(code.indexOf(pointText)), positions.map(_.point).distinct)
    }
  }
}
