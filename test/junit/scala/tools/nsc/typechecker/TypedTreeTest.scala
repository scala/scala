package scala.tools.nsc.typechecker

import org.junit.Assert.{assertEquals, assertFalse, assertNotEquals}
import org.junit.Test

import scala.reflect.internal.util.Position
import scala.tools.testkit.{BytecodeTesting, Compiler}
import scala.tools.testkit.BytecodeTesting._

class TypedTreeTest extends BytecodeTesting {
  override def compilerArgs = "-Ystop-after:typer"

  @Test def t12703(): Unit = {
    import compiler._
    val a =
      """object Foo {
        |  sealed trait A
        |  sealed trait B
        |  final case class C(x: Int) extends A with B
        |}
        |""".stripMargin
    val b =
      """object T {
        |  import Foo._
        |  def f(a: A) = a match {
        |    case b: B => 0
        |    case _ => 1
        |  }
        |}
        |""".stripMargin

    def check(a: String, b: String) = {
      val r = newRun()
      r.compileSources(makeSourceFile(a, "A.scala") :: makeSourceFile(b, "B.scala") :: Nil)
      checkReport()
    }

    check(a, b)
    check(b, a)
  }

  @Test
  def keepBlockUndetparams(): Unit = {
    import compiler.global._
    val code =
      """class C {
        |  def f = Option(Map("a" -> "c")).getOrElse { println(); Map.empty } // was: Map[_ >: String with K, Any]
        |  def g = Option(Map("a" -> "c")).getOrElse { Map.empty }
        |}
        |""".stripMargin
    val run = compiler.newRun()
    run.compileSources(List(BytecodeTesting.makeSourceFile(code, "UnitTestSource.scala")))
    val t: Tree = run.units.next().body
    val c: Symbol = t.collect { case cd: ClassDef => cd.symbol }.head
    for (m <- List("f", "g"))
      assertEquals(c.info.member(TermName("f")).tpe.toString, "scala.collection.immutable.Map[String,String]")
  }

  @Test
  def constantFoldedOriginalTreeAttachment(): Unit = {
    import compiler.global._
    val code =
      """object O {
        |  final val x = 42       // accessor gets inlined constant
        |  def f(x: Int) = x
        |  def f(x: Boolean) = x
        |  f(O.x)                 // arg is inlined constant
        |}
      """.stripMargin
    val run = compiler.newRun()
    run.compileSources(List(BytecodeTesting.makeSourceFile(code, "UnitTestSource.scala")))
    val tree = run.units.next().body
    tree.filter(_.hasAttachment[analyzer.OriginalTreeAttachment])
      .sortBy(_.pos.start)
      .toList
      .map(t => s"$t:${t.attachments.all}") match {
        case "42:Set(OriginalTreeAttachment(O.this.x))" :: "42:Set(OriginalTreeAttachment(O.x))" :: Nil =>
        case wrong => throw new MatchError(wrong)
      }
  }


  // Ensure SingletonTypeTree#ref is typed and it has symbol after typing.
  // see: https://github.com/scala/bug/issues/12296
  @Test
  def singletonTypeTreeRefTyped(): Unit = {
    val code =
      """|object root {
         |  object impl
         |  val f: impl.type => Unit = {
         |    case _: impl.type => ()
         |  }
         |}
      """.stripMargin
    val run = compiler.newRun()
    run.compileSources(List(BytecodeTesting.makeSourceFile(code, "UnitTestSingletonTypeTreeSource.scala")))
    val tree = run.units.next().body

    import compiler.global._

    val singletonTypeTrees = collection.mutable.Buffer[SingletonTypeTree]()
    object traverser extends Traverser {
      override def traverse(t: Tree): Unit = {
        t match {
          case tt: TypeTree if tt.original != null => traverse(tt.original)
          case st: SingletonTypeTree =>
            singletonTypeTrees += st
          case _ => super.traverse(t)
        }
      }
    }
    traverser.traverse(tree)

    singletonTypeTrees.foreach { t =>
      assertEquals(t.ref.symbol.fullName, "root.impl")
      assertNotEquals(NoPosition, t.pos)
    }
  }

  private def assignment(stat: String) =
    s"""|class C { var v = 0; var l = List(1); def self = this }
        |class Op { def +++(i: Int) = i }
        |object O {
        |  implicit def toOp(i: Int): Op = new Op
        |  var w = 0
        |  def f() = new C
        |  def g(x: C): Unit = { var k = 0; $stat }
        |}
        |""".stripMargin

  /** The kind and the position of the operators in `code`,
   *  also where the typer applied them to types.
   */
  private def operators(compiler: Compiler, code: String): List[(String, Position)] = {
    import compiler.global._
    def isOperator(tree: Tree): Boolean = tree match {
      case Select(_, name)   => name.startsWith(nme.PLUS)
      case TypeApply(fun, _) => isOperator(fun)
      case _                 => false
    }
    val run = compiler.newRun()
    run.compileSources(newSourceFile(code) :: Nil)
    compiler.checkReport()
    run.units.next().body.collect { case t if isOperator(t) => (t.productPrefix, t.pos) }
  }

  private def checkOperators(compiler: Compiler)(stat: String, expected: String*): Unit = {
    val code = assignment(stat)
    val positions = operators(compiler, code)
    assertEquals(expected.toList,
      positions.map { case (kind, pos) => s"$kind(${code.substring(pos.start, pos.end)})" })
    assertFalse(stat, positions.exists(_._2.isOpaqueRange))
    assertEquals(stat, List(code.indexOf("+", code.indexOf(stat))),
      positions.map(_._2.point).distinct)
  }

  @Test
  def rangePosOfAssignmentOperator(): Unit = {
    val compiler = newCompiler(
      extraArgs = "-Ystop-after:typer -Yvalidate-pos:parser,typer -language:implicitConversions")
    def check(stat: String, expected: String*): Unit = checkOperators(compiler)(stat, expected: _*)
    check("x.v += 1",
      "Select(x.v +=)")
    check("x.v += (1)",
      "Select(x.v +=)")
    check("x.v.+=(1)",
      "Select(x.v.+=)")
    check("x.l ++= List(2)",
      "TypeApply(x.l ++=)", "Select(x.l ++=)")
    check("x.v +++= 1",
      "Select(x.v +++=)")
    check("k += 1",
      "Select(k +=)")
    check("w += 1",
      "Select(w +=)")
    check("x.self.v += 1",
      "Select(x.self.v +=)")
    check("f().v += 1",
      "Select(f().v +=)")
  }

  @Test
  def offsetPosOfAssignmentOperator(): Unit = {
    val compiler =
      newCompiler(extraArgs = "-Ystop-after:typer -Yrangepos:false -language:implicitConversions")
    def check(stat: String, expected: String*): Unit = checkOperators(compiler)(stat, expected: _*)
    check("x.v += 1",
      "Select()")
    check("x.v.+=(1)",
      "Select()")
    check("x.l ++= List(2)",
      "TypeApply()", "Select()")
    check("k += 1",
      "Select()")
    check("f().v += 1",
      "Select()")
  }

  @Test
  def treeAtAssignmentOperator(): Unit = {
    val compiler =
      newCompiler(extraArgs = "-Ystop-after:typer -Yrangepos -language:implicitConversions")
    import compiler.global._
    def check(stat: String, expected: String): Unit = {
      val code = assignment(stat)
      val run = compiler.newRun()
      val src = newSourceFile(code)
      run.compileSources(src :: Nil)
      val start = code.indexOf("+", code.indexOf(stat))
      val tree = new Locator(rangePos(src, start, start, start + 1)).locateIn(run.units.next().body)
      assertEquals(expected,
        s"${tree.productPrefix}(${code.substring(tree.pos.start, tree.pos.end)})")
    }
    check("x.v += 1", "Apply(x.v += 1)")
    check("x.l ++= List(2)", "Apply(x.l ++= List(2))")
    check("k += 1", "Assign(k += 1)")
    check("f().v += 1", "Block(f().v += 1)")
  }
}
