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

  private def handlerCode(expr: String): String =
    s"""|class C {
        |  type H = PartialFunction[Throwable, Int]
        |  implicit def toH(s: String): H = { case _ => 1 }
        |  def recover(t: Throwable): Int = 2
        |  def v(x: Int, h: H, f: Throwable => Int): Any = $expr
        |}
        |""".stripMargin

  private def compileHandler(compiler: Compiler, code: String): compiler.global.Tree = {
    val run = compiler.newRun()
    run.compileSources(compiler.global.newSourceFile(code) :: Nil)
    assertFalse(code, compiler.global.reporter.hasErrors)
    run.units.next().body
  }

  private def checkHandlers(compiler: Compiler)(expr: String, expected: String*): Unit = {
    import compiler.global._
    val code = handlerCode(expr)
    val trees = compileHandler(compiler, code).collect {
      case t: Try => t.catches.flatMap(c => List(c, c.pat))
    }.flatten
    assertEquals(expr, expected.toList, trees.map { tree =>
      val pos = tree.pos
      if (pos.isRange) s"${tree.productPrefix}(${code.substring(pos.start, pos.end)})"
      else if (pos.isDefined) s"${tree.productPrefix} at ${code.charAt(pos.point)}"
      else s"${tree.productPrefix} without position"
    })
  }

  @Test
  def rangePosOfHandler(): Unit = {
    val compiler =
      newCompiler(extraArgs = "-Ystop-after:typer -Yrangepos -language:implicitConversions")
    def check(expr: String, expected: String*): Unit = checkHandlers(compiler)(expr, expected: _*)
    check("try x catch h",
      "CaseDef without position", "Bind without position")
    check("try x catch (h)",
      "CaseDef without position", "Bind without position")
    check("try x catch { h } finally println()",
      "CaseDef without position", "Bind without position")
    check("try x catch { println(); h }",
      "CaseDef without position", "Bind without position")
    check("try x catch f",
      "CaseDef without position", "Bind without position")
    check("try x catch { f }",
      "CaseDef without position", "Bind without position")
    check("try x catch (t => x)",
      "CaseDef without position", "Bind without position")
    check("try x catch recover",
      "CaseDef without position", "Bind without position")
    check("try x catch (\"s\")",
      "CaseDef without position", "Bind without position")
    check("try x catch new PartialFunction[Throwable, Int] { def isDefinedAt(t: Throwable) = true; def apply(t: Throwable) = 2 }",
      "CaseDef without position", "Bind without position")
    check("while (x > 0) try x catch (h)",
      "CaseDef without position", "Bind without position")
    check("{ val (a, b), (c, d) = try (x, x) catch (_ => (x, x)); a }",
      "CaseDef without position", "Bind without position",
      "CaseDef without position", "Bind without position")
    check("try x catch { case t: Throwable => x }",
      "CaseDef(t: Throwable => x)", "Bind(t: Throwable)")
  }

  @Test
  def offsetPosOfHandler(): Unit = {
    val compiler =
      newCompiler(extraArgs = "-Ystop-after:typer -Yrangepos:false -language:implicitConversions")
    def check(expr: String, expected: String*): Unit = checkHandlers(compiler)(expr, expected: _*)
    check("try x catch (h)",
      "CaseDef without position", "Bind without position")
    check("try x catch { f }",
      "CaseDef without position", "Bind without position")
  }

  @Test
  def validatePosOfHandler(): Unit = {
    val compiler = newCompiler(
      extraArgs = "-Ystop-after:typer -Yvalidate-pos:typer -language:implicitConversions")
    import compiler.global._
    def validate(expr: String): Option[String] =
      try {
        compileHandler(compiler, handlerCode(expr))
        None
      } catch {
        case e: ValidateException => Some(e.getMessage.takeWhile(_ != '#').trim)
      }
    val exprs = List(
      "try x catch h",
      "try x catch { h } finally println()",
      "try x catch { println(); h }",
      "try x catch f",
      "try x catch (t => x)",
      "try x catch recover",
      "try x catch (\"s\")",
      "{ val (a, b), (c, d) = try (x, x) catch (_ => (x, x)); a }",
    )
    for (expr <- exprs)
      assertEquals(expr, Some("Unpositioned tree"), validate(expr))
  }

  @Test
  def treeAtHandler(): Unit = {
    val compiler =
      newCompiler(extraArgs = "-Ystop-after:typer -Yrangepos -language:implicitConversions")
    import compiler.global._
    def check(expr: String, text: String, expected: String): Unit = {
      val code = handlerCode(expr)
      val body = compileHandler(compiler, code)
      val start = code.indexOf(text, code.indexOf(expr))
      val tree =
        new Locator(Position.range(body.pos.source, start, start, start + 1)).locateIn(body)
      assertEquals(text, expected,
        s"${tree.productPrefix}(${code.substring(tree.pos.start, tree.pos.end)})")
    }
    check("try x catch (h)", "x",
      "Ident(x)")
    check("try x catch (h)", "catch",
      "Try(try x catch (h))")
    check("try x catch (h)", "(",
      "Try(try x catch (h))")
    check("try x catch (h)", "h)",
      "Try(try x catch (h))")
    check("try x catch (h)", ")",
      "Try(try x catch (h))")
    check("try x catch { f }", "f",
      "Try(try x catch { f })")
    check("try x catch { f }", "}",
      "Try(try x catch { f })")
  }

  @Test
  def lineNumbersOfHandler(): Unit = {
    import scala.tools.testkit.ASMConverters.LineNumber
    val compiler = newCompiler()
    def check(expr: String, expected: Int*): Unit = {
      val code =
        s"def v(x: () => Int, h: PartialFunction[Throwable, Int], f: Throwable => Int, y: () => Unit) =\n$expr"
      val method = compiler.compileMethod(code, allowMessage = _ => true)
      assertEquals(expr, expected.toList,
        method.instructions.collect { case LineNumber(line, _) => line })
    }
    check("try x() catch h",
      2)
    check("try\n  x()\ncatch\n  h\nfinally\n  y()",
      3, 5, 7)
    check("try {\n  x()\n} catch {\n  f\n}",
      3, 5)
  }
}
