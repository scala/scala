package scala.tools.nsc.typechecker

import org.junit.Assert.{assertEquals, assertFalse, assertNotEquals}
import org.junit.Test

import scala.reflect.internal.util.Position
import scala.tools.nsc.reporters.StoreReporter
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

  private def indexedCode(stat: String): String =
    s"""|class M { def apply(k: Int): Int = k; def update(k: Int, v: Int): Unit = () }
        |class M2 { def apply(i: Int, j: Int): Int = i; def update(i: Int, j: Int, v: Int): Unit = () }
        |class D { def apply(k: Int = 0): Int = k; def update(k: Int, v: Int): Unit = () }
        |class N { def apply(k: Int)(implicit s: String): Int = k; def update(k: Int, v: Int): Unit = () }
        |class T { def apply[A](k: Int): Int = k; def update(k: Int, v: Int): Unit = () }
        |class B { def apply(k: Int): Int = k; def update(k: Int, v: => Int): Unit = () }
        |class W { @deprecated("", "") def apply(k: Int): Int = k; @deprecated("", "") def update(k: Int, v: Int): Unit = () }
        |class A { val b = new M }
        |class C {
        |  def apply(k: Int): Int = k
        |  def update(k: Int, v: Int): Unit = ()
        |  def f(): M = new M
        |  def i(): Int = 0
        |  implicit val s: String = ""
        |  def v(m: M, m2: M2, d: D, n: N, t: T, b: B, w: W, a: A, arr: Array[Int]): Unit = { $stat; () }
        |}
        |""".stripMargin

  private def compileIndexed(compiler: Compiler, code: String): compiler.global.Tree = {
    val run = compiler.newRun()
    run.compileSources(compiler.global.newSourceFile(code) :: Nil)
    assertFalse(code, compiler.global.reporter.hasErrors)
    run.units.next().body
  }

  /** The trees of the first `update` call in `tree`, without type trees. */
  private def indexedTrees(compiler: Compiler)(
      tree: compiler.global.Tree): List[compiler.global.Tree] = {
    import compiler.global._
    val update = tree.find {
      case Apply(Select(_, nme.update), _) => true
      case _                               => false
    }
    update.toList.flatMap(_.filter {
      case _: TypeTree => false
      case _           => true
    })
  }

  private def wordAtPoint(code: String, point: Int): String = {
    val word = code.drop(point).takeWhile(Character.isJavaIdentifierPart)
    if (word.isEmpty) code.substring(point, point + 1) else word
  }

  /** The kind of a tree and its range, in angle brackets if transparent,
   *  or the word at its point.
   */
  private def describeIndexed(code: String, kind: String, pos: Position): String =
    if (pos.isOpaqueRange) s"$kind(${code.substring(pos.start, pos.end)})"
    else if (pos.isRange) s"$kind<${code.substring(pos.start, pos.end)}>"
    else s"$kind at ${wordAtPoint(code, pos.point)}"

  private def checkIndexed(compiler: Compiler)(stat: String, expected: String*): Unit = {
    val code = indexedCode(stat)
    assertEquals(stat, expected.toList,
      indexedTrees(compiler)(compileIndexed(compiler, code))
        .map(t => describeIndexed(code, t.productPrefix, t.pos)))
  }

  @Test
  def rangePosOfIndexedAssignment(): Unit = {
    val compiler = newCompiler(extraArgs = "-Ystop-after:typer -Yrangepos")
    def check(stat: String, expected: String*): Unit = checkIndexed(compiler)(stat, expected: _*)
    check("m(0) += 1",
      "Apply(m(0) += 1)", "Select<m>", "Ident<m>", "Literal(0)",
      "Apply<m(0) += 1>", "Select<m(0) +=>",
      "Apply<m(0) += 1>", "Select<m>", "Ident at m", "Literal at 0",
      "Literal(1)")
    check("m.apply(0) += 1",
      "Apply(m.apply(0) += 1)", "Select<m>", "Ident(m)", "Literal(0)",
      "Apply<m.apply(0) += 1>", "Select<m.apply(0) +=>",
      "Apply<m.apply(0) += 1>", "Select<m.apply>", "Ident at m", "Literal at 0",
      "Literal(1)")
    check("m2(0, 2) += 1",
      "Apply(m2(0, 2) += 1)", "Select<m2>", "Ident<m2>", "Literal(0)", "Literal(2)",
      "Apply<m2(0, 2) += 1>", "Select<m2(0, 2) +=>",
      "Apply<m2(0, 2) += 1>", "Select<m2>", "Ident at m2", "Literal at 0", "Literal at 2",
      "Literal(1)")
    check("m(k = 0) += 1",
      "Apply(m(k = 0) += 1)", "Select<m>", "Ident<m>", "Literal(0)",
      "Apply<m(k = 0) += 1>", "Select<m(k = 0) +=>",
      "Apply<m(k = 0) += 1>", "Select<m>", "Ident at m", "Literal at 0",
      "Literal(1)")
    check("d() += 1",
      "Apply(d() += 1)", "Select<d>", "Ident<d>", "Ident at d",
      "Apply<d() += 1>", "Select<d() +=>",
      "Apply<d() += 1>", "Select<d>", "Ident at d", "Ident at d",
      "Literal(1)")
    check("n(0) += 1",
      "Apply(n(0) += 1)", "Select<n>", "Ident<n>", "Literal(0)",
      "Apply<n(0) += 1>", "Select<n(0) +=>",
      "Apply<n(0) += 1>", "Apply<n(0) += 1>", "Select<n>", "Ident at n", "Literal at 0",
      "Select at (", "This at (",
      "Literal(1)")
    check("t.apply[Int](0) += 1",
      "Apply(t.apply[Int](0) += 1)", "Select<t>", "Ident(t)", "Literal(0)",
      "Apply<t.apply[Int](0) += 1>", "Select<t.apply[Int](0) +=>",
      "Apply<t.apply[Int](0) += 1>", "TypeApply<t.apply>", "Select<t.apply>",
      "Ident at t", "Literal at 0",
      "Literal(1)")
    check("a.b(0) += 1",
      "Apply(a.b(0) += 1)", "Select<a.b>", "Select<a.b>", "Ident(a)", "Literal(0)",
      "Apply<a.b(0) += 1>", "Select<a.b(0) +=>",
      "Apply<a.b(0) += 1>", "Select<a.b>", "Select at b", "Ident at a", "Literal at 0",
      "Literal(1)")
    check("this(0) += 1",
      "Apply(this(0) += 1)", "Select<this>", "This<this>", "Literal(0)",
      "Apply<this(0) += 1>", "Select<this(0) +=>",
      "Apply<this(0) += 1>", "Select<this>", "This at this", "Literal at 0",
      "Literal(1)")
    check("f()(0) += 1",
      "Apply<f()(0) += 1>", "Select<f()>", "Ident at (", "Literal(0)",
      "Apply<f()(0) += 1>", "Select<f()(0) +=>",
      "Apply<f()(0) += 1>", "Select<f()>", "Ident at (", "Literal at 0",
      "Literal(1)")
    check("m(i()) += 1",
      "Apply<m(i()) += 1>", "Select<m>", "Ident<m>", "Ident at (",
      "Apply<m(i()) += 1>", "Select<m(i()) +=>",
      "Apply<m(i()) += 1>", "Select<m>", "Ident at m", "Ident at (",
      "Literal(1)")
    check("f()(i()) += 1",
      "Apply<f()(i()) += 1>", "Select<f()>", "Ident at (", "Ident at (",
      "Apply<f()(i()) += 1>", "Select<f()(i()) +=>",
      "Apply<f()(i()) += 1>", "Select<f()>", "Ident at (", "Ident at (",
      "Literal(1)")
    check("f().apply(i()) *= 2",
      "Apply<f().apply(i()) *= 2>", "Select<f()>", "Ident at (", "Ident at (",
      "Apply<f().apply(i()) *= 2>", "Select<f().apply(i()) *=>",
      "Apply<f().apply(i()) *= 2>", "Select<f().apply>", "Ident at (", "Ident at (",
      "Literal(2)")
    check("arr(0) += 1",
      "Apply(arr(0) += 1)", "Select<arr>", "Ident<arr>", "Literal(0)",
      "Apply<arr(0) += 1>", "Select<arr(0) +=>",
      "Apply<arr(0) += 1>", "Select<arr>", "Ident at arr", "Literal at 0",
      "Literal(1)")
    check("b(0) += 1",
      "Apply(b(0) += 1)", "Select<b>", "Ident<b>", "Literal(0)",
      "Apply<b(0) += 1>", "Select<b(0) +=>",
      "Apply<b(0) += 1>", "Select<b>", "Ident at b", "Literal at 0",
      "Literal(1)")
  }

  @Test
  def offsetPosOfIndexedAssignment(): Unit = {
    val compiler = newCompiler(extraArgs = "-Ystop-after:typer -Yrangepos:false")
    def check(stat: String, expected: String*): Unit = checkIndexed(compiler)(stat, expected: _*)
    check("m(0) += 1",
      "Apply((0) += 1)", "Select at m", "Ident at m", "Literal at 0",
      "Apply((0) += 1)", "Select((0) +=)",
      "Apply((0) += 1)", "Select at m", "Ident at m", "Literal at 0",
      "Literal at 1")
    check("m.apply(0) += 1",
      "Apply((0) += 1)", "Select at m", "Ident at m", "Literal at 0",
      "Apply((0) += 1)", "Select((0) +=)",
      "Apply((0) += 1)", "Select at m", "Ident at m", "Literal at 0",
      "Literal at 1")
    check("n(0) += 1",
      "Apply((0) += 1)", "Select at n", "Ident at n", "Literal at 0",
      "Apply((0) += 1)", "Select((0) +=)",
      "Apply((0) += 1)", "Apply((0) += 1)", "Select at n", "Ident at n", "Literal at 0",
      "Select at (", "This at (",
      "Literal at 1")
    check("f().apply(i()) *= 2",
      "Apply((i()) *= 2)", "Select at (", "Ident at (", "Ident at (",
      "Apply((i()) *= 2)", "Select((i()) *=)",
      "Apply((i()) *= 2)", "Select at (", "Ident at (", "Ident at (",
      "Literal at 2")
  }

  @Test
  def pointOfIndexedAssignment(): Unit =
    for (args <- List("-Yrangepos", "-Yrangepos:false")) {
      val compiler = newCompiler(extraArgs = s"-Ystop-after:typer $args")
      def check(stat: String, expected: String*): Unit = {
        val code = indexedCode(stat)
        val trees = indexedTrees(compiler)(compileIndexed(compiler, code))
        assertEquals(s"$args: $stat", expected.toList,
          trees.map(t => s"${t.productPrefix} at ${wordAtPoint(code, t.pos.point)}"))
      }
      check("m(0) += 1",
        "Apply at +", "Select at m", "Ident at m", "Literal at 0",
        "Apply at +", "Select at +",
        "Apply at +", "Select at m", "Ident at m", "Literal at 0",
        "Literal at 1")
      check("m.apply(0) += 1",
        "Apply at +", "Select at m", "Ident at m", "Literal at 0",
        "Apply at +", "Select at +",
        "Apply at +", "Select at m", "Ident at m", "Literal at 0",
        "Literal at 1")
      check("t.apply[Int](0) += 1",
        "Apply at +", "Select at t", "Ident at t", "Literal at 0",
        "Apply at +", "Select at +",
        "Apply at +", "TypeApply at t", "Select at t", "Ident at t", "Literal at 0",
        "Literal at 1")
      check("n(0) += 1",
        "Apply at +", "Select at n", "Ident at n", "Literal at 0",
        "Apply at +", "Select at +",
        "Apply at +", "Apply at +", "Select at n", "Ident at n", "Literal at 0",
        "Select at (", "This at (",
        "Literal at 1")
      check("f().apply(i()) *= 2",
        "Apply at *", "Select at (", "Ident at (", "Ident at (",
        "Apply at *", "Select at *",
        "Apply at *", "Select at (", "Ident at (", "Ident at (",
        "Literal at 2")
    }

  @Test
  def validatePosOfIndexedAssignment(): Unit = {
    val compiler = newCompiler(extraArgs = "-Ystop-after:typer -Yvalidate-pos:parser,typer")
    import compiler.global._
    def validate(stat: String): Option[String] =
      try {
        compileIndexed(compiler, indexedCode(stat))
        None
      } catch {
        case e: ValidateException => Some(e.getMessage.takeWhile(_ != '#').trim)
      }
    val stats = List(
      "m(0) += 1",
      "m.apply(0) += 1",
      "m2(0, 2) += 1",
      "m(k = 0) += 1",
      "d() += 1",
      "n(0) += 1",
      "t.apply[Int](0) += 1",
      "a.b(0) += 1",
      "this(0) += 1",
      "f()(0) += 1",
      "m(i()) += 1",
      "f()(i()) += 1",
      "f().apply(i()) *= 2",
      "arr(0) += 1",
      "b(0) += 1",
      "m(\n    0) += 1",
    )
    for (stat <- stats)
      assertEquals(stat, None, validate(stat))
  }

  @Test
  def treeAtIndexedAssignment(): Unit = {
    val compiler = newCompiler(extraArgs = "-Ystop-after:typer -Yrangepos")
    import compiler.global._
    def check(stat: String, text: String, expected: String): Unit = {
      val code = indexedCode(stat)
      val body = compileIndexed(compiler, code)
      val start = code.indexOf(text, code.indexOf(stat))
      val tree =
        new Locator(Position.range(body.pos.source, start, start, start + 1)).locateIn(body)
      assertEquals(s"$stat at $text", expected,
        s"${tree.productPrefix}(${code.substring(tree.pos.start, tree.pos.end)})")
    }
    check("m(0) += 1", "m",
      "Apply(m(0) += 1)")
    check("m(0) += 1", "(",
      "Apply(m(0) += 1)")
    check("m(0) += 1", "0",
      "Literal(0)")
    check("m(0) += 1", ")",
      "Apply(m(0) += 1)")
    check("m(0) += 1", "+",
      "Apply(m(0) += 1)")
    check("m(0) += 1", "1",
      "Literal(1)")
    check("m.apply(0) += 1", "m",
      "Ident(m)")
    check("m.apply(0) += 1", ".apply",
      "Apply(m.apply(0) += 1)")
    check("m.apply(0) += 1", "(",
      "Apply(m.apply(0) += 1)")
    check("m.apply(0) += 1", "0",
      "Literal(0)")
    check("m.apply(0) += 1", ")",
      "Apply(m.apply(0) += 1)")
    check("m.apply(0) += 1", "+",
      "Apply(m.apply(0) += 1)")
    check("m2(0, 2) += 1", ",",
      "Apply(m2(0, 2) += 1)")
    check("m(k = 0) += 1", "k =",
      "Apply(m(k = 0) += 1)")
    check("m(k = 0) += 1", "= 0",
      "Apply(m(k = 0) += 1)")
    check("t.apply[Int](0) += 1", "[",
      "Apply(t.apply[Int](0) += 1)")
    check("a.b(0) += 1", "a",
      "Ident(a)")
    check("this(0) += 1", "this",
      "Apply(this(0) += 1)")
    check("f()(0) += 1", "0",
      "Literal(0)")
    check("f().apply(i()) *= 2", "*",
      "Block(f().apply(i()) *= 2)")
  }

  @Test
  def deprecationOfIndexedAssignment(): Unit = {
    val compiler = newCompiler(extraArgs = "-Ystop-after:refchecks -deprecation -Yrangepos")
    def check(stat: String, expected: String*): Unit = {
      val code = indexedCode(stat)
      compileIndexed(compiler, code)
      val warnings = compiler.global.reporter.asInstanceOf[StoreReporter].infos.toList.map { info =>
        val pos   = info.pos
        val range = if (pos.isRange) code.substring(pos.start, pos.end) else ""
        s"${info.msg.split(' ')(1)}($range) at ${wordAtPoint(code, pos.point)}"
      }
      assertEquals(stat, expected.toList, warnings)
    }
    check("w(0) += 1",
      "update(w) at w", "apply(w) at w")
    check("w.apply(0) += 1",
      "update(w) at w", "apply(w.apply) at w")
  }

  @Test
  def lineNumbersOfIndexedAssignment(): Unit = {
    import scala.tools.testkit.ASMConverters.LineNumber
    val compiler = newCompiler()
    def check(stat: String, expected: Int*): Unit = {
      val method = getMethod(findClass(compiler.compileClasses(indexedCode(stat)), "C"), "v")
      assertEquals(stat, expected.toList,
        method.instructions.collect { case LineNumber(line, _) => line })
    }
    check("m(0) += 1",
      15)
    check("m(\n    0) += 1",
      15, 16, 15, 16)
    check("m.apply(\n    0) += 1",
      15, 16, 15, 16)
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
      "CaseDef(h)", "Bind at h")
    check("try x catch (h)",
      "CaseDef((h))", "Bind at (")
    check("try x catch { h } finally println()",
      "CaseDef({ h })", "Bind at {")
    check("try x catch { println(); h }",
      "CaseDef({ println(); h })", "Bind at {")
    check("try x catch f",
      "CaseDef(f)", "Bind at f")
    check("try x catch { f }",
      "CaseDef({ f })", "Bind at {")
    check("try x catch (t => x)",
      "CaseDef((t => x))", "Bind at (")
    check("try x catch recover",
      "CaseDef(recover)", "Bind at r")
    check("try x catch (\"s\")",
      "CaseDef((\"s\"))", "Bind at (")
    check("try x catch new PartialFunction[Throwable, Int] { def isDefinedAt(t: Throwable) = true; def apply(t: Throwable) = 2 }",
      "CaseDef(new PartialFunction[Throwable, Int] { def isDefinedAt(t: Throwable) = true; def apply(t: Throwable) = 2 })",
      "Bind at n")
    check("while (x > 0) try x catch (h)",
      "CaseDef((h))", "Bind at (")
    check("{ val (a, b), (c, d) = try (x, x) catch (_ => (x, x)); a }",
      "CaseDef at (", "Bind at (",
      "CaseDef((_ => (x, x)))", "Bind at (")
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
      assertEquals(expr, None, validate(expr))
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
      "CaseDef((h))")
    check("try x catch (h)", "h)",
      "Ident(h)")
    check("try x catch (h)", ")",
      "CaseDef((h))")
    check("try x catch { f }", "f",
      "Ident(f)")
    check("try x catch { f }", "}",
      "CaseDef({ f })")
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

  private def etaCode(expr: String): String =
    s"""|class C {
        |  def a(): Int = 1
        |  def c(): Int = 2
        |  def f(): C = this
        |  def g(x: Int)(y: Int): Int = x
        |  def h(x: => Int)(y: Int): Int = x
        |  def k(x: Int)(y: Int)(z: Int): Int = x
        |  def m(y: Int): Int = y
        |  def n(x: Int, y: Int)(z: Int): Int = x
        |  def v: Any = $expr
        |}
        |object O { def apply(x: Int)(y: Int): Int = x }
        |""".stripMargin

  private def compileEta(compiler: Compiler, code: String): compiler.global.Tree = {
    val run = compiler.newRun()
    run.compileSources(compiler.global.newSourceFile(code) :: Nil)
    assertFalse(code, compiler.global.reporter.hasErrors)
    run.units.next().body
  }

  private def etaTrees(compiler: Compiler)(
      tree: compiler.global.Tree): List[compiler.global.Tree] = {
    import compiler.global._
    val trees = List.newBuilder[Tree]
    tree.foreach {
      case t: ValDef if t.pos.isDefined && !t.symbol.isParameter =>
        trees += t
        t.rhs match {
          case f: Function => trees += f
          case _           =>
        }
      case _ =>
    }
    trees.result()
  }

  private def checkEta(compiler: Compiler)(expr: String, expected: String*): Unit = {
    val code = etaCode(expr)
    assertEquals(expr, expected.toList, etaTrees(compiler)(compileEta(compiler, code)).map { tree =>
      val pos = tree.pos
      if (pos.isRange) s"${tree.productPrefix}(${code.substring(pos.start, pos.end)})"
      else s"${tree.productPrefix} at ${code.charAt(pos.point)}"
    })
  }

  @Test
  def rangePosOfEtaExpansion(): Unit = {
    val compiler = newCompiler(extraArgs = "-Ystop-after:typer -Yrangepos")
    def check(expr: String, expected: String*): Unit = checkEta(compiler)(expr, expected: _*)
    check("g(c()) _",
      "ValDef(c())")
    check("h(c()) _",
      "ValDef(c())",
      "Function(c())")
    check("f().m _",
      "ValDef(f())")
    check("k(a())(c()) _",
      "ValDef(a())",
      "ValDef(c())")
    check("n(y = a(), x = c()) _",
      "ValDef(a())",
      "ValDef(c())")
    check("g(c()): (Int => Int)",
      "ValDef(c())")
    check("O(c()) _",
      "ValDef(c())")
  }

  @Test
  def offsetPosOfEtaExpansion(): Unit = {
    val compiler = newCompiler(extraArgs = "-Ystop-after:typer -Yrangepos:false")
    def check(expr: String, expected: String*): Unit = checkEta(compiler)(expr, expected: _*)
    check("g(c()) _",
      "ValDef at (")
    check("h(c()) _",
      "ValDef at (",
      "Function at (")
  }

  @Test
  def validatePosOfEtaExpansion(): Unit = {
    val compiler = newCompiler(extraArgs = "-Ystop-after:typer -Yvalidate-pos:typer")
    import compiler.global._
    def check(expr: String, expected: Option[String]): Unit = {
      val result =
        try {
          compileEta(compiler, etaCode(expr))
          None
        } catch {
          case e: ValidateException => Some(e.getMessage.takeWhile(_ != '[').trim)
        }
      assertEquals(expr, expected, result)
    }
    check("g(c()) _",
      None)
    check("h(c()) _",
      None)
    check("f().m _",
      None)
    check("k(a())(c()) _",
      None)
    check("n(y = a(), x = c()) _",
      None)
    check("g(c()): (Int => Int)",
      None)
    check("O(c()) _",
      None)
  }

  @Test
  def treeAtEtaExpansion(): Unit = {
    val compiler = newCompiler(extraArgs = "-Ystop-after:typer -Yrangepos")
    import compiler.global._
    def check(expr: String, text: String, expected: String): Unit = {
      val code = etaCode(expr)
      val body = compileEta(compiler, code)
      val start = code.indexOf(text, code.indexOf(expr))
      val tree =
        new Locator(Position.range(body.pos.source, start, start, start + 1)).locateIn(body)
      assertEquals(text, expected,
        s"${tree.productPrefix}(${code.substring(tree.pos.start, tree.pos.end)})")
    }
    check("g(c()) _", "g",
      "Select(g)")
    check("g(c()) _", "c",
      "Select(c)")
    check("g(c()) _", "()",
      "Apply(c())")
    check("h(c()) _", "c",
      "Select(c)")
    check("h(c()) _", "()",
      "Apply(c())")
  }

  @Test
  def pointOfEtaExpansion(): Unit =
    for (args <- List("-Yrangepos", "-Yrangepos:false")) {
      val compiler = newCompiler(extraArgs = s"-Ystop-after:typer $args")
      def check(expr: String, expected: String*): Unit = {
        val code = etaCode(expr)
        val start = code.indexOf(expr)
        assertEquals(args, expected.toList.map(arg => code.indexOf(arg, start) + arg.indexOf('(')),
          etaTrees(compiler)(compileEta(compiler, code)).map(_.pos.point))
      }
      check("h(c()) _", "c()", "c()")
      check("k(a())(c()) _", "a()", "c()")
    }

  private def dynamicCode(expr: String): String =
    s"""|import scala.language.dynamics
        |class D extends Dynamic {
        |  def selectDynamic[T](name: String): D = this
        |  def applyDynamic[T](name: String)(arg: T): D = this
        |  def applyDynamicNamed(name: String)(arg: (String, Int)): D = this
        |  def updateDynamic(name: String)(value: Int): Unit = ()
        |}
        |class C {
        |  def v(d: D): Any = $expr
        |}
        |""".stripMargin

  private def compileDynamic(compiler: Compiler, code: String): compiler.global.Tree = {
    val run = compiler.newRun()
    run.compileSources(compiler.global.newSourceFile(code) :: Nil)
    assertFalse(code, compiler.global.reporter.hasErrors)
    run.units.next().body
  }

  /** The trees of each dynamic call in `tree`, and the type arguments of its type application. */
  private def dynamicTrees(compiler: Compiler)(
      tree: compiler.global.Tree): List[compiler.global.Tree] = {
    import compiler.global._
    def isDynamic(t: Tree) = treeInfo.dissectCore(t) match {
      case sel: Select => treeInfo.isApplyDynamicName(sel.name)
      case _           => false
    }
    tree.collect {
      case t: TypeApply if isDynamic(t)                => t :: t.args
      case t @ (_: Apply | _: Select) if isDynamic(t) => t :: Nil
    }.flatten
  }

  private def wordAt(code: String, offset: Int): String = {
    val word = code.drop(offset).takeWhile(Character.isJavaIdentifierPart)
    if (word.isEmpty) code.substring(offset, offset + 1) else word
  }

  /** The kind of a tree and its range, in angle brackets if transparent,
   *  or the word at its offset.
   */
  private def describe(code: String, kind: String, pos: Position): String =
    if (pos.isOpaqueRange) s"$kind(${code.substring(pos.start, pos.end)})"
    else if (pos.isRange) s"$kind<${code.substring(pos.start, pos.end)}>"
    else s"$kind at ${wordAt(code, pos.point)}"

  private def checkDynamic(compiler: Compiler)(expr: String, expected: String*): Unit = {
    val code = dynamicCode(expr)
    assertEquals(expr, expected.toList,
      dynamicTrees(compiler)(compileDynamic(compiler, code))
        .map(t => describe(code, t.productPrefix, t.pos)))
  }

  @Test
  def rangePosOfDynamicCall(): Unit = {
    val compiler = newCompiler(extraArgs = "-Ystop-after:typer -Yrangepos")
    def check(expr: String, expected: String*): Unit = checkDynamic(compiler)(expr, expected: _*)
    check("d.sel",
      "Apply(d.sel)", "TypeApply<d.sel>", "TypeTree at sel", "Select<d.sel>")
    check("d.app(1)",
      "Apply(d.app(1))", "Apply(d.app)", "TypeApply<d.app>", "TypeTree at app", "Select<d.app>")
    check("d.app[Int](1)",
      "Apply(d.app[Int](1))", "Apply(d.app[Int)", "TypeApply(d.app[Int)", "TypeTree(Int)",
      "Select<d.app>")
    check("d.nam(x = 1)",
      "Apply(d.nam(x = 1))", "Apply(d.nam)", "Select<d.nam>")
    check("d.upd = 1",
      "Apply(d.upd = 1)", "Apply(d.upd)", "Select<d.upd>")
    check("d app 1",
      "Apply(d app 1)", "Apply(d app)", "TypeApply<d app>", "TypeTree at app", "Select<d app>")
    check("d(1)",
      "Apply(d(1))", "Apply(d)", "TypeApply<d>", "TypeTree at d", "Select<d>")
    check("d.sel.app(1)",
      "Apply(d.sel.app(1))", "Apply(d.sel.app)",
      "TypeApply<d.sel.app>", "TypeTree at app", "Select<d.sel.app>",
      "Apply(d.sel)", "TypeApply<d.sel>", "TypeTree at sel", "Select<d.sel>")
  }

  @Test
  def pointOfDynamicCall(): Unit = {
    val compiler = newCompiler(extraArgs = "-Ystop-after:typer -Yrangepos")
    def check(expr: String, expected: String*): Unit = {
      val code = dynamicCode(expr)
      assertEquals(expr, expected.toList,
        dynamicTrees(compiler)(compileDynamic(compiler, code))
          .map(t => s"${t.productPrefix} at ${wordAt(code, t.pos.point)}"))
    }
    check("d.sel",
      "Apply at sel", "TypeApply at sel", "TypeTree at sel", "Select at sel")
    check("d.app(1)",
      "Apply at (", "Apply at app", "TypeApply at app", "TypeTree at app", "Select at app")
    check("d.upd = 1",
      "Apply at upd", "Apply at upd", "Select at upd")
    check("d app 1",
      "Apply at app", "Apply at app", "TypeApply at app", "TypeTree at app", "Select at app")
    check("d(1)",
      "Apply at (", "Apply at d", "TypeApply at d", "TypeTree at d", "Select at d")
  }

  @Test
  def offsetPosOfDynamicCall(): Unit = {
    val compiler = newCompiler(extraArgs = "-Ystop-after:typer -Yrangepos:false")
    def check(expr: String, expected: String*): Unit = checkDynamic(compiler)(expr, expected: _*)
    check("d.sel",
      "Apply at sel", "TypeApply at sel", "TypeTree at sel", "Select at sel")
    check("d.app(1)",
      "Apply at (", "Apply at app", "TypeApply at app", "TypeTree at app", "Select at app")
    check("d.upd = 1",
      "Apply(upd = )", "Apply at upd", "Select at upd")
  }

  @Test
  def validatePosOfDynamicCall(): Unit = {
    val compiler = newCompiler(extraArgs = "-Ystop-after:typer -Yvalidate-pos:typer")
    import compiler.global._
    def validate(expr: String): Option[String] =
      try {
        compileDynamic(compiler, dynamicCode(expr))
        None
      } catch {
        case e: ValidateException => Some(e.getMessage.takeWhile(_ != '#').trim)
      }
    val exprs = List(
      "d.sel",
      "d.app(1)",
      "d.app[Int](1)",
      "d.nam(x = 1)",
      "d.upd = 1",
      "d app 1",
      "d(1)",
      "d.sel.app(1)",
    )
    for (expr <- exprs)
      assertEquals(expr, None, validate(expr))
  }

  @Test
  def treeAtDynamicCall(): Unit = {
    val compiler = newCompiler(extraArgs = "-Ystop-after:typer -Yrangepos")
    import compiler.global._
    def check(expr: String, text: String, expected: String): Unit = {
      val code = dynamicCode(expr)
      val body = compileDynamic(compiler, code)
      val start = code.indexOf(text, code.indexOf(expr))
      val tree =
        new Locator(Position.range(body.pos.source, start, start, start + 1)).locateIn(body)
      assertEquals(text, expected,
        s"${tree.productPrefix}(${code.substring(tree.pos.start, tree.pos.end)})")
    }
    check("d.sel", "d",
      "Ident(d)")
    check("d.sel", "sel",
      "Apply(d.sel)")
    check("d.app[Int](1)", "app",
      "TypeApply(d.app[Int)")
    check("d.app[Int](1)", "[",
      "TypeApply(d.app[Int)")
    check("d.upd = 1", "upd",
      "Apply(d.upd)")
    check("d.upd = 1", "=",
      "Apply(d.upd = 1)")
  }

  @Test
  def lineNumbersOfDynamicCall(): Unit = {
    import scala.tools.testkit.ASMConverters.LineNumber
    val compiler = newCompiler()
    def check(expr: String, expected: Int*): Unit = {
      val method = getMethod(findClass(compiler.compileClasses(dynamicCode(expr)), "C"), "v")
      assertEquals(expr, expected.toList,
        method.instructions.collect { case LineNumber(line, _) => line })
    }
    check("d.sel",
      9)
    check("d\n    .sel",
      9, 10)
    check("d\n    .app(\"a\")",
      9, 10)
    check("d.app(\n    d.sel)",
      9, 10)
  }
}
