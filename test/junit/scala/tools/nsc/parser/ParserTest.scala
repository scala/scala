package scala.tools.nsc.parser

import org.junit.Test
import org.junit.runner.RunWith
import org.junit.runners.JUnit4
import org.junit.Assert._

import scala.reflect.internal.util.{FreshNameCreator, Position}
import scala.tools.nsc.reporters.StoreReporter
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

  /** The kind and the position of each definition, match and typed expression in `tree`. */
  private def definitionTrees(compiler: Compiler)(
      tree: compiler.global.Tree): List[(String, Position)] = {
    import compiler.global._
    tree.collect {
      case t @ (_: ValDef | _: Match | _: Typed) if t.pos.isDefined => (t.productPrefix, t.pos)
    }
  }

  private def parseDefinitions(compiler: Compiler, code: String): List[(String, Position)] = {
    val run = compiler.newRun()
    run.compileSources(compiler.global.newSourceFile(code) :: Nil)
    definitionTrees(compiler)(run.units.toList.head.body)
  }

  private def rangesOfDefinitions(code: String, positions: List[(String, Position)]): List[String] =
    positions.collect {
      case (kind, pos) if pos.isRange => s"$kind(${code.substring(pos.start, pos.end)})"
    }

  private def checkDefinition(definition: String, expected: String*): Unit = {
    val code = s"object O { $definition }"
    val positions = parseDefinitions(compiler, code)
    assertFalse(compiler.global.reporter.hasErrors)
    assertEquals(expected.toList, rangesOfDefinitions(code, positions))
  }

  @Test
  def rangePosOfPatternDefinition(): Unit = {
    checkDefinition("val (a, b) = t",
      "ValDef((a, b) = t)",
      "Match((a, b) = t)",
      "ValDef(val (a, b) = t)", "ValDef(val (a, b) = t)")
    checkDefinition("val (a, b) = (t)",
      "ValDef((a, b) = (t))",
      "Match((a, b) = (t))",
      "ValDef(val (a, b) = (t))", "ValDef(val (a, b) = (t))")
    checkDefinition("val (a, b) = ( t )",
      "ValDef((a, b) = ( t ))",
      "Match((a, b) = ( t ))",
      "ValDef(val (a, b) = ( t ))", "ValDef(val (a, b) = ( t ))")
    checkDefinition("val (a, b) = ((t))",
      "ValDef((a, b) = ((t)))",
      "Match((a, b) = ((t)))",
      "ValDef(val (a, b) = ((t)))", "ValDef(val (a, b) = ((t)))")
    checkDefinition("val (a, b) = (t, u)",
      "ValDef((a, b) = (t, u))",
      "Match((a, b) = (t, u))",
      "ValDef(val (a, b) = (t, u))", "ValDef(val (a, b) = (t, u))")
    checkDefinition("val (a, b) = { t }",
      "ValDef((a, b) = { t })",
      "Match((a, b) = { t })",
      "ValDef(val (a, b) = { t })", "ValDef(val (a, b) = { t })")
    checkDefinition("val (a, b) = { t; u }",
      "ValDef((a, b) = { t; u })",
      "Match((a, b) = { t; u })",
      "ValDef(val (a, b) = { t; u })", "ValDef(val (a, b) = { t; u })")
  }

  @Test
  def rangePosOfPatternDefinitionWithOneVariable(): Unit = {
    checkDefinition("val Some(x) = (e)",
      "ValDef(val Some(x) = (e))",
      "Match(Some(x) = (e))")
    checkDefinition("val Some(x) = { e }",
      "ValDef(val Some(x) = { e })",
      "Match(Some(x) = { e })")
  }

  @Test
  def rangePosOfPatternDefinitionWithoutVariables(): Unit = {
    checkDefinition("val Some(_) = (e)",
      "ValDef(val Some(_) = (e))",
      "Match(Some(_) = (e))")
    checkDefinition("val _ = (e)",
      "ValDef(val _ = (e))",
      "Match(_ = (e))")
  }

  @Test
  def rangePosOfPatternDefinitionWithModifiers(): Unit = {
    checkDefinition("var (a, b) = (t)",
      "ValDef((a, b) = (t))",
      "Match((a, b) = (t))",
      "ValDef(var (a, b) = (t))", "ValDef(var (a, b) = (t))")
    checkDefinition("lazy val (a, b) = (t)",
      "ValDef((a, b) = (t))",
      "Match((a, b) = (t))",
      "ValDef(lazy val (a, b) = (t))", "ValDef(lazy val (a, b) = (t))")
    checkDefinition("def f = { val (a, b) = (t); a }",
      "ValDef((a, b) = (t))",
      "Match((a, b) = (t))",
      "ValDef(val (a, b) = (t))", "ValDef(val (a, b) = (t))")
    checkDefinition("def f = { lazy val (a, b) = (t); a }",
      "ValDef((a, b) = (t))",
      "Match((a, b) = (t))",
      "ValDef(lazy val (a, b) = (t))", "ValDef(lazy val (a, b) = (t))")
  }

  @Test
  def rangePosOfPatternDefinitionWithType(): Unit = {
    checkDefinition("val (a, b): T = (t)",
      "ValDef((a, b): T = (t))",
      "Match((a, b): T = (t))",
      "Typed(T = (t))",
      "ValDef(val (a, b): T = (t))", "ValDef(val (a, b): T = (t))")
    checkDefinition("val Some(x): Option[Int] = (e)",
      "ValDef(val Some(x): Option[Int] = (e))",
      "Match(Some(x): Option[Int] = (e))",
      "Typed(Option[Int] = (e))")
  }

  @Test
  def rangePosOfPatternDefinitionWithSeveralPatterns(): Unit =
    checkDefinition("val (a, b), (c, d) = (t)",
      "ValDef((a, b), (c, d) = (t))",
      "Match((a, b), (c, d) = (t))",
      "ValDef(val (a, b), (c, d) = (t))", "ValDef(val (a, b), (c, d) = (t))",
      "ValDef((c, d) = (t))",
      "Match((c, d) = (t))",
      "ValDef(val (a, b), (c, d) = (t))", "ValDef(val (a, b), (c, d) = (t))")

  @Test
  def rangePosOfPatternDefinitionBeforeOtherCode(): Unit = {
    checkDefinition("val (a, b) = (t) // comment\n",
      "ValDef((a, b) = (t))",
      "Match((a, b) = (t))",
      "ValDef(val (a, b) = (t))", "ValDef(val (a, b) = (t))")
    checkDefinition("val (a, b) = (t) /* comment */",
      "ValDef((a, b) = (t))",
      "Match((a, b) = (t))",
      "ValDef(val (a, b) = (t))", "ValDef(val (a, b) = (t))")
    checkDefinition("val (a, b) = (t)\n\n  def w = 1",
      "ValDef((a, b) = (t))",
      "Match((a, b) = (t))",
      "ValDef(val (a, b) = (t))", "ValDef(val (a, b) = (t))")
    checkDefinition("val (a, b) = (t); val z = 1",
      "ValDef((a, b) = (t))",
      "Match((a, b) = (t))",
      "ValDef(val (a, b) = (t))", "ValDef(val (a, b) = (t))",
      "ValDef(val z = 1)")
    checkDefinition("val (a, b) = t\n\n  def w = 1",
      "ValDef((a, b) = t)",
      "Match((a, b) = t)",
      "ValDef(val (a, b) = t)", "ValDef(val (a, b) = t)")
  }

  @Test
  def rangePosOfPatternDefinitionAtEndOfFile(): Unit = {
    val code = "val (a, b) = (t)"
    compiler.newRun()
    assertEquals(
      List(
        "ValDef((a, b) = (t))",
        "Match((a, b) = (t))",
        "ValDef(val (a, b) = (t))", "ValDef(val (a, b) = (t))"),
      rangesOfDefinitions(code,
        compiler.global.newUnitParser(code).parseStats().flatMap(definitionTrees(compiler)(_))))
  }

  @Test
  def rangePosOfPatternDefinitionWithXml(): Unit = {
    checkDefinition("val (a, b) = <a/>\n\n  def w = 1",
      "ValDef((a, b) = <a/>)",
      "Match((a, b) = <a/>)",
      "ValDef(val (a, b) = <a/>)", "ValDef(val (a, b) = <a/>)")
    checkDefinition("val (a, b) = <a/> /* comment */",
      "ValDef((a, b) = <a/>)",
      "Match((a, b) = <a/>)",
      "ValDef(val (a, b) = <a/>)", "ValDef(val (a, b) = <a/>)")
    checkDefinition("val (a, b) = (<a/>)",
      "ValDef((a, b) = (<a/>))",
      "Match((a, b) = (<a/>))",
      "ValDef(val (a, b) = (<a/>))", "ValDef(val (a, b) = (<a/>))")
  }

  @Test
  def rangePosOfVariableDefinition(): Unit = {
    checkDefinition("val x = (e)",
      "ValDef(val x = (e))")
    checkDefinition("val x: Int = { e }",
      "ValDef(val x: Int = { e })")
    checkDefinition("val x, y = (e)",
      "ValDef(val x, y = (e))", "ValDef(val x, y = (e))")
    checkDefinition("var x: Int = _",
      "ValDef(var x: Int = _)")
  }

  @Test
  def rangePosOfPatternDefinitionWithoutRightSide(): Unit = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = compilerArgs)
    val code = "object O { val (a, b) = }"
    val positions = parseDefinitions(compiler, code)
    assertTrue(compiler.global.reporter.hasErrors)
    assertEquals(
      List(
        "ValDef((a, b) = )",
        "Match((a, b) = )",
        "ValDef(val (a, b) =)", "ValDef(val (a, b) =)"),
      rangesOfDefinitions(code, positions))
  }

  @Test
  def rangePosOfSymbolOfPatternDefinition(): Unit = {
    val compiler =
      BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:typer -Yvalidate-pos:parser,typer")
    def check(definition: String, expected: String): Unit = {
      import compiler.global._
      val code = s"class C(t: (Int, Int)) { $definition }"
      val run = compiler.newRun()
      run.compileSources(newSourceFile(code) :: Nil)
      assertFalse(reporter.hasErrors)
      assertEquals(List(expected), run.units.toList.head.body.collect {
        case t: ValDef if t.symbol.isArtifact =>
          code.substring(t.symbol.pos.start, t.symbol.pos.end)
      })
    }
    check("val (a, b) = (t)",
      "(a, b) = (t)")
    check("var (a, b) = { t }",
      "(a, b) = { t }")
    check("val (a, b): (Int, Int) = (t)",
      "(a, b): (Int, Int) = (t)")
    check("def f = { val (a, b) = (t); a }",
      "(a, b) = (t)")
    check("def f = { lazy val (a, b) = (t); a }",
      "(a, b) = (t)")
  }

  @Test
  def rangePosOfWarningOnImplicitPatternDefinition(): Unit = {
    val compiler = BytecodeTesting.newCompiler(
      extraArgs = "-Ystop-after:typer -Yvalidate-pos:parser,typer -deprecation")
    import compiler.global._
    val code = "class C { def f = { implicit val Some(_) = (Option(1)); 1 } }"
    compiler.newRun().compileSources(newSourceFile(code) :: Nil)
    val List(pos) = reporter.asInstanceOf[StoreReporter].infos.toList.map(_.pos): @unchecked
    assertEquals(
      "Some(_) = (Option(1))",
      code.substring(pos.start, pos.end))
    assertEquals(code.indexOf("(_"), pos.point)
  }

  @Test
  def treeAtEndOfPatternDefinition(): Unit = {
    import compiler.global._
    def check(definition: String, text: String, expected: String): Unit = {
      val code = s"object O { def v = { $definition; 1 } }"
      val run = compiler.newRun()
      val src = newSourceFile(code)
      run.compileSources(src :: Nil)
      val end = code.indexOf(text) + text.length
      val tree =
        new Locator(rangePos(src, end - 1, end - 1, end)).locateIn(run.units.toList.head.body)
      assertEquals(expected,
        s"${tree.productPrefix}(${code.substring(tree.pos.start, tree.pos.end)})")
    }
    check("val (a, b) = (t)", "= (t",
      "Ident(t)")
    check("val (a, b) = (t)", "= (t)",
      "Block({ val (a, b) = (t); 1 })")
    check("val Some(x) = (e)", "= (e)",
      "ValDef(val Some(x) = (e))")
    check("val (a, b): T = (t)", "= (t",
      "Ident(t)")
    check("val (a, b): T = (t)", "= (t)",
      "Typed(T = (t))")
    check("val Some(x): T = (e)", "= (e)",
      "Typed(T = (e))")
  }

  @Test
  def pointOfPatternDefinition(): Unit = {
    val code = "object O { val (a, b): T = (t) }"
    val expected = List("(a", "(a", "t)", "a,", "b)")
    def points(positions: List[(String, Position)]) =
      positions.map { case (_, pos) => code.substring(pos.point, pos.point + 2) }
    assertEquals(expected, points(parseDefinitions(compiler, code)))
    val offsetCompiler =
      BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos:false")
    val offsets = parseDefinitions(offsetCompiler, code)
    assertFalse(offsets.exists(_._2.isRange))
    assertEquals(expected, points(offsets))
  }

  @Test
  def offsetPosOfPatternDefinitionWithOperator(): Unit = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos:false")
    val code = "object O { val (a, b) = (t ++ u) }"
    assertEquals(
      List(
        "ValDef((a, b) = (t ++ u))",
        "Match((a, b) = (t ++ u))"),
      rangesOfDefinitions(code, parseDefinitions(compiler, code)))
  }

  private def checkTyped(compiler: Compiler)(definition: String, expected: String*): Unit = {
    val code = s"object O { $definition }"
    val positions = parseDefinitions(compiler, code)
    assertFalse(compiler.global.reporter.hasErrors)
    assertEquals(expected.toList, positions.collect {
      case ("Typed", pos) if pos.isRange =>
        s"${if (pos.isTransparent) "transparent " else ""}${code.substring(pos.start, pos.end)}"
    })
  }

  @Test
  def rangePosOfTypeOfPatternDefinitions(): Unit = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos")
    def check(definition: String, expected: String*): Unit =
      checkTyped(compiler)(definition, expected: _*)
    check("val (a, b): T = (t)",
      "T = (t)")
    check("val (a, b), (c, d): T = (t)",
      "transparent T = (t)",
      "T = (t)")
    check("val (a, b), (c, d), (e, f): T = { t }",
      "transparent T = { t }",
      "transparent T = { t }",
      "T = { t }")
    check("val Some(a), Some(b): Option[Int] = e",
      "transparent Option[Int] = e",
      "Option[Int] = e")
    check("val List(a), List(b): List[Int] = e",
      "transparent List[Int] = e",
      "List[Int] = e")
    check("val (a, b), c: T = (t)",
      "transparent T = (t)")
    check("val c, (a, b): T = (t)",
      "T = (t)")
    check("val (a, b), _: T = t",
      "transparent T = t",
      "_: T")
    check("val Some(_), (a, b): T = t",
      "transparent T = t",
      "T = t")
    check("var (a, b), (c, d): T = t",
      "transparent T = t",
      "T = t")
    check("lazy val (a, b), (c, d): T = t",
      "transparent T = t",
      "T = t")
    check("def f = { val (a, b), (c, d): T = t; a }",
      "transparent T = t",
      "T = t")
  }

  @Test
  def rangePosOfTypeOfPatternDefinitionsWithXml(): Unit = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos")
    def check(definition: String, expected: String*): Unit =
      checkTyped(compiler)(definition, expected: _*)
    check("val (a, b): T = <a/>",
      "T = <a/>")
    check("val (a, b), (c, d): T = <a/>",
      "transparent T = <a/>",
      "T = <a/>")
    check("val (a, b), (c, d): T = (<a/>)",
      "transparent T = (<a/>)",
      "T = (<a/>)")
  }

  private def typedPatternDefinitions(definition: String): String =
    s"class C { def v(t: (Int, Int), o: Option[Int]) = { $definition; 1 } }"

  @Test
  def validatePosOfTypeOfPatternDefinitions(): Unit = {
    val argsOfCompilers = List(
      "-Ystop-after:parser -Yvalidate-pos:parser",
      "-Ystop-after:typer -Yvalidate-pos:typer",
      "-Ystop-after:typer -Yvalidate-pos:typer -Xlint:valpattern -Wunused:patvars",
    )
    val cases = List(
      "val (a, b), (c, d): (Int, Int) = (t)",
      "val (a, b), (c, d), (e, f): (Int, Int) = { t }",
      "val Some(a), Some(b): Option[Int] = o",
      "val (a, b), c: (Int, Int) = t",
      "val (a, b), _: (Int, Int) = t",
      "val Some(_), Some(a): Option[Int] = o",
      "var (a, b), (c, d): (Int, Int) = t",
      "lazy val (a, b), (c, d): (Int, Int) = t",
    )
    for (args <- argsOfCompilers) {
      val compiler = BytecodeTesting.newCompiler(extraArgs = args)
      import compiler.global._
      def validate(definition: String): Option[String] =
        try {
          parseDefinitions(compiler, typedPatternDefinitions(definition))
          assertFalse(definition, reporter.hasErrors)
          None
        } catch {
          case e: ValidateException => Some(e.getMessage)
        }
      for (definition <- cases)
        assertEquals(s"$args: $definition", None, validate(definition))
    }
  }

  @Test
  def treeAtTypeOfPatternDefinitions(): Unit =
    for (phaseName <- List("parser", "typer")) {
      val compiler = BytecodeTesting.newCompiler(extraArgs = s"-Ystop-after:$phaseName -Yrangepos")
      import compiler.global._
      def check(definition: String, text: String, expected: String): Unit = {
        val code = typedPatternDefinitions(definition)
        val run = compiler.newRun()
        val src = newSourceFile(code)
        run.compileSources(src :: Nil)
        assertFalse(reporter.hasErrors)
        val start = code.indexOf(text, code.indexOf(definition))
        val tree =
          new Locator(rangePos(src, start, start, start + 1)).locateIn(run.units.next().body)
        assertEquals(s"$phaseName: $text", expected,
          s"${tree.productPrefix}(${code.substring(tree.pos.start, tree.pos.end)})")
      }
      check("val (a, b), (c, d): (Int, Int) = (t)", "= (",
        "Typed((Int, Int) = (t))")
      check("val (a, b), (c, d): (Int, Int) = (t)", "(t",
        "Typed((Int, Int) = (t))")
      check("val (a, b), (c, d): (Int, Int) = (t)", "t);",
        "Ident(t)")
      check("val (a, b), c: (Int, Int) = (t)", "= (",
        "Block({ val (a, b), c: (Int, Int) = (t); 1 })")
      check("val (a, b), c: (Int, Int) = (t)", "(t",
        "Block({ val (a, b), c: (Int, Int) = (t); 1 })")
      check("val (a, b), c: (Int, Int) = (t)", "t);",
        "Ident(t)")
      check("val c, (a, b): (Int, Int) = (t)", "= (",
        "Typed((Int, Int) = (t))")
    }

  @Test
  def pointOfTypeOfPatternDefinitions(): Unit = {
    val code = "object O { val (a, b), (c, d): T = (t) }"
    def check(args: String, expected: String*): Unit = {
      val positions = parseDefinitions(
        BytecodeTesting.newCompiler(extraArgs = s"-Ystop-after:parser $args"), code)
      assertEquals(args, expected.toList,
        positions.collect { case ("Typed", pos) => code.substring(pos.point, pos.point + 2) })
    }
    check("-Yrangepos", "t)", "t)")
    check("-Yrangepos:false", "t)", "t)")
  }

  @Test
  def offsetPosOfTypeOfPatternDefinitions(): Unit = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos:false")
    checkTyped(compiler)("val (a, b), (c, d): T = (t)")
    checkTyped(compiler)("val (a, b), c: T = (t)")
  }

  @Test
  def lineNumbersOfPatternDefinitions(): Unit = {
    import scala.tools.testkit.ASMConverters.LineNumber
    val code =
      "def v(t: () => (Int, Int)): Int = {\nval (a, b),\n(c, d): (Int, Int) =\nt()\na + d\n}"
    assertEquals(
      List(4, 2, 4, 2, 4, 3, 4, 3, 5),
      BytecodeTesting.newCompiler().compileMethod(code).instructions.collect {
        case LineNumber(line, _) => line
      })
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

  /** The position of each pattern binding in `code`. */
  private def binds(compiler: Compiler, code: String): List[Position] = {
    import compiler.global._
    val run = new Run
    run.compileSources(newSourceFile(code) :: Nil)
    assertFalse(reporter.hasErrors)
    run.units.toList.head.body.collect { case t: Bind => t.pos }
  }

  private def checkBinds(code: String, expected: String*): Unit =
    assertEquals(expected.toList, binds(compiler, code).collect {
      case pos if pos.isRange => code.substring(pos.start, pos.end)
    })

  @Test
  def rangePosOfBind(): Unit = {
    checkBinds("object O { f { case y @ _ => } }",
      "y @ _")
    checkBinds("object O { f { case y @ Some(_) => } }",
      "y @ Some(_)")
    checkBinds("object O { f { case y @ (z: Int) => } }",
      "y @ (z: Int)", "z: Int")
    checkBinds("object O { f { case y @ ((_: Int)) => } }",
      "y @ ((_: Int))")
    checkBinds("object O { f { case y @ ( _: Int ) => } }",
      "y @ ( _: Int )")
    checkBinds("object O { f { case y @ (z @ (_: Int)) => } }",
      "y @ (z @ (_: Int))", "z @ (_: Int)")
    checkBinds("object O { f { case y @ (_, _) => } }",
      "y @ (_, _)")
    checkBinds("object O { f { case _ @ (z: Int) => } }",
      "z: Int")
  }

  @Test
  def rangePosOfBindWithOperators(): Unit = {
    checkBinds("object O { f { case y @ ((_: Int) | (_: Long)) => } }",
      "y @ ((_: Int) | (_: Long))")
    checkBinds("object O { f { case y @ (_: Int) | (_: Long) => } }",
      "y @ (_: Int)")
    checkBinds("object O { f { case y @ (_ :: _) => } }",
      "y @ (_ :: _)")
    checkBinds("object O { f { case y @ (_) :: (_) => } }",
      "y @ (_) :: (_)")
    checkBinds("object O { f { case List(y @ (_: Int), z @ _*) => } }",
      "y @ (_: Int)", "z @ _*")
  }

  @Test
  def rangePosOfBindWithXml(): Unit = {
    checkBinds("object O { f { case y @ <a>{_*}</a> => } }",
      "y @ <a>{_*}</a>")
    checkBinds("object O { f { case y @ (<a>{_*}</a>) => } }",
      "y @ (<a>{_*}</a>)")
  }

  @Test
  def rangePosOfBindInDefinition(): Unit = {
    checkBinds("object O { val y @ (Some(_)) = x }",
      "y @ (Some(_))")
    checkBinds("object O { val (y @ (z: Int)) = 1 }",
      "y @ (z: Int)", "z: Int")
    checkBinds("object O { for (y @ (Some(_)) <- xs) yield y }",
      "y @ (Some(_))")
  }

  @Test
  def rangePosOfSymbolOfBind(): Unit = {
    val compiler =
      BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:typer -Yvalidate-pos:parser,typer")
    def check(code: String, expected: String): Unit = {
      import compiler.global._
      val run = new Run
      run.compileSources(newSourceFile(code) :: Nil)
      assertFalse(reporter.hasErrors)
      assertEquals(List(expected), run.units.toList.head.body.collect {
        case t: DefTree if t.name == TermName("y") && t.symbol.pos.isRange =>
          code.substring(t.symbol.pos.start, t.symbol.pos.end)
      })
    }
    check("object O { def f = { val y @ (_: Int) = 1; y } }",
      "y @ (_: Int)")
    check("object O { def f = for (y @ (_: Int) <- List(1)) yield y }",
      "y @ (_: Int)")
    check("object O { def f(x: Any) = x match { case y @ (_: Int) => y } }",
      "y @ (_: Int)")
  }

  @Test
  def treeAtEndOfBind(): Unit = {
    import compiler.global._
    def check(code: String, text: String, expected: String): Unit = {
      val run = new Run
      val src = newSourceFile(code)
      run.compileSources(src :: Nil)
      val start = code.indexOf(text)
      val pos = Position.range(src, start, start, start + text.length)
      assertEquals(expected, new Locator(pos).locateIn(run.units.toList.head.body).productPrefix)
    }
    val code = "object O { f { case y @ (_: Int) => } }"
    check(code, "y", "Bind")
    check(code, "(", "Bind")
    check(code, "Int", "Ident")
    check(code, ")", "Bind")
  }

  @Test
  def pointOfBind(): Unit = {
    val code = "object O { f { case y @ (_: Int) => } }"
    val List(pos) = binds(compiler, code): @unchecked
    assertEquals(code.indexOf("y @"), pos.point)
    val offsetCompiler =
      BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos:false")
    val List(offsetPos) = binds(offsetCompiler, code): @unchecked
    assertFalse(offsetPos.isRange)
    assertEquals(code.indexOf("y @"), offsetPos.point)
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

  private def parseHandler(compiler: Compiler, code: String): compiler.global.Tree = {
    val run = compiler.newRun()
    run.compileSources(compiler.global.newSourceFile(code) :: Nil)
    assertFalse(code, compiler.global.reporter.hasErrors)
    run.units.next().body
  }

  /** The positions of each `try` in `tree`, of its handlers and of their right sides. */
  private def handlers(compiler: Compiler)(
      tree: compiler.global.Tree): List[(Position, List[(Position, Position)])] = {
    import compiler.global._
    tree.collect { case t: Try => (t.pos, t.catches.map(c => (c.pos, c.body.pos))) }
  }

  private def checkHandlers(compiler: Compiler)(expr: String, expected: String*): Unit = {
    val code = s"object O { def v = $expr }"
    assertEquals(expected.toList,
      handlers(compiler)(parseHandler(compiler, code)).flatMap(_._2).collect {
        case (pos, _) if pos.isRange => code.substring(pos.start, pos.end)
      })
  }

  @Test
  def rangePosOfHandler(): Unit = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos")
    def check(expr: String, expected: String*): Unit = checkHandlers(compiler)(expr, expected: _*)
    check("try x catch h",
      "h")
    check("try x catch p.h",
      "p.h")
    check("try x catch (h)",
      "(h)")
    check("try x catch ( h )",
      "( h )")
    check("try x catch { h }",
      "{ h }")
    check("try x catch { h; g }",
      "{ h; g }")
    check("try x catch { val f = h; f }",
      "{ val f = h; f }")
    check("try x catch {}",
      "{}")
    check("try x catch (e => h)",
      "(e => h)")
    check("try x catch new P { }",
      "new P { }")
    check("try\n  x\ncatch\n  h",
      "h")
    check("try x catch (try y catch (h))",
      "(try y catch (h))", "(h)")
  }

  @Test
  def rangePosOfHandlerBeforeFinally(): Unit = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos")
    def check(expr: String, expected: String*): Unit = checkHandlers(compiler)(expr, expected: _*)
    check("try x catch h finally y",
      "h")
    check("try { x } catch { h } finally { y }",
      "{ h }")
  }

  @Test
  def rangePosOfHandlerBeforeOtherCode(): Unit = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos")
    def check(expr: String, expected: String*): Unit = checkHandlers(compiler)(expr, expected: _*)
    check("try x catch (h) // comment\n",
      "(h)")
    check("{ try x catch (h)\n\n y }",
      "(h)")
    check("{ try x catch (h); y }",
      "(h)")
    check("c match { case 1 => try x catch (h) case 2 => y }",
      "(h)")
    check("if (c) try x catch (h) else y",
      "(h)")
    check("if (c) try x catch (h); else y",
      "(h)")
    check("while (c) try x catch (h)",
      "(h)")
    check("{ val (a, b), (c, d) = try x catch h; a }",
      "h")
  }

  @Test
  def rangePosOfHandlerWithCases(): Unit = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos")
    def check(expr: String, expected: String*): Unit = checkHandlers(compiler)(expr, expected: _*)
    check("try x catch { case a => b; case c => d }",
      "a => b", "c => d")
  }

  @Test
  def validatePosOfHandler(): Unit = {
    val compiler =
      BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yvalidate-pos:parser")
    import compiler.global._
    def validate(expr: String): Option[String] =
      try {
        parseHandler(compiler, s"object O { def v = $expr }")
        None
      } catch {
        case e: ValidateException => Some(e.getMessage)
      }
    for (expr <- List("try x catch h", "try x catch (h)", "try x catch { h } finally y",
                      "try x catch { h; g }", "try x catch {}"))
      assertEquals(expr, None, validate(expr))
  }

  @Test
  def treeAtHandler(): Unit = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos")
    import compiler.global._
    def check(expr: String, text: String, expected: String): Unit = {
      val code = s"object O { def v = $expr }"
      val body = parseHandler(compiler, code)
      val start = code.indexOf(text, code.indexOf(expr))
      val tree =
        new Locator(Position.range(body.pos.source, start, start, start + 1)).locateIn(body)
      assertEquals(text, expected,
        s"${tree.productPrefix}(${code.substring(tree.pos.start, tree.pos.end)})")
    }
    check("try x catch (h)", "try",
      "Try(try x catch (h))")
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
    check("try x catch { h } finally y", "}",
      "CaseDef({ h })")
    check("try x catch { h } finally y", "finally",
      "Try(try x catch { h } finally y)")
  }

  @Test
  def pointOfHandler(): Unit = {
    val code = "object O { def v = try x catch (h) }"
    def points(args: String): List[String] = {
      val compiler = BytecodeTesting.newCompiler(extraArgs = s"-Ystop-after:parser $args")
      val List((tryPos, List((casePos, bodyPos)))) =
        handlers(compiler)(parseHandler(compiler, code)): @unchecked
      List(tryPos, casePos, bodyPos).map(pos => code.substring(pos.point, pos.point + 2))
    }
    assertEquals(
      List("tr", "(h", "h)"),
      points("-Yrangepos"))
    assertEquals(
      List("tr", "tr", "h)"),
      points("-Yrangepos:false"))
  }

  @Test
  def offsetPosOfHandler(): Unit = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos:false")
    for (expr <- List("try x catch h", "try x catch { h } finally y"))
      assertFalse(handlers(compiler)(parseHandler(compiler, s"object O { def v = $expr }"))
        .flatMap(_._2).exists(_._1.isRange))
  }

  /** The kind and the position of each call, closure and value of the `for` in `tree`. */
  private def forTrees(compiler: Compiler)(tree: compiler.global.Tree): List[(String, Position)] = {
    import compiler.global._
    tree.collect {
      case t: Apply if t.fun.hasAttachment[ForAttachment.type] => (t.productPrefix, t.pos)
      case t: Function                                         => (t.productPrefix, t.pos)
      case t: ValDef if t.rhs.nonEmpty                         => (t.productPrefix, t.pos)
    }
  }

  private def parseFor(compiler: Compiler, code: String): List[(String, Position)] = {
    import compiler.global._
    val run = new Run
    run.compileSources(newSourceFile(code) :: Nil)
    assertFalse(reporter.hasErrors)
    forTrees(compiler)(run.units.toList.head.body)
  }

  private def ranges(code: String, positions: List[(String, Position)]): List[String] =
    positions.collect {
      case (kind, pos) if pos.isRange => s"$kind(${code.substring(pos.start, pos.end)})"
    }

  private def checkFor(expr: String, expected: String*): Unit = {
    val code = s"object O { def v = $expr }"
    assertEquals(expected.toList, ranges(code, parseFor(compiler, code)))
  }

  @Test
  def rangePosOfForYield(): Unit = {
    checkFor("for (x <- xs) yield x",
      "Apply(for (x <- xs) yield x)",
      "Function(x <- xs) yield x)")
    checkFor("for (x <- xs) yield (x)",
      "Apply(for (x <- xs) yield (x))",
      "Function(x <- xs) yield (x))")
    checkFor("for (x <- xs) yield ( x )",
      "Apply(for (x <- xs) yield ( x ))",
      "Function(x <- xs) yield ( x ))")
    checkFor("for (x <- xs) yield (x, x)",
      "Apply(for (x <- xs) yield (x, x))",
      "Function(x <- xs) yield (x, x))")
    checkFor("for (x <- xs) yield { x }",
      "Apply(for (x <- xs) yield { x })",
      "Function(x <- xs) yield { x })")
    checkFor("for (x <- xs) yield { x; x }",
      "Apply(for (x <- xs) yield { x; x })",
      "Function(x <- xs) yield { x; x })")
  }

  @Test
  def rangePosOfForeach(): Unit = {
    checkFor("for (x <- xs) x",
      "Apply(for (x <- xs) x)",
      "Function(x <- xs) x)")
    checkFor("for (x <- xs) (x)",
      "Apply(for (x <- xs) (x))",
      "Function(x <- xs) (x))")
    checkFor("for (x <- xs) { x }",
      "Apply(for (x <- xs) { x })",
      "Function(x <- xs) { x })")
  }

  @Test
  def rangePosOfForWithGenerators(): Unit = {
    checkFor("for (x <- xs; y <- ys) yield (y)",
      "Apply(for (x <- xs; y <- ys) yield (y))",
      "Function(x <- xs; y <- ys) yield (y))",
      "Apply(y <- ys) yield (y))",
      "Function(y <- ys) yield (y))")
    checkFor("for { x <- xs; y <- ys } yield (y)",
      "Apply(for { x <- xs; y <- ys } yield (y))",
      "Function(x <- xs; y <- ys } yield (y))",
      "Apply(y <- ys } yield (y))",
      "Function(y <- ys } yield (y))")
    checkFor("for (Some(x) <- xs) yield (x)",
      "Apply(for (Some(x) <- xs) yield (x))",
      "Function(Some(x) <- xs) yield (x))")
    checkFor("for (x <- xs) yield (for (y <- ys) yield (y))",
      "Apply(for (x <- xs) yield (for (y <- ys) yield (y)))",
      "Function(x <- xs) yield (for (y <- ys) yield (y)))",
      "Apply(for (y <- ys) yield (y))",
      "Function(y <- ys) yield (y))")
  }

  @Test
  def rangePosOfForWithRefutablePattern(): Unit = {
    import compiler.global._
    val code = "object O { def v = for (Some(x) <- xs) yield (x) }"
    val run = new Run
    run.compileSources(newSourceFile(code) :: Nil)
    assertEquals(
      List(
        "Match(Some(x) <- xs) yield (x))",
        "CaseDef(Some(x) <- xs) yield (x))"),
      ranges(code, run.units.toList.head.body.collect {
        case t @ (_: Match | _: CaseDef) => (t.productPrefix, t.pos)
      }))
  }

  @Test
  def rangePosOfForWithGuards(): Unit = {
    checkFor("for (x <- xs if x) yield x",
      "Apply(for (x <- xs if x) yield x)",
      "Apply(xs if x)",
      "Function(x <- xs if x)",
      "Function(x <- xs if x) yield x)")
    checkFor("for (x <- xs if (x)) yield x",
      "Apply(for (x <- xs if (x)) yield x)",
      "Apply(xs if (x))",
      "Function(x <- xs if (x))",
      "Function(x <- xs if (x)) yield x)")
    checkFor("for (x <- xs; if (x)) yield x",
      "Apply(for (x <- xs; if (x)) yield x)",
      "Apply(xs; if (x))",
      "Function(x <- xs; if (x))",
      "Function(x <- xs; if (x)) yield x)")
    checkFor("for { x <- xs\n if { x }\n } yield x",
      "Apply(for { x <- xs\n if { x }\n } yield x)",
      "Apply(xs\n if { x })",
      "Function(x <- xs\n if { x })",
      "Function(x <- xs\n if { x }\n } yield x)")
    checkFor("for (x <- xs if (x) if (y)) yield x",
      "Apply(for (x <- xs if (x) if (y)) yield x)",
      "Apply(xs if (x) if (y))",
      "Apply(xs if (x))",
      "Function(x <- xs if (x))",
      "Function(x <- xs if (x) if (y))",
      "Function(x <- xs if (x) if (y)) yield x)")
    checkFor("for (Some(x) <- xs if (x)) yield x",
      "Apply(for (Some(x) <- xs if (x)) yield x)",
      "Apply(xs if (x))",
      "Function((x) <- xs if (x))",
      "Function(Some(x) <- xs if (x)) yield x)")
  }

  @Test
  def rangePosOfForWithValues(): Unit = {
    checkFor("for (x <- xs; y = x) yield y",
      "Apply(for (x <- xs; y = x) yield y)",
      "Apply(x <- xs; y = x)",
      "Function(x <- xs; y = x)",
      "ValDef(y = x)",
      "Function(x <- xs; y = x) yield y)")
    checkFor("for (x <- xs; y = (x)) yield y",
      "Apply(for (x <- xs; y = (x)) yield y)",
      "Apply(x <- xs; y = (x))",
      "Function(x <- xs; y = (x))",
      "ValDef(y = (x))",
      "Function(x <- xs; y = (x)) yield y)")
    checkFor("for (x <- xs; y = { x }; z = (y)) yield z",
      "Apply(for (x <- xs; y = { x }; z = (y)) yield z)",
      "Apply(x <- xs; y = { x }; z = (y))",
      "Function(x <- xs; y = { x }; z = (y))",
      "ValDef(y = { x })",
      "ValDef(z = (y))",
      "Function(x <- xs; y = { x }; z = (y)) yield z)")
    checkFor("for (x <- xs; (y, z) = (x)) yield y",
      "Apply(for (x <- xs; (y, z) = (x)) yield y)",
      "Apply(x <- xs; (y, z) = (x))",
      "Function(x <- xs; (y, z) = (x))",
      "ValDef((y, z) = (x))",
      "ValDef(y)",
      "ValDef(z)",
      "Function(x <- xs; (y, z) = (x)) yield y)")
  }

  @Test
  def rangePosOfForWithGuardsAndValues(): Unit = {
    checkFor("for (x <- xs; y = (x) if (y)) yield y",
      "Apply(for (x <- xs; y = (x) if (y)) yield y)",
      "Apply(x <- xs; y = (x) if (y))",
      "Apply(x <- xs; y = (x))",
      "Function(x <- xs; y = (x))",
      "ValDef(y = (x))",
      "Function(x <- xs; y = (x) if (y))",
      "Function(x <- xs; y = (x) if (y)) yield y)")
    checkFor("for (x <- xs if (x); y = (x)) yield y",
      "Apply(for (x <- xs if (x); y = (x)) yield y)",
      "Apply(x <- xs if (x); y = (x))",
      "Apply(xs if (x))",
      "Function(x <- xs if (x))",
      "Function(x <- xs if (x); y = (x))",
      "ValDef(y = (x))",
      "Function(x <- xs if (x); y = (x)) yield y)")
  }

  @Test
  def rangePosOfForBeforeOtherCode(): Unit = {
    checkFor("for (x <- xs) yield x\n\n  def w = 1",
      "Apply(for (x <- xs) yield x)",
      "Function(x <- xs) yield x)")
    checkFor("for (x <- xs) yield (x)\n\n  def w = 1",
      "Apply(for (x <- xs) yield (x))",
      "Function(x <- xs) yield (x))")
    checkFor("for (x <- xs) yield (x) // comment\n",
      "Apply(for (x <- xs) yield (x))",
      "Function(x <- xs) yield (x))")
    checkFor("for (x <- xs) yield (x) /* comment */",
      "Apply(for (x <- xs) yield (x))",
      "Function(x <- xs) yield (x))")
    checkFor("c match { case 1 => for (x <- xs) yield (x) case 2 => 2 }",
      "Apply(for (x <- xs) yield (x))",
      "Function(x <- xs) yield (x))")
    checkFor("if (c) for (x <- xs) yield (x) else 2",
      "Apply(for (x <- xs) yield (x))",
      "Function(x <- xs) yield (x))")
  }

  @Test
  def rangePosOfForWithXml(): Unit = {
    checkFor("for (x <- xs) yield <a/>\n\n  def w = 1",
      "Apply(for (x <- xs) yield <a/>)",
      "Function(x <- xs) yield <a/>)")
    checkFor("for { x <- xs; y = <a/>\n } yield y",
      "Apply(for { x <- xs; y = <a/>\n } yield y)",
      "Apply(x <- xs; y = <a/>)",
      "Function(x <- xs; y = <a/>)",
      "ValDef(y = <a/>)",
      "Function(x <- xs; y = <a/>\n } yield y)")
  }

  @Test
  def rangePosOfTypedFor(): Unit = {
    val compiler =
      BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:typer -Yvalidate-pos:parser,typer")
    val code =
      """|class C(xs: List[Int], os: List[Option[Int]], ps: List[(Int, Int)]) {
         |  for (x <- xs) yield (x)
         |  for (x <- xs) yield { x }
         |  for (x <- xs) (println(x))
         |  for (x <- xs) { println(x) }
         |  for (x <- xs; y <- xs) yield (y)
         |  for { x <- xs; y <- xs } yield (y)
         |  for (Some(x) <- os) yield (x)
         |  for (x <- xs) yield (for (y <- xs) yield (y))
         |  for (x <- xs if (x > 0) if (x > 1)) yield (x) // comment
         |  for { x <- xs; if { x > 0 } } yield x
         |  for (Some(x) <- os if (x > 0)) yield x
         |  for (x <- xs; y = { x }; z = (y)) yield z
         |  for (p <- ps; (y, z) = (p)) yield y
         |  for (x <- xs; y = (x) if (y > 0)) yield y
         |  for (x <- xs if (x > 0); y = (x)) yield y
         |  xs match { case Nil => for (x <- xs) yield (x) case _ => 2 }
         |}
         |""".stripMargin
    compiler.newRun().compileSources(compiler.global.newSourceFile(code) :: Nil)
    assertFalse(compiler.global.reporter.hasErrors)
  }

  @Test
  def rangePosOfForFromTrees(): Unit = {
    import compiler.global._
    new Run
    val code = "x <- xs if c; y = d"
    val src = newSourceFile(code)
    def ident(name: String) = {
      val start = code.indexOf(name)
      Ident(TermName(name)).setPos(rangePos(src, start, start, start + name.length))
    }
    def bind(name: String) = Bind(TermName(name), Ident(nme.WILDCARD)).setPos(ident(name).pos)
    val enums = List(gen.ValFrom(bind("x"), ident("xs")), gen.Filter(ident("c")),
      gen.ValEq(bind("y"), ident("d")))
    val tree = gen.mkFor(enums, gen.Yield(Ident(TermName("y"))))(new FreshNameCreator)
    assertEquals(
      List("Apply(xs if c)", "Function(x <- xs if c)", "ValDef(y = d)"),
      ranges(code, forTrees(compiler)(tree)))
  }

  @Test
  def treeAtEndOfFor(): Unit = {
    import compiler.global._
    def check(expr: String, text: String, expected: String): Unit = {
      val code = s"object O { def v = $expr }"
      val run = new Run
      val src = newSourceFile(code)
      run.compileSources(src :: Nil)
      val end = code.indexOf(text) + text.length
      val tree =
        new Locator(rangePos(src, end - 1, end - 1, end)).locateIn(run.units.toList.head.body)
      assertEquals(expected,
        s"${tree.productPrefix}(${code.substring(tree.pos.start, tree.pos.end)})")
    }
    check("for (x <- xs) yield x", "yield x",
      "Ident(x)")
    check("for (x <- xs) yield (x)", "yield (x",
      "Ident(x)")
    check("for (x <- xs) yield (x)", "yield (x)",
      "Apply(for (x <- xs) yield (x))")
    check("for (x <- xs) { x }", "{ x }",
      "Apply(for (x <- xs) { x })")
    check("for (x <- xs; y <- ys) yield (y)", "yield (y)",
      "Apply(y <- ys) yield (y))")
    check("for (x <- xs if (x)) yield x", "if (x)",
      "Apply(xs if (x))")
    check("for (x <- xs; y = (x)) yield y", "y = (x)",
      "ValDef(y = (x))")
  }

  @Test
  def pointOfFor(): Unit = {
    val code = "object O { def v = for (x <- xs if (x); y = (x)) yield (y) }"
    val expected = List("<-", "<-", "xs", "xs", "<-", "y ", "<-")
    def points(positions: List[(String, Position)]) =
      positions.map { case (_, pos) => code.substring(pos.point, pos.point + 2) }
    assertEquals(expected, points(parseFor(compiler, code)))
    val offsetCompiler =
      BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos:false")
    val offsets = parseFor(offsetCompiler, code)
    assertFalse(offsets.exists(_._2.isRange))
    assertEquals(expected, points(offsets))
  }

  private def loopCode(loop: String): String =
    s"object O { def v(c: Boolean, d: Boolean, x: Int, y: Int): Any = $loop }"

  private def compileLoop(compiler: Compiler, code: String): compiler.global.Tree = {
    val run = compiler.newRun()
    run.compileSources(compiler.global.newSourceFile(code) :: Nil)
    assertFalse(code, compiler.global.reporter.hasErrors)
    run.units.next().body
  }

  /** The kind and the position of each tree of the first loop in `tree`. */
  private def loopTrees(compiler: Compiler)(
      tree: compiler.global.Tree): List[(String, Position)] = {
    import compiler.global._
    tree.collect { case t: LabelDef => t }.take(1)
      .flatMap(_.collect { case t => (t.productPrefix, t.pos) })
  }

  private def checkLoop(compiler: Compiler)(loop: String, expected: String*): Unit = {
    val code = loopCode(loop)
    assertEquals(expected.toList, loopTrees(compiler)(compileLoop(compiler, code)).collect {
      case (kind @ ("LabelDef" | "If" | "Block"), pos) if pos.isRange =>
        s"${if (pos.isTransparent) "transparent " else ""}$kind(${code.substring(pos.start, pos.end)})"
    })
  }

  @Test
  def rangePosOfWhile(): Unit = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos")
    def check(loop: String, expected: String*): Unit = checkLoop(compiler)(loop, expected: _*)
    check("while (c) x",
      "LabelDef(while (c) x)",
      "If(while (c) x)",
      "transparent Block(while (c) x)")
    check("while (c) (x)",
      "LabelDef(while (c) (x))",
      "If(while (c) (x))",
      "transparent Block(while (c) (x)")
    check("while (c) { x }",
      "LabelDef(while (c) { x })",
      "If(while (c) { x })",
      "transparent Block(while (c) { x)")
    check("while (c) { x; y }",
      "LabelDef(while (c) { x; y })",
      "If(while (c) { x; y })",
      "transparent Block(while (c) { x; y })",
      "Block({ x; y })")
    check("while (true) {}",
      "LabelDef(while (true) {})",
      "If(while (true) {})",
      "transparent Block(while (true) {})")
    check("while (\n  c &&\n  d) x",
      "LabelDef(while (\n  c &&\n  d) x)",
      "If(while (\n  c &&\n  d) x)",
      "transparent Block(while (\n  c &&\n  d) x)")
    check("while (c)\n  x\n",
      "LabelDef(while (c)\n  x)",
      "If(while (c)\n  x)",
      "transparent Block(while (c)\n  x)")
    check("{ while (c) x; y }",
      "LabelDef(while (c) x)",
      "If(while (c) x)",
      "transparent Block(while (c) x)")
    check("while (List(c).exists(a => a)) x",
      "LabelDef(while (List(c).exists(a => a)) x)",
      "If(while (List(c).exists(a => a)) x)",
      "transparent Block(while (List(c).exists(a => a)) x)")
  }

  @Test
  def rangePosOfWhileWithXml(): Unit = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos")
    def check(loop: String, expected: String*): Unit = checkLoop(compiler)(loop, expected: _*)
    check("while (c) <a/>",
      "LabelDef(while (c) <a/>)",
      "If(while (c) <a/>)",
      "transparent Block(while (c) <a/>)")
  }

  @Test
  def rangePosOfDoWhile(): Unit = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos")
    def check(loop: String, expected: String*): Unit = checkLoop(compiler)(loop, expected: _*)
    check("do x while (c)",
      "LabelDef(do x while (c))",
      "Block(do x while (c))",
      "transparent If(do x while (c)")
    check("do (x) while (c)",
      "LabelDef(do (x) while (c))",
      "Block(do (x) while (c))",
      "transparent If(do (x) while (c)")
    check("do { x; y } while (c)",
      "LabelDef(do { x; y } while (c))",
      "Block(do { x; y } while (c))",
      "Block({ x; y })",
      "transparent If(do { x; y } while (c)")
    check("do {} while (true)",
      "LabelDef(do {} while (true))",
      "Block(do {} while (true))",
      "transparent If(do {} while (true)")
    check("do x; while (c)",
      "LabelDef(do x; while (c))",
      "Block(do x; while (c))",
      "transparent If(do x; while (c)")
    check("do\n  x\nwhile (\n  c\n)",
      "LabelDef(do\n  x\nwhile (\n  c\n))",
      "Block(do\n  x\nwhile (\n  c\n))",
      "transparent If(do\n  x\nwhile (\n  c)")
    check("{ do x while (c); y }",
      "LabelDef(do x while (c))",
      "Block(do x while (c))",
      "transparent If(do x while (c)")
  }

  @Test
  def rangePosOfNestedLoop(): Unit = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos")
    def check(loop: String, expected: String*): Unit = checkLoop(compiler)(loop, expected: _*)
    check("while (c) while (d) x",
      "LabelDef(while (c) while (d) x)",
      "If(while (c) while (d) x)",
      "transparent Block(while (c) while (d) x)",
      "LabelDef(while (d) x)",
      "If(while (d) x)",
      "transparent Block(while (d) x)")
    check("while (c) do x while (d)",
      "LabelDef(while (c) do x while (d))",
      "If(while (c) do x while (d))",
      "transparent Block(while (c) do x while (d))",
      "LabelDef(do x while (d))",
      "Block(do x while (d))",
      "transparent If(do x while (d)")
    check("do while (d) x while (c)",
      "LabelDef(do while (d) x while (c))",
      "Block(do while (d) x while (c))",
      "LabelDef(while (d) x)",
      "If(while (d) x)",
      "transparent Block(while (d) x)",
      "transparent If(do while (d) x while (c)")
  }

  private val loops = List(
    "while (c) x",
    "while (c) { x; y }",
    "while (true) {}",
    "while (List(c).exists(a => a)) x",
    "while (c) while (d) x",
    "do x while (c)",
    "do { x; y } while (c)",
    "do {} while (true)",
    "do while (d) x while (c)",
    "{ while (c) x; do y while (d); x }",
  )

  @Test
  def validatePosOfLoop(): Unit =
    for (phaseName <- List("parser", "typer")) {
      val compiler = BytecodeTesting.newCompiler(
        extraArgs = s"-Ystop-after:$phaseName -Yvalidate-pos:$phaseName")
      import compiler.global._
      def validate(loop: String): Option[String] =
        try {
          compileLoop(compiler, loopCode(loop))
          None
        } catch {
          case e: ValidateException => Some(e.getMessage)
        }
      for (loop <- loops)
        assertEquals(s"$phaseName: $loop", None, validate(loop))
    }

  @Test
  def treeAtLoop(): Unit =
    for (phaseName <- List("parser", "typer")) {
      val compiler = BytecodeTesting.newCompiler(extraArgs = s"-Ystop-after:$phaseName -Yrangepos")
      import compiler.global._
      def check(loop: String, text: String, expected: String): Unit = {
        val code = loopCode(loop)
        val body = compileLoop(compiler, code)
        val start = code.indexOf(text, code.indexOf(loop))
        val tree =
          new Locator(Position.range(body.pos.source, start, start, start + 1)).locateIn(body)
        assertEquals(
          s"$phaseName: $text",
          expected,
          s"${tree.productPrefix}(${code.substring(tree.pos.start, tree.pos.end)})")
      }
      check("while (c) x", "while",
        "If(while (c) x)")
      check("while (c) x", "(c",
        "If(while (c) x)")
      check("while (c) x", "c)",
        "Ident(c)")
      check("while (c) x", " x",
        "If(while (c) x)")
      check("while (c) x", "x",
        "Ident(x)")
      check("while (c && d) x", "d)",
        "Ident(d)")
      check("while (c) { x }", "{",
        "If(while (c) { x })")
      check("while (c) { x }", "}",
        "If(while (c) { x })")
      check("while (c) while (d) x", "c)",
        "Ident(c)")
      check("while (c) while (d) x", "d)",
        "Ident(d)")
      check("do x while (c)", "do",
        "Block(do x while (c))")
      check("do x while (c)", "x",
        "Ident(x)")
      check("do x while (c)", "while",
        "Block(do x while (c))")
      check("do x while (c)", "c)",
        "Ident(c)")
      check("do x while (c)", ")",
        "Block(do x while (c))")
      check("do { x; y } while (c)", "y",
        "Ident(y)")
      check("do { x; y } while (c)", "}",
        "Block({ x; y })")
    }

  @Test
  def pointOfLoop(): Unit =
    for (args <- List("-Yrangepos", "-Yrangepos:false")) {
      val compiler = BytecodeTesting.newCompiler(extraArgs = s"-Ystop-after:parser $args")
      def check(loop: String, expected: String*): Unit = {
        val code = loopCode(loop)
        val trees = loopTrees(compiler)(compileLoop(compiler, code))
        assertEquals(args, args == "-Yrangepos", trees.exists(_._2.isRange))
        assertEquals(args, expected.toList,
          trees.map { case (kind, pos) => s"$kind at ${code.charAt(pos.point)}" })
      }
      check("while (c) x",
        "LabelDef at w", "If at w", "Ident at c", "Block at w",
        "Ident at x", "Apply at x", "Ident at x", "Literal at w")
      check("do x while (c)",
        "LabelDef at d", "Block at d", "Ident at x", "If at d",
        "Ident at c", "Apply at d", "Ident at d", "Literal at d")
    }

  @Test
  def lineNumbersOfLoop(): Unit = {
    import scala.tools.testkit.ASMConverters.LineNumber
    val compiler = BytecodeTesting.newCompiler()
    def check(loop: String, expected: Int*): Unit = {
      val method = compiler.compileMethod(
        s"def v(c: () => Boolean, d: () => Boolean, x: () => Unit, y: () => Unit) = {\n$loop\n}")
      assertEquals(loop, expected.toList,
        method.instructions.collect { case LineNumber(line, _) => line })
    }
    check("while (c()) x()",
      2)
    check("while (\n  c() &&\n  d())\n{\n  x()\n  y()\n}",
      3, 4, 6, 7, 5, 2)
    check("while (\n  c() &&\n  d()) x()",
      3, 4, 4, 2)
    check("while (c())\n  while (d())\n    x()",
      2, 3, 4, 3, 2)
    check("do x() while (c())",
      2)
    check("do {\n  x()\n  y()\n} while (\n  c() &&\n  d())",
      3, 4, 6, 7, 2)
  }

  /** The kind, the range and the point of each package object's package, and of the package's
   *  name, in `code`.
   */
  private def packageObjects(compiler: Compiler, code: String): List[String] = {
    import compiler.global._
    val run = compiler.newRun()
    run.compileSources(newSourceFile(code) :: Nil)
    val trees = List.newBuilder[Tree]
    run.units.next().body.foreach {
      case t: PackageDef
          if t.stats.exists { case m: ModuleDef => m.name == nme.PACKAGE case _ => false } =>
        trees += t += t.pid
      case _ =>
    }
    trees.result().map { t =>
      val pos = t.pos
      val range = if (pos.isRange) s"(${code.substring(pos.start, pos.end)})" else ""
      s"${t.productPrefix}$range at ${code.drop(pos.point).takeWhile(_ != ' ')}"
    }
  }

  @Test
  def rangePosOfPackageObject(): Unit = {
    def check(code: String, expected: String*): Unit = {
      assertEquals(code, expected.toList, packageObjects(compiler, code))
      assertFalse(code, compiler.global.reporter.hasErrors)
    }
    check("package object a0 { def x = 1 }",
      "PackageDef(package object a0 { def x = 1 }) at a0",
      "Ident at a0")
    check("package p\npackage object a1 { def x = 1 }",
      "PackageDef(package object a1 { def x = 1 }) at a1",
      "Ident at a1")
    check("class A\npackage object a2 { def x = 1 }",
      "PackageDef(package object a2 { def x = 1 }) at a2",
      "Ident at a2")
    check("/** A package. */\npackage object a3 { def x = 1 }",
      "PackageDef(package object a3 { def x = 1 }) at a3",
      "Ident at a3")
  }

  @Test
  def rangePosOfPackageObjectWithoutName(): Unit = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos")
    val code = "package object { def x = 1 }"
    assertEquals(List(
      "PackageDef(package object { def x = 1 }) at {",
      "Ident at {"),
      packageObjects(compiler, code))
    assertTrue(compiler.global.reporter.hasErrors)
  }

  @Test
  def offsetPosOfPackageObject(): Unit = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos:false")
    assertEquals(List(
      "PackageDef at a0",
      "Ident at a0"),
      packageObjects(compiler, "package object a0 { def x = 1 }"))
  }

  @Test
  def rangePosOfSymbolOfPackageObject(): Unit = {
    val compiler =
      BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:typer -Yvalidate-pos:parser,typer")
    import compiler.global._
    val code = "package object a0 { def x = 1 }"
    val run = compiler.newRun()
    run.compileSources(newSourceFile(code) :: Nil)
    assertFalse(reporter.hasErrors)
    assertEquals(List("package object a0 { def x = 1 } at a0"), run.units.next().body.collect {
      case t: PackageDef if t.pid.name == TermName("a0") =>
        val pos = t.symbol.pos
        s"${code.substring(pos.start, pos.end)} at ${code.drop(pos.point).takeWhile(_ != ' ')}"
    })
  }

  /** The kind and the range of each tree in the patterns of the cases in `code`. */
  private def rangesOfCasePatterns(compiler: Compiler, code: String): List[String] = {
    import compiler.global._
    val run = compiler.newRun()
    run.compileSources(newSourceFile(code) :: Nil)
    assertFalse(code, reporter.hasErrors)
    run.units.next().body.collect { case t: CaseDef => t.pat }.flatMap(_.collect {
      case t if t.pos.isOpaqueRange =>
        s"${t.productPrefix}(${code.substring(t.pos.start, t.pos.end)})"
    })
  }

  @Test
  def rangePosOfXmlPattern(): Unit = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos")
    def check(code: String, expected: String*): Unit =
      assertEquals(code, expected.toList, rangesOfCasePatterns(compiler, code))
    check("object O { f { case 1 | <a/> => } }",
      "Alternative(1 | <a/>)", "Literal(1)", "Apply(<a/>)")
    check("object O { f { case 1 :: <a/> => } }",
      "Apply(1 :: <a/>)", "Literal(1)", "Apply(<a/>)")
    check("object O { f { case y @ <a/> => } }",
      "Bind(y @ <a/>)", "Apply(<a/>)")
    check("object O { f { case 1 | <a/>=> } }",
      "Alternative(1 | <a/>)", "Literal(1)", "Apply(<a/>)")
    check("object O { f { case <a>{ 1 | <b/> }</a> => } }",
      "Apply(<a>{ 1 | <b/> }</a>)", "Alternative(1 | <b/>)", "Literal(1)", "Apply(<b/>)")
    check("object O { val <a/> = e }",
      "Apply(<a/>)")
    check("object O { val 1 :: <a/> = e }",
      "Apply(1 :: <a/>)", "Literal(1)", "Apply(<a/>)")
    check("object O { for (1 :: <a/> <- xs) yield 1 }",
      "Apply(1 :: <a/>)", "Literal(1)", "Apply(<a/>)")
  }

  @Test
  def rangePosOfXmlPatternBeforeOtherCode(): Unit = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos")
    def check(code: String, expected: String*): Unit =
      assertEquals(code, expected.toList, rangesOfCasePatterns(compiler, code))
    check("object O { f { case 1 | <a/> /* c */ => } }",
      "Alternative(1 | <a/>)", "Literal(1)", "Apply(<a/>)")
    check("object O { f { case 1 | <a/>\n  => } }",
      "Alternative(1 | <a/>)", "Literal(1)", "Apply(<a/>)")
    check("object O { f { case 1 | <a/>\r\n  => } }",
      "Alternative(1 | <a/>)", "Literal(1)", "Apply(<a/>)")
  }

  @Test
  def truncatedXmlPattern(): Unit = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos")
    import compiler.global._
    val run = compiler.newRun()
    run.compileSources(newSourceFile("object O { f { case 1 | <a>") :: Nil)
    assertTrue(
      reporter.asInstanceOf[StoreReporter].infos.exists(_.msg == "input ended while parsing XML"))
  }

  @Test
  def treeAtEndOfXmlPattern(): Unit = {
    import compiler.global._
    def check(code: String, text: String, expected: String): Unit = {
      val run = compiler.newRun()
      val src = newSourceFile(code)
      run.compileSources(src :: Nil)
      val end = code.indexOf(text) + text.length
      val tree = new Locator(rangePos(src, end - 1, end - 1, end)).locateIn(run.units.next().body)
      assertEquals(text, expected, tree.productPrefix)
    }
    val code = "object O { f { case 1 | <a/> => } }"
    check(code, "1", "Literal")
    check(code, "<a/>", "Apply")
    check(code, "<a/> ", "CaseDef")
  }

  /** The kind and position of each operation, selection, ascription and block in `expr`,
   *  a method's right side.
   */
  private def operandTrees(compiler: Compiler, expr: String): List[(String, Position)] = {
    import compiler.global._
    val run = compiler.newRun()
    run.compileSources(newSourceFile(s"object O { def v = $expr }") :: Nil)
    assertFalse(expr, reporter.hasErrors)
    run.units.next().body.collect {
      case t: DefDef if t.name == TermName("v") => t.rhs
    }.head.collect {
      case t @ (_: Apply | _: Select | _: TypeApply | _: Typed | _: Annotated |
                _: Match | _: Assign | _: Function | _: Block | _: ValDef)
        if t.pos.isDefined => (t.productPrefix, t.pos)
    }
  }

  /** Each tree of `operandTrees`: its kind and range, in angle brackets if transparent,
   *  or the word at its offset.
   */
  private def operandPositions(compiler: Compiler, expr: String): List[String] = {
    val code = s"object O { def v = $expr }"
    operandTrees(compiler, expr).map {
      case (kind, pos) if pos.isOpaqueRange => s"$kind(${code.substring(pos.start, pos.end)})"
      case (kind, pos) if pos.isRange       => s"$kind<${code.substring(pos.start, pos.end)}>"
      case (kind, pos)                      => s"$kind at ${operandWordAt(code, pos.point)}"
    }
  }

  private def operandWordAt(code: String, offset: Int): String = {
    val word = code.drop(offset).takeWhile(Character.isJavaIdentifierPart)
    if (word.isEmpty) code.substring(offset, offset + 1) else word
  }

  private def checkOperands(compiler: Compiler)(expr: String, expected: String*): Unit =
    assertEquals(expr, expected.toList, operandPositions(compiler, expr))

  @Test
  def rangePosOfInfixOperationOnBlock(): Unit = {
    def check(expr: String, expected: String*): Unit = checkOperands(compiler)(expr, expected: _*)
    check("{ x } + y",
      "Apply(x } + y)", "Select(x } +)")
    check("{ x } + y + z",
      "Apply(x } + y + z)", "Select(x } + y +)", "Apply(x } + y)", "Select(x } +)")
    check("a + { b } * c",
      "Apply(a + { b } * c)", "Select(a +)", "Apply(b } * c)", "Select(b } *)")
    check("{ x } +: r",
      "Block(x } +: r)", "ValDef(x)", "Apply(+: r)", "Select<+: r>")
    check("{ x => g(x) } andThen h",
      "Apply(x => g(x) } andThen h)", "Select(x => g(x) } andThen)",
      "Function(x => g(x))", "ValDef(x)", "Apply(g(x))")
    check("{ x } op",
      "Select(x } op)")
  }

  @Test
  def rangePosOfInfixOperationOnOtherOperand(): Unit = {
    def check(expr: String, expected: String*): Unit = checkOperands(compiler)(expr, expected: _*)
    check("(x) + y",
      "Apply((x) + y)", "Select((x) +)")
    check("x + { y }",
      "Apply(x + { y })", "Select(x +)")
    check("x +: { r }",
      "Block(x +: { r })", "ValDef(x)", "Apply(+: { r)", "Select<+: { r>")
    check("{ x; y } + z",
      "Apply({ x; y } + z)", "Select({ x; y } +)", "Block({ x; y })")
    check("(x) op",
      "Select((x) op)")
  }

  @Test
  def rangePosOfExpressionAfterBlock(): Unit = {
    def check(expr: String, expected: String*): Unit = checkOperands(compiler)(expr, expected: _*)
    check("{ x } match { case _ => 1 }",
      "Match(x } match { case _ => 1 })")
    check("{ x }: T",
      "Typed(x }: T)")
    check("{ x }: @a",
      "Annotated(x }: @a)", "Apply(a)", "Select(a)")
    check("{ x } = e",
      "Assign(x } = e)")
    check("f({ xs }: _*)",
      "Apply(f({ xs }: _*))", "Typed(xs }: _*)")
    check("{ f }[T]",
      "TypeApply(f }[T])")
    check("{ f } _",
      "Typed(f } _)", "Function at _")
  }

  @Test
  def rangePosOfExpressionAfterParentheses(): Unit = {
    def check(expr: String, expected: String*): Unit = checkOperands(compiler)(expr, expected: _*)
    check("(x): T",
      "Typed(x): T)")
    check("(x): @a",
      "Annotated(x): @a)", "Apply(a)", "Select(a)")
    check("f((xs): _*)",
      "Apply(f((xs): _*))", "Typed(xs): _*)")
    check("(x) match { case _ => 1 }",
      "Match((x) match { case _ => 1 })")
    check("(f)[T]",
      "TypeApply((f)[T])")
    check("{ x }.y",
      "Select({ x }.y)")
  }

  @Test
  def rangePosOfScala3VarargOfBlock(): Unit = {
    val compiler = BytecodeTesting.newCompiler(
      extraArgs = "-Ystop-after:parser -Yvalidate-pos:parser -Yrangepos -Xsource:3")
    def check(expr: String, expected: String*): Unit = checkOperands(compiler)(expr, expected: _*)
    check("f({ xs }*)",
      "Apply(f({ xs }*))", "Typed(xs }*)")
    check("f(xs*)",
      "Apply(f(xs*))", "Typed(xs*)")
  }

  @Test
  def pointOfOperationOnBlock(): Unit = {
    def check(compiler: Compiler)(expr: String, expected: String*): Unit = {
      val code = s"object O { def v = $expr }"
      val points = operandTrees(compiler, expr).map {
        case (kind, pos) => s"$kind at ${operandWordAt(code, pos.point)}"
      }
      assertEquals(expr, expected.toList, points)
    }
    check(compiler)("{ x } + y",
      "Apply at +", "Select at +")
    check(compiler)("{ x } +: r",
      "Block at +", "ValDef at x", "Apply at +", "Select at +")
    check(compiler)("{ x } op",
      "Select at op")
    check(compiler)("{ x } match { case _ => 1 }",
      "Match at match")
    check(compiler)("{ x }: T",
      "Typed at :")
    check(compiler)("{ x }: @a",
      "Annotated at a", "Apply at a", "Select at a")
    check(compiler)("{ x } = e",
      "Assign at =")
    check(compiler)("f({ xs }: _*)",
      "Apply at (", "Typed at :")
    check(compiler)("{ f }[T]",
      "TypeApply at [")
    check(compiler)("{ f } _",
      "Typed at _", "Function at _")
    check(BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos -Xsource:3"))(
      "f({ xs }*)",
      "Apply at (", "Typed at xs")
  }

  @Test
  def offsetPosOfOperationOnBlock(): Unit = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = "-Ystop-after:parser -Yrangepos:false")
    def check(expr: String, expected: String*): Unit = checkOperands(compiler)(expr, expected: _*)
    check("{ x } op",
      "Select(x } op)")
    check("{ x } + y",
      "Apply(x } + y)", "Select(x } +)")
    check("{ a + b } * c",
      "Apply(a + b } * c)", "Select(a + b } *)", "Apply(a + b)", "Select(a +)")
    check("{ x }: T",
      "Typed at :")
    check("{ x } match { case _ => 1 }",
      "Match at match")
    check("{ f }[T]",
      "TypeApply at [")
  }

  private def operationCode(expr: String): String =
    s"""|import scala.language.postfixOps
        |class C {
        |  var x = 1; val y = 2; val r = List(3); val xs = List(4); val e = 5
        |  def f(is: Int*) = is.sum; def g(i: Int) = i
        |  def p[T](t: T) = t; val h: Int => Int = i => i
        |  class a extends scala.annotation.StaticAnnotation
        |  def v: Any = $expr
        |}
        |""".stripMargin

  @Test
  def validatePosOfOperationOnBlock(): Unit = {
    def validator(args: String): String => Option[String] = {
      val compiler = BytecodeTesting.newCompiler(
        extraArgs = s"-Ystop-after:typer -Yvalidate-pos:parser,typer $args")
      import compiler.global._
      expr =>
        try {
          val run = compiler.newRun()
          run.compileSources(newSourceFile(operationCode(expr)) :: Nil)
          assertFalse(expr, reporter.hasErrors)
          None
        } catch {
          case e: ValidateException => Some(e.getMessage.takeWhile(_ != '#').trim)
        }
    }
    val exprs = List(
      "{ x } + y",
      "{ x } + y + y",
      "y + { x } * y",
      "{ x } +: r",
      "{ (x: Int) => g(x) } andThen h",
      "{ x } toString",
      "{ x } match { case _ => 1 }",
      "{ x }: Int",
      "{ x }: @a",
      "{ x } = e",
      "f({ xs }: _*)",
      "{ p }[Int](1)",
      "{ g } _",
      "(x): Int",
      "(x): @a",
      "f((xs): _*)",
    )
    val validate = validator("")
    for (expr <- exprs)
      assertEquals(expr, None, validate(expr))
    assertEquals(None, validator("-Xsource:3")("f({ xs }*)"))
  }

  @Test
  def treeAtBlockOfOperation(): Unit = {
    import compiler.global._
    def check(expr: String, expected: String): Unit = {
      val code = s"object O { def v = $expr }"
      val run = compiler.newRun()
      val src = newSourceFile(code)
      run.compileSources(src :: Nil)
      val start = code.indexOf("{", code.indexOf(expr))
      val tree = new Locator(rangePos(src, start, start, start + 1)).locateIn(run.units.next().body)
      assertEquals(expr, expected,
        s"${tree.productPrefix}(${code.substring(tree.pos.start, tree.pos.end)})")
    }
    check("{ x } + y",
      "DefDef(def v = { x } + y)")
    check("{ x } +: r",
      "DefDef(def v = { x } +: r)")
    check("{ x } match { case _ => 1 }",
      "DefDef(def v = { x } match { case _ => 1 })")
    check("{ x }: T",
      "DefDef(def v = { x }: T)")
    check("{ f } _",
      "DefDef(def v = { f } _)")
    check("{ x; y } + z",
      "Block({ x; y })")
  }
}
