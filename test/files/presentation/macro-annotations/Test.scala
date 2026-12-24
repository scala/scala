//> using options -Ymacro-annotations
import scala.annotation.StaticAnnotation
import scala.language.experimental.macros
import scala.reflect.internal.util.BatchSourceFile
import scala.reflect.macros.blackbox
import scala.tools.nsc.interactive.Response
import scala.tools.nsc.interactive.tests.InteractiveTest

class addMember extends StaticAnnotation {
  def macroTransform(annottees: Any*): Any = macro Macros.addMember
}

object Macros {
  def answer: Int = macro answerImpl
  def answerImpl(c: blackbox.Context): c.Expr[Int] = {
    import c.universe._
    c.Expr[Int](q"42")
  }

  def addMember(c: blackbox.Context)(annottees: c.Expr[Any]*): c.Expr[Any] = {
    import c.universe._
    val q"object $name { ..$stats }" = annottees.head.tree
    c.Expr[Any](q"object $name { ..$stats; def generated: Int = 42 }")
  }
}

object Test {
  def main(args: Array[String]): Unit = {
    new Check(enabled = false).main(args)
    new Check(enabled = true).main(args)
  }
}

class Check(enabled: Boolean) extends InteractiveTest {
  override protected def prepareSettings(settings: scala.tools.nsc.Settings): Unit = {
    super.prepareSettings(settings)
    settings.classpath.value = sys.props("partest.output")
    settings.YmacroAnnotations.value = enabled
  }

  private def completed[T](response: Response[T]): T = response.get(TIMEOUT) match {
    case Some(Left(result)) => result
    case Some(Right(error)) => throw error
    case None => throw new AssertionError("presentation compiler request timed out")
  }

  private def load(name: String, text: String, expected: List[String] = Nil): BatchSourceFile = {
    val source = new BatchSourceFile(name, text)
    completed(ask[Unit](compiler.askReload(List(source), _)))
    completed(askLoadedTyped(source, keepLoaded = true))
    val errors = compiler.ask(() => compiler.getUnitOf(source).get.problems.toList
      .filter(_.severityLevel == 2).map(_.msg))
    assert(errors == expected, s"$name, -Ymacro-annotations:$enabled, expected $expected, got $errors")
    source
  }

  private def checkAt(source: BatchSourceFile, token: String, symbol: String): Unit = {
    val index = new String(source.content).indexOf(token)
    assert(index >= 0)
    val tree = completed(ask[compiler.Tree](compiler.askTypeAt(source.position(index), _)))
    compiler.ask { () =>
      assert(tree.pos.isRange && tree.symbol != null && tree.symbol.name.toString == symbol, (token, tree))
      if (!tree.isDef) assert(tree.tpe =:= compiler.definitions.IntTpe, tree.tpe)
    }
  }

  private def check(annotation: String, expected: List[String], method: String = "original"): Unit = {
    val source = load("Input.scala", s"""
      $annotation object Example { def $method(x: Int = 0): Int = x }
      object Use { val value: Int = Example.$method() + Example.generated }
    """, expected)
    checkAt(source, "Example {", "Example")
    checkAt(source, method + "(", method)
    checkAt(source, "x: Int", "x")
    checkAt(source, "x }", "x")
    if (expected.isEmpty) checkAt(source, "generated", "generated")
  }

  private def checkPendingOwner(): Unit = {
    val owner = new BatchSourceFile("Pending.scala", "object Pending { def answer = 42 }")
    val user = new BatchSourceFile("Client.scala", "object Client { val n: Int = Pending.answer }")
    // Entering a second file starts a new typer run. Keep the requests together
    // so background typing cannot complete Pending before Client needs it.
    compiler.ask { () =>
      for (src <- List(owner, user))
        completed(ask[compiler.Tree](compiler.askParsedEntered(src, keepLoaded = true, _)))
      for (src <- List(user, owner)) {
        completed(askLoadedTyped(src, keepLoaded = true))
        val errors = compiler.getUnitOf(src).get.problems.filter(_.severityLevel == 2)
        assert(errors.isEmpty, errors.mkString("\n"))
      }
    }
    checkAt(user, "answer", "answer")
  }

  private def checkDiscardedOwners(): Unit = compiler.ask { () =>
    def enter(src: BatchSourceFile): compiler.Symbol = {
      val pkg = completed(ask[compiler.Tree](compiler.askParsedEntered(src, keepLoaded = true, _)))
      pkg.asInstanceOf[compiler.PackageDef].stats.head.symbol
    }
    val closed = new BatchSourceFile("Closed.scala", "object Closed")
    val edited = new BatchSourceFile("Edited.scala", "object Before")
    val closedSym = enter(closed)
    val oldSym = enter(edited)
    compiler.removeUnitOf(closed)
    val replacement = new BatchSourceFile("Edited.scala", "object After")
    completed(ask[Unit](compiler.askReload(List(replacement), _)))
    assert(!compiler.currentRun.compiles(closedSym), "closed file retained")
    assert(!compiler.currentRun.compiles(oldSym), "replaced file retained")
    val newSym = enter(replacement)
    assert(compiler.currentRun.compiles(newSym))
  }

  override def execute(): Unit = {
    checkDiscardedOwners()
    checkPendingOwner()
    val missing = List("value generated is not a member of object Example")
    if (enabled) {
      check("@addMember", Nil)
      check("@addMember", Nil, method = "renamed")
      check("", missing)
      check("@addMember", Nil)
    } else check("@addMember", missing)

    // A successful annotation expansion must not change subsequent ordinary macros.
    assert(settings.Ymacroexpand.value == settings.MacroExpand.Discard)
    checkAt(load("Other.scala", "object Other { val n: Int = Macros.answer }"), "answer", "answer")

    load("Scopes.scala", """
      object Scopes {
        def f = {
          object M { def outer = 1 }
          val b = { object M { def inner = 2 }; M.inner }
          val c = { case class M(x: Int); M(2) }
          M.outer
        }
        def g = {
          object M { def outer = 1 }
          if ("".isEmpty) {
            case class M(x: Int)
            M(0).x
          }
        }
      }
    """)

    if (enabled) {
      // Replace the parsed file before the pending annotation is typed.
      val pending = new BatchSourceFile("Edit.scala", """package edits; @deprecated("a", "1") class Old""")
      val pkg = completed(ask[compiler.Tree](compiler.askParsedEntered(pending, keepLoaded = true, _)))
      val old = compiler.ask(() => pkg.symbol.moduleClass.info.decls.filter(_.name.toString == "Old").toList)
      load("Edit.scala", "package edits; object New")
      compiler.ask { () =>
        val decls = pkg.symbol.moduleClass.info.decls
        assert(!decls.exists(_.name.toString == "Old"))
        assert(old.nonEmpty && !old.exists(compiler.currentRun.compiles))
      }
    }

    // A non-macro annotation initially reserves a possible companion.
    for (_ <- 1 to 3) load("Plain.scala", """@deprecated("a", "1") class Plain""")
    compiler.ask { () =>
      assert(!compiler.deletedTopLevelSyms.exists(_.name.toString == "Plain"))
    }
  }
}
