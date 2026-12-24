package scala.tools.nsc

import org.junit.Test

import scala.reflect.internal.util.{BatchSourceFile, SourceFile}

class DeterminismTest {
  private val tester = new DeterminismTester
  import tester.test

  @Test def testLambdaLift(): Unit = {
    def code = List[SourceFile](
      source("a.scala",
        """
          |package demo
          |
          |class a {
          |  def x = {
          |    def local = "x"
          |  }
          |  def y = {
          |    def local = "y"
          |  }
          |}
          |
      """.stripMargin),
      source("b.scala",
      """
        |package demo
        |
        |class b {
        |  def test(): Unit = {
        |    new a().y
        |  }
        |}
      """.stripMargin)

    )
    test(List(code))
  }
  @Test def testTyperFreshName(): Unit = {
    def code = List[SourceFile](
      source("a.scala",
        """
          |package demo
          |
          |class a {
          |  def x = {
          |    { case x if "".isEmpty => "" }: PartialFunction[Any, Any]
          |  }
          |  def y = {
          |    { case x if "".isEmpty => "" }: PartialFunction[Any, Any]
          |  }
          |}
          |
      """.stripMargin),
      source("b.scala",
      """
        |package demo
        |
        |class b {
        |  def test(): Unit = {
        |    new a().y
        |  }
        |}
      """.stripMargin)

    )
    test(List(code))
  }

  @Test def testTryCatchExprFreshName(): Unit = {
    def code = List[SourceFile](
      source("a.scala",
        """
          |package demo
          |
          |class a {
          |  def handler: PartialFunction[Throwable, String] = { case _: RuntimeException => "" }
          |  def x = try "" catch handler
          |  def y = try "" catch handler
          |}
          |
      """.stripMargin),
      source("b.scala",
      """
        |package demo
        |
        |class b {
        |  def test(): Unit = {
        |    new a().y
        |  }
        |}
      """.stripMargin)

    )
    test(List(code))
  }

  @Test def testQuasiquoteFreshNameOrder(): Unit = {
    def code = List[SourceFile](
      source("p.scala",
        """
          |package demo
          |
          |import scala.reflect.macros.whitebox
          |
          |class P(val c: whitebox.Context) {
          |  import c.universe._
          |  def p1(f: Tree): Tree = q"$f(_)"
          |  def p2(f: Tree): Tree = q"$f(_, _, _, _, _, _, _, _)"
          |}
      """.stripMargin),
      source("q.scala",
        """
          |package demo
          |
          |import scala.reflect.macros.whitebox
          |
          |class Q(val c: whitebox.Context) {
          |  import c.universe._
          |  def pack(cons: Tree): Tree = q"$cons(_, _)"
          |}
      """.stripMargin)
    )
    test(List(code))
  }

  @Test def testReify(): Unit = {
    def code = List[SourceFile](
      source("a.scala",
        """
          |package demo
          |
          |import language.experimental.macros
          |import scala.reflect.macros.blackbox.Context
          |
          |class a {
          |  def x(c: Context) = {
          |    import c.universe._
          |    reify { type T = Option[_]; () }.tree
          |  }
          |  def y(c: Context) = {
          |    import c.universe._
          |    reify { type T = Option[_]; () }.tree
          |  }
          |}
          |
      """.stripMargin),
      source("b.scala",
      """
        |package demo
        |
        |class b {
        |  def test(): Unit = {
        |    new a().y(null)
        |  }
        |}
      """.stripMargin)

    )
    test(List(code))
  }

  @Test def testMacroFreshName(): Unit = {
    val macroCode = source("macro.scala",
        """
          |package demo
          |
          |import language.experimental.macros
          |import scala.reflect.macros.blackbox.Context
          |
          |object Macro {
          |  def impl(c: Context)(): c.Tree = {
          |    import c.universe._
          |    val name = c.freshName("foo")
          |    Block(ValDef(NoMods, TermName(name), tq"_root_.scala.Int", Literal(Constant(0))) :: Nil, Ident(name))
          |  }
          |  def m(): Unit = macro impl
          |}
          |
      """.stripMargin)
    def code = List(
      source("a.scala",
      """
        |package demo
        |
        |class a {
        |  def test(): Unit = {
        |    Macro.m
        |  }
        |}
      """.stripMargin),
        source("b.scala",
      """
        |package demo
        |
        |class b {
        |  def test(): Unit = {
        |    Macro.m
        |  }
        |}
      """.stripMargin)

    )
    test(List(List(macroCode), code))
  }


  @Test def testRefinementTypeOverride(): Unit = {
    def code = List[SourceFile](
      source("a.scala",
        """
          |class Global
          |trait Analyzer extends StdAttachments {
          |  val global: Global
          |}
          |trait Context {
          |  val universe: Global
          |}
          |
          |trait StdAttachments {
          |  self: Analyzer =>
          |
          |  type UnaffiliatedMacroContext = Context
          |  type MacroContext = UnaffiliatedMacroContext { val universe: self.global.type }
          |}
          |
      """.stripMargin),
      source("b.scala",
        """
          |class Macros {
          |    self: Analyzer =>
          |  def foo = List.apply[MacroContext]()
          |}
          |
        """.stripMargin)
    )
    test(List(code))
  }

  @Test def testAnnotations1(): Unit = {
    def code = List[SourceFile](
      source("a.scala",
        """
          |class Annot1(s: String) extends scala.annotation.StaticAnnotation
          |class Annot2(s: Class[_]) extends scala.annotation.StaticAnnotation
          |
      """.stripMargin),
      source("b.scala",
        """
          |@Annot1("foo")
          |@Annot2(classOf[AnyRef])
          |class Test
        """.stripMargin)
    )
    test(List(code))
  }

  @Test def testAnnotationLiteralArgRepickled(): Unit = {
    // The inferred result types of `Test` carry a type annotation read from `a.scala`, either typed from source or
    // unpickled. Its literal arguments must be pickled the same way in both cases.
    def code = List[SourceFile](
      source("a.scala",
        """
          |class Annot1(s: String, i: Int, c: Class[_]) extends scala.annotation.StaticAnnotation with scala.annotation.TypeConstraint
          |class A {
          |  def x: Int @Annot1("foo", 42, classOf[String]) = 1
          |  def y: String @Annot1(null, -1, classOf[Int]) = ""
          |}
      """.stripMargin),
      source("b.scala",
        """
          |class Test {
          |  def x = new A().x
          |  def y = new A().y
          |}
        """.stripMargin)
    )
    test(List(code))
  }

  @Test def testAnnotationDefaultArg(): Unit = {
    // A use of an annotation gets the default expression of the annotation class, whether that class is typed
    // before the use, after it, or loaded from a classfile.
    def code = List[SourceFile](
      source("a.scala",
        """
          |class Annot1(s: String = "") extends scala.annotation.StaticAnnotation
          |class Annot2[T](x: Int = D.k, y: Int = D.i, zs: List[T] = Nil) extends scala.annotation.StaticAnnotation
          |class Annot3(x: Int = 1)(y: Int = x + 1) extends scala.annotation.StaticAnnotation
          |class Annot4(x: Int, y: => Int) extends scala.annotation.StaticAnnotation {
          |  def this(s: String = "") = this(s.length, 0)
          |}
          |class Annot5(x: Int = 1) extends scala.annotation.ConstantAnnotation
          |class Annot6(x: Int = 1, y: => Int = D.i, f: Int => Int = i => i + 1) extends scala.annotation.StaticAnnotation
          |class Annot7(c: Class[_] = classOf[String], s: String = null, b: Boolean = !D.b) extends scala.annotation.StaticAnnotation
          |class Annot8(x: 1 = 1, s: "a" = "a") extends scala.annotation.StaticAnnotation
          |object D { final val k = 42; final val b = true; def i = 0 }
      """.stripMargin),
      source("b.scala",
        """
          |class Test {
          |  @Annot1 def f1 = 1
          |  @Annot1() def f2 = 2
          |  @Annot2 def f3 = 3
          |  @Annot2(y = 2) def f4 = 4
          |  @Annot3()() def f5 = 5
          |  @Annot4() def f6 = 6
          |  @Annot5 def f7 = 7
          |  @Annot6 def f8 = 8
          |  @Annot7 def f9 = 9
          |  def f10: Int @Annot1 = 10
          |  @Annot8 def f11 = 11
          |}
        """.stripMargin)
    )
    test(List(code))
  }

  @Test def testAnnotationsJava(): Unit = {
    def code = List[SourceFile](
      source("Annot1.java",
        """
          |import java.lang.annotation.*;
          |@Retention(RetentionPolicy.RUNTIME)
          |@Target(ElementType.TYPE)
          |@Inherited
          |@interface Annot1 { String value() default ""; }
          |
          |@Retention(RetentionPolicy.RUNTIME)
          |@Target(ElementType.TYPE)
          |@Inherited
          |@interface Annot2 { Class value(); }
          |
      """.stripMargin),
      source("b.scala",
        """
          |@Annot1("foo") @Annot2(classOf[AnyRef]) class Test
        """.stripMargin)
    )
    test(List(code))
  }

  @Test def testAnnotationsJavaRepeatable(): Unit = {
    val javaAnnots = source("Annot1.java",
      """
        |import java.lang.annotation.*;
        |@Repeatable(Annot1.Container.class)
        |@Retention(RetentionPolicy.RUNTIME)
        |@Target(ElementType.TYPE)
        |@interface Annot1 { String value() default "";
        |
        |    @Retention(RetentionPolicy.RUNTIME)
        |    @Target(ElementType.TYPE)
        |    public static @interface Container {
        |        Annot1[] value();
        |    }
        |}
        |
        |@Retention(RetentionPolicy.RUNTIME)
        |@Target(ElementType.TYPE)
        |@Inherited
        |@interface Annot2 { Class value(); }
      """.stripMargin)
    def code =
      List(source("dummy.scala", ""), source("b.scala",
        """
          |@Annot1("foo") @Annot2(classOf[String]) @Annot1("bar") class Test
        """.stripMargin)
    )
    test(List(javaAnnots) :: code :: Nil)
  }

  @Test def testPackedType(): Unit = {
    def code = List[SourceFile](
      source("a.scala",
        """
          | class C {
          |   def foo = { object A; object B; object C; object D; object E; object F; def foo[A](a: A) = (a, a); foo((A, B, C, D, E))}
          | }
          |
      """.stripMargin)
    )
    test(List(code))
  }

  @Test def testSyntheticModuleLocationInDecls(): Unit = {
    def code = List[SourceFile](
      source("a.scala",
        """
          | object A {
          |   class C(val a: Any) extends AnyVal
          |   implicit class I1(a: String)
          |   implicit class IV(val a: String) extends AnyVal
          |   case class CC()
          | }
          |
      """.stripMargin),
      source("b.scala",
        """
          | object B {
          |   // Order here reversed from definition order in A
          |   A.CC()
          |   A.IV("")
          |   A.I1("")
          |   new A.C("")
          | }
          |
      """.stripMargin)
    )
    test(List(code))
  }

  @Test def testAsync(): Unit = {
    def code = List[SourceFile](
      source("a.scala",
        """
          | object A {
          |   import scala.tools.nsc.OptionAwait.{optionally, value}
          |   def test = optionally {
          |      if (value(Some(true))) {
          |        var x = ""
          |        if (value(Some(false))) {
          |          value(Some(x)) + value(Some(2))
          |        }
          |      }
          |   }
          | }
          |
      """.stripMargin)
    )
    test(List(code))
  }

  @Test def testReferenceToInnerClassMadeNonPrivate(): Unit = {
    def code = List[SourceFile](
      source("t.scala",
             """
               | trait T {
               |   private class Inner
               |   class OtherInner { new Inner } // triggers makeNotPrivate of Inner
               |   private val v: Option[Inner] = None
               | }
        """.stripMargin),
      source("c.scala","""class C extends T""")
      )
    test(List(code))
  }

  @Test def testPackageObjectUserLand(): Unit = {
    def code = List[SourceFile](
      source("package.scala", "package userland; object `package` { type Throwy = java.lang.Throwable }"),
      source("th.scala", "package userland; class th[T <: Throwy](cause: T = null)")
      )
    test(code :: Nil)
  }

  @Test def testJavaEnumValueOf(): Unit = {
    // The parameter of the implicitly declared `valueOf` of a Java enum is named `name`, whether the enum is
    // parsed from source or loaded from a classfile. The lambda body that eta-expands it takes that name.
    def code = List[SourceFile](
      source("E.java", "public enum E { A, B }"),
      source("u.scala", "object U { def f(xs: List[String]) = xs.map(E.valueOf) }")
    )
    test(List(code))
  }

  @Test def testJavaObjectParent(): Unit = {
    // The superclass of a Java interface is `Object`, whether it is parsed from source or loaded from a classfile.
    // `A` inherits it as its superclass, and its pickle refers to it.
    def code = List[SourceFile](
      source("J.java", "public interface J { String name(); }"),
      source("a.scala", "case class A(name: String) extends J")
    )
    test(List(code))
  }

  @Test def testMixinForwarderTypeParamRenaming(): Unit = {
    // The mixin forwarder `M.compose[A$]` must not rename the type parameter of `Function1.compose`,
    // which would change the generic signature of the static forwarder `L.compose[A]`.
    def code = List[SourceFile](
      source("a.scala", "class M[A] extends (Int => A) { def apply(i: Int): A = ??? }"),
      source("b.scala", "case class L(child: String)"),
      // `Iterable.lazyZip[B]` returns `LazyZip2[A, B, this.type]`, so the forwarder's info is an existential
      source("c.scala", "abstract class S1 extends scala.collection.immutable.Set[String]"),
      source("d.scala", "abstract class S2[B] extends scala.collection.immutable.Set[B]")
    )
    test(List(code))
  }

  @Test def testJavaThrowsClause(): Unit = {
    // Forwarders to Java methods carry the same `throws` clause whether the Java interface is
    // parsed from source or loaded from a classfile.
    def code = List[SourceFile](
      source("J.java",
        """
          |public interface J<X extends java.io.IOException> {
          |  default String f() throws java.io.IOException, InterruptedException { return ""; }
          |  default <E extends RuntimeException> void g() throws E {}
          |  default <E extends X> void h() throws E, X {}
          |  default void i() throws X {}
          |}
        """.stripMargin),
      source("b.scala", "object O extends J[java.io.FileNotFoundException]; class C extends J[java.io.IOException]")
    )
    test(List(code))
  }

  @Test def testJavaConstantExpression(): Unit = {
    // A reference to a Java constant variable is inlined whether the Java class is parsed from source
    // or loaded from a classfile, where it has a `ConstantValue` attribute.
    def code = List[SourceFile](
      source("J.java",
        """
          |public class J {
          |  public static final int SIZE = 4;
          |  public static final int NUM_BYTES = SIZE * 1024;
          |}
        """.stripMargin),
      source("b.scala", "class C { def f = new Array[Byte](J.NUM_BYTES) }")
    )
    test(List(code))
  }

  @Test def testPredefImportMask(): Unit = {
    // The import masks the root import of `Predef` whether or not it has been completed when `s` is, so `String` in
    // the pickle of `A` is always `java.lang.String`.
    def code = List[SourceFile](
      source("a.scala",
        """
          |import scala.Predef.{assert}
          |class A { def s(x: String) = x }
        """.stripMargin),
      source("b.scala", "class B { def f = new A().s(\"\") }")
    )
    test(List(code))
  }

  @Test def testPredefImportMaskCompletedBySelector(): Unit = {
    // Looking up `genericArrayOps` completes the import, and typing its qualifier consults the mask in progress.
    def code = List[SourceFile](
      source("a.scala",
        """
          |import scala.Predef.{genericArrayOps}
          |class A { def s(x: String, xs: Array[Int]) = (x, xs.head) }
        """.stripMargin),
      source("b.scala", "class B { def f = new A().s(\"\", null) }")
    )
    test(List(code))
  }

  @Test def testSpecializedOverrideCallSite(): Unit = {
    // `IntBox.get` has no specialized type variables in its info, so transforming the call reads `overloads` directly.
    // That map is filled by the info transform of `IntBox`, so it only finds `get$mcI$sp` if `IntBox` was forced first.
    def code = List[SourceFile](
      source("a.scala",
        """
          |class Box[@specialized(Int) T] { def get: T = ??? }
          |class IntBox extends Box[Int] { override def get: Int = 1 }
      """.stripMargin),
      source("b.scala", "object Use { def use = new IntBox().get }")
    )
    test(List(code))
  }

  @Test def testSpecializedOverrideCallSiteSubclass(): Unit = {
    // A subclass of `IntBox` forces `IntBox`'s info as a parent, so without forcing at the call site the call in
    // `Use` would depend on whether `Sub`'s unit came first.
    def code = List[SourceFile](
      source("a.scala",
        """
          |class Box[@specialized(Int) T] { def get: T = ??? }
          |class IntBox extends Box[Int] { override def get: Int = 1 }
      """.stripMargin),
      source("s.scala", "class Sub extends IntBox { def x = get }"),
      source("b.scala", "object Use { def use(s: Sub) = s.get + new IntBox().get }")
    )
    test(List(code))
  }

  @Test def testSpecializedOverrideCallSiteSeparate(): Unit = {
    // The same with the classes defining the overrides on the classpath: a class extending `Int => Int`, and one
    // extending a specialized trait at `Int`, like `IntStepper`.
    def lib = List[SourceFile](
      source("lib.scala",
        """
          |class Box[@specialized(Int) T] { def get: T = ??? }
          |class IntBox extends Box[Int] { override def get: Int = 1 }
          |trait F extends (Int => Int) { override def apply(x: Int): Int = x }
          |trait St[@specialized(Int) A] { def next(): A }
          |trait IntSt extends St[Int] { override def next(): Int = 0 }
      """.stripMargin)
    )
    def code = List[SourceFile](
      source("s.scala",
        """
          |class Sub extends IntBox { override def get: Int = 2 }
          |class G extends F
          |class Impl extends IntSt
      """.stripMargin),
      source("b.scala", "object Use { def use(b: IntBox, f: F, s: IntSt) = b.get + f(1) + s.next() }")
    )
    test(List(lib, code))
  }

  @Test def testLubParentOrder(): Unit = {
    // The parents of the inferred lub `Zed with Abe`, and hence its erasure, don't depend on whether
    // the traits are entered from source (in declaration order) or from the classpath.
    def code = List[SourceFile](
      source("a.scala",
        """
          |trait Zed
          |trait Abe
          |class S extends Zed with Abe
          |class T extends Abe with Zed
        """.stripMargin),
      source("b.scala", "class U { def f(b: Boolean) = if (b) new S else new T }")
    )
    test(List(code))
  }

  def source(name: String, code: String): SourceFile = new BatchSourceFile(name, code)
}



import scala.annotation.compileTimeOnly
import scala.language.experimental.macros
import scala.reflect.macros.blackbox

object OptionAwait {
  def optionally[T](body: T): Option[T] = macro impl
  @compileTimeOnly("[async] `value` must be enclosed in `optionally`")
  def value[T](option: Option[T]): T = ???
  def impl(c: blackbox.Context)(body: c.Tree): c.Tree = {
    import c.universe._
    val awaitSym = typeOf[OptionAwait.type].decl(TermName("value"))
    def mark(t: DefDef): Tree = c.internal.markForAsyncTransform(c.internal.enclosingOwner, t, awaitSym, Map.empty)
    val name = TypeName("stateMachine$async")
    q"""
      final class $name extends _root_.scala.tools.nsc.OptionStateMachine {
        ${mark(q"""override def apply(tr$$async: _root_.scala.Option[_root_.scala.AnyRef]) = ${body}""")}
      }
      new $name().start().asInstanceOf[${c.macroApplication.tpe}]
    """
  }
}

trait AsyncStateMachine[F, R] {
  /** Assign `i` to the state variable */
  protected def state_=(i: Int): Unit
  /** Retrieve the current value of the state variable */
  protected def state: Int
  /** Complete the state machine with the given failure. */
  protected def completeFailure(t: Throwable): Unit
  /** Complete the state machine with the given value. */
  protected def completeSuccess(value: AnyRef): Unit
  /** Register the state machine as a completion callback of the given future. */
  protected def onComplete(f: F): Unit
  /** Extract the result of the given future if it is complete, or `null` if it is incomplete. */
  protected def getCompleted(f: F): R
  /**
   * Extract the success value of the given future. If the state machine detects a failure it may
   * complete the async block and return `this` as a sentinel value to indicate that the caller
   * (the state machine dispatch loop) should immediately exit.
   */
  protected def tryGet(tr: R): AnyRef
}


abstract class OptionStateMachine extends AsyncStateMachine[Option[AnyRef], Option[AnyRef]] {
  var result$async: Option[AnyRef] = _

  // FSM translated method
  def apply(tr$async: Option[AnyRef]): Unit

  // Required methods
  private[this] var state$async: Int = 0
  protected def state: Int = state$async
  protected def state_=(s: Int): Unit = state$async = s
  protected def completeFailure(t: Throwable): Unit = throw t
  protected def completeSuccess(value: AnyRef): Unit = result$async = Some(value)
  protected def onComplete(f: Option[AnyRef]): Unit = ???
  protected def getCompleted(f: Option[AnyRef]): Option[AnyRef] = {
    f
  }
  protected def tryGet(tr: Option[AnyRef]): AnyRef = tr match {
    case Some(value) =>
      value.asInstanceOf[AnyRef]
    case None =>
      result$async = None
      this // sentinel value to indicate the dispatch loop should exit.
  }
  def start(): Option[AnyRef] = {
    apply(None)
    result$async
  }
}

