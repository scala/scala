//> using options -Xasync

import scala.concurrent._, duration._
import scala.tools.testkit.async.Async.{async, await}
import ExecutionContext.Implicits.global

// A val or var in a loop body is a fresh binding per iteration; a function, local method, local class or local
// object created in that iteration refers to that iteration's binding even when it is lifted to a field of the
// state machine.
object Test {
  def force(thunk: => Int): () => Int = () => thunk
  def run[T](f: Future[T]): Unit = println(Await.result(f, 10.seconds))

  def main(args: Array[String]): Unit = {
    // functions created before and after the await
    val r1 = Await.result(async {
      var i = 0; var fns = List.empty[() => Int]
      while (i < 3) {
        val k = i * 10
        fns ::= (() => k)
        await(Future.successful(()))
        fns ::= (() => k + 1)
        i += 1
      }
      fns.map(_())
    }, 10.seconds)
    println(r1)

    // function created after the await, by-name argument, nested function
    val r2 = Await.result(async {
      var i = 0; var fns = List.empty[() => Int]
      while (i < 3) {
        val k = i * 10
        val s = await(Future.successful("k=" + k))
        fns ::= (() => k + s.length)
        fns ::= force(k)
        fns ::= (() => List(1).map(_ + k).head)
        i += 1
      }
      fns.map(_())
    }, 10.seconds)
    println(r2)

    // a function sees a later assignment to a var that it captures
    val r3 = Await.result(async {
      var i = 0; var res = List.empty[Int]
      while (i < 3) {
        var v = i
        val f = () => v
        v += await(Future.successful(100))
        res ::= f()
        i += 1
      }
      res
    }, 10.seconds)
    println(r3)

    // a pattern binder is a val too
    val r4 = Await.result(async {
      var i = 0; var fns = List.empty[() => Int]
      while (i < 3) {
        Option(i * 10) match {
          case Some(k) =>
            fns ::= (() => k)
            await(Future.successful(()))
            fns ::= (() => k + 1)
            i += 1
          case None =>
        }
      }
      fns.map(_())
    }, 10.seconds)
    println(r4)

    // a lazy val
    val r5 = Await.result(async {
      var i = 0; var fns = List.empty[() => Int]
      while (i < 3) {
        val j = i
        lazy val k = j * 10
        fns ::= (() => k)
        await(Future.successful(()))
        fns ::= (() => k + 1)
        i += 1
      }
      fns.map(_())
    }, 10.seconds)
    println(r5)

    // a var in a loop body is a new variable in each iteration, which its functions share with the loop body
    val r6 = Await.result(async {
      var i = 0; var gets = List.empty[() => Int]; var incs = List.empty[() => Unit]
      while (i < 3) {
        var v = i * 10
        gets ::= (() => v)
        incs ::= (() => v += 1)
        await(Future.successful(()))
        v += 100
        i += 1
      }
      incs.foreach(_())
      gets.map(_())
    }, 10.seconds)
    println(r6)

    // likewise for a var of a reference type
    val r7 = Await.result(async {
      var i = 0; var fns = List.empty[() => String]
      while (i < 3) {
        var s = "s" + i
        fns ::= (() => s)
        await(Future.successful(()))
        s += "!"
        i += 1
      }
      fns.map(_())
    }, 10.seconds)
    println(r7)

    // an assignment to a boxed var needs its box, so its field is not nulled out before
    val r8 = Await.result(async {
      var i = 0; var fns = List.empty[() => Int]
      while (i < 3) {
        var v = i * 10
        fns ::= (() => v)
        await(Future.successful(()))
        i += 1
        await(Future.successful(()))
        v = -i
      }
      fns.map(_())
    }, 10.seconds)
    println(r8)

    // a local class, instantiated before and after the await
    run(async {
      var i = 0; var objs = List.empty[Any]
      while (i < 3) {
        val k = i
        class C { override def toString = "C" + k }
        objs ::= new C
        await(Future.successful(()))
        objs ::= new C
        i += 1
      }
      objs.map(_.toString)
    })

    // a local method, called from functions created before and after the await
    run(async {
      var i = 0; var fns = List.empty[() => Int]
      while (i < 3) {
        val k = i
        def m = k
        fns ::= (() => m)
        await(Future.successful(()))
        fns ::= (() => m + 10)
        i += 1
      }
      fns.map(_())
    })

    // a local object
    run(async {
      var i = 0; var objs = List.empty[Any]
      while (i < 3) {
        val k = i
        object O { override def toString = "O" + k }
        objs ::= O
        await(Future.successful(()))
        objs ::= O
        i += 1
      }
      objs.map(_.toString)
    })

    // a local class that assigns a var shares it with the rest of its iteration
    run(async {
      var i = 0; var incs = List.empty[() => Unit]; var gets = List.empty[() => Int]
      while (i < 3) {
        var v = i * 10
        class Inc { def apply(): Unit = v += 1 }
        val inc = new Inc
        incs ::= (() => inc())
        gets ::= (() => v)
        await(Future.successful(()))
        inc()
        i += 1
      }
      incs.foreach(_())
      gets.map(_())
    })
  }
}
