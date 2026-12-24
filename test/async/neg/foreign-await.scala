//> using options -Xasync

import scala.tools.partest.async.OptionAwait._
import scala.tools.testkit.async.Async._
import scala.concurrent.{ExecutionContext, Future}

object Test {
  def foo(implicit ec: ExecutionContext) = async {
    await(Future(1)) + value(Some(2))
  }
}
