import scala.annotation.tailrec

final class C {
  @tailrec def other(o: C, n: Int): Int = synchronized { if (n == 0) 0 else o.other(o, n - 1) }
  @tailrec def same(n: Int): Int = synchronized { if (n == 0) 0 else this.same(n - 1) }
}
