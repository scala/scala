public class C<B extends CharSequence> {
  @SafeVarargs public final int bounded(B... bs) { return bs.length; }
}
