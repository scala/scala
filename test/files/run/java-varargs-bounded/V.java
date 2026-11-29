public class V {
  @SafeVarargs public static <B extends CharSequence> int bounded(B... bs) { return bs.length; }
  @SafeVarargs public static <B extends Number & Comparable<B>> int intersection(String s, B... bs) { return bs.length; }
  @SafeVarargs public static <B> int unbounded(B... bs) { return bs.length; }
  public static int primitive(int... xs) { return xs.length; }
  // the element type erases to a generic class
  @SafeVarargs public static <K extends Comparable<K>, B extends java.util.List<K>> int list(B... bs) { return bs.length; }
  @SafeVarargs public static <B extends Enum<B>> int enumeration(B... bs) { return bs.length; }

  public static int callScala() { return S.s() + S.s("a"); }
}
