package kometa.javalang

import kometa.domain.*
import kyo.*
import kyo.test.*

class JavaLanguageTest extends Test[Any]:
  private val path = Path("src/A.java")

  private def types(definitions: Chunk[Definition]): Chunk[Definition] =
    definitions.filter(definition => Set(Kind.Class, Kind.Trait, Kind.Enum)(definition.kind))

  private def summaries(definitions: Chunk[Definition]): Chunk[(String, Kind, String)] =
    definitions.map(definition => (definition.name.value, definition.kind, definition.signature.value))

  "a class is outlined with its package, header and lines" in:
    val text =
      """package com.example;
        |
        |import java.util.List;
        |
        |/** Docs. */
        |@Deprecated
        |public final class Box<T extends Comparable<T>>
        |    extends Base<T> implements Sized {
        |  private T value;
        |}
        |""".stripMargin
    JavaLanguage
      .outline(path, text)
      .map: definitions =>
        val signature = "public final class Box<T extends Comparable<T>> extends Base<T> implements Sized"
        val expected = Chunk(
          Definition(
            DefinitionName("com.example.Box"),
            Kind.Class,
            Location.Workspace(path),
            line = SourceLine(7),
            LineRange(SourceLine(6), SourceLine(10)),
            Signature(signature)
          )
        )
        assert(types(definitions) == expected, definitions.toString)

  "every kind of type is outlined with its signature" in:
    val text =
      """public interface Shape<A> extends Comparable<A> {}
        |@Retention(RUNTIME) public @interface Marker { String value() default ""; }
        |enum Color implements Named { RED, GREEN }
        |public record Point<N extends Number>(N x, @Positive N y) implements Shape<N> {}
        |sealed abstract class Base permits Leaf {}
        |non-sealed class Leaf extends Base {}
        |""".stripMargin
    JavaLanguage
      .outline(path, text)
      .map: definitions =>
        val expected = Chunk(
          ("Shape", Kind.Trait, "public interface Shape<A> extends Comparable<A>"),
          ("Marker", Kind.Trait, "public @interface Marker"),
          ("Color", Kind.Enum, "enum Color implements Named"),
          ("Point", Kind.Class, "public record Point<N extends Number>(N x, @Positive N y) implements Shape<N>"),
          ("Base", Kind.Class, "sealed abstract class Base permits Leaf"),
          ("Leaf", Kind.Class, "non-sealed class Leaf extends Base")
        )
        val actual = summaries(types(definitions))
        assert(actual == expected, actual.mkString("\n"))

  "nested types are named by their owners and span their bodies" in:
    val text =
      """package a.b;
        |class Outer {
        |  interface Inner {
        |    @interface Note {}
        |  }
        |  enum Mode {
        |    ON { class InConstant {} }, OFF(new Object() { class InArgument {} });
        |    record Pair(int left, int right) {
        |      static class Deep {}
        |    }
        |  }
        |  void method() { class Local {} }
        |  Object field = new Object() { class Anonymous {} };
        |  static { class InInitializer {} }
        |}
        |""".stripMargin
    JavaLanguage
      .outline(path, text)
      .map: definitions =>
        val expected = Chunk(
          ("a.b.Outer", 2, (2, 15)),
          ("a.b.Outer.Inner", 3, (3, 5)),
          ("a.b.Outer.Inner.Note", 4, (4, 4)),
          ("a.b.Outer.Mode", 6, (6, 11)),
          ("a.b.Outer.Mode.Pair", 8, (8, 10)),
          ("a.b.Outer.Mode.Pair.Deep", 9, (9, 9))
        )
        val actual = types(definitions).map(definition =>
          (definition.name.value, definition.line.value, (definition.lines.first.value, definition.lines.last.value))
        )
        assert(actual == expected, actual.mkString("\n"))

  "methods and constructors are methods with their headers, constructors named by their types" in:
    val text =
      """package p;
        |abstract class Box<T> {
        |  @SafeVarargs
        |  public static <E extends Comparable<? super E>> List<E> of(
        |      E... items) throws IOException, IllegalStateException {
        |    return List.of(items);
        |  }
        |  protected abstract int[] sizes(Map<String, List<Integer>> byName, @Nullable T fallback);
        |  public Box() {}
        |  <A> Box(A first, T second) throws Exception { this(); }
        |}
        |interface Shape { default double area() { return 0; } double perimeter(); }
        |@interface Marker { String value() default ""; int[] counts() default {}; }
        |record Point(int x, int y) { public Point { assert x >= 0; } static Point origin() { return null; } }
        |""".stripMargin
    JavaLanguage
      .outline(path, text)
      .map: definitions =>
        val expected = Chunk(
          ("p.Box", Kind.Class, "abstract class Box<T>"),
          (
            "p.Box.of",
            Kind.Method,
            "public static <E extends Comparable<? super E>> List<E> of(E... items) " +
              "throws IOException, IllegalStateException"
          ),
          (
            "p.Box.sizes",
            Kind.Method,
            "protected abstract int[] sizes(Map<String, List<Integer>> byName, @Nullable T fallback)"
          ),
          ("p.Box.Box", Kind.Method, "public Box()"),
          ("p.Box.Box", Kind.Method, "<A> Box(A first, T second) throws Exception"),
          ("p.Shape", Kind.Trait, "interface Shape"),
          ("p.Shape.area", Kind.Method, "default double area()"),
          ("p.Shape.perimeter", Kind.Method, "double perimeter()"),
          ("p.Marker", Kind.Trait, "@interface Marker"),
          ("p.Marker.value", Kind.Method, "String value() default \"\""),
          ("p.Marker.counts", Kind.Method, "int[] counts() default {}"),
          ("p.Point", Kind.Class, "record Point(int x, int y)"),
          ("p.Point.Point", Kind.Method, "public Point"),
          ("p.Point.origin", Kind.Method, "static Point origin()")
        )
        val actual = summaries(definitions)
        assert(actual == expected, actual.mkString("\n"))

  "fields are vals when final, or in interfaces, and vars otherwise, one per declarator" in:
    val text =
      """class Fields {
        |  public static final String NAME = "n", OTHER = NAME + ", x";
        |  private int count, sizes[] = {1, 2}, total = sizes.length;
        |  volatile Map<String, List<Integer>> byName = new HashMap<>();
        |  Map<String, Integer> empty = Collections.<String, Integer>emptyMap(), afterGeneric = empty;
        |}
        |interface Limits { int LIMIT = 10; }
        |@interface Marker { String DEFAULT = ""; }
        |""".stripMargin
    JavaLanguage
      .outline(path, text)
      .map: definitions =>
        val expected = Chunk(
          ("Fields", Kind.Class, "class Fields"),
          ("Fields.NAME", Kind.Val, "public static final String NAME"),
          ("Fields.OTHER", Kind.Val, "public static final String OTHER"),
          ("Fields.count", Kind.Var, "private int count"),
          ("Fields.sizes", Kind.Var, "private int sizes[]"),
          ("Fields.total", Kind.Var, "private int total"),
          ("Fields.byName", Kind.Var, "volatile Map<String, List<Integer>> byName"),
          ("Fields.empty", Kind.Var, "Map<String, Integer> empty"),
          ("Fields.afterGeneric", Kind.Var, "Map<String, Integer> afterGeneric"),
          ("Limits", Kind.Trait, "interface Limits"),
          ("Limits.LIMIT", Kind.Val, "int LIMIT"),
          ("Marker", Kind.Trait, "@interface Marker"),
          ("Marker.DEFAULT", Kind.Val, "String DEFAULT")
        )
        val actual = summaries(definitions)
        assert(actual == expected, actual.mkString("\n"))

  "type arguments in field initializers declare nothing, unlike comparisons" in:
    val text =
      """class Fields {
        |  Ref<A, B, C> ref = new Ref<A, B, C>() {}, other;
        |  List<B> list = Lists.<A, B[]>convert(), sized = Lists.<@Nullable A, B>sized(1);
        |  Map<K, V> map = new HashMap<java.util.List<A>, B>(), copy;
        |  boolean less = low < high, more = low > high, both;
        |}
        |""".stripMargin
    JavaLanguage
      .outline(path, text)
      .map: definitions =>
        val expected = Chunk("ref", "other", "list", "sized", "map", "copy", "less", "more", "both")
        val actual = definitions.drop(1).map(_.name.value.stripPrefix("Fields."))
        assert(actual == expected, actual.mkString("\n"))

  "enum constants are enum cases with their arguments, spanning their bodies" in:
    val text =
      """enum Planet implements Named {
        |  @Deprecated
        |  MERCURY(3.3e23, 2.4e6),
        |  EARTH(5.9e24, new double[] {6.3e6}) {
        |    @Override public String label() { return "home"; }
        |  },
        |  PLUTO;
        |  private final double mass;
        |  Planet(double mass, double... radius) { this.mass = mass; }
        |}
        |enum Empty { ; static int count; }
        |enum Trailing { FIRST, SECOND, }
        |""".stripMargin
    JavaLanguage
      .outline(path, text)
      .map: definitions =>
        val expected = Chunk(
          ("Planet", Kind.Enum, "enum Planet implements Named", 1, (1, 10)),
          ("Planet.MERCURY", Kind.EnumCase, "MERCURY(3.3e23, 2.4e6)", 3, (2, 3)),
          ("Planet.EARTH", Kind.EnumCase, "EARTH(5.9e24, new double[] {6.3e6})", 4, (4, 6)),
          ("Planet.PLUTO", Kind.EnumCase, "PLUTO", 7, (7, 7)),
          ("Planet.mass", Kind.Val, "private final double mass", 8, (8, 8)),
          ("Planet.Planet", Kind.Method, "Planet(double mass, double... radius)", 9, (9, 9)),
          ("Empty", Kind.Enum, "enum Empty", 11, (11, 11)),
          ("Empty.count", Kind.Var, "static int count", 11, (11, 11)),
          ("Trailing", Kind.Enum, "enum Trailing", 12, (12, 12)),
          ("Trailing.FIRST", Kind.EnumCase, "FIRST", 12, (12, 12)),
          ("Trailing.SECOND", Kind.EnumCase, "SECOND", 12, (12, 12))
        )
        val actual = definitions.map: definition =>
          (
            definition.name.value,
            definition.kind,
            definition.signature.value,
            definition.line.value,
            (definition.lines.first.value, definition.lines.last.value)
          )
        assert(actual == expected, actual.mkString("\n"))

  "annotations, generics, lambdas, anonymous classes, initializers and locals declare nothing" in:
    val text =
      """class Owner {
        |  @SuppressWarnings({"unchecked", "rawtypes"})
        |  @Table(name = "owners", indexes = @Index(columns = "id"))
        |  private final List<Map<String, Integer>> rows = new ArrayList<>();
        |  static { int staticLocal = 1; class InStatic {} }
        |  { int instanceLocal = 2; }
        |  Runnable task = () -> { int lambdaLocal = 3; }, after = () -> {};
        |  BiFunction<Integer, Integer, Integer> sum = (left, right) -> left + right;
        |  Object anonymous = new Object() { int anonymousField; void anonymousMethod() {} };
        |  <K, V extends Comparable<V>> Map<K, V> index(@Named("key") Function<? super V, ? extends K> key) {
        |    int local = 4;
        |    Runnable inner = () -> { int innerLocal = 5; };
        |    return new HashMap<K, V>() { int deep; };
        |  }
        |}
        |""".stripMargin
    JavaLanguage
      .outline(path, text)
      .map: definitions =>
        val expected = Chunk(
          ("Owner", Kind.Class, "class Owner"),
          ("Owner.rows", Kind.Val, "private final List<Map<String, Integer>> rows"),
          ("Owner.task", Kind.Var, "Runnable task"),
          ("Owner.after", Kind.Var, "Runnable after"),
          ("Owner.sum", Kind.Var, "BiFunction<Integer, Integer, Integer> sum"),
          ("Owner.anonymous", Kind.Var, "Object anonymous"),
          (
            "Owner.index",
            Kind.Method,
            """<K, V extends Comparable<V>> Map<K, V> index(@Named("key") Function<? super V, ? extends K> key)"""
          )
        )
        val actual = summaries(definitions)
        assert(actual == expected, actual.mkString("\n"))

  "a member spans from its annotations to its end, on its name's line" in:
    val text =
      """abstract class Lines {
        |  @Deprecated
        |  int
        |      field = 1,
        |      other;
        |  /** Docs. */
        |  @Override
        |  public String
        |      toString() {
        |    return "";
        |  }
        |  abstract void
        |      run();
        |}
        |""".stripMargin
    JavaLanguage
      .outline(path, text)
      .map: definitions =>
        val expected = Chunk(
          ("Lines", 1, (1, 14)),
          ("Lines.field", 4, (2, 5)),
          ("Lines.other", 5, (2, 5)),
          ("Lines.toString", 9, (7, 11)),
          ("Lines.run", 13, (12, 13))
        )
        val actual = definitions.map(definition =>
          (definition.name.value, definition.line.value, (definition.lines.first.value, definition.lines.last.value))
        )
        assert(actual == expected, actual.mkString("\n"))

  "comments and literals declare nothing, even with unbalanced brackets" in:
    val quotes = "\"\"\""
    val text =
      raw"""// class LineComment { (
           |/* class BlockComment { [ */
           |/** class Javadoc { $quotes */
           |class Real {
           |  String string = "class InString { \" ( // /*";
           |  char brace = '{';
           |  char quote = '\'';
           |  char doubleQuote = '"';
           |  String block = $quotes
           |      class InTextBlock { \$quotes " ''
           |      $quotes;
           |  String afterBlock = "\\";
           |}
           |""".stripMargin
    JavaLanguage
      .outline(path, text)
      .map: definitions =>
        val actual = types(definitions).map(definition => (definition.name.value, definition.lines.last.value))
        assert(actual == Chunk(("Real", 13)), actual.toString)
  "Unicode escapes stand for their characters, on the raw file's lines" in:
    val text =
      """class \u0041 \u007b
        |  int \uuuu0062 = 1;
        |  String c = "\\u0022", d;
        |\u007d
        |// Not escapes: \u00zz \u12 \u""".stripMargin
    JavaLanguage
      .outline(path, text)
      .map: definitions =>
        val expected = Chunk(
          ("A", Kind.Class, "class A", 1, (1, 4)),
          ("A.b", Kind.Var, "int b", 2, (2, 2)),
          ("A.c", Kind.Var, "String c", 3, (3, 3)),
          ("A.d", Kind.Var, "String d", 3, (3, 3))
        )
        val actual = definitions.map: definition =>
          (
            definition.name.value,
            definition.kind,
            definition.signature.value,
            definition.line.value,
            (definition.lines.first.value, definition.lines.last.value)
          )
        assert(actual == expected, actual.mkString("\n"))

  "a backslash after an escaped backslash may start an escape, like javac's" in:
    val text =
      """// \u005c\\u000aclass A {}
        |// \u005c\\\u000aclass E {}""".stripMargin
    JavaLanguage
      .outline(path, text)
      .map: definitions =>
        val names = types(definitions).map(_.name.value)
        assert(names == Chunk("A"), names.toString)

  "escaped backslashes pair with backslashes like JDK-8269150's cases" in:
    val cases = Chunk(
      """\\]""" -> """\\]""",
      """\u005C\]""" -> """\\]""",
      """\\u005C]""" -> """\\u005C]""",
      """\u005C\u005C]""" -> """\\]""",
      """\\\\]""" -> """\\\\]""",
      """\u005C\\\]""" -> """\\\\]""",
      """\\u005C\\]""" -> """\\u005C\\]""",
      """\\\u005C\]""" -> """\\\\]""",
      """\\\\u005C]""" -> """\\\\u005C]""",
      """\u005C\u005C\\]""" -> """\\\\]""",
      """\u005C\\u005C\]""" -> """\\\\]""",
      """\u005C\\\u005C]""" -> """\\\\u005C]""",
      """\\u005C\u005C\]""" -> """\\u005C\\]""",
      """\\u005C\\u005C]""" -> """\\u005C\\u005C]""",
      """\\\u005C\u005C]""" -> """\\\\]""",
      """\u005C\u005C\u005C\]""" -> """\\\\]""",
      """\u005C\\u005C\u005C]""" -> """\\\\]""",
      """\u005C\u005C\\u005C]""" -> """\\\\u005C]""",
      """\\u005C\u005C\u005C]""" -> """\\u005C\\]""",
      """\u005C\u005C\u005C\u005C]""" -> """\\\\]"""
    )
    def element(index: Int, literal: String): String = s"""String c$index() default "$literal""""
    val text = cases.zipWithIndex
      .map:
        case ((source, _), index) => s"  ${element(index, source)};"
      .mkString("@interface T {\n", "\n", "\n}")
    JavaLanguage
      .outline(path, text)
      .map: definitions =>
        val expected = cases.zipWithIndex.map:
          case ((_, decoded), index) => element(index, decoded)
        val actual = definitions.filter(_.kind == Kind.Method).map(_.signature.value)
        assert(actual == expected, actual.mkString("\n"))

  "unbalanced input fails with its position" in:
    val quotes = "\"\"\""
    val inputs = Chunk(
      "class A {\n  void f() {\n}\n" -> "1:9: unclosed `{`",
      "class A {}\n}\n" -> "2:1: unmatched `}`",
      "class A { void f(] {} }" -> "1:18: unmatched `]`",
      "class A { /* x }" -> "1:11: unclosed comment",
      "class A { String s = \"x; }\n}" -> "1:22: unclosed string literal",
      "class A { char c = '{; }\n}" -> "1:20: unclosed character literal",
      s"class A { String s = $quotes\n  x }\n}" -> "1:22: unclosed text block",
      "class \\u0041 { void f(] {} }" -> "1:23: unmatched `]`",
      "class \\u0041 { /* x }" -> "1:16: unclosed comment"
    )
    Kyo
      .foreach(inputs)((text, _) => Abort.run(JavaLanguage.outline(path, text)).map(_.failure.map(_.message)))
      .map: messages =>
        assert(messages == inputs.map((_, message) => Present(message)), messages.mkString("\n"))

  "only Java files are handled" in:
    val handled = Chunk("src/A.java", "src/A.scala", "A.java.txt").filter(path => JavaLanguage.handles(Path(path)))
    assert(handled == Chunk("src/A.java"), handled.toString)
end JavaLanguageTest
