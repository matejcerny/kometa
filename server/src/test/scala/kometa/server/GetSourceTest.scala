package kometa.server

import kometa.domain.{
  Artifact,
  Definition,
  FailedFile,
  GitFailed,
  IndexSnapshot,
  Module,
  ModuleClasspath,
  ModuleId,
  ModuleName,
  ParseError,
  Platform,
  SourcesJar,
  Version
}
import kometa.scala3.Scala3Language
import kometa.server.domain.{
  DependenciesUnavailable,
  DependencyMatches,
  FetchFailed,
  GetSourceInput,
  Indexed,
  WorkspaceName
}
import kyo.*
import kyo.McpHandler.ToolOutcome
import kyo.test.*

class GetSourceTest extends Test[Any]:
  private val shapesPath = Path("src/Shapes.scala")

  private val shapesText =
    """package shapes
      |
      |/** A shape. */
      |trait Shape:
      |  def area: Double
      |  def describe: String = s"area $area"
      |
      |class Square(val side: Double) extends Shape:
      |  def area: Double =
      |    side * side
      |  def scaled(by: Double): Square = Square(side * by)
      |  def scaled(by: Int): Square = Square(side * by)
      |end Square
      |
      |object Square:
      |  val unit: Square = Square(1)
      |""".stripMargin

  private val noDependencies = DependencyMatches.Found(Chunk.empty, pending = 0)

  "a workspace definition shows its file's lines, without their shared indentation" in:
    inShapes("Square.area").map: (root, outcome) =>
      val expected =
        s"""$root/src/Shapes.scala:9-10
           |def area: Double =
           |  side * side""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "overloads show one after another, separated by a blank line" in:
    inShapes("Square.scaled").map: (root, outcome) =>
      val expected =
        s"""$root/src/Shapes.scala:11
           |def scaled(by: Double): Square = Square(side * by)
           |
           |$root/src/Shapes.scala:12
           |def scaled(by: Int): Square = Square(side * by)""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a class shows up to its end marker, then its companion" in:
    inShapes("shapes.Square").map: (root, outcome) =>
      val expected =
        s"""$root/src/Shapes.scala:8-13
           |class Square(val side: Double) extends Shape:
           |  def area: Double =
           |    side * side
           |  def scaled(by: Double): Square = Square(side * by)
           |  def scaled(by: Int): Square = Square(side * by)
           |end Square
           |
           |$root/src/Shapes.scala:15-16
           |object Square:
           |  val unit: Square = Square(1)""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "blank lines don't count toward the shared indentation" in:
    val nested =
      """object Outer:
        |  object Inner:
        |    def one: Int = 1
        |
        |    def two: Int = 2
        |""".stripMargin
    inWorkspace(nested, "Outer.Inner").map: (root, outcome) =>
      val expected =
        s"""$root/src/Shapes.scala:2-5
           |object Inner:
           |  def one: Int = 1
           |
           |  def two: Int = 2""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "each definition stops at the limit, naming how many lines more" in:
    inShapes("shapes.Square", limit = 2).map: (root, outcome) =>
      val expected =
        s"""$root/src/Shapes.scala:8-13
           |class Square(val side: Double) extends Shape:
           |  def area: Double =
           |… 4 more lines, raise limit
           |
           |$root/src/Shapes.scala:15-16
           |object Square:
           |  val unit: Square = Square(1)""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a simple name of several definitions is an error listing their full names" in:
    inShapes("area").map: (root, outcome) =>
      val expected =
        s""""area" names several definitions; call get-source with a full name:
           |method  shapes.Shape.area  $root/src/Shapes.scala:5
           |method  shapes.Square.area  $root/src/Shapes.scala:9""".stripMargin
      assert(outcome.isError && text(outcome) == expected, text(outcome))

  "the full names a simple name matches are listed up to 20" in:
    val objects = (1 to 25).map(number => s"object Runner$number:\n  def run: Int = $number\n").mkString
    inWorkspace(objects, "run").map: (_, outcome) =>
      val lines = text(outcome).linesIterator.toList
      assert(
        outcome.isError && lines.size == 22 && lines(1).startsWith("method  Runner1.run  ") &&
          lines.last == "… 5 more",
        text(outcome)
      )

  "a member a type doesn't declare in its sources is an error pointing to inspect" in:
    inShapes("Square.describe").map: (_, outcome) =>
      val expected =
        """No definition is named "Square.describe". If Square inherits it, call inspect with "Square.describe" to see where it's declared."""
      assert(outcome.isError && text(outcome) == expected, text(outcome))

  "a name nothing matches is an error" in:
    inShapes("Circle.area").map: (_, outcome) =>
      assert(outcome.isError && text(outcome) == """No definition is named "Circle.area".""", text(outcome))

  "a dependency definition shows its sources jar entry's lines, located by artifact and version" in:
    inJars("cats.effect.IO.flatMap", Chunk("3.7.1")).map: outcome =>
      val expected =
        """cats-effect_3:3.7.1 cats/effect/IO.scala:4-5
          |def flatMap[B](f: A => IO[B]): IO[B] =
          |  IO.FlatMap(this, f)""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a member a dependency type doesn't declare in its sources is an error pointing to inspect" in:
    inJars("cats.effect.IO.describe", Chunk("3.7.1")).map: outcome =>
      val expected =
        """No definition is named "cats.effect.IO.describe". If cats.effect.IO inherits it, call inspect with "cats.effect.IO.describe" to see where it's declared."""
      assert(outcome.isError && text(outcome) == expected, text(outcome))

  "a module shows the copy in the jar on its classpath" in:
    val modules = Chunk(holding("app", "3.6.0"), holding("core", "3.7.1"))
    for
      app <- inJars("cats.effect.IO.version", Chunk("3.7.1", "3.6.0"), modules, module = Present("app"))
      core <- inJars("cats.effect.IO.version", Chunk("3.6.0", "3.7.1"), modules, module = Present("core"))
    yield
      val expected = (version: String) => s"""cats-effect_3:$version cats/effect/IO.scala:8
           |val version = "$version"""".stripMargin
      assert(text(app) == expected("3.6.0") && text(core) == expected("3.7.1"), s"${text(app)}\n${text(core)}")

  "a module with several copies on its classpath shows the first one there" in:
    val app = holding("app", "3.6.0")
    val both = app.copy(classpath = app.classpath :+ Path("cats-effect_3-3.7.1.jar"))
    inJars("cats.effect.IO.version", Chunk("3.7.1", "3.6.0"), Chunk(both)).map: outcome =>
      val expected =
        """cats-effect_3:3.6.0 cats/effect/IO.scala:8
          |val version = "3.6.0"""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "without a module, main JVM modules' jars come first, the sbt build's left out" in:
    val modules = Chunk(
      holding("app-build", "3.6.0", isSbtBuild = true),
      holding("app-test", "3.6.0", isTest = true),
      holding("app", "3.7.1")
    )
    inJars("cats.effect.IO.version", Chunk("3.6.0", "3.7.1"), modules).map: outcome =>
      val expected =
        """cats-effect_3:3.7.1 cats/effect/IO.scala:8
          |val version = "3.7.1"""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "with no classpaths loaded, a definition in several jars shows the first jar's copy, listing the others" in:
    inJars("cats.effect.IO.version", Chunk("3.7.1", "3.6.0"), module = Present("app")).map: outcome =>
      val expected =
        """cats-effect_3:3.7.1 cats/effect/IO.scala:8 (also 3.6.0)
          |val version = "3.7.1"""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "an unknown module is an error naming the known ones" in:
    val modules = Chunk(holding("app", "3.6.0"), holding("core", "3.7.1"))
    inJars("cats.effect.IO.version", Chunk("3.7.1", "3.6.0"), modules, module = Present("nope")).map: outcome =>
      assert(outcome.isError && text(outcome) == "Unknown module: nope. Known: app, core.", text(outcome))

  "skipped workspaces and jars still indexing are noted after the source" in:
    for
      root <- Path.run(Path.tempDir("kometa-source"))
      _ <- Path.run((root / shapesPath).write(shapesText, Path.WriteOptions(createFolders = true)))
      definitions <- Scala3Language.outline(shapesPath, shapesText)
      failed = Indexed(WorkspaceName("metals"), Path("/repos/metals"), Left(GitFailed("boom")))
      outcome <- GetSource.reply(
        Chunk(workspace(root, definitions), failed),
        classpaths = Chunk.empty,
        DependencyMatches.Found(Chunk.empty, pending = 2),
        GetSourceInput("Square.unit")
      )
    yield
      val expected =
        s"""$root/src/Shapes.scala:16
           |val unit: Square = Square(1)
           |
           |Skipped metals: boom
           |2 jars still indexing.""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "docs adds the Scaladoc directly above the definition's annotations" in:
    inWorkspace(documentedText, "Documented.double", docs = true).map: (root, outcome) =>
      val expected =
        s"""$root/src/Shapes.scala:4-10
           |/** Doubles a number.
           |  *
           |  * @param number any number
           |  */
           |@deprecated("use twice", "1.0")
           |@inline
           |def double(number: Int): Int = number * 2""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "docs adds a one-line Scaladoc" in:
    inWorkspace(documentedText, "Documented.one", docs = true).map: (root, outcome) =>
      val expected =
        s"""$root/src/Shapes.scala:12-13
           |/** One. */
           |val one: Int = 1""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "docs leaves out a comment that isn't a Scaladoc" in:
    inWorkspace(documentedText, "Documented.two", docs = true).map: (root, outcome) =>
      val expected =
        s"""$root/src/Shapes.scala:16
           |val two: Int = 2""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "docs shows just the definition when no comment is above it" in:
    inWorkspace(documentedText, "Documented.three", docs = true).map: (root, outcome) =>
      val expected =
        s"""$root/src/Shapes.scala:18
           |val three: Int = 3""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "without docs, the Scaladoc is left out" in:
    inWorkspace(documentedText, "Documented.one").map: (root, outcome) =>
      val expected =
        s"""$root/src/Shapes.scala:13
           |val one: Int = 1""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a definition only in a file that failed to parse is an error naming the failure" in:
    for
      root <- Path.run(Path.tempDir("kometa-source"))
      _ <- Path.run((root / shapesPath).write("package shapes\n", Path.WriteOptions(createFolders = true)))
      lastGood <- Scala3Language.outline(shapesPath, shapesText)
      snapshot = IndexSnapshot(lastGood, failedFiles = Chunk(FailedFile(shapesPath, ParseError("boom"))))
      indexed = Indexed(WorkspaceName("shapes"), root, Right(snapshot))
      input = GetSourceInput("Square.area", docs = true)
      outcome <- GetSource.reply(Chunk(indexed), classpaths = Chunk.empty, noDependencies, input)
    yield
      val expected = s"Not shown, as $root/src/Shapes.scala failed to parse: boom"
      assert(outcome.isError && text(outcome) == expected, text(outcome))

  "definitions in a file that failed to parse are noted, the others shown" in:
    withBroken("object Square:\n  val unit: Square = Square(0)\n", "Square.unit").map: (root, outcome) =>
      val expected =
        s"""$root/src/Shapes.scala:16
           |val unit: Square = Square(1)
           |
           |Not shown, as $root/src/Broken.scala failed to parse: boom""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a dependency is shown over a same-named definition in a file that failed to parse" in:
    for
      folder <- Path.run(Path.tempDir("kometa-jars"))
      jar = folder / "geometry_3-1.0-sources.jar"
      _ <- TestJar.write(jar, "shapes/Circle.scala" -> "package shapes\n\nobject Circle:\n  val unit: Int = 2\n")
      outlined <- JarOutliner.outline(jar, Artifact("geometry_3"), Present(Version("1.0")))
      dependencies = DependencyMatches.Found(outlined.definitions, pending = 0)
      (root, outcome) <- withBroken("object Circle:\n  val unit: Int = 1\n", "shapes.Circle.unit", dependencies)
    yield
      val expected =
        s"""geometry_3:1.0 shapes/Circle.scala:4
           |val unit: Int = 2
           |
           |Not shown, as $root/src/Broken.scala failed to parse: boom""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "names only in a file that failed to parse don't make a name ambiguous" in:
    withBroken("object Circle:\n  val unit: Int = 1\n", "unit").map: (root, outcome) =>
      val expected =
        s"""$root/src/Shapes.scala:16
           |val unit: Square = Square(1)""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a failure in every workspace is an error" in:
    val failed = Indexed(WorkspaceName("metals"), Path("/repos/metals"), Left(GitFailed("boom")))
    GetSource
      .reply(Chunk(failed), classpaths = Chunk.empty, noDependencies, GetSourceInput("Square"))
      .map: outcome =>
        assert(outcome.isError && text(outcome) == "Skipped metals: boom", text(outcome))

  "an artifact's definition shows its sources jar entry's lines" in:
    for
      folder <- Path.run(Path.tempDir("kometa-artifact"))
      jar = SourcesJar(folder / "cats-effect_3-3.7.1-sources.jar", Artifact("cats-effect_3"), Present(Version("3.7.1")))
      _ <- TestJar.write(jar.path, "cats/effect/IO.scala" -> ioText("3.7.1"))
      outcome <- inArtifact(Result.succeed(Present(jar)), GetSourceInput("cats.effect.IO.flatMap"))
    yield
      val expected =
        """cats-effect_3:3.7.1 cats/effect/IO.scala:4-5
          |def flatMap[B](f: A => IO[B]): IO[B] =
          |  IO.FlatMap(this, f)""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a Java artifact's definition shows its sources jar entry's lines with its Javadoc" in:
    val stringsJava =
      """package com.google.common.base;
        |
        |public final class Strings {
        |  /** Whether `string` is null or empty. */
        |  public static boolean isNullOrEmpty(String string) {
        |    return string == null || string.isEmpty();
        |  }
        |}
        |""".stripMargin
    for
      folder <- Path.run(Path.tempDir("kometa-artifact"))
      jar = SourcesJar(folder / "guava-33.0.0-jre-sources.jar", Artifact("guava"), Present(Version("33.0.0-jre")))
      _ <- TestJar.write(jar.path, "com/google/common/base/Strings.java" -> stringsJava)
      input = GetSourceInput("com.google.common.base.Strings.isNullOrEmpty", docs = true)
      outcome <- inArtifact(Result.succeed(Present(jar)), input, artifact = "com.google.guava:guava:33.0.0-jre")
    yield
      val expected =
        """guava:33.0.0-jre com/google/common/base/Strings.java:4-7
          |/** Whether `string` is null or empty. */
          |public static boolean isNullOrEmpty(String string) {
          |  return string == null || string.isEmpty();
          |}""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "with an unusable DB, a workspace definition shows, then that dependencies are unavailable" in:
    for
      cache <- UnusableCache.init
      dependencies <- DependencyIndex.init(cache)
      workspace <- UnusableCache.workspace(
        cache,
        dependencies,
        "src/Shapes.scala" -> "package shapes\n\nclass Circle\n"
      )
      outcome <- GetSource.search(Chunk(workspace), dependencies, GetSourceInput("shapes.Circle"))
      message <- UnusableCache.message(dependencies)
    yield
      val expected = s"${workspace.path}/src/Shapes.scala:3\nclass Circle\n\n$message"
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "with an unusable DB, an artifact's definition is an error saying dependencies are unavailable" in:
    for
      folder <- Path.run(Path.tempDir("kometa-artifact"))
      jar = SourcesJar(folder / "cats-effect_3-3.7.1-sources.jar", Artifact("cats-effect_3"), Present(Version("3.7.1")))
      _ <- TestJar.write(jar.path, "cats/effect/IO.scala" -> ioText("3.7.1"))
      cache <- UnusableCache.init
      dependencies <- DependencyIndex.init(cache)
      fetcher = FakeFetcher(Result.succeed(Present(jar)))
      input = GetSourceInput("cats.effect.IO.flatMap")
      outcome <- GetSource.inArtifact("org.typelevel::cats-effect:3.7.1", fetcher, FakeFinder(), dependencies, input)
      message <- UnusableCache.message(dependencies)
    yield assert(outcome.isError && text(outcome) == message, text(outcome))

  "an artifact with a module or workspaces is an error" in:
    val notFetched = Result.fail(FetchFailed("cs ran"))
    for
      module <- inArtifact(notFetched, GetSourceInput("IO", module = Present("core")))
      both <- inArtifact(notFetched, GetSourceInput("IO", module = Present("core"), workspaces = Chunk("kometa")))
    yield assert(
      module.isError && text(module) == "artifact can't be combined with module." &&
        both.isError && text(both) == "artifact can't be combined with module or workspaces.",
      s"${text(module)}\n${text(both)}"
    )

  "an artifact with no sources jar is an error naming its coordinates" in:
    inArtifact(Result.succeed(Absent), GetSourceInput("IO")).map: outcome =>
      val expected = "No sources jar is published for org.typelevel::cats-effect:3.7.1."
      assert(outcome.isError && text(outcome) == expected, text(outcome))

  "a failed fetch is an error with cs's message" in:
    val failed = FetchFailed("Resolution error: Error downloading org.typelevel:cats-effect_3:3.7.1")
    inArtifact(Result.fail(failed), GetSourceInput("IO")).map: outcome =>
      assert(outcome.isError && text(outcome) == failed.message, text(outcome))

  /** get-source's answer for `artifact`, whose sources jar fetches as `fetched`. */
  private def inArtifact(
      fetched: Result[FetchFailed, Maybe[SourcesJar]],
      input: GetSourceInput,
      artifact: String = "org.typelevel::cats-effect:3.7.1"
  )(using Frame): ToolOutcome < (Async & Scope & Abort[FileSystemException]) =
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      dependencies <- DependencyIndex.init(cache)
      outcome <- GetSource.inArtifact(artifact, FakeFetcher(fetched), FakeFinder(), dependencies, input)
    yield outcome

  /** The source of `name` in `module`, with no workspace definitions and cats-effect_3's sources jar in each of
    * `versions`, indexed, and `classpaths`' jars in the same folder.
    */
  private def inJars(
      name: String,
      versions: Chunk[String],
      classpaths: Chunk[ModuleClasspath] = Chunk.empty,
      module: Maybe[String] = Absent
  )(using Frame): ToolOutcome < (Async & Scope & Abort[FileSystemException | DependenciesUnavailable]) =
    for
      folder <- Path.run(Path.tempDir("kometa-jars"))
      jars <- Kyo.foreach(versions): version =>
        val path = folder / s"cats-effect_3-$version-sources.jar"
        TestJar
          .write(path, "cats/effect/IO.scala" -> ioText(version))
          .andThen(SourcesJar(path, Artifact("cats-effect_3"), Present(Version(version))))
      cache <- Path.run(Path.tempDir("kometa-cache"))
      index <- DependencyIndex.init(cache)
      _ <- Kyo.foreachDiscard(jars)(index.awaitNamed(_, name))
      dependencies <- index.named(jars, name)
      input = GetSourceInput(name, module = module)
      resolved = classpaths.map(module => module.copy(classpath = module.classpath.map(jar => folder / jar.toString)))
      outcome <- GetSource.reply(Chunk(workspace(folder, Chunk.empty)), resolved, dependencies, input)
    yield outcome

  /** Module `name`, compiling against cats-effect_3's `version`, its jar relative to the sources jars' folder. */
  private def holding(
      name: String,
      version: String,
      isTest: Boolean = false,
      isSbtBuild: Boolean = false
  ): ModuleClasspath =
    val module = Module(ModuleId(name), ModuleName(name), name, Platform.Jvm, isSbtBuild, isTest)
    ModuleClasspath(module, Path(s"/repos/app/$name/classes"), Chunk(Path(s"cats-effect_3-$version.jar")))

  private def ioText(version: String): String =
    s"""package cats.effect
       |
       |sealed abstract class IO[+A]:
       |  def flatMap[B](f: A => IO[B]): IO[B] =
       |    IO.FlatMap(this, f)
       |
       |object IO:
       |  val version = "$version"
       |  final case class FlatMap[A, B](io: IO[A], f: A => IO[B]) extends IO[B]
       |""".stripMargin

  private val documentedText =
    """package docs
      |
      |object Documented:
      |  /** Doubles a number.
      |    *
      |    * @param number any number
      |    */
      |  @deprecated("use twice", "1.0")
      |  @inline
      |  def double(number: Int): Int = number * 2
      |
      |  /** One. */
      |  val one: Int = 1
      |
      |  /* Not a Scaladoc. */
      |  val two: Int = 2
      |
      |  val three: Int = 3
      |""".stripMargin

  /** `root`, a temporary workspace holding `src/Shapes.scala` and an empty `src/Broken.scala` that failed to parse,
    * last outlined from `lastGood`, and the source of `name` there.
    */
  private def withBroken(lastGood: String, name: String, dependencies: DependencyMatches = noDependencies)(using
      Frame
  ): (Path, ToolOutcome) < (Sync & Scope & Abort[FileSystemException | ParseError]) =
    val brokenPath = Path("src/Broken.scala")
    for
      root <- Path.run(Path.tempDir("kometa-source"))
      _ <- Path.run((root / shapesPath).write(shapesText, Path.WriteOptions(createFolders = true)))
      _ <- Path.run((root / brokenPath).write("", Path.WriteOptions(createFolders = true)))
      shapes <- Scala3Language.outline(shapesPath, shapesText)
      stale <- Scala3Language.outline(brokenPath, s"package shapes\n\n$lastGood")
      snapshot = IndexSnapshot(shapes ++ stale, failedFiles = Chunk(FailedFile(brokenPath, ParseError("boom"))))
      indexed = Indexed(WorkspaceName("shapes"), root, Right(snapshot))
      outcome <- GetSource.reply(Chunk(indexed), classpaths = Chunk.empty, dependencies, GetSourceInput(name))
    yield (root, outcome)

  /** `root`, a temporary workspace holding `src/Shapes.scala`, and the source of `name` there. */
  private def inShapes(name: String, limit: Int = 100)(using
      Frame
  ): (Path, ToolOutcome) < (Sync & Scope & Abort[FileSystemException | ParseError]) =
    inWorkspace(shapesText, name, limit)

  /** `root`, a temporary workspace holding `text` in `src/Shapes.scala`, and the source of `name` there. */
  private def inWorkspace(text: String, name: String, limit: Int = 100, docs: Boolean = false)(using
      Frame
  ): (Path, ToolOutcome) < (Sync & Scope & Abort[FileSystemException | ParseError]) =
    for
      root <- Path.run(Path.tempDir("kometa-source"))
      _ <- Path.run((root / shapesPath).write(text, Path.WriteOptions(createFolders = true)))
      definitions <- Scala3Language.outline(shapesPath, text)
      input = GetSourceInput(name, limit = limit, docs = docs)
      outcome <- GetSource.reply(Chunk(workspace(root, definitions)), classpaths = Chunk.empty, noDependencies, input)
    yield (root, outcome)

  private def workspace(root: Path, definitions: Chunk[Definition]): Indexed =
    Indexed(WorkspaceName("shapes"), root, Right(IndexSnapshot(definitions, failedFiles = Chunk.empty)))

  private def text(outcome: ToolOutcome): String =
    outcome.content.collect { case McpContent.Text(text, _) => text }.mkString
end GetSourceTest
