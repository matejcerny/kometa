package kometa.server

import kometa.domain.CompileStatus
import kometa.sbt.{ SbtLauncher, ignoredOnNativeMac }
import kometa.server.domain.{ InspectInput, SbtStart, Workspace }
import kyo.*
import kyo.test.*

class Sbt1InspectEndToEndTest extends InspectEndToEndTest("1.12.9")

class Sbt2InspectEndToEndTest extends InspectEndToEndTest("2.1.0")

/** Runs inspect on a real sbt build: slow, and needs `sbt` and `git` on the `PATH`. */
abstract class InspectEndToEndTest(sbtVersion: String) extends Test[Any]:
  override protected def timeout: Duration = 15.minutes

  // Each test boots its own sbt server; booting several at once overloads the CI runner.
  override def config: RunConfig = super.config.sequential.globallySequential(true)

  /** Modules compiling the same sources, each in a package of its name, with their Scala versions. */
  private val compiledModules = Chunk("scala33" -> "3.3.7", "scala39" -> "3.9.0", "scala310" -> "3.10.0")

  private val buildSbt =
    val compiled =
      compiledModules.map((name, version) => s"lazy val $name = project.settings(scalaVersion := \"$version\")")
    val names = compiledModules.map(_(0)) :+ "uncompiled"
    ("ThisBuild / scalaVersion := \"3.9.0\"" +: compiled :+ "lazy val uncompiled = project" :+
      s"lazy val root = project.in(file(\".\")).aggregate(${names.mkString(", ")})").mkString("", "\n\n", "\n")

  private def boxSource(packageName: String): String =
    s"""package $packageName
       |
       |trait Named:
       |  def name: String
       |  def greeting: String = s"Hi $$name"
       |
       |class Box(val size: Int) extends Named:
       |  def this(text: String) = this(text.length)
       |  def name: String = "box"
       |  def twice = size * 2
       |  def add(value: Int): Int = size + value
       |  def add(value: String): Int = size + value.length
       |  @deprecated("use add", "1.0") def plus(value: Int): Int = add(value)
       |  private val hidden = 1
       |
       |object Box:
       |  def empty: Box = Box(0)
       |""".stripMargin

  private def metersSource(packageName: String): String =
    s"""package $packageName
       |
       |opaque type Meters = Double
       |
       |object Meters:
       |  def apply(value: Double): Meters = value
       |  extension (meters: Meters)
       |    def value: Double = meters
       |    def +(other: Meters): Meters = meters + other
       |""".stripMargin

  private def versionSource(packageName: String): String =
    s"""package $packageName
       |
       |class Version(val number: Int) extends Ordered[Version]:
       |  def compare(that: Version): Int = number - that.number
       |  def next = Version(number + 1)
       |""".stripMargin

  private val draftSource =
    """package uncompiled
      |
      |class Draft(val title: String):
      |  def words = title.split(' ').length
      |  def shout: String = title.toUpperCase
      |""".stripMargin

  "modules on Scala 3.3, 3.9 and 3.10 answer from .tasty, an uncompiled one from sources".slow.ignoredOnNativeMac in:
    for
      workspace <- project
      cacheFolder <- Path.run(Path.tempDir("kometa-cache"))
      dependencies <- DependencyIndex.init(cacheFolder)
      workspaces <- Workspaces.init(
        Chunk(workspace),
        dependencies,
        cacheFolder,
        SbtStart.OnFirstCall,
        SbtLauncher.start,
        SbtLauncher.shutdown
      )
      only = workspaces.all.head
      modules <- only.listing.modules
      toCompile = modules.filter(module => !module.isTest && compiledModules.exists(_(0) == module.name.value))
      (compiled, diagnostics) <- only.compilation.compile(toCompile.map(_.id), onProgress = _ => Kyo.unit)
      _ <- Async.timeout(10.minutes)(untilFetched(only, dependencies))
      answers <- Kyo.foreach(compiledModules): (packageName, _) =>
        Kyo.foreach(Chunk("Box", "Meters", "Version")): name =>
          inspect(workspaces, dependencies, InspectInput(s"$packageName.$name"))
      draft <- inspect(workspaces, dependencies, InspectInput("Draft"))
      library <- inspect(workspaces, dependencies, InspectInput("scala.math.Ordered", module = Present("scala310")))
    yield
      assert(toCompile.size == compiledModules.size, toCompile.toString)
      assert(compiled.status == CompileStatus.Ok && diagnostics.isEmpty, s"$compiled $diagnostics")
      val expected = compiledModules.flatMap: (packageName, scalaVersion) =>
        Chunk(
          box(workspace, packageName),
          meters(workspace, packageName),
          version(workspace, packageName, scalaVersion)
        )
      val wrong = (answers.flatten :+ draft)
        .zip(expected :+ draftAnswer(workspace))
        .filter((answer, wanted) => answer != (false, wanted))
      assert(wrong.isEmpty, wrong.map((answer, wanted) => s"${answer(1)}\n--- expected:\n$wanted").mkString("\n\n"))
      val libraryLines = library(1).linesIterator.take(2).toList
      val libraryHead = List(
        "scala.math.Ordered from .tasty, module scala310.",
        "trait Ordered[A] extends Any, Comparable[A]  // scala-library:3.10.0 scala/math/Ordered.scala:62"
      )
      assert(!library(0) && libraryLines == libraryHead, library(1))

  private def box(workspace: Path, packageName: String): String =
    val path = workspace / packageName / "src" / "main" / "scala" / "Box.scala"
    s"""$packageName.Box from .tasty, module $packageName.
       |class Box extends Object, Named  // $path:7
       |  Constructors:
       |    def this(size: Int)  // line 7
       |    def this(text: String)  // line 8
       |  Members:
       |    val size: Int  // line 7
       |    def name: String  // line 9
       |    def twice: Int  // line 10
       |    def add(value: Int): Int  // line 11
       |    def add(value: String): Int  // line 12
       |    @deprecated def plus(value: Int): Int  // line 13
       |  Inherited from $packageName.Named  // $path:3
       |    def greeting: String  // line 5
       |object Box extends Object  // $path:16
       |  Members:
       |    def empty: Box  // line 17""".stripMargin
  end box

  private def meters(workspace: Path, packageName: String): String =
    val path = workspace / packageName / "src" / "main" / "scala" / "Meters.scala"
    s"""$packageName.Meters from .tasty, module $packageName.
       |opaque type Meters = Double  // $path:3
       |  Members:
       |    extension (meters: Meters) def value: Double  // line 8
       |    extension (meters: Meters) def +(other: Meters): Meters  // line 9
       |object Meters extends Object  // $path:5
       |  Members:
       |    def apply(value: Double): Meters  // line 6""".stripMargin

  private def version(workspace: Path, packageName: String, scalaVersion: String): String =
    val path = workspace / packageName / "src" / "main" / "scala" / "Version.scala"
    val inherited = scalaVersion match
      // Scala 2's library, without .tasty files; scala.package's alias leads to scala.math.Ordered.
      case "3.3.7" => "  Not read, no .tasty file: scala.package.Ordered"
      case _       =>
        // 3.10's Ordered.scala has one more line above compareTo.
        val compareToLine = if scalaVersion == "3.9.0" then 103 else 104
        s"""  Inherited from scala.math.Ordered  // scala-library:$scalaVersion scala/math/Ordered.scala:62
           |    def <(that: Version): Boolean  // line 85
           |    def >(that: Version): Boolean  // line 91
           |    def <=(that: Version): Boolean  // line 94
           |    def >=(that: Version): Boolean  // line 97
           |    def compareTo(that: Version): Int  // line $compareToLine
           |  Not read, no .tasty file: java.lang.Comparable""".stripMargin
    s"""$packageName.Version from .tasty, module $packageName.
       |class Version extends Object, Ordered[Version]  // $path:3
       |  Constructors:
       |    def this(number: Int)  // line 3
       |  Members:
       |    val number: Int  // line 3
       |    def compare(that: Version): Int  // line 4
       |    def next: Version  // line 5
       |$inherited""".stripMargin
  end version

  private def draftAnswer(workspace: Path): String =
    val path = workspace / "uncompiled" / "src" / "main" / "scala" / "Draft.scala"
    s"""uncompiled.Draft from sources: no module's classpath holds its .tasty file yet. Missing: inherited members and inferred types. Compile the module holding $path, then call inspect again.
       |class Draft(val title: String)  // $path:3
       |  Members:
       |    val title: String  // line 3
       |    def words  // line 4
       |    def shout: String  // line 5""".stripMargin

  /** Whether inspect answered with an error, and its text. */
  private def inspect(workspaces: Workspaces, dependencies: DependencyIndex, input: InspectInput)(using
      Frame
  ): (Boolean, String) < Async =
    Inspect
      .search(workspaces.all, dependencies, input)
      .map: outcome =>
        (outcome.isError, outcome.content.collect { case McpContent.Text(text, _) => text }.mkString)

  /** Waits until the build's classpaths and sources jars are fetched, and the jars indexed. */
  private def untilFetched(workspace: Workspace, dependencies: DependencyIndex)(using Frame): Unit < Async =
    for
      classpaths <- workspace.classpaths.get
      jars <- workspace.sourcesJars.get
      indexed <- dependencies.indexed(jars)
      _ <-
        if classpaths.nonEmpty && jars.nonEmpty && indexed.pending == 0 then Kyo.unit
        else Async.sleep(500.millis).andThen(untilFetched(workspace, dependencies))
    yield ()

  /** A fresh git repository holding the fixture build; `Workspaces` stops the sbt it boots. */
  private def project(using
      Frame
  ): Path < (Async & Scope & Abort[FileSystemException | CommandException | Process.ExitCode]) =
    for
      // sbt reports real paths; macOS temp dirs sit behind a symlink.
      workspace <- Path.run(Path.tempDir("kometa-inspect").map(_.realPath))
      _ <- Command("git", "init", "-q").cwd(workspace).stdin("").waitForSuccess
      _ <- write(workspace / ".gitignore", "target/\n")
      _ <- write(workspace / "project" / "build.properties", s"sbt.version=$sbtVersion\n")
      _ <- write(workspace / "build.sbt", buildSbt)
      _ <- Kyo.foreachDiscard(compiledModules): (packageName, _) =>
        val folder = workspace / packageName / "src" / "main" / "scala"
        write(folder / "Box.scala", boxSource(packageName))
          .andThen(write(folder / "Meters.scala", metersSource(packageName)))
          .andThen(write(folder / "Version.scala", versionSource(packageName)))
      _ <- write(workspace / "uncompiled" / "src" / "main" / "scala" / "Draft.scala", draftSource)
    yield workspace

  private def write(file: Path, text: String)(using Frame): Unit < (Sync & Abort[FileSystemException]) =
    Path.run(file.write(text, Path.WriteOptions(createFolders = true)))
end InspectEndToEndTest
