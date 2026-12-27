package kometa.server

import kometa.domain.CompileStatus
import kometa.sbt.{ SbtLauncher, ignoredOnNativeMac }
import kometa.server.domain.{ DependencyMatches, FindSymbolInput, GetSourceInput, InspectInput, SbtStart, Workspace }
import kyo.*
import kyo.test.*
import scala.util.matching.Regex

class Sbt1InspectEndToEndTest
    extends InspectEndToEndTest("1.12.9", generatedFolder = "scala213/target/scala-2.13/src_managed/main")

class Sbt2InspectEndToEndTest
    extends InspectEndToEndTest("2.1.0", generatedFolder = "target/out/jvm/scala-2.13.18/scala213/src_managed/main")

/** Runs inspect on a real sbt build: slow, and needs `sbt` and `git` on the `PATH`. `generatedFolder` is where sbt
  * writes the `scala213` module's generated sources, relative to the build.
  */
abstract class InspectEndToEndTest(sbtVersion: String, generatedFolder: String) extends Test[Any]:
  override protected def timeout: Duration = 15.minutes

  // Each test boots its own sbt server; booting several at once overloads the CI runner.
  override def config: RunConfig = super.config.sequential.globallySequential(true)

  /** Scala 3 modules, each in a package of its name, with their Scala versions. */
  private val scala3Modules = Chunk("scala33" -> "3.3.7", "scala39" -> "3.9.0", "scala310" -> "3.10.0")

  /** Modules compiling the same sources, each in a package of its name, with their Scala versions. */
  private val compiledModules = scala3Modules :+ ("scala213" -> "2.13.18")

  /** A Scala 2.13 module depending on cats-core, generating `Generated213.scala`. */
  private val scala213Project =
    """lazy val scala213 = project.settings(
      |  scalaVersion := "2.13.18",
      |  libraryDependencies += "org.typelevel" %% "cats-core" % "2.13.0",
      |  Compile / sourceGenerators += Def.task {
      |    val file = (Compile / sourceManaged).value / "Generated213.scala"
      |    IO.write(file, "package scala213\n\nclass Generated213\n")
      |    Seq(file)
      |  }.taskValue
      |)""".stripMargin

  private val buildSbt =
    val compiled =
      scala3Modules.map((name, version) => s"lazy val $name = project.settings(scalaVersion := \"$version\")")
    val names = compiledModules.map(_(0)) :+ "uncompiled"
    ("ThisBuild / scalaVersion := \"3.9.0\"" +: compiled :+ "lazy val uncompiled = project" :+ scala213Project :+
      s"lazy val root = project.in(file(\".\")).aggregate(${names.mkString(", ")})").mkString("", "\n\n", "\n")

  private val oldNamesSource =
    """package scala213
      |
      |// Scala 3 keywords as names.
      |class OldNames {
      |  def given(enum: Int): Int = enum
      |}
      |""".stripMargin

  // Braces and `new`, for Scala 2.13 too.
  private def boxSource(packageName: String): String =
    s"""package $packageName
       |
       |trait Named {
       |  def name: String
       |  def greeting: String = s"Hi $$name"
       |}
       |
       |class Box(val size: Int) extends Named {
       |  def this(text: String) = this(text.length)
       |  def name: String = "box"
       |  def twice = size * 2
       |  def add(value: Int): Int = size + value
       |  def add(value: String): Int = size + value.length
       |  @deprecated("use add", "1.0") def plus(value: Int): Int = add(value)
       |  private val hidden = 1
       |}
       |
       |object Box {
       |  def empty: Box = new Box(0)
       |}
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
       |class Version(val number: Int) extends Ordered[Version] {
       |  def compare(that: Version): Int = number - that.number
       |  def next = new Version(number + 1)
       |}
       |""".stripMargin

  private val draftSource =
    """package uncompiled
      |
      |class Draft(val title: String):
      |  def words = title.split(' ').length
      |  def shout: String = title.toUpperCase
      |""".stripMargin

  "modules on Scala 3 answer from .tasty, on 2.13 from class files, an uncompiled one from sources".slow.ignoredOnNativeMac in:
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
      answers <- Kyo.foreach(compiledModules): (packageName, scalaVersion) =>
        // Opaque types and extensions are Scala 3 only.
        val names = if isScala213(scalaVersion) then Chunk("Box", "Version") else Chunk("Box", "Meters", "Version")
        Kyo.foreach(names)(name => inspect(workspaces, dependencies, InspectInput(s"$packageName.$name")))
      draft <- inspect(workspaces, dependencies, InspectInput("Draft"))
      library <- inspect(workspaces, dependencies, InspectInput("scala.math.Ordered", module = Present("scala310")))
      list <- inspect(
        workspaces,
        dependencies,
        InspectInput("scala.collection.immutable.List", module = Present("scala33"))
      )
      functor <- inspect(workspaces, dependencies, InspectInput("cats.Functor", module = Present("scala213")))
    yield
      assert(toCompile.size == compiledModules.size, toCompile.toString)
      assert(compiled.status == CompileStatus.Ok && diagnostics.isEmpty, s"$compiled $diagnostics")
      val expected = compiledModules.flatMap: (packageName, scalaVersion) =>
        val box = this.box(workspace, packageName)
        val version = this.version(workspace, packageName, scalaVersion)
        if isScala213(scalaVersion) then Chunk(box, version).map(fromPickle)
        else Chunk(box, meters(workspace, packageName), version)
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
      // Scala 2.13's library, as Scala 3.3 uses it.
      val listLines = Chunk(
        "scala.collection.immutable.List from Scala 2.13 class file, module scala33.",
        "sealed abstract class List[+A] extends AbstractSeq[A], LinearSeq[A], LinearSeqOps[A, List, List[A]], " +
          "StrictOptimizedLinearSeqOps[A, List, List[A]], StrictOptimizedSeqOps[A, List, List[A]], " +
          "IterableFactoryDefaults[A, List], DefaultSerializable  // scala-library:2.13.16 scala/collection/immutable/List.scala:79",
        "    def ::[B >: A](elem: B): List[B]  // line 97",
        "    override final def map[B](f: A => B): List[B]  // line 245",
        "  Inherited from scala.collection.LinearSeqOps  // scala-library:2.13.16 scala/collection/LinearSeq.scala:35",
        "    def head: A",
        "object List extends AnyRef, StrictOptimizedSeqFactory[List]  // scala-library:2.13.16 scala/collection/immutable/List.scala:682",
        "    def apply[A](elems: A*): List[A]"
      )
      assert(!list(0) && listLines.forall(list(1).linesIterator.toSet.contains), list(1))
      val functorLines = Chunk(
        "cats.Functor from Scala 2.13 class file, module scala213.",
        "trait Functor[F[_]] extends AnyRef, Invariant[F]  // cats-core_2.13:2.13.0 cats/Functor.scala:31",
        "    def map[A, B](fa: F[A])(f: A => B): F[B]  // line 32",
        "    def compose[G[_]](implicit evidence$1: Functor[G]): Functor[[α] =>> F[G[α]]]  // line 214",
        "  Inherited from cats.Invariant  // cats-core_2.13:2.13.0 cats/Invariant.scala:37",
        "object Functor extends AnyRef, Serializable  // cats-core_2.13:2.13.0 cats/Functor.scala:233",
        "    def apply[F[_]](implicit instance: Functor[F]): Functor[F]  // line 238"
      )
      assert(!functor(0) && functorLines.forall(functor(1).linesIterator.toSet.contains), functor(1))

  "find-symbol and get-source find a 2.13 module's file Scala 3 rejects, and its generated file".slow.ignoredOnNativeMac in:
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
      // Loads the build's sources into the index.
      _ <- only.listing.modules
      // Then no jar is still indexing, which find-symbol and get-source would note.
      _ <- Async.timeout(10.minutes)(untilFetched(only, dependencies))
      found <- Kyo.foreach(Chunk("OldNames", "Generated213")): name =>
        FindSymbol.search(workspaces.all, dependencies, FindSymbolInput(name))
      shown <- Kyo.foreach(Chunk("scala213.OldNames", "scala213.Generated213")): name =>
        GetSource.search(workspaces.all, dependencies, GetSourceInput(name))
    yield
      val oldNames = workspace / "scala213" / "src" / "main" / "scala" / "OldNames.scala"
      val generated = workspace / generatedFolder / "Generated213.scala"
      val answers = (found ++ shown).map: outcome =>
        (outcome.isError, outcome.content.collect { case McpContent.Text(text, _) => text }.mkString)
      val expected = Chunk(
        s"class  scala213.OldNames  $oldNames:4\n        class OldNames\n" +
          s"method  scala213.OldNames.given  $oldNames:5\n        def given(enum: Int): Int",
        s"class  scala213.Generated213  $generated:3\n        class Generated213",
        s"$oldNames:4-6\nclass OldNames {\n  def given(enum: Int): Int = enum\n}",
        s"$generated:3\nclass Generated213"
      ).map((false, _))
      assert(answers == expected, answers.map(_(1)).mkString("\n\n"))

  private def box(workspace: Path, packageName: String): String =
    val path = workspace / packageName / "src" / "main" / "scala" / "Box.scala"
    s"""$packageName.Box from .tasty, module $packageName.
       |class Box extends Object, Named  // $path:8
       |  Constructors:
       |    def this(size: Int)  // line 8
       |    def this(text: String)  // line 9
       |  Members:
       |    val size: Int  // line 8
       |    def name: String  // line 10
       |    def twice: Int  // line 11
       |    def add(value: Int): Int  // line 12
       |    def add(value: String): Int  // line 13
       |    @deprecated def plus(value: Int): Int  // line 14
       |  Inherited from $packageName.Named  // $path:3
       |    def greeting: String  // line 5
       |object Box extends Object  // $path:18
       |  Members:
       |    def empty: Box  // line 19""".stripMargin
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
      // Scala 2.13's library, whose class files have no members' lines.
      case "3.3.7" | "2.13.18" =>
        val library = if scalaVersion == "3.3.7" then "2.13.16" else scalaVersion
        s"""  Inherited from scala.math.Ordered  // scala-library:$library scala/math/Ordered.scala:59
           |    def <(that: Version): Boolean
           |    def >(that: Version): Boolean
           |    def <=(that: Version): Boolean
           |    def >=(that: Version): Boolean
           |    def compareTo(that: Version): Int
           |  Not read, no .tasty or Scala 2.13 class file: java.lang.Comparable""".stripMargin
      case _ =>
        // 3.10's Ordered.scala has one more line above compareTo.
        val compareToLine = if scalaVersion == "3.9.0" then 103 else 104
        s"""  Inherited from scala.math.Ordered  // scala-library:$scalaVersion scala/math/Ordered.scala:62
           |    def <(that: Version): Boolean  // line 85
           |    def >(that: Version): Boolean  // line 91
           |    def <=(that: Version): Boolean  // line 94
           |    def >=(that: Version): Boolean  // line 97
           |    def compareTo(that: Version): Int  // line $compareToLine
           |  Not read, no .tasty or Scala 2.13 class file: java.lang.Comparable""".stripMargin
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

  private def isScala213(scalaVersion: String): Boolean = scalaVersion.startsWith("2.13.")

  /** A Scala 3 module's answer as a 2.13 module's, given the known differences. */
  private def fromPickle(answer: String): String =
    val renamed = answer
      .replace(" from .tasty, ", " from Scala 2.13 class file, ")
      // Pickles name the parent `AnyRef`.
      .replace(" extends Object", " extends AnyRef")
    // Only the inspected class's own members take lines from sources.
    inheritedSection.replaceAllIn(
      renamed,
      section => Regex.quoteReplacement(section.matched.replaceAll("  // line \\d+", ""))
    )

  /** An answer's `Inherited from` line and the members under it. */
  private val inheritedSection = "(?m)^  Inherited from .*(\\n    .*)*".r

  private def draftAnswer(workspace: Path): String =
    val path = workspace / "uncompiled" / "src" / "main" / "scala" / "Draft.scala"
    s"""uncompiled.Draft from sources: no module's classpath holds its .tasty or class file yet. Missing: inherited members and inferred types. Compile the module holding $path, then call inspect again.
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
      indexed <- dependencies.search(jars, query = "IO", kinds = Set.empty, limit = 1)
      _ <- indexed match
        case DependencyMatches.Found(_, 0) if classpaths.nonEmpty && jars.nonEmpty => Kyo.unit
        case _ => Async.sleep(500.millis).andThen(untilFetched(workspace, dependencies))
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
      _ <- Kyo.foreachDiscard(compiledModules): (packageName, scalaVersion) =>
        val folder = workspace / packageName / "src" / "main" / "scala"
        val meters =
          if isScala213(scalaVersion) then Kyo.unit else write(folder / "Meters.scala", metersSource(packageName))
        write(folder / "Box.scala", boxSource(packageName))
          .andThen(meters)
          .andThen(write(folder / "Version.scala", versionSource(packageName)))
      _ <- write(workspace / "uncompiled" / "src" / "main" / "scala" / "Draft.scala", draftSource)
      _ <- write(workspace / "scala213" / "src" / "main" / "scala" / "OldNames.scala", oldNamesSource)
    yield workspace

  private def write(file: Path, text: String)(using Frame): Unit < (Sync & Abort[FileSystemException]) =
    Path.run(file.write(text, Path.WriteOptions(createFolders = true)))
end InspectEndToEndTest
