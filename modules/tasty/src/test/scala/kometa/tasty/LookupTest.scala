package kometa.tasty

import java.io.ByteArrayOutputStream
import java.util.zip.{ ZipEntry, ZipOutputStream }
import kometa.domain.*
import kometa.tasty.domain.{ CompiledFile, FoundTasty }
import kyo.*
import kyo.test.*
import scala.util.Using

class LookupTest extends Test[Any]:
  "a workspace class is in its module's class folder" in:
    for
      classes <- testPath("KOMETA_CORE_CLASSES")
      jar <- testPath("KOMETA_KYO_DATA_JAR")
      found <- Lookup.file(workspace("kometa.domain.Definition", Kind.Class), module(classes, jar))
    yield assert(place(found) == Present((classes, "kometa/domain/Definition.tasty")), place(found).toString)

  "a workspace class of a module on the classpath is in that module's class folder" in:
    for
      classes <- testPath("KOMETA_CORE_CLASSES")
      jar <- testPath("KOMETA_KYO_DATA_JAR")
      empty <- Path.run(Path.tempDir("kometa-classes"))
      found <- Lookup.file(workspace("kometa.SymbolIndex", Kind.Class), module(empty, jar, classes))
    yield assert(place(found) == Present((classes, "kometa/SymbolIndex.tasty")), place(found).toString)

  "a dependency class is in the jar matching its sources jar" in:
    for
      classes <- testPath("KOMETA_CORE_CLASSES")
      jar <- testPath("KOMETA_KYO_DATA_JAR")
      // Holds a kyo/Chunk.tasty too, but matches no sources jar.
      decoy <- jarWith(classes, "kyo/Chunk.tasty")
      found <- Lookup.file(dependency("kyo.Chunk", Kind.Class, jar, "kyo/Chunk.scala"), module(classes, decoy, jar))
      elsewhere <- Lookup.file(dependency("kyo.Chunk", Kind.Class, jar, "kyo/Chunk.scala"), module(classes, decoy))
    yield
      assert(place(found) == Present((jar, "kyo/Chunk.tasty")), place(found).toString)
      assert(elsewhere.isEmpty, place(elsewhere).toString)

  "sbt 2's unversioned scala-library.jar in its boot folder matches the sources jar of its Scala version" in:
    def ordered(version: String): Definition =
      val sources = Path(s"/cache/scala-library-$version-sources.jar")
      val location =
        Location.Dependency(sources, Artifact("scala-library"), Present(Version(version)), JarEntry("Ordered"))
      definition("scala.math.Ordered", Kind.Trait, location)
    for
      classes <- testPath("KOMETA_CORE_CLASSES")
      boot <- jarWith(classes, "scala/math/Ordered.tasty", at = "scala-3.9.0/lib/scala-library.jar")
      found <- Lookup.file(ordered("3.9.0"), module(classes, boot))
      other <- Lookup.file(ordered("3.10.0"), module(classes, boot))
    yield
      assert(place(found) == Present((boot, "scala/math/Ordered.tasty")), place(found).toString)
      assert(other.isEmpty, place(other).toString)

  "in an Ivy layout, which names every version's jars alike, a sources jar matches only its own version's binary" in:
    def ivy(version: String, file: String): Path = Path(s"/home/.ivy2/local/org.example/models_3/$version/$file")
    val sources = Chunk(ivy("0.1.0", "srcs/models_3-sources.jar"), ivy("0.2.0", "srcs/models_3-sources.jar"))
    val binaries = Chunk(ivy("0.1.0", "jars/models_3.jar"), ivy("0.2.0", "jars/models_3.jar"))
    val matching = for
      jar <- sources
      binary <- binaries
      if Lookup.isBinary(jar, binary)
    yield (jar, binary)
    assert(matching == sources.zip(binaries), matching.toString)

  "a Maven sources jar matches only the binary in its folder, as other groups may name their jars alike" in:
    val binary = Path("/cache/org/one/models/1.0/models-1.0.jar")
    val own = Path("/cache/org/one/models/1.0/models-1.0-sources.jar")
    val otherGroup = Path("/cache/org/two/models/1.0/models-1.0-sources.jar")
    assert(Lookup.isBinary(own, binary) && !Lookup.isBinary(otherGroup, binary))

  "a nested class is in its outermost class's file" in:
    for
      classes <- testPath("KOMETA_CORE_CLASSES")
      jar <- testPath("KOMETA_KYO_DATA_JAR")
      found <- Lookup.file(dependency("kyo.Chunk.Indexed", Kind.Class, jar, "kyo/Chunk.scala"), module(classes, jar))
    yield assert(place(found) == Present((jar, "kyo/Chunk.tasty")), place(found).toString)

  "a top-level definition is in its source file's $package file" in:
    for
      classes <- testPath("KOMETA_CORE_CLASSES")
      jar <- testPath("KOMETA_KYO_DATA_JAR")
      classpath = module(classes, jar)
      opaqueType <- Lookup.file(workspace("kometa.domain.DefinitionName", Kind.Type), classpath)
      companion <- Lookup.file(workspace("kometa.domain.DefinitionName", Kind.Object), classpath)
      // kyo/Render.tasty holds class Render.
      extension <- Lookup.file(dependency("kyo.render", Kind.Extension, jar, "kyo/Render.scala"), classpath)
    yield
      val expected = Present((classes, "kometa/domain/DefinitionName$package.tasty"))
      assert(place(opaqueType) == expected && place(companion) == expected, (opaqueType, companion).toString)
      assert(place(extension) == Present((jar, "kyo/Render$package.tasty")), place(extension).toString)

  "a parent is in the first classpath root holding it; missing roots are skipped" in:
    for
      classes <- testPath("KOMETA_CORE_CLASSES")
      jar <- testPath("KOMETA_KYO_DATA_JAR")
      decoy <- folderWith(classes, "kyo/Chunk.tasty")
      missing = Chunk(decoy / "missing", decoy / "missing.jar")
      found <- Lookup.parent("kyo.Chunk", module(classes, (missing ++ Chunk(classes, jar, decoy))*))
      unknown <- Lookup.parent("kyo.Missing", module(classes, classes, jar))
    yield
      assert(place(found) == Present((jar, "kyo/Chunk.tasty")), place(found).toString)
      assert(unknown.isEmpty, place(unknown).toString)

  "a symbolic name is encoded as in class files" in:
    for
      classes <- testPath("KOMETA_CORE_CLASSES")
      folder <- folderWith(classes, "p/$less$colon$less.tasty")
      found <- Lookup.parent("p.<:<", module(folder, folder))
    yield assert(place(found) == Present((folder, "p/$less$colon$less.tasty")), place(found).toString)

  "a Scala 2.13 class, object without a class, package object or nested class is in its outermost class file" in:
    for
      classes <- testPath("KOMETA_SCALA213_CLASSES")
      empty <- Path.run(Path.tempDir("kometa-classes"))
      classpath = module(empty, classes)
      cls <- Lookup.file(workspace("kometa.scala213.Shapes", Kind.Class), classpath)
      obj <- Lookup.file(workspace("kometa.scala213.Black", Kind.Object), classpath)
      packageObject <- Lookup.file(workspace("kometa.scala213", Kind.Object), classpath)
      nested <- Lookup.file(workspace("kometa.scala213.Plain.Nested", Kind.Class), classpath)
    yield
      val found = Chunk(cls, obj, packageObject, nested).map(place)
      val expected = Chunk("Shapes.class", "Black.class", "package.class", "Plain.class")
        .map(file => Present((classes, s"kometa/scala213/$file")))
      assert(found == expected, found.toString)
      assert(Chunk(cls, obj).forall(_.exists(_.file.isInstanceOf[CompiledFile.Scala2])), cls.toString)

  "a class file is read only with a Scala 2.13 signature: not Scala 2.12's, nor a Scala 3 class's" in:
    for
      core <- testPath("KOMETA_CORE_CLASSES")
      scala3Class <- Path.runReadOnly((core / "kometa/domain/Definition.class").readBytes)
      files = Chunk(
        "p/Old.class" -> TestClassFiles.scala2(5, 0),
        "p/New.class" -> TestClassFiles.scala2(5, 2),
        "p/Scala3.class" -> scala3Class
      )
      folder <- Path.run(Path.tempDir("kometa-classes"))
      _ <- Kyo.foreachDiscard(files)((entry, bytes) => Path.run((folder / entry).writeBytes(bytes)))
      jar <- jarHolding(files*)()
      found <- Kyo.foreach(Chunk(folder, jar))(root =>
        Kyo.foreach(Chunk("p.Old", "p.New", "p.Scala3"))(name => Lookup.parent(name, module(folder, root)))
      )
    yield
      val expected = Chunk(folder, jar).map(root => Chunk(Absent, Present((root, "p/New.class")), Absent))
      assert(found.map(_.map(place)) == expected, found.map(_.map(place)).toString)

  "a name finds the definitions with that full name, else those it ends" in:
    val definitions = Chunk("kyo.Chunk", "kyo.Chunk.Indexed", "kyo.internal.Chunk", "kyo.ChunkBuilder")
      .map(workspace(_, Kind.Class))
    def named(name: String): Chunk[String] = Lookup.named(definitions, name).map(_.name.value)
    assert(named("kyo.Chunk") == Chunk("kyo.Chunk"), named("kyo.Chunk").toString)
    assert(named("Chunk") == Chunk("kyo.Chunk", "kyo.internal.Chunk"), named("Chunk").toString)
    assert(named("Chunk.Indexed") == Chunk("kyo.Chunk.Indexed"), named("Chunk.Indexed").toString)
    assert(named("hunk").isEmpty, named("hunk").toString)

  private def testPath(variable: String)(using Frame, AssertScope): Path < Sync =
    System.env[String](variable).map(_.fold(fail(s"$variable isn't set"))(Path(_)))

  /** A temporary class folder holding core's `Definition.tasty` at `entry`. */
  private def folderWith(classes: Path, entry: String)(using
      Frame
  ): Path < (Sync & Scope & Abort[FileSystemException]) =
    for
      folder <- Path.run(Path.tempDir("kometa-classes"))
      bytes <- Path.runReadOnly((classes / "kometa/domain/Definition.tasty").readBytes)
      _ <- Path.run((folder / entry).writeBytes(bytes))
    yield folder

  /** A temporary jar, at `at` in a fresh folder, holding core's `Definition.tasty` at `entry`. */
  private def jarWith(classes: Path, entry: String, at: String = "other.jar")(using
      Frame
  ): Path < (Sync & Scope & Abort[FileSystemException]) =
    Path
      .runReadOnly((classes / "kometa/domain/Definition.tasty").readBytes)
      .map(tasty => jarHolding(entry -> tasty)(at = at))

  /** A temporary jar, at `at` in a fresh folder, holding `entries`. */
  private def jarHolding(entries: (String, Span[Byte])*)(at: String = "other.jar")(using
      Frame
  ): Path < (Sync & Scope & Abort[FileSystemException]) =
    for
      folder <- Path.run(Path.tempDir("kometa-jar"))
      bytes <- Sync.defer:
        val out = ByteArrayOutputStream()
        Using.resource(ZipOutputStream(out)): zip =>
          entries.foreach: (entry, bytes) =>
            zip.putNextEntry(ZipEntry(entry))
            zip.write(bytes.toArray)
        out.toByteArray
      _ <- Path.run((folder / at).writeBytes(Span.from(bytes), Path.WriteOptions(createFolders = true)))
    yield folder / at

  private def place(found: Maybe[FoundTasty]): Maybe[(Path, String)] = found.map(file => (file.root, file.entry))

  private def module(classFolder: Path, classpath: Path*): ModuleClasspath =
    val module = Module(ModuleId("core"), ModuleName("core"), "core", Platform.Jvm, isSbtBuild = false, isTest = false)
    ModuleClasspath(module, classFolder, Chunk.from(classpath))

  private def workspace(name: String, kind: Kind): Definition =
    val path = Path(s"core/src/main/scala/${name.split('.').init.mkString("/")}/${name.split('.').last}.scala")
    definition(name, kind, Location.Workspace(path))

  /** `jar`'s sources jar holds `entry`. */
  private def dependency(name: String, kind: Kind, jar: Path, entry: String): Definition =
    val sources = Path(jar.toString.stripSuffix(".jar") + "-sources.jar")
    definition(name, kind, Location.Dependency(sources, Artifact("kyo-data_3"), Absent, JarEntry(entry)))

  private def definition(name: String, kind: Kind, location: Location): Definition =
    Definition(
      DefinitionName(name),
      kind,
      location,
      SourceLine(1),
      LineRange(SourceLine(1), SourceLine(1)),
      Signature(name)
    )
end LookupTest
