package kometa.server

import kometa.domain.{
  Artifact,
  Module,
  ModuleClasspath,
  ModuleId,
  ModuleName,
  Platform,
  ScalaSources,
  ScalaVersion,
  SourceEntry,
  SourcesJar,
  Version
}
import kyo.*
import kyo.test.*

class SavedJarsTest extends Test[Any]:
  private val workspace = Path("/projects/app")

  private val jars = Chunk(
    SourcesJar(
      Path("/coursier/cats-effect_3-3.7.1-sources.jar"),
      artifact = Artifact("cats-effect_3"),
      version = Present(Version("3.7.1"))
    ),
    SourcesJar(Path("/lib/local-sources.jar"), artifact = Artifact("local"), version = Absent)
  )

  "a written list reads back" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      _ <- SavedJars.write(cache, workspace, jars)
      read <- SavedJars.read(cache, workspace)
    yield assert(read == jars, read.toString)

  "written classpaths read back, apart from the sources jars" in:
    val module = Module(
      ModuleId("file:/projects/app/#core/Test"),
      ModuleName("coreJS-test"),
      baseName = "core-test",
      Platform.Js,
      isSbtBuild = false,
      isTest = true
    )
    val classFolder = Path("/projects/app/core/js/target/test-classes")
    val classpaths = Chunk(ModuleClasspath(module, classFolder, Chunk(classFolder, jars.head.path)))
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      _ <- SavedJars.write(cache, workspace, jars)
      _ <- SavedJars.writeClasspaths(cache, workspace, classpaths)
      read <- SavedJars.readClasspaths(cache, workspace)
      readJars <- SavedJars.read(cache, workspace)
    yield assert(read == classpaths && readJars == jars, s"$read $readJars")

  "written module sources read back, but not for another workspace sharing their file" in:
    // "Aa" and "BB" have the same hash code.
    val writer = Path("/work/Aa/app")
    val reader = Path("/work/BB/app")
    val sources = Chunk(
      ScalaSources(
        ModuleId("file:/work/Aa/app/#core/Compile"),
        ScalaVersion("2.13.18"),
        Chunk(
          SourceEntry(writer / "core/src/main/scala", isDirectory = true, generated = false),
          SourceEntry(writer / "core/target/BuildInfo.scala", isDirectory = false, generated = true)
        )
      )
    )
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      _ <- SavedJars.writeSources(cache, writer, sources)
      read <- SavedJars.readSources(cache, writer)
      other <- SavedJars.readSources(cache, reader)
    yield assert(read == sources && other.isEmpty, s"$read $other")

  "a missing list reads as empty" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      read <- SavedJars.read(cache, workspace)
    yield assert(read.isEmpty, read.toString)

  "a list that isn't JSON reads as empty" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      _ <- SavedJars.write(cache, workspace, jars)
      files <- Path.runReadOnly((cache / "workspaces").list)
      _ <- Kyo.foreachDiscard(files)(file => Path.run(file.write("not json")))
      read <- SavedJars.read(cache, workspace)
    yield assert(files.size == 1 && read.isEmpty, s"$files $read")

  "a list written by another workspace sharing its file reads as empty" in:
    // "Aa" and "BB" have the same hash code.
    val writer = Path("/work/Aa/app")
    val reader = Path("/work/BB/app")
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      _ <- SavedJars.write(cache, writer, jars)
      files <- Path.runReadOnly((cache / "workspaces").list)
      read <- SavedJars.read(cache, reader)
    yield assert(
      writer.toString.hashCode == reader.toString.hashCode && files.size == 1 && read.isEmpty,
      s"$files $read"
    )
end SavedJarsTest
