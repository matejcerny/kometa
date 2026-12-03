package kometa.server

import kometa.TestRepository.*
import kometa.bsp.BspClient
import kometa.bsp.FakeBspServer
import kometa.bsp.FileUri
import kometa.bsp.WirePair
import kyo.*
import kyo.test.*

class WorkspacesTest extends Test[Any]:
  private val connecting: Workspaces.Connector = _ => Async.never[BspClient]

  private def bsp(path: Path): WorkspaceFolder = WorkspaceFolder(path, BuildBackend.Bsp)

  "a file belongs to the innermost workspace holding it" in:
    for
      outer <- gitRepository
      inner = outer / "inner"
      _ <- Path.run(inner.mkDir)
      _ <- git(inner, "init", "-q")
      workspaces <- Workspaces.init(Chunk(inner, outer).map(bsp), connecting, _ => Kyo.unit)
    yield
      val owners = Chunk(inner / "A.scala", outer / "A.scala", outer / "innerSibling" / "A.scala", Path("/A.scala"))
        .map(file => workspaces.containing(file).map(_.path))
      assert(owners == Chunk(Present(inner), Present(outer), Present(outer), Absent), owners.toString)

  "a workspace is named after its folder" in:
    for
      repository <- gitRepository
      workspaces <- Workspaces.init(Chunk(repository).map(bsp), connecting, _ => Kyo.unit)
    yield
      val names = workspaces.all.map(_.name)
      assert(names == Chunk(repository.name.getOrElse("")), names.toString)

  "a workspace is found by its name or by any path to its folder" in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      links <- Path.run(Path.tempDir("kometa-links"))
      link = links / "linked"
      _ <- Command("ln", "-s", repository.toString, link.toString).stdin("").waitForSuccess
      workspaces <- Workspaces.init(Chunk(repository).map(bsp), connecting, _ => Kyo.unit)
      lookups = Chunk(
        repository.name.getOrElse(""),
        repository.toString,
        s"$repository/",
        link.toString,
        (repository / "missing").toString,
        "unknown"
      )
      found <- Kyo.foreach(lookups)(lookup => workspaces.find(lookup).map(_.map(_.path)))
    yield assert(
      found == Chunk(
        Present(repository),
        Present(repository),
        Present(repository),
        Present(repository),
        Absent,
        Absent
      ),
      found.toString
    )

  "once sbt loads the build, the index adds generated sources and skips those only Scala 2 modules hold" in:
    for
      // sbt reports real paths; macOS temp folders are symbolic links.
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      _ <- write(repository, ".gitignore", text = "target/\n")
      _ <- Kyo.foreachDiscard(Chunk("core/src/Alpha", "legacy/src/Beta", "shared/src/Delta", "target/managed/Gamma")):
        file => write(repository, s"$file.scala", text = s"object ${file.split('/').last}\n")
      targets = Chunk(target("core", scalaVersion = "3.9.0"), target("legacy", scalaVersion = "2.13.16"))
      sources = Chunk(
        sourcesItem(
          "core",
          (repository / "core/src", false),
          (repository / "shared/src", false),
          (repository / "target/managed", true)
        ),
        sourcesItem("legacy", (repository / "legacy/src", false), (repository / "shared/src", false))
      )
      replies = Map(
        "workspace/buildTargets" -> targets.mkString("""{"targets":[""", ",", "]}"),
        "buildTarget/sources" -> sources.mkString("""{"items":[""", ",", "]}")
      )
      workspaces <- Workspaces.init(Chunk(repository).map(bsp), fakeSbt(replies), _ => Kyo.unit)
      workspace = workspaces.all.head
      before <- workspace.index.refresh
      _ <- workspace.bsp.client
      after <- workspace.index.refresh
    yield
      val names = Chunk(before, after).map(_.definitions.map(_.name).sorted)
      assert(names == Chunk(Chunk("Alpha", "Beta", "Delta"), Chunk("Alpha", "Delta", "Gamma")), names.toString)

  "a generated folder that cannot be listed keeps its files' last good definitions and names them" in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      _ <- write(repository, ".gitignore", text = "target/\n")
      _ <- write(repository, "target/managed/Gamma.scala", text = "object Gamma\n")
      replies = Map(
        "workspace/buildTargets" -> s"""{"targets":[${target("core", scalaVersion = "3.9.0")}]}""",
        "buildTarget/sources" -> s"""{"items":[${sourcesItem("core", (repository / "target/managed", true))}]}"""
      )
      workspaces <- Workspaces.init(Chunk(repository).map(bsp), fakeSbt(replies), _ => Kyo.unit)
      workspace = workspaces.all.head
      _ <- workspace.bsp.client
      _ <- workspace.index.refresh
      // Lets the temporary directory be removed even if the test fails.
      _ <- Scope.ensure(Abort.run(chmod(repository, target = "target/managed", mode = "755")))
      _ <- chmod(repository, target = "target/managed", mode = "000")
      denied <- workspace.index.refresh
    yield
      assert(denied.definitions.map(_.name) == Chunk("Gamma"), denied.toString)
      assert(denied.failedFiles.map(_.path) == Chunk(Path("target/managed/Gamma.scala")), denied.toString)

  "a generated subfolder that cannot be listed keeps the folder's last good definitions" in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      _ <- write(repository, ".gitignore", text = "target/\n")
      _ <- write(repository, "target/managed/Alpha.scala", text = "object Alpha\n")
      _ <- write(repository, "target/managed/nested/Gamma.scala", text = "object Gamma\n")
      replies = Map(
        "workspace/buildTargets" -> s"""{"targets":[${target("core", scalaVersion = "3.9.0")}]}""",
        "buildTarget/sources" -> s"""{"items":[${sourcesItem("core", (repository / "target/managed", true))}]}"""
      )
      workspaces <- Workspaces.init(Chunk(repository).map(bsp), fakeSbt(replies), _ => Kyo.unit)
      workspace = workspaces.all.head
      _ <- workspace.bsp.client
      _ <- workspace.index.refresh
      _ <- Scope.ensure(Abort.run(chmod(repository, target = "target/managed/nested", mode = "755")))
      _ <- chmod(repository, target = "target/managed/nested", mode = "000")
      denied <- workspace.index.refresh
    yield
      assert(denied.definitions.map(_.name).sorted == Chunk("Alpha", "Gamma"), denied.toString)
      assert(denied.failedFiles.map(_.path) == Chunk(Path("target/managed/nested/Gamma.scala")), denied.toString)

  private def fakeSbt(replies: Map[String, String]): Workspaces.Connector = workspace =>
    for
      (clientSide, serverSide) <- WirePair.init
      _ <- FakeBspServer.init(serverSide, replies)
      client <- BspClient.init(clientSide, workspace)
    yield client

  private def target(name: String, scalaVersion: String): String =
    s"""{"id":{"uri":"file:/work/#$name/Compile"},"displayName":"$name","tags":[],"languageIds":["scala"],
       |"dependencies":[],"capabilities":{},"dataKind":"scala",
       |"data":{"scalaVersion":"$scalaVersion","platform":1}}""".stripMargin

  /** Each folder with whether sbt generates it. */
  private def sourcesItem(module: String, folders: (Path, Boolean)*): String =
    val entries =
      folders.map((folder, generated) => s"""{"uri":"${FileUri.fromPath(folder)}","kind":2,"generated":$generated}""")
    s"""{"target":{"uri":"file:/work/#$module/Compile"},"sources":[${entries.mkString(",")}]}"""
end WorkspacesTest
