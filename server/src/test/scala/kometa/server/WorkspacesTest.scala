package kometa.server

import kometa.BuildFailure
import kometa.TestRepository.*
import kometa.bsp.BspClient
import kometa.bsp.FakeBspServer
import kometa.bsp.FileUri
import kometa.bsp.WirePair
import kometa.sbt.FakeSbtServer
import kometa.sbt.ignoredOnNativeMac
import kyo.*
import kyo.test.*

class WorkspacesTest extends Test[Any]:
  private val connecting: Workspaces.Connector = _ => Async.never[BspClient]
  private val noStart: Workspaces.Start = _ => Kyo.unit
  private val noShutdown: Workspaces.Shutdown = _ => Kyo.unit

  private def bsp(path: Path): WorkspaceFolder = WorkspaceFolder(path, sbtVersion = Absent)

  private def direct(path: Path): WorkspaceFolder = WorkspaceFolder(path, Present("2.1.0"))

  private val oneModule = Map(
    "workspace/buildTargets" -> s"""{"targets":[${target("core", scalaVersion = "3.9.0")}]}""",
    "buildTarget/sources" -> """{"items":[]}"""
  )

  private val oneTarget = Map(
    "bspWorkspaceBuildTargets" -> FakeSbtServer.answer(s"""{"targets":[${target("core", scalaVersion = "3.9.0")}]}""")
  )

  "every build call asks sbt directly on verified versions, without BSP, and through BSP on the rest" in:
    val versions = Chunk(Present("1.12.9"), Present("2.1.0"), Present("1.11.7"), Absent)
    for
      repositories <- Kyo.foreach(versions)(_ => gitRepository.map(path => Path.runReadOnly(path.realPath)))
      connected <- AtomicRef.init(Chunk.empty[Path])
      connector: Workspaces.Connector = path => connected.updateAndGet(_.append(path)).andThen(fakeSbt(oneModule)(path))
      workspaces <- Workspaces.init(
        repositories.zip(versions).map(WorkspaceFolder(_, _)),
        connector,
        noStart,
        noShutdown
      )
      listed <- Kyo.foreach(workspaces.all)(workspace =>
        Abort.run[BuildFailure](workspace.listing.modules.map(_.map(_.name)))
      )
      owners <- Kyo.foreach(workspaces.all)(workspace =>
        Abort.run[BuildFailure](workspace.compilation.moduleOf(workspace.path / "A.scala", platform = Absent))
      )
      testOwners <- Kyo.foreach(workspaces.all)(workspace =>
        Abort.run[BuildFailure](workspace.testing.moduleOf(workspace.path / "A.scala", platform = Absent))
      )
      reloads <- Kyo.foreach(workspaces.all)(workspace => Abort.run[BuildFailure](workspace.reloading.reload))
      connectedTo <- connected.get
    yield
      // No sbt answers on its own socket here.
      val direct = repositories.take(2).map(path => Result.fail(BuildFailure(s"No sbt server is running in $path.")))
      val throughBsp = repositories.drop(2).map(_ => Result.succeed(Chunk("core")))
      assert(listed == direct ++ throughBsp, listed.toString)
      assert(owners == direct ++ repositories.drop(2).map(_ => Result.succeed(Absent)), owners.toString)
      assert(testOwners == owners, testOwners.toString)
      assert(reloads == direct ++ repositories.drop(2).map(_ => Result.unit), reloads.toString)
      assert(connectedTo == repositories.drop(2), connectedTo.toString)
    end for

  "a direct start-up joins sbt first, and exit stops the sbt it booted once".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      socket = repository / "sock"
      // Listens before the start-up writes active.json.
      _ <- FakeSbtServer.serve(socket, oneTarget)
      clientsAtStart <- AtomicRef.init(Maybe.empty[Chunk[Path]])
      stopped <- AtomicRef.init(Chunk.empty[Path])
      listed <- Scope.run:
        for
          workspaces <- Workspaces.init(
            Chunk(direct(repository)),
            connecting,
            booting(clientsAtStart, socket),
            shutdown = path => stopped.updateAndGet(_.append(path)).unit
          )
          listed <- Abort.run[BuildFailure](workspaces.all.head.listing.modules.map(_.map(_.name)))
        yield listed
      atStart <- clientsAtStart.get
      stoppedIn <- stopped.get
    yield
      val ownClientFile = SbtClients.folder(repository) / Pid.current.toString
      assert(listed == Result.succeed(Chunk("core")), listed.toString)
      assert(atStart == Present(Chunk(ownClientFile)), atStart.toString)
      assert(stoppedIn == Chunk(repository), stoppedIn.toString)

  "exit leaves running an sbt that was running already, directly or through BSP".ignoredOnNativeMac in:
    for
      directRepository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      bspRepository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      _ <- FakeSbtServer.init(directRepository, oneTarget)
      _ <- write(bspRepository, "project/target/active.json", text = "{}")
      stopped <- AtomicRef.init(Chunk.empty[Path])
      listed <- Scope.run:
        for
          workspaces <- Workspaces.init(
            Chunk(direct(directRepository), bsp(bspRepository)),
            fakeSbt(oneModule),
            noStart,
            shutdown = path => stopped.updateAndGet(_.append(path)).unit
          )
          listed <- Kyo.foreach(workspaces.all)(workspace =>
            Abort.run[BuildFailure](workspace.listing.modules.map(_.map(_.name)))
          )
        yield listed
      stoppedIn <- stopped.get
    yield
      assert(listed == Chunk.fill(2)(Result.succeed(Chunk("core"))), listed.toString)
      assert(stoppedIn.isEmpty, stoppedIn.toString)

  "a file belongs to the innermost workspace holding it" in:
    for
      outer <- gitRepository
      inner = outer / "inner"
      _ <- Path.run(inner.mkDir)
      _ <- git(inner, "init", "-q")
      workspaces <- Workspaces.init(Chunk(inner, outer).map(bsp), connecting, noStart, noShutdown)
    yield
      val owners = Chunk(inner / "A.scala", outer / "A.scala", outer / "innerSibling" / "A.scala", Path("/A.scala"))
        .map(file => workspaces.containing(file).map(_.path))
      assert(owners == Chunk(Present(inner), Present(outer), Present(outer), Absent), owners.toString)

  "a workspace is named after its folder" in:
    for
      repository <- gitRepository
      workspaces <- Workspaces.init(Chunk(repository).map(bsp), connecting, noStart, noShutdown)
    yield
      val names = workspaces.all.map(_.name)
      assert(names == Chunk(repository.name.getOrElse("")), names.toString)

  "a workspace is found by its name or by any path to its folder" in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      links <- Path.run(Path.tempDir("kometa-links"))
      link = links / "linked"
      _ <- Command("ln", "-s", repository.toString, link.toString).stdin("").waitForSuccess
      workspaces <- Workspaces.init(Chunk(repository).map(bsp), connecting, noStart, noShutdown)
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
      workspaces <- Workspaces.init(Chunk(repository).map(bsp), fakeSbt(replies), noStart, noShutdown)
      workspace = workspaces.all.head
      before <- workspace.index.refresh
      _ <- workspace.listing.modules
      after <- workspace.index.refresh
    yield
      val names = Chunk(before, after).map(_.definitions.map(_.name).sorted)
      assert(names == Chunk(Chunk("Alpha", "Beta", "Delta"), Chunk("Alpha", "Delta", "Gamma")), names.toString)

  "a direct workspace's index adds the build's sources on its first listing, or on an import-build".ignoredOnNativeMac in:
    for
      repositories <- Kyo.foreach(Chunk("listing", "import-build"))(_ =>
        gitRepository.map(path => Path.runReadOnly(path.realPath))
      )
      _ <- Kyo.foreachDiscard(repositories): repository =>
        for
          _ <- write(repository, ".gitignore", text = "target/\n")
          _ <- Kyo.foreachDiscard(Chunk("core/src/Alpha", "legacy/src/Beta", "target/managed/Gamma")): file =>
            write(repository, s"$file.scala", text = s"object ${file.split('/').last}\n")
          targets = Chunk(target("core", scalaVersion = "3.9.0"), target("legacy", scalaVersion = "2.13.16"))
          sources = Chunk(
            sourcesItem("core", (repository / "core/src", false), (repository / "target/managed", true)),
            sourcesItem("legacy", (repository / "legacy/src", false))
          )
          commands = Map(
            "bspWorkspaceBuildTargets" -> targets.mkString("""{"targets":[""", ",", "]}"),
            "bspBuildTargetSources file:/work/#core/Compile file:/work/#legacy/Compile" ->
              sources.mkString("""{"items":[""", ",", "]}"),
            // initialize is kometa-1 and the listing kometa-2.
            "bspReload kometa-3" -> "null"
          )
          _ <- FakeSbtServer.init(repository, commands.map((line, json) => line -> FakeSbtServer.answer(json)))
        yield ()
      workspaces <- Workspaces.init(repositories.map(direct), connecting, noStart, noShutdown)
      before <- Kyo.foreach(workspaces.all)(_.index.refresh)
      _ <- workspaces.all(0).listing.modules
      _ <- workspaces.all(1).reloading.reload
      after <- Kyo.foreach(workspaces.all)(_.index.refresh)
    yield
      val names = (before ++ after).map(_.definitions.map(_.name).sorted)
      val gitOnly = Chunk("Alpha", "Beta")
      val loaded = Chunk("Alpha", "Gamma")
      assert(names == Chunk(gitOnly, gitOnly, loaded, loaded), names.toString)

  "a direct workspace's index adds the build's sources on the listing after a failed load or import-build".ignoredOnNativeMac in:
    for
      repositories <- Kyo.foreach(Chunk("listing", "import-build"))(_ =>
        gitRepository.map(path => Path.runReadOnly(path.realPath))
      )
      _ <- Kyo.foreachDiscard(repositories): repository =>
        for
          _ <- write(repository, ".gitignore", text = "target/\n")
          _ <- Kyo.foreachDiscard(Chunk("core/src/Alpha", "target/managed/Gamma")): file =>
            write(repository, s"$file.scala", text = s"object ${file.split('/').last}\n")
          sources = sourcesItem("core", (repository / "core/src", false), (repository / "target/managed", true))
          answered = oneTarget +
            ("bspBuildTargetSources file:/work/#core/Compile" -> FakeSbtServer.answer(s"""{"items":[$sources]}"""))
          // Answers neither the sources nor a reload.
          _ <- FakeSbtServer.init(repository, oneTarget)
          _ <- FakeSbtServer.serve(repository / "answered", answered)
        yield ()
      workspaces <- Workspaces.init(repositories.map(direct), connecting, noStart, noShutdown)
      _ <- workspaces.all(0).listing.modules
      reloaded <- Abort.run[BuildFailure](workspaces.all(1).reloading.reload)
      _ <- Kyo.foreachDiscard(repositories)(repository => FakeSbtServer.activeJson(repository, repository / "answered"))
      _ <- Kyo.foreachDiscard(workspaces.all)(_.listing.modules)
      after <- Kyo.foreach(workspaces.all)(_.index.refresh)
    yield
      val names = after.map(_.definitions.map(_.name).sorted)
      assert(reloaded.isFailure, reloaded.toString)
      assert(names == Chunk.fill(2)(Chunk("Alpha", "Gamma")), names.toString)

  "a generated folder that cannot be listed keeps its files' last good definitions and names them" in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      _ <- write(repository, ".gitignore", text = "target/\n")
      _ <- write(repository, "target/managed/Gamma.scala", text = "object Gamma\n")
      replies = Map(
        "workspace/buildTargets" -> s"""{"targets":[${target("core", scalaVersion = "3.9.0")}]}""",
        "buildTarget/sources" -> s"""{"items":[${sourcesItem("core", (repository / "target/managed", true))}]}"""
      )
      workspaces <- Workspaces.init(Chunk(repository).map(bsp), fakeSbt(replies), noStart, noShutdown)
      workspace = workspaces.all.head
      _ <- workspace.listing.modules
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
      workspaces <- Workspaces.init(Chunk(repository).map(bsp), fakeSbt(replies), noStart, noShutdown)
      workspace = workspaces.all.head
      _ <- workspace.listing.modules
      _ <- workspace.index.refresh
      _ <- Scope.ensure(Abort.run(chmod(repository, target = "target/managed/nested", mode = "755")))
      _ <- chmod(repository, target = "target/managed/nested", mode = "000")
      denied <- workspace.index.refresh
    yield
      assert(denied.definitions.map(_.name).sorted == Chunk("Alpha", "Gamma"), denied.toString)
      assert(denied.failedFiles.map(_.path) == Chunk(Path("target/managed/nested/Gamma.scala")), denied.toString)

  /** Records the sbt client files, then points active.json at `socket`, as a booting sbt does. */
  private def booting(clientsAtStart: AtomicRef[Maybe[Chunk[Path]]], socket: Path): Workspaces.Start = path =>
    Abort
      .run[FileSystemException](Path.runReadOnly(SbtClients.folder(path).list))
      .map(listed => clientsAtStart.set(listed.toMaybe))
      .andThen(Abort.run[BuildFailure](FakeSbtServer.activeJson(path, socket)).unit)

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
