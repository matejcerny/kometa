package kometa.server

import kometa.BuildFailure
import kometa.TestRepository.*
import kometa.sbt.FileUri
import kometa.sbt.FakeSbtServer
import kometa.sbt.ignoredOnNativeMac
import kyo.*
import kyo.test.*

class WorkspacesTest extends Test[Any]:
  private val noStart: Workspaces.Start = _ => Kyo.unit
  private val noShutdown: Workspaces.Shutdown = _ => Kyo.unit

  private val oneTarget = Map(
    "bspWorkspaceBuildTargets" -> FakeSbtServer.answer(s"""{"targets":[${target("core", scalaVersion = "3.9.0")}]}""")
  )

  "every build call asks the workspace's sbt on its own socket".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      sources = s"""{"items":[${sourcesItem("core", (repository / "src", false))}]}"""
      commands = oneTarget ++ Map(
        "bspBuildTargetSources file:/work/#core/Compile" -> FakeSbtServer.answer(sources),
        // initialize is kometa-1 and the listing kometa-2.
        "bspReload kometa-3" -> FakeSbtServer.answer("null")
      )
      _ <- FakeSbtServer.init(repository, commands)
      workspaces <- Workspaces.init(Chunk(repository), noStart, noShutdown)
      workspace = workspaces.all.head
      file = repository / "src" / "A.scala"
      listed <- Abort.run[BuildFailure](workspace.listing.modules.map(_.map(_.name)))
      owner <- Abort.run[BuildFailure](workspace.compilation.moduleOf(file, platform = Absent).map(_.map(_.name)))
      testOwner <- Abort.run[BuildFailure](workspace.testing.moduleOf(file, platform = Absent).map(_.map(_.name)))
      reloaded <- Abort.run[BuildFailure](workspace.reloading.reload)
    yield
      assert(listed == Result.succeed(Chunk("core")), listed.toString)
      assert(owner == Result.succeed(Present("core")) && testOwner == owner, s"$owner $testOwner")
      assert(reloaded == Result.unit, reloaded.toString)

  "a start-up joins sbt first, and exit stops the sbt it booted once".ignoredOnNativeMac in:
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
            Chunk(repository),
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

  "exit leaves running an sbt that was running already".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      _ <- FakeSbtServer.init(repository, oneTarget)
      stopped <- AtomicRef.init(Chunk.empty[Path])
      listed <- Scope.run:
        for
          workspaces <- Workspaces.init(
            Chunk(repository),
            noStart,
            shutdown = path => stopped.updateAndGet(_.append(path)).unit
          )
          listed <- Abort.run[BuildFailure](workspaces.all.head.listing.modules.map(_.map(_.name)))
        yield listed
      stoppedIn <- stopped.get
    yield
      assert(listed == Result.succeed(Chunk("core")), listed.toString)
      assert(stoppedIn.isEmpty, stoppedIn.toString)

  "a file belongs to the innermost workspace holding it" in:
    for
      outer <- gitRepository
      inner = outer / "inner"
      _ <- Path.run(inner.mkDir)
      _ <- git(inner, "init", "-q")
      workspaces <- Workspaces.init(Chunk(inner, outer), noStart, noShutdown)
    yield
      val owners = Chunk(inner / "A.scala", outer / "A.scala", outer / "innerSibling" / "A.scala", Path("/A.scala"))
        .map(file => workspaces.containing(file).map(_.path))
      assert(owners == Chunk(Present(inner), Present(outer), Present(outer), Absent), owners.toString)

  "a workspace is named after its folder" in:
    for
      repository <- gitRepository
      workspaces <- Workspaces.init(Chunk(repository), noStart, noShutdown)
    yield
      val names = workspaces.all.map(_.name)
      assert(names == Chunk(repository.name.getOrElse("")), names.toString)

  "a workspace is found by its name or by any path to its folder" in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      links <- Path.run(Path.tempDir("kometa-links"))
      link = links / "linked"
      _ <- Command("ln", "-s", repository.toString, link.toString).stdin("").waitForSuccess
      workspaces <- Workspaces.init(Chunk(repository), noStart, noShutdown)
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

  "once sbt loads the build, the index adds generated sources and skips those only Scala 2 modules hold".ignoredOnNativeMac in:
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
      _ <- FakeSbtServer.init(
        repository,
        Map(
          "bspWorkspaceBuildTargets" -> FakeSbtServer.answer(targets.mkString("""{"targets":[""", ",", "]}")),
          "bspBuildTargetSources file:/work/#core/Compile file:/work/#legacy/Compile" ->
            FakeSbtServer.answer(sources.mkString("""{"items":[""", ",", "]}"))
        )
      )
      workspaces <- Workspaces.init(Chunk(repository), noStart, noShutdown)
      workspace = workspaces.all.head
      before <- workspace.index.refresh
      _ <- workspace.listing.modules
      after <- workspace.index.refresh
    yield
      val names = Chunk(before, after).map(_.definitions.map(_.name).sorted)
      assert(names == Chunk(Chunk("Alpha", "Beta", "Delta"), Chunk("Alpha", "Delta", "Gamma")), names.toString)

  "the index adds the build's sources on the first listing, or on an import-build".ignoredOnNativeMac in:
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
      workspaces <- Workspaces.init(repositories, noStart, noShutdown)
      before <- Kyo.foreach(workspaces.all)(_.index.refresh)
      _ <- workspaces.all(0).listing.modules
      _ <- workspaces.all(1).reloading.reload
      after <- Kyo.foreach(workspaces.all)(_.index.refresh)
    yield
      val names = (before ++ after).map(_.definitions.map(_.name).sorted)
      val gitOnly = Chunk("Alpha", "Beta")
      val loaded = Chunk("Alpha", "Gamma")
      assert(names == Chunk(gitOnly, gitOnly, loaded, loaded), names.toString)

  "the index adds the build's sources on the listing after a failed load or import-build".ignoredOnNativeMac in:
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
      workspaces <- Workspaces.init(repositories, noStart, noShutdown)
      _ <- workspaces.all(0).listing.modules
      reloaded <- Abort.run[BuildFailure](workspaces.all(1).reloading.reload)
      _ <- Kyo.foreachDiscard(repositories)(repository => FakeSbtServer.activeJson(repository, repository / "answered"))
      _ <- Kyo.foreachDiscard(workspaces.all)(_.listing.modules)
      after <- Kyo.foreach(workspaces.all)(_.index.refresh)
    yield
      val names = after.map(_.definitions.map(_.name).sorted)
      assert(reloaded.isFailure, reloaded.toString)
      assert(names == Chunk.fill(2)(Chunk("Alpha", "Gamma")), names.toString)

  "the index adds the build's sources on the listing after a cancelled load or import-build".ignoredOnNativeMac in:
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
          sourcesCommand = "bspBuildTargetSources file:/work/#core/Compile"
          held = FakeSbtServer.Run(Chunk.empty, Right("null"), hold = 1.minute)
          // Holds the sources and a reload past the calls' timeouts; initialize is kometa-1 and the listing kometa-2.
          _ <- FakeSbtServer.init(repository, oneTarget ++ Map(sourcesCommand -> held, "bspReload kometa-3" -> held))
          _ <- FakeSbtServer.serve(
            repository / "answered",
            oneTarget + (sourcesCommand -> FakeSbtServer.answer(s"""{"items":[$sources]}"""))
          )
        yield ()
      workspaces <- Workspaces.init(repositories, noStart, noShutdown)
      listed <- Abort.run[Timeout](Async.timeout(1.second)(workspaces.all(0).listing.modules))
      reloaded <- Abort.run[Timeout](Async.timeout(1.second)(workspaces.all(1).reloading.reload))
      _ <- Kyo.foreachDiscard(repositories)(repository => FakeSbtServer.activeJson(repository, repository / "answered"))
      _ <- Kyo.foreachDiscard(workspaces.all)(_.listing.modules)
      after <- Kyo.foreach(workspaces.all)(_.index.refresh)
    yield
      val names = after.map(_.definitions.map(_.name).sorted)
      assert(listed.isFailure && reloaded.isFailure, s"$listed $reloaded")
      assert(names == Chunk.fill(2)(Chunk("Alpha", "Gamma")), names.toString)

  "a generated folder that cannot be listed keeps its files' last good definitions and names them".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      _ <- write(repository, ".gitignore", text = "target/\n")
      _ <- write(repository, "target/managed/Gamma.scala", text = "object Gamma\n")
      _ <- FakeSbtServer.init(repository, oneTarget ++ managedSources(repository))
      workspaces <- Workspaces.init(Chunk(repository), noStart, noShutdown)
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

  "a generated subfolder that cannot be listed keeps the folder's last good definitions".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      _ <- write(repository, ".gitignore", text = "target/\n")
      _ <- write(repository, "target/managed/Alpha.scala", text = "object Alpha\n")
      _ <- write(repository, "target/managed/nested/Gamma.scala", text = "object Gamma\n")
      _ <- FakeSbtServer.init(repository, oneTarget ++ managedSources(repository))
      workspaces <- Workspaces.init(Chunk(repository), noStart, noShutdown)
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

  /** `core`'s sources: only `target/managed`, which sbt generates. */
  private def managedSources(repository: Path): Map[String, FakeSbtServer.Run] =
    val sources = s"""{"items":[${sourcesItem("core", (repository / "target/managed", true))}]}"""
    Map("bspBuildTargetSources file:/work/#core/Compile" -> FakeSbtServer.answer(sources))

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
