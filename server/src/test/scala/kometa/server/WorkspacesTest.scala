package kometa.server

import kometa.TestRepository.*
import kometa.domain.{
  Artifact,
  BuildFailure,
  FileUri,
  Kind,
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
import kometa.sbt.{ FakeSbtServer, ignoredOnNativeMac }
import kometa.server.domain.SbtStart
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
      workspaces <- initWorkspaces(Chunk(repository))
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
          workspaces <- initWorkspaces(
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
          workspaces <- initWorkspaces(
            Chunk(repository),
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
      workspaces <- initWorkspaces(Chunk(inner, outer))
    yield
      val owners = Chunk(inner / "A.scala", outer / "A.scala", outer / "innerSibling" / "A.scala", Path("/A.scala"))
        .map(file => workspaces.containing(file).map(_.path))
      assert(owners == Chunk(Present(inner), Present(outer), Present(outer), Absent), owners.toString)

  "a workspace is named after its folder" in:
    for
      repository <- gitRepository
      workspaces <- initWorkspaces(Chunk(repository))
    yield
      val names = workspaces.all.map(_.name)
      assert(names == Chunk(repository.name.getOrElse("")), names.toString)

  "a workspace is found by its name or by any path to its folder" in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      links <- Path.run(Path.tempDir("kometa-links"))
      link = links / "linked"
      _ <- Command("ln", "-s", repository.toString, link.toString).stdin("").waitForSuccess
      workspaces <- initWorkspaces(Chunk(repository))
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

  "once sbt loads the build, the index adds Scala 3 and 2.13 modules' generated sources and skips files only unsupported modules hold".ignoredOnNativeMac in:
    for
      // sbt reports real paths; macOS temp folders are symbolic links.
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      _ <- write(repository, ".gitignore", text = "target/\n")
      files = Chunk(
        "core/src/Alpha",
        "legacy/src/Beta",
        "old/src/Epsilon",
        "shared/src/Delta",
        "target/managed/Gamma",
        "target/legacy/Zeta",
        "target/old/Eta"
      )
      _ <- Kyo.foreachDiscard(files)(file =>
        write(repository, s"$file.scala", text = s"object ${file.split('/').last}\n")
      )
      modules = Chunk("core" -> "3.9.0", "legacy" -> "2.13.16", "old" -> "2.12.20")
      sources = Chunk(
        sourcesItem(
          "core",
          (repository / "core/src", false),
          (repository / "shared/src", false),
          (repository / "target/managed", true)
        ),
        sourcesItem(
          "legacy",
          (repository / "legacy/src", false),
          (repository / "shared/src", false),
          (repository / "target/legacy", true)
        ),
        sourcesItem("old", (repository / "old/src", false), (repository / "target/old", true))
      )
      _ <- FakeSbtServer.init(repository, buildOf(modules, sources))
      workspaces <- initWorkspaces(Chunk(repository))
      workspace = workspaces.all.head
      before <- workspace.index.refresh
      _ <- workspace.listing.modules
      after <- workspace.index.refresh
    yield
      val names = Chunk(before, after).map(_.definitions.map(_.name.value).sorted)
      val expected = Chunk(Chunk("Alpha", "Beta", "Delta", "Epsilon"), Chunk("Alpha", "Beta", "Delta", "Gamma", "Zeta"))
      assert(names == expected, names.toString)

  "once sbt loads the build, a file only 2.13 modules hold parses as Scala 2.13, and others as Scala 3 first".ignoredOnNativeMac in:
    // Scala 3 prints its keywords in backticks, and rejects them without.
    val backticked = "def `given`(`enum`: Int): Int = `enum`"
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      members = Chunk(
        "legacy/src/Legacy" -> backticked,
        "legacy/src/LegacyKeyword" -> "val enum = 1",
        "shared/src/Shared" -> backticked,
        "shared/src/SharedKeyword" -> "val then = 1"
      )
      _ <- Kyo.foreachDiscard(members): (file, member) =>
        write(repository, s"$file.scala", text = s"object ${file.split('/').last} {\n  $member\n}\n")
      modules = Chunk("core" -> "3.9.0", "legacy" -> "2.13.16")
      sources = Chunk(
        sourcesItem("core", (repository / "shared/src", false)),
        sourcesItem("legacy", (repository / "legacy/src", false), (repository / "shared/src", false))
      )
      _ <- FakeSbtServer.init(repository, buildOf(modules, sources))
      workspaces <- initWorkspaces(Chunk(repository))
      workspace = workspaces.all.head
      before <- workspace.index.refresh
      _ <- workspace.listing.modules
      after <- workspace.index.refresh
    yield
      val signatures = Chunk(before, after).map(
        _.definitions.filter(_.kind != Kind.Object).map(member => (member.name.value, member.signature.value)).sorted
      )
      val scala3 = "def `given`(`enum`: Int): Int"
      def expected(legacy: String) =
        Chunk(
          ("Legacy.given", legacy),
          ("LegacyKeyword.enum", "val enum"),
          ("Shared.given", scala3),
          ("SharedKeyword.then", "val then")
        )
      assert(signatures == Chunk(expected(scala3), expected("def given(enum: Int): Int")), signatures.mkString("\n"))
    end for

  "the index adds the build's sources on the first listing, or on an reload-build".ignoredOnNativeMac in:
    for
      repositories <- Kyo.foreach(Chunk("listing", "reload-build"))(_ =>
        gitRepository.map(path => Path.runReadOnly(path.realPath))
      )
      _ <- Kyo.foreachDiscard(repositories): repository =>
        for
          _ <- write(repository, ".gitignore", text = "target/\n")
          _ <- Kyo.foreachDiscard(Chunk("core/src/Alpha", "legacy/src/Beta", "target/managed/Gamma")): file =>
            write(repository, s"$file.scala", text = s"object ${file.split('/').last}\n")
          targets = Chunk(target("core", scalaVersion = "3.9.0"), target("legacy", scalaVersion = "2.12.20"))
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
      workspaces <- initWorkspaces(repositories)
      before <- Kyo.foreach(workspaces.all)(_.index.refresh)
      _ <- workspaces.all(0).listing.modules
      _ <- workspaces.all(1).reloading.reload
      after <- Kyo.foreach(workspaces.all)(_.index.refresh)
    yield
      val names = (before ++ after).map(_.definitions.map(_.name.value).sorted)
      val gitOnly = Chunk("Alpha", "Beta")
      val loaded = Chunk("Alpha", "Gamma")
      assert(names == Chunk(gitOnly, gitOnly, loaded, loaded), names.toString)

  "the index adds the build's sources on the listing after a failed load or reload-build".ignoredOnNativeMac in:
    for
      repositories <- Kyo.foreach(Chunk("listing", "reload-build"))(_ =>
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
      workspaces <- initWorkspaces(repositories)
      _ <- workspaces.all(0).listing.modules
      reloaded <- Abort.run[BuildFailure](workspaces.all(1).reloading.reload)
      _ <- Kyo.foreachDiscard(repositories)(repository => FakeSbtServer.activeJson(repository, repository / "answered"))
      _ <- Kyo.foreachDiscard(workspaces.all)(_.listing.modules)
      after <- Kyo.foreach(workspaces.all)(_.index.refresh)
    yield
      val names = after.map(_.definitions.map(_.name.value).sorted)
      assert(reloaded.isFailure, reloaded.toString)
      assert(names == Chunk.fill(2)(Chunk("Alpha", "Gamma")), names.toString)

  "the index adds the build's sources on the listing after a cancelled load or reload-build".ignoredOnNativeMac in:
    for
      repositories <- Kyo.foreach(Chunk("listing", "reload-build"))(_ =>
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
      workspaces <- initWorkspaces(repositories)
      listed <- Abort.run[Timeout](Async.timeout(1.second)(workspaces.all(0).listing.modules))
      reloaded <- Abort.run[Timeout](Async.timeout(1.second)(workspaces.all(1).reloading.reload))
      _ <- Kyo.foreachDiscard(repositories)(repository => FakeSbtServer.activeJson(repository, repository / "answered"))
      _ <- Kyo.foreachDiscard(workspaces.all)(_.listing.modules)
      after <- Kyo.foreach(workspaces.all)(_.index.refresh)
    yield
      val names = after.map(_.definitions.map(_.name.value).sorted)
      assert(listed.isFailure && reloaded.isFailure, s"$listed $reloaded")
      assert(names == Chunk.fill(2)(Chunk("Alpha", "Gamma")), names.toString)

  "the workspace fetches the classpaths and sources jars once sbt loads the build, and again on each reload-build".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      _ <- FakeSbtServer.init(repository, withCatsEffect(repository, version = "3.7.1"))
      _ <- FakeSbtServer.serve(repository / "updated", withCatsEffect(repository, version = "3.7.2"))
      workspaces <- initWorkspaces(Chunk(repository))
      workspace = workspaces.all.head
      versions = workspace.sourcesJars.get.map(_.map(_.version))
      fetched = versions.map(jars => workspace.classpaths.get.map((_, jars)))
      before <- fetched
      _ <- workspace.listing.modules
      loaded <- polled(fetched)((classpaths, jars) => classpaths.nonEmpty && jars.nonEmpty)
      _ <- FakeSbtServer.activeJson(repository, repository / "updated")
      _ <- workspace.reloading.reload
      reloaded <- polled(fetched)((classpaths, jars) => classpaths != loaded(0) && jars != loaded(1))
    yield
      assert(before == (Chunk.empty, Chunk.empty), before.toString)
      assert(
        loaded == (Chunk(catsEffectClasspath(repository, "3.7.1")), Chunk(Present(Version("3.7.1")))) &&
          reloaded == (Chunk(catsEffectClasspath(repository, "3.7.2")), Chunk(Present(Version("3.7.2")))),
        s"$loaded $reloaded"
      )
    end for

  "after a failed fetch, the next listing fetches the sources jars again".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      asked <- Latch.init(1)
      failing = FakeSbtServer.Run(Chunk.empty, Left((-33000, "")), beforeReply = asked.release)
      _ <- FakeSbtServer.init(
        repository,
        withCatsEffect(repository, version = "3.7.1") +
          ("bspBuildTargetDependencySources file:/work/#core/Compile" -> failing)
      )
      _ <- FakeSbtServer.serve(repository / "answered", withCatsEffect(repository, version = "3.7.1"))
      workspaces <- initWorkspaces(Chunk(repository))
      workspace = workspaces.all.head
      _ <- workspace.listing.modules
      _ <- asked.await
      _ <- FakeSbtServer.activeJson(repository, repository / "answered")
      // Lists until one runs after the failure is recorded.
      fetched <- polled(Abort.run[BuildFailure](workspace.listing.modules).andThen(workspace.sourcesJars.get))(
        _.nonEmpty
      )
    yield assert(fetched.map(_.version) == Chunk(Present(Version("3.7.1"))), fetched.toString)

  "a failed classpaths fetch waits for the next listing to fetch again".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      asked <- AtomicInt.init
      failing = FakeSbtServer.Run(Chunk.empty, Left((-33000, "")), beforeReply = asked.incrementAndGet.unit)
      _ <- FakeSbtServer.init(
        repository,
        withCatsEffect(repository, version = "3.7.1") +
          ("bspBuildTargetScalacOptions file:/work/#core/Compile" -> failing)
      )
      workspaces <- initWorkspaces(Chunk(repository))
      workspace = workspaces.all.head
      _ <- workspace.listing.modules
      _ <- polled(workspace.sourcesJars.get)(_.nonEmpty)
      // Time for a looping fetch to ask again.
      _ <- Async.sleep(200.millis)
      settled <- asked.get
      _ <- workspace.listing.modules
      retried <- polled(asked.get)(_ > settled)
    yield assert(settled == 1 && retried == 2, s"$settled $retried")

  "fetches run one at a time, so the last reload-build's jars win".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      events <- AtomicRef.init(Chunk.empty[String])
      asked <- Latch.init(1)
      released <- Latch.init(1)
      logged = (event: String) => events.updateAndGet(_.append(event)).unit
      heldFetch = logged("asked 3.7.1").andThen(asked.release).andThen(released.await).andThen(logged("answered 3.7.1"))
      _ <- FakeSbtServer.init(repository, withCatsEffect(repository, version = "3.7.1", beforeJars = heldFetch))
      _ <- FakeSbtServer.serve(
        repository / "updated",
        withCatsEffect(repository, version = "3.7.2", beforeJars = logged("asked 3.7.2"))
      )
      workspaces <- initWorkspaces(Chunk(repository))
      workspace = workspaces.all.head
      _ <- workspace.listing.modules
      _ <- asked.await
      _ <- FakeSbtServer.activeJson(repository, repository / "updated")
      _ <- workspace.reloading.reload
      // Gives a second fetch, if one runs alongside, time to ask.
      _ <- Async.sleep(200.millis)
      _ <- released.release
      versions <- polled(workspace.sourcesJars.get.map(_.map(_.version)))(_ == Chunk(Present(Version("3.7.2"))))
      order <- events.get
    yield assert(order == Chunk("asked 3.7.1", "answered 3.7.1", "asked 3.7.2"), s"$order $versions")

  "exit stops a fetch in flight, so it can't rejoin sbt after leaving".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      asked <- Latch.init(1)
      released <- Latch.init(1)
      fetching = repository / "fetching"
      sources = s"""{"items":[${sourcesItem("core", (repository / "src", false))}]}"""
      // The fetch after the listing connects to `fetching`, which holds its build targets.
      toFetching = Abort.run[BuildFailure](FakeSbtServer.activeJson(repository, fetching)).unit
      listed = FakeSbtServer.answer(sources).copy(beforeReply = toFetching)
      held = oneTarget("bspWorkspaceBuildTargets").copy(beforeReply = asked.release.andThen(released.await))
      _ <- FakeSbtServer.init(repository, oneTarget + ("bspBuildTargetSources file:/work/#core/Compile" -> listed))
      _ <- FakeSbtServer.serve(fetching, Map("bspWorkspaceBuildTargets" -> held))
      _ <- Scope.run(initWorkspaces(Chunk(repository)).map(_.all.head.listing.modules).andThen(asked.await))
      _ <- released.release
      // Gives a fetch still running time to rejoin.
      _ <- Async.sleep(200.millis)
      joined <- Path.runReadOnly((SbtClients.folder(repository) / Pid.current.toString).exists)
    yield assert(!joined)

  "a workspace starts with the jars and classpaths its last fetch saved, and indexes the jars without a search" in:
    for
      repository <- gitRepository
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jarPath <- Path.run(Path.temp("kometa", "-sources.jar"))
      _ <- TestJar.write(jarPath, "cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      jar = SourcesJar(jarPath, artifact = Artifact("cats-effect_3"), version = Present(Version("3.7.1")))
      classpath = catsEffectClasspath(repository, version = "3.7.1")
      _ <- SavedJars.write(cache, repository, Chunk(jar))
      _ <- SavedJars.writeClasspaths(cache, repository, Chunk(classpath))
      workspaces <- initWorkspacesIn(cache, Chunk(repository))
      started <- workspaces.all.head.sourcesJars.get
      startedClasspaths <- workspaces.all.head.classpaths.get
      store <- IndexStore.init(DependencyIndex.database(cache), DependencyIndex.outlineVersion)
      stamp <- Path.runReadOnly(jarPath.stat)
      indexed <- polled(store.has(jarPath, stamp))(identity)
    yield assert(
      started == Chunk(jar) && startedClasspaths == Chunk(classpath) && indexed,
      s"$started $startedClasspaths $indexed"
    )

  "a new launch starts with the last listed jars, classpaths and module sources, unloaded".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      cache <- Path.run(Path.tempDir("kometa-cache"))
      _ <- FakeSbtServer.init(repository, withCatsEffect(repository, version = "3.7.1"))
      workspaces <- initWorkspacesIn(cache, Chunk(repository))
      _ <- workspaces.all.head.listing.modules
      relaunched = Scope.run(
        initWorkspacesIn(cache, Chunk(repository)).map: relaunched =>
          val workspace = relaunched.all.head
          for
            classpaths <- workspace.classpaths.get
            jars <- workspace.sourcesJars.get
            build <- workspace.buildSources.get
          yield (classpaths, jars.map(_.version), workspace.savedSources, build)
      )
      started <- polled(relaunched)((_, versions, _, _) => versions.nonEmpty)
    yield
      val core = SourceEntry(repository / "src", isDirectory = true, generated = false)
      val sources = ScalaSources(ModuleId("file:/work/#core/Compile"), ScalaVersion("3.9.0"), Chunk(core))
      val expected =
        (Chunk(catsEffectClasspath(repository, "3.7.1")), Chunk(Present(Version("3.7.1"))), Chunk(sources), Absent)
      assert(started == expected, started.toString)

  "at launch, sbt starts and the workspace fetches the sources jars without a build call".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      socket = repository / "sock"
      _ <- FakeSbtServer.serve(socket, withCatsEffect(repository, version = "3.7.1"))
      started <- AtomicRef.init(Chunk.empty[Path])
      workspaces <- initWorkspaces(
        Chunk(repository),
        sbtStart = SbtStart.AtLaunch,
        start = path =>
          started
            .updateAndGet(_.append(path))
            .andThen(Abort.run[BuildFailure](FakeSbtServer.activeJson(path, socket)).unit)
      )
      fetched <- polled(workspaces.all.head.sourcesJars.get)(_.nonEmpty)
      startedIn <- started.get
    yield
      assert(startedIn == Chunk(repository), startedIn.toString)
      assert(fetched.map(_.version) == Chunk(Present(Version("3.7.1"))), fetched.toString)

  "a generated folder that cannot be listed keeps its files' last good definitions and names them".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      _ <- write(repository, ".gitignore", text = "target/\n")
      _ <- write(repository, "target/managed/Gamma.scala", text = "object Gamma\n")
      _ <- FakeSbtServer.init(repository, oneTarget ++ managedSources(repository))
      workspaces <- initWorkspaces(Chunk(repository))
      workspace = workspaces.all.head
      _ <- workspace.listing.modules
      _ <- workspace.index.refresh
      // Lets the temporary directory be removed even if the test fails.
      _ <- Scope.ensure(Abort.run(chmod(repository, target = "target/managed", mode = "755")))
      _ <- chmod(repository, target = "target/managed", mode = "000")
      denied <- workspace.index.refresh
    yield
      assert(denied.definitions.map(_.name.value) == Chunk("Gamma"), denied.toString)
      assert(denied.failedFiles.map(_.path) == Chunk(Path("target/managed/Gamma.scala")), denied.toString)

  "a generated subfolder that cannot be listed keeps the folder's last good definitions".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      _ <- write(repository, ".gitignore", text = "target/\n")
      _ <- write(repository, "target/managed/Alpha.scala", text = "object Alpha\n")
      _ <- write(repository, "target/managed/nested/Gamma.scala", text = "object Gamma\n")
      _ <- FakeSbtServer.init(repository, oneTarget ++ managedSources(repository))
      workspaces <- initWorkspaces(Chunk(repository))
      workspace = workspaces.all.head
      _ <- workspace.listing.modules
      _ <- workspace.index.refresh
      _ <- Scope.ensure(Abort.run(chmod(repository, target = "target/managed/nested", mode = "755")))
      _ <- chmod(repository, target = "target/managed/nested", mode = "000")
      denied <- workspace.index.refresh
    yield
      assert(denied.definitions.map(_.name.value).sorted == Chunk("Alpha", "Gamma"), denied.toString)
      assert(denied.failedFiles.map(_.path) == Chunk(Path("target/managed/nested/Gamma.scala")), denied.toString)

  /** Workspaces caching in a fresh folder. */
  private def initWorkspaces(
      folders: Chunk[Path],
      start: Workspaces.Start = noStart,
      shutdown: Workspaces.Shutdown = noShutdown,
      sbtStart: SbtStart = SbtStart.OnFirstCall
  )(using Frame): Workspaces < (Async & Scope & Abort[FileSystemException]) =
    Path.run(Path.tempDir("kometa-cache")).map(cache => initWorkspacesIn(cache, folders, start, shutdown, sbtStart))

  private def initWorkspacesIn(
      cache: Path,
      folders: Chunk[Path],
      start: Workspaces.Start = noStart,
      shutdown: Workspaces.Shutdown = noShutdown,
      sbtStart: SbtStart = SbtStart.OnFirstCall
  )(using Frame): Workspaces < (Async & Scope & Abort[FileSystemException]) =
    DependencyIndex.init(cache).map(Workspaces.init(folders, _, cache, sbtStart, start, shutdown))

  /** Reads until `done`, for at most 5 seconds. */
  private def polled[A](read: A < (Async & Abort[FileSystemException | SqlException]))(done: A => Boolean)(using
      Frame
  ): A < (Async & Abort[Timeout | FileSystemException | SqlException]) =
    def poll: A < (Async & Abort[FileSystemException | SqlException]) =
      read.map(value => if done(value) then value else Async.sleep(10.millis).andThen(poll))
    Async.timeout(5.seconds)(poll)

  /** One module, `core`, depending on cats-effect_3 `version`. Answers one reload; runs `beforeJars` before listing the
    * sources jars.
    */
  private def withCatsEffect(
      repository: Path,
      version: String,
      beforeJars: Unit < Async = Kyo.unit
  ): Map[String, FakeSbtServer.Run] =
    val jar = s"/cache/cats-effect_3/$version/cats-effect_3-$version-sources.jar"
    val sources = s"""{"items":[${sourcesItem("core", (repository / "src", false))}]}"""
    val dependencySources = s"""{"items":[{"target":{"uri":"file:/work/#core/Compile"},"sources":["file:$jar"]}]}"""
    val classpath = catsEffectClasspath(repository, version)
    val uris = classpath.classpath.map(entry => s""""${FileUri.fromPath(entry)}"""").mkString(",")
    val scalacOptions =
      s"""{"items":[{"target":{"uri":"file:/work/#core/Compile"},"options":[],"classpath":[$uris],""" +
        s""""classDirectory":"${FileUri.fromPath(classpath.classFolder)}"}]}"""
    oneTarget ++ Map(
      "bspBuildTargetScalacOptions file:/work/#core/Compile" -> FakeSbtServer.answer(scalacOptions),
      "bspBuildTargetSources file:/work/#core/Compile" -> FakeSbtServer.answer(sources),
      "bspBuildTargetDependencySources file:/work/#core/Compile" ->
        FakeSbtServer.answer(dependencySources).copy(beforeReply = beforeJars),
      // initialize is kometa-1 and the listing kometa-2.
      "bspReload kometa-3" -> FakeSbtServer.answer("null")
    )
  end withCatsEffect

  /** `core`'s classes and cats-effect_3 `version`. */
  private def catsEffectClasspath(repository: Path, version: String): ModuleClasspath =
    val core = Module(
      ModuleId("file:/work/#core/Compile"),
      ModuleName("core"),
      baseName = "core",
      Platform.Jvm,
      isSbtBuild = false,
      isTest = false
    )
    val classFolder = repository / "core" / "target" / "classes"
    ModuleClasspath(
      core,
      classFolder,
      Chunk(classFolder, Path(s"/cache/cats-effect_3/$version/cats-effect_3-$version.jar"))
    )
  end catsEffectClasspath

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

  /** Answers the targets of `modules`, each a name and a Scala version, and their `sources`. */
  private def buildOf(modules: Chunk[(String, String)], sources: Chunk[String]): Map[String, FakeSbtServer.Run] =
    val targets = modules.map((name, version) => target(name, scalaVersion = version))
    val ids = modules.map((name, _) => s"file:/work/#$name/Compile")
    Map(
      "bspWorkspaceBuildTargets" -> FakeSbtServer.answer(targets.mkString("""{"targets":[""", ",", "]}")),
      s"bspBuildTargetSources ${ids.mkString(" ")}" -> FakeSbtServer.answer(
        sources.mkString("""{"items":[""", ",", "]}")
      )
    )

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
