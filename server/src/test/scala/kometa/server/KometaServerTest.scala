package kometa.server

import kometa.TestRepository.*
import kometa.bsp.BspClient
import kometa.bsp.BuildTargetId
import kometa.bsp.ConnectionFailed
import kometa.bsp.FakeBspServer
import kometa.bsp.FileUri
import kometa.bsp.WirePair
import kyo.*
import kyo.test.*

class KometaServerTest extends Test[Any]:
  private val initialize =
    """{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"test","version":"0"}}}"""
  private val initialized = """{"jsonrpc":"2.0","method":"notifications/initialized"}"""

  // Keeps real sbt out of the tests.
  private val connecting: Workspaces.Connector = _ => Async.never[BspClient]
  private val noShutdown: Workspaces.Shutdown = _ => Kyo.unit

  "answers initialize as kometa and returns when stdin closes" in:
    for
      repository <- gitRepository
      (output, _) <- Console.withOut(
        Console.withIn(Chunk(initialize))(serve(Chunk(repository)))
      )
    yield
      val lines = output.stdOut.linesIterator.toList
      assert(lines.size == 1 && lines.head.contains(""""name":"kometa""""), output.toString)

  "starts no sbt at launch and stops none at exit" in:
    for
      first <- gitRepository
      second <- gitRepository
      started <- AtomicRef.init(Set.empty[Path])
      stopped <- AtomicRef.init(Chunk.empty[Path])
      connector: Workspaces.Connector = path => started.updateAndGet(_ + path).andThen(connecting(path))
      (output, _) <- Console.withOut(
        Console.withIn(Chunk(initialize))(serve(Chunk(first, second), connector, recording(stopped)))
      )
      connected <- started.get
      stoppedIn <- stopped.get
    yield assert(
      connected.isEmpty && stoppedIn.isEmpty && output.stdOut.contains(""""name":"kometa""""),
      s"$connected\n$stoppedIn\n$output"
    )

  "keeps serving after an unknown notification" in:
    val input = Chunk(
      initialize,
      initialized,
      """{"jsonrpc":"2.0","method":"notifications/unknown"}""",
      """{"jsonrpc":"2.0","id":2,"method":"ping"}"""
    )
    for
      repository <- gitRepository
      (output, _) <- Console.withOut(Console.withIn(input)(serve(Chunk(repository))))
    yield assert(output.stdOut.linesIterator.exists(_.contains(""""id":2""")), output.toString)

  "lists the tools with their arguments, find-symbol and list-modules as read-only" in:
    val input = Chunk(initialize, initialized, """{"jsonrpc":"2.0","id":2,"method":"tools/list"}""")
    for
      repository <- gitRepository
      (output, _) <- Console.withOut(Console.withIn(input)(serve(Chunk(repository))))
    yield
      val tools = Json.decode[ToolsReply](secondReply(output)).map(_.result.tools)
      val properties = Map(
        "query" -> Property("string"),
        "kinds" -> Property("array"),
        "limit" -> Property("integer"),
        "workspaces" -> Property("array")
      )
      val expected = Chunk(
        ListedTool(
          name = "find-symbol",
          inputSchema = InputSchema(properties, required = Chunk("query")),
          annotations = Annotations(readOnlyHint = true)
        ),
        ListedTool(
          name = "list-modules",
          inputSchema = InputSchema(Map("workspace" -> Property("string")), required = Chunk("workspace")),
          annotations = Annotations(readOnlyHint = true)
        ),
        ListedTool(
          name = "compile",
          inputSchema = InputSchema(
            Map("scope" -> Property("string")) ++
              Chunk("path", "workspace", "module", "platform").map(_ -> optionalString).toMap ++ outputArguments,
            required = Chunk("scope")
          ),
          annotations = compileAnnotations
        ),
        ListedTool(
          name = "import-build",
          inputSchema = InputSchema(Map("workspace" -> Property("string")), required = Chunk("workspace")),
          annotations = compileAnnotations
        )
      )
      assert(tools == Result.succeed(expected), s"$tools\n$output")
    end for

  "every tool's description ends with every workspace's name and path" in:
    val input = Chunk(initialize, initialized, """{"jsonrpc":"2.0","id":2,"method":"tools/list"}""")
    for
      first <- gitRepository
      second <- gitRepository
      (output, _) <- Console.withOut(Console.withIn(input)(serve(Chunk(first, second))))
    yield
      val descriptions = Json.decode[DescribedToolsReply](secondReply(output)).map(_.result.tools.map(_.description))
      val listing = s"\nWorkspaces: ${first.name.getOrElse("")} ($first), ${second.name.getOrElse("")} ($second)."
      val listed = descriptions.exists(all => all.nonEmpty && all.forall(_.endsWith(listing)))
      assert(listed, s"$descriptions\n$output")

  "find-symbol finds definitions in the workspace, by absolute path" in:
    for
      repository <- gitRepository
      _ <- write(repository, "src/Alpha.scala", text = "object Alpha:\n  def beta(x: Int): Int = x\n")
      (output, _) <- Console.withOut(
        Console.withIn(findSymbol("""{"query":"beta"}"""))(serve(Chunk(repository)))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected = ToolResult(
        Chunk(TextContent("text", s"method  Alpha.beta  $repository/src/Alpha.scala:2\n        def beta(x: Int): Int")),
        isError = false
      )
      assert(result == Result.succeed(expected), s"$result\n$output")

  "find-symbol searches every workspace by default" in:
    for
      first <- gitRepository
      second <- gitRepository
      _ <- write(first, "src/Alpha.scala", text = "object Alpha:\n  def beta(x: Int): Int = x\n")
      _ <- write(second, "src/Gamma.scala", text = "object Gamma:\n  def beta(x: Int): Int = x\n")
      (output, _) <- Console.withOut(
        Console.withIn(findSymbol("""{"query":"beta"}"""))(serve(Chunk(first, second)))
      )
    yield
      val text = Json.decode[ToolReply](secondReply(output)).map(_.result.content.map(_.text).mkString)
      val found = text.exists: text =>
        text.contains(s"$first/src/Alpha.scala:2") && text.contains(s"$second/src/Gamma.scala:2")
      assert(found, s"$text\n$output")

  "find-symbol searches only the workspaces named, by name or path" in:
    for
      first <- gitRepository.map(real)
      second <- gitRepository.map(real)
      third <- gitRepository.map(real)
      _ <- Kyo.foreachDiscard(Chunk(first, second, third)):
        write(_, "src/Alpha.scala", text = "object Alpha:\n  def beta(x: Int): Int = x\n")
      arguments = s"""{"query":"beta","workspaces":["${first.name.getOrElse("")}","$second"]}"""
      (output, _) <- Console.withOut(
        Console.withIn(findSymbol(arguments))(serve(Chunk(first, second, third)))
      )
    yield
      val text = Json.decode[ToolReply](secondReply(output)).map(_.result.content.map(_.text).mkString)
      val found = text.exists: text =>
        text.contains(s"$first/") && text.contains(s"$second/") && !text.contains(s"$third/")
      assert(found, s"$text\n$output")

  "find-symbol answers an unknown workspace with an error listing the known names" in:
    for
      repository <- gitRepository
      (output, _) <- Console.withOut(
        Console.withIn(findSymbol("""{"query":"beta","workspaces":["missing"]}"""))(serve(Chunk(repository)))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected = ToolResult(
        Chunk(TextContent("text", s"Unknown workspaces: missing. Known: ${repository.name.getOrElse("")}.")),
        isError = true
      )
      assert(result == Result.succeed(expected), s"$result\n$output")

  "find-symbol returns at most limit hits" in:
    val source = "object Alpha:\n  def beta(x: Int): Int = x\n  def betaTwo(x: Int): Int = x\n"
    for
      repository <- gitRepository
      _ <- write(repository, "src/Alpha.scala", text = source)
      (output, _) <- Console.withOut(
        Console.withIn(findSymbol("""{"query":"beta","limit":1}"""))(serve(Chunk(repository)))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected = ToolResult(
        Chunk(TextContent("text", s"method  Alpha.beta  $repository/src/Alpha.scala:2\n        def beta(x: Int): Int")),
        isError = false
      )
      assert(result == Result.succeed(expected), s"$result\n$output")

  "find-symbol answers a git failure in every workspace with a tool error" in:
    for
      folder <- Path.run(Path.tempDir("kometa-no-git"))
      (output, _) <- Console.withOut(
        Console.withIn(findSymbol("""{"query":"beta"}"""))(
          Scope.run(KometaServer.serveStdio(Chunk(folder), connecting, noShutdown))
        )
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val failed = result.exists: toolResult =>
        val text = toolResult.content.map(_.text).mkString
        toolResult.isError && text.startsWith(s"Skipped ${folder.name.getOrElse("")}: git ls-files failed in $folder: ")
      assert(failed, s"$result\n$output")

  "list-modules lists the named workspace's modules from its sbt" in:
    for
      repository <- gitRepository
      servers <- AtomicRef.init(Chunk.empty[FakeBspServer])
      sbt = fakeSbt(servers, Map("workspace/buildTargets" -> buildTargets(scalaTarget("core", platform = 1))))
      arguments = s"""{"workspace":"${repository.name.getOrElse("")}"}"""
      (output, _) <- Console.withOut(
        Console.withIn(listModules(arguments))(serve(Chunk(repository), sbt))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected = ToolResult(Chunk(TextContent("text", "core  JVM")), isError = false)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "list-modules answers an unknown workspace with an error listing the known names" in:
    for
      repository <- gitRepository
      (output, _) <- Console.withOut(
        Console.withIn(listModules("""{"workspace":"missing"}"""))(serve(Chunk(repository)))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected = ToolResult(
        Chunk(TextContent("text", s"Unknown workspaces: missing. Known: ${repository.name.getOrElse("")}.")),
        isError = true
      )
      assert(result == Result.succeed(expected), s"$result\n$output")

  "list-modules answers sbt's error when the build fails to load" in:
    val failing: Workspaces.Connector = _ => Abort.fail(ConnectionFailed("build.sbt:3: error: not found: value foo"))
    for
      repository <- gitRepository.map(real)
      (output, _) <- Console.withOut(
        Console.withIn(listModules(s"""{"workspace":"$repository"}"""))(serve(Chunk(repository), failing))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected =
        ToolResult(Chunk(TextContent("text", "build.sbt:3: error: not found: value foo")), isError = true)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "compile compiles the module holding the file, given a path relative to the working folder" in:
    for
      repository <- gitRepository.map(real)
      _ <- write(repository, "core/src/A.scala")
      cwd <- Path.cwd.map(real)
      relative = (Chunk.fill(cwd.parts.size)("..") ++ (repository / "core/src/A.scala").parts).mkString("/")
      sources = s"""{"items":[${sourcesItem("core", repository / "core/src")},
                   |${sourcesItem("other", repository / "other/src")}]}""".stripMargin
      servers <- AtomicRef.init(Chunk.empty[FakeBspServer])
      sbt = fakeSbt(
        servers,
        Map(
          "workspace/buildTargets" -> buildTargets(
            scalaTarget("core", platform = 1),
            scalaTarget("other", platform = 1)
          ),
          "buildTarget/sources" -> sources
        )
      )
      (output, _) <- Console.withOut(
        Console.withIn(toolCall("compile", s"""{"scope":"file","path":"$relative"}"""))(serve(Chunk(repository), sbt))
      )
      compiled <- compiledTargets(servers)
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected = ToolResult(Chunk(TextContent("text", "Compiled: 0 errors, 0 warnings")), isError = false)
      assert(
        result == Result.succeed(expected) && compiled == Chunk(Chunk("file:/work/#core/Compile")),
        s"$result\n$compiled\n$output"
      )

  "compile answers a file outside every workspace with the workspaces and their paths" in:
    for
      repository <- gitRepository.map(real)
      outside <- Path.run(Path.tempDir("kometa-outside")).map(real)
      _ <- write(outside, "A.scala")
      (output, _) <- Console.withOut(
        Console.withIn(toolCall("compile", s"""{"scope":"file","path":"$outside/A.scala"}"""))(serve(Chunk(repository)))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val message =
        s"$outside/A.scala is outside every workspace. Workspaces: ${repository.name.getOrElse("")} ($repository)."
      val expected = ToolResult(Chunk(TextContent("text", message)), isError = true)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "compile answers a missing file with an error" in:
    for
      repository <- gitRepository.map(real)
      (output, _) <- Console.withOut(
        Console.withIn(toolCall("compile", s"""{"scope":"file","path":"$repository/A.scala"}"""))(
          serve(Chunk(repository))
        )
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected = ToolResult(Chunk(TextContent("text", s"$repository/A.scala: no such file")), isError = true)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "compile answers a file behind a locked folder with permission denied" in:
    for
      repository <- gitRepository.map(real)
      parent <- Path.run(Path.tempDir("kometa-locked")).map(real)
      _ <- write(parent, "locked/A.scala")
      _ <- Scope.acquireRelease(chmod(parent, target = "locked", mode = "000"))(_ =>
        Abort.run(chmod(parent, target = "locked", mode = "700"))
      )
      (output, _) <- Console.withOut(
        Console.withIn(toolCall("compile", s"""{"scope":"file","path":"$parent/locked/A.scala"}"""))(
          serve(Chunk(repository))
        )
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val denied = result.toMaybe.exists: reply =>
        reply.isError && reply.content.map(_.text).exists(_.startsWith(s"$parent/locked/A.scala: Permission denied"))
      assert(denied, s"$result\n$output")

  "compile with a platform compiles that platform's module of a file shared across platforms" in:
    for
      repository <- gitRepository.map(real)
      _ <- write(repository, "core/shared/src/A.scala")
      sources = s"""{"items":[${sourcesItem("core", repository / "core/shared/src")},
                   |${sourcesItem("coreJS", repository / "core/shared/src")}]}""".stripMargin
      servers <- AtomicRef.init(Chunk.empty[FakeBspServer])
      sbt = fakeSbt(
        servers,
        Map(
          "workspace/buildTargets" -> buildTargets(
            scalaTarget("core", platform = 1),
            scalaTarget("coreJS", platform = 1)
          ),
          "buildTarget/sources" -> sources
        )
      )
      call = toolCall("compile", s"""{"scope":"file","path":"$repository/core/shared/src/A.scala","platform":"JS"}""")
      (output, _) <- Console.withOut(Console.withIn(call)(serve(Chunk(repository), sbt)))
      compiled <- compiledTargets(servers)
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected = ToolResult(Chunk(TextContent("text", "Compiled: 0 errors, 0 warnings")), isError = false)
      assert(
        result == Result.succeed(expected) && compiled == Chunk(Chunk("file:/work/#coreJS/Compile")),
        s"$result\n$compiled\n$output"
      )

  "compile with a platform answers a file in no module of that platform with an error" in:
    for
      repository <- gitRepository.map(real)
      _ <- write(repository, "core/shared/src/A.scala")
      sources = s"""{"items":[${sourcesItem("core", repository / "core/shared/src")}]}"""
      servers <- AtomicRef.init(Chunk.empty[FakeBspServer])
      sbt = fakeSbt(
        servers,
        Map(
          "workspace/buildTargets" -> buildTargets(
            scalaTarget("core", platform = 1),
            scalaTarget("coreJS", platform = 1)
          ),
          "buildTarget/sources" -> sources
        )
      )
      file = repository / "core/shared/src/A.scala"
      call = toolCall("compile", s"""{"scope":"file","path":"$file","platform":"js"}""")
      (output, _) <- Console.withOut(Console.withIn(call)(serve(Chunk(repository), sbt)))
      compiled <- compiledTargets(servers)
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val message = s"$file is in no JS module of ${repository.name.getOrElse("")}."
      val expected = ToolResult(Chunk(TextContent("text", message)), isError = true)
      assert(result == Result.succeed(expected) && compiled.isEmpty, s"$result\n$compiled\n$output")

  "compile compiles the named module and shows up to limit errors sbt published" in:
    for
      repository <- gitRepository
      servers <- AtomicRef.init(Chunk.empty[FakeBspServer])
      sbt = fakeSbt(
        servers,
        Map(
          "workspace/buildTargets" -> buildTargets(
            scalaTarget("core", platform = 1),
            scalaTarget("other", platform = 1)
          ),
          "buildTarget/compile" -> """{"statusCode":2}"""
        ),
        beforeCompileReply = _ => Chunk(FakeBspServer.publishDiagnostics("A.scala", reset = true, "boom", "bang"))
      )
      arguments = s"""{"scope":"module","workspace":"${repository.name.getOrElse("")}","module":"core","limit":1}"""
      (output, _) <- Console.withOut(
        Console.withIn(toolCall("compile", arguments))(serve(Chunk(repository), sbt))
      )
      compiled <- compiledTargets(servers)
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val text =
        "Compilation failed: 2 errors, 0 warnings (showing 1 error)\n/work/core/src/main/scala/A.scala:2:3: error: boom"
      val expected = ToolResult(Chunk(TextContent("text", text)), isError = false)
      assert(
        result == Result.succeed(expected) && compiled == Chunk(Chunk("file:/work/#core/Compile")),
        s"$result\n$compiled\n$output"
      )

  "compile compiles every module of the platform given" in:
    for
      repository <- gitRepository.map(real)
      servers <- AtomicRef.init(Chunk.empty[FakeBspServer])
      targets = buildTargets(scalaTarget("core", platform = 1), scalaTarget("coreJS", platform = 2))
      sbt = fakeSbt(servers, Map("workspace/buildTargets" -> targets))
      arguments = s"""{"scope":"all","workspace":"$repository","platform":"JS"}"""
      (output, _) <- Console.withOut(
        Console.withIn(toolCall("compile", arguments))(serve(Chunk(repository), sbt))
      )
      compiled <- compiledTargets(servers)
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected = ToolResult(Chunk(TextContent("text", "Compiled: 0 errors, 0 warnings")), isError = false)
      assert(
        result == Result.succeed(expected) && compiled == Chunk(Chunk("file:/work/#coreJS/Compile")),
        s"$result\n$compiled\n$output"
      )

  "import-build on a workspace whose sbt isn't running only starts it" in:
    for
      repository <- gitRepository
      servers <- AtomicRef.init(Chunk.empty[FakeBspServer])
      sbt = fakeSbt(servers, Map("workspace/buildTargets" -> buildTargets()))
      arguments = s"""{"workspace":"${repository.name.getOrElse("")}"}"""
      (output, _) <- Console.withOut(
        Console.withIn(toolCall("import-build", arguments))(serve(Chunk(repository), sbt))
      )
      started <- servers.get
      methods <- Kyo.foreach(started)(_.received).map(_.flatten.map(_.method))
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val text = s"Loaded the sbt build of ${repository.name.getOrElse("")}."
      val expected = ToolResult(Chunk(TextContent("text", text)), isError = false)
      assert(
        result == Result.succeed(expected) && started.size == 1 && !methods.contains("workspace/reload"),
        s"$result\n$methods\n$output"
      )

  "import-build answers sbt's error when the build fails to load" in:
    val failing: Workspaces.Connector = _ => Abort.fail(ConnectionFailed("build.sbt:3: error: not found: value foo"))
    for
      repository <- gitRepository.map(real)
      (output, _) <- Console.withOut(
        Console.withIn(toolCall("import-build", s"""{"workspace":"$repository"}"""))(serve(Chunk(repository), failing))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected =
        ToolResult(Chunk(TextContent("text", "build.sbt:3: error: not found: value foo")), isError = true)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "list-modules reports loading the build while sbt boots, under the client's progress token" in:
    for
      repository <- gitRepository.map(real)
      servers <- AtomicRef.init(Chunk.empty[FakeBspServer])
      sbt = fakeSbt(servers, Map("workspace/buildTargets" -> buildTargets(scalaTarget("core", platform = 1))))
      booting: Workspaces.Connector = path => Async.sleep(1500.millis).andThen(sbt(path))
      call = toolCall("list-modules", s"""{"workspace":"$repository"}""", progressToken = Present("boot"))
      (output, _) <- Console.withOut(Console.withIn(call)(serve(Chunk(repository), booting)))
    yield
      val sent = progressSent(output)
      val loading = s"Loading the sbt build of ${repository.name.getOrElse("")}"
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      assert(ticks(sent, "boot") && sent.forall(_.message == loading) && result.exists(!_.isError), output.toString)

  "compile reports sbt's compile progress" in:
    val taskStart =
      "build/taskStart" ->
        """{"taskId":{"id":"7","parents":[]},"eventTime":1,"message":"Compiling core",
          |"dataKind":"compile-task","data":{"target":{"uri":"file:/work/#core/Compile"}}}""".stripMargin
    for
      repository <- gitRepository.map(real)
      servers <- AtomicRef.init(Chunk.empty[FakeBspServer])
      sbt = fakeSbt(
        servers,
        Map("workspace/buildTargets" -> buildTargets(scalaTarget("core", platform = 1))),
        beforeCompileReply = _ => Chunk(taskStart),
        holdReply = method => if method == "buildTarget/compile" then Async.sleep(1500.millis) else Kyo.unit
      )
      arguments = s"""{"scope":"module","workspace":"$repository","module":"core"}"""
      call = toolCall("compile", arguments, progressToken = Present("compile"))
      (output, _) <- Console.withOut(Console.withIn(call)(serve(Chunk(repository), sbt)))
    yield
      val sent = progressSent(output)
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      assert(
        ticks(sent, "compile") && sent.lastOption.exists(_.message == "Compiling core") && result.exists(!_.isError),
        output.toString
      )
    end for

  "logs to a file of its own in the log folder, its workspaces first, nothing in the workspaces" in:
    for
      first <- gitRepository
      second <- gitRepository
      logFolder <- Path.run(Path.tempDir("kometa-logs"))
      _ <- Console.withOut(
        Console.withIn(Chunk.empty[String])(KometaServer.serve(Chunk(first, second), connecting, noShutdown, logFolder))
      )
      _ <- Log.flush
      logs <- Path.runReadOnly(logFolder.list)
      text <- Path.runReadOnly(Kyo.foreach(logs)(_.read)).map(_.mkString)
      status <- Command("git", "status", "--porcelain").cwd(first).stdin("").text
    yield
      val firstLine = text.linesIterator.nextOption().getOrElse("")
      assert(
        logs.size == 1 && firstLine.endsWith(s"Serving $first, $second") && status.isEmpty,
        s"$logs\n$text\n$status"
      )

  "at exit, stops the sbt it used and deletes its client file" in:
    for
      repository <- gitRepository.map(real)
      stopped <- AtomicRef.init(Chunk.empty[Path])
      stoppedIn <- exitAfterListModules(repository, stopped)
      clients <- Path.runReadOnly(SbtClients.folder(repository).list)
    yield assert(stoppedIn == Chunk(repository) && clients.isEmpty, s"$stoppedIn\n$clients")

  "at exit, leaves sbt running while another running Kometa uses it, and git ignores the client files" in:
    for
      repository <- gitRepository.map(real)
      // Process 1, the system's init, is always running.
      other = SbtClients.folder(repository) / "1"
      _ <- Path.run(other.write(""))
      stopped <- AtomicRef.init(Chunk.empty[Path])
      stoppedIn <- exitAfterListModules(repository, stopped)
      clients <- Path.runReadOnly(SbtClients.folder(repository).list)
      status <- Command("git", "status", "--porcelain").cwd(repository).stdin("").text
    yield assert(
      stoppedIn.isEmpty && clients == Chunk(other) && status.isEmpty,
      s"$stoppedIn\n$clients\n$status"
    )

  "at exit, a client file of a process no longer running doesn't keep sbt running" in:
    for
      repository <- gitRepository.map(real)
      exited <- Command("true").spawn.map(process => process.waitFor.andThen(process.pid))
      _ <- Path.run((SbtClients.folder(repository) / exited.toString).write(""))
      stopped <- AtomicRef.init(Chunk.empty[Path])
      stoppedIn <- exitAfterListModules(repository, stopped)
    yield assert(stoppedIn == Chunk(repository), stoppedIn.toString)

  "refuses an sbt serving another folder, and leaves it running at exit" in:
    for
      repository <- gitRepository.map(real)
      original = Path("/elsewhere/original")
      servers <- AtomicRef.init(Chunk.empty[FakeBspServer])
      targets = buildTargets(
        scalaTarget("root", platform = 1, base = Present(original)),
        scalaTarget("core", platform = 1, base = Present(original / "core"))
      )
      sbt = fakeSbt(servers, Map("workspace/buildTargets" -> targets))
      stopped <- AtomicRef.init(Chunk.empty[Path])
      (output, _) <- Console.withOut(
        Console.withIn(listModules(s"""{"workspace":"$repository"}"""))(
          serve(Chunk(repository), sbt, recording(stopped))
        )
      )
      stoppedIn <- stopped.get
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val message = s"The running sbt serves $original, not $repository. " +
        s"Delete $repository/project/target/active.json, which points at it, then run import-build."
      val expected = ToolResult(Chunk(TextContent("text", message)), isError = true)
      assert(result == Result.succeed(expected) && stoppedIn.isEmpty, s"$result\n$stoppedIn\n$output")

  // Logs to a fresh folder, not the user's.
  private def serve(
      workspaces: Chunk[Path],
      connector: Workspaces.Connector = connecting,
      shutdown: Workspaces.Shutdown = noShutdown
  )(using Frame): Unit < (Async & Scope & Abort[FileSystemException]) =
    Path.run(Path.tempDir("kometa-logs")).map(KometaServer.serve(workspaces, connector, shutdown, _))

  private def recording(stopped: AtomicRef[Chunk[Path]]): Workspaces.Shutdown =
    path => stopped.updateAndGet(_.append(path)).unit

  /** Serves one `list-modules` on `repository`, then returns the workspaces `shutdown` ran in. */
  private def exitAfterListModules(repository: Path, stopped: AtomicRef[Chunk[Path]])(using
      Frame
  ): Chunk[Path] < (Async & Scope & Abort[FileSystemException]) =
    for
      servers <- AtomicRef.init(Chunk.empty[FakeBspServer])
      core = scalaTarget("core", platform = 1, base = Present(repository / "core"))
      sbt = fakeSbt(servers, Map("workspace/buildTargets" -> buildTargets(core)))
      _ <- Console.withOut(
        Console.withIn(listModules(s"""{"workspace":"$repository"}"""))(
          serve(Chunk(repository), sbt, recording(stopped))
        )
      )
      stoppedIn <- stopped.get
    yield stoppedIn

  private val optionalString = Property(oneOf = Chunk(PropertyType("string"), PropertyType("null")))

  private val outputArguments = Map("limit" -> Property("integer"), "fullMessages" -> Property("boolean"))

  private val compileAnnotations =
    Annotations(readOnlyHint = false, destructiveHint = Present(false), idempotentHint = Present(true))

  // sbt reports real paths; macOS temp folders are symbolic links.
  private def real(path: Path)(using Frame): Path < (Async & Abort[FileSystemException]) =
    Path.runReadOnly(path.realPath)

  /** A fake sbt per connection attempt, each added to `servers`. */
  private def fakeSbt(
      servers: AtomicRef[Chunk[FakeBspServer]],
      replies: Map[String, String],
      beforeCompileReply: Chunk[String] => Chunk[(String, String)] = _ => Chunk.empty,
      holdReply: String => Unit < Async = _ => ()
  ): Workspaces.Connector = workspace =>
    for
      (clientSide, serverSide) <- WirePair.init
      server <- FakeBspServer.init(serverSide, replies, beforeCompileReply = beforeCompileReply, holdReply = holdReply)
      _ <- servers.updateAndGet(_.append(server))
      client <- BspClient.init(clientSide, workspace)
    yield client

  /** The targets of each compile request, in order. */
  private def compiledTargets(servers: AtomicRef[Chunk[FakeBspServer]])(using Frame): Chunk[Chunk[String]] < Sync =
    servers.get
      .map(Kyo.foreach(_)(_.received))
      .map:
        _.flatten
          .filter(_.method == "buildTarget/compile")
          .map(entry => Structure.decode[CompileRequest](entry.params).toMaybe.fold(Chunk.empty)(_.targets.map(_.uri)))

  /** sbt ends `base` with a slash. */
  private def scalaTarget(name: String, platform: Int, base: Maybe[Path] = Absent): String =
    val baseDirectory = base.fold("")(folder => s""""baseDirectory":"${FileUri.fromPath(folder)}/",""")
    s"""{"id":{"uri":"file:/work/#$name/Compile"},"displayName":"$name",$baseDirectory"tags":[],"languageIds":["scala"],
       |"dependencies":[],"capabilities":{},"dataKind":"scala",
       |"data":{"scalaVersion":"3.9.0","platform":$platform}}""".stripMargin

  private def buildTargets(targets: String*): String = targets.mkString("""{"targets":[""", ",", "]}")

  private def sourcesItem(module: String, folder: Path): String =
    s"""{"target":{"uri":"file:/work/#$module/Compile"},
       |"sources":[{"uri":"${FileUri.fromPath(folder)}","kind":2,"generated":false}]}""".stripMargin

  private def findSymbol(arguments: String): Chunk[String] = toolCall("find-symbol", arguments)

  private def listModules(arguments: String): Chunk[String] = toolCall("list-modules", arguments)

  private def toolCall(tool: String, arguments: String, progressToken: Maybe[String] = Absent): Chunk[String] =
    val meta = progressToken.fold("")(token => s""","_meta":{"progressToken":"$token"}""")
    val call =
      s"""{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"$tool","arguments":$arguments$meta}}"""
    Chunk(initialize, initialized, call)

  private def progressSent(output: Console.Out): Chunk[ProgressParams] =
    Chunk
      .from(output.stdOut.linesIterator.filter(_.contains("notifications/progress")).toList)
      .map: line =>
        Json.decode[ProgressNotification](line).map(_.params).getOrElse(ProgressParams("undecodable", 0, line))

  // A slower machine sends more ticks, so only their numbering is fixed.
  private def ticks(sent: Chunk[ProgressParams], token: String): Boolean =
    sent.nonEmpty && sent.zipWithIndex.forall((params, index) =>
      params.progressToken == token && params.progress == index + 1
    )

  private def secondReply(output: Console.Out): String =
    output.stdOut.linesIterator.find(_.contains(""""id":2""")).getOrElse("")
end KometaServerTest

// kyo's McpContent schema does not decode from JSON text.
final private case class ToolReply(jsonrpc: String, id: Int, result: ToolResult) derives Schema
final private case class ToolResult(content: Chunk[TextContent], isError: Boolean) derives Schema
final private case class TextContent(`type`: String, text: String) derives Schema

final private case class ToolsReply(result: ToolList) derives Schema
final private case class ToolList(tools: Chunk[ListedTool]) derives Schema
final private case class ListedTool(name: String, inputSchema: InputSchema, annotations: Annotations) derives Schema
final private case class InputSchema(properties: Map[String, Property], required: Chunk[String]) derives Schema
final private case class Property(`type`: Maybe[String] = Absent, oneOf: Chunk[PropertyType] = Chunk.empty)
    derives Schema
private object Property:
  def apply(`type`: String): Property = Property(`type` = Present(`type`))
final private case class PropertyType(`type`: String) derives Schema
final private case class Annotations(
    readOnlyHint: Boolean,
    destructiveHint: Maybe[Boolean] = Absent,
    idempotentHint: Maybe[Boolean] = Absent
) derives Schema

final private case class ProgressNotification(jsonrpc: String, method: String, params: ProgressParams) derives Schema
final private case class ProgressParams(progressToken: String, progress: Double, message: String) derives Schema

final private case class CompileRequest(targets: Chunk[BuildTargetId], originId: String) derives Schema

final private case class DescribedToolsReply(result: DescribedToolList) derives Schema
final private case class DescribedToolList(tools: Chunk[DescribedTool]) derives Schema
final private case class DescribedTool(description: String) derives Schema
