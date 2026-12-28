package kometa.server

import kometa.TestRepository.*
import kometa.domain.{ BuildFailure, FileUri }
import kometa.sbt.FakeSbtServer.Run
import kometa.sbt.domain.ConnectionFailed
import kometa.sbt.{ FakeSbtServer, ignoredOnNativeMac }
import kometa.server.domain.SbtStart
import kyo.*
import kyo.test.*
import scala.collection.View

class KometaServerTest extends Test[Any]:
  private val initialize =
    """{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"test","version":"0"}}}"""
  private val initialized = """{"jsonrpc":"2.0","method":"notifications/initialized"}"""

  private val noStart: Workspaces.Start = _ => Kyo.unit
  private val noShutdown: Workspaces.Shutdown = _ => Kyo.unit

  "answers initialize as kometa and returns when stdin closes" in:
    for
      repository <- gitRepository
      (output, _) <- Console.withOut(
        Console.withIn(Chunk(initialize))(serve(Chunk(repository)))
      )
    yield
      val lines = output.stdOut.linesIterator.toList
      val serverInfo = s""""serverInfo":{"name":"kometa","version":"${BuildInfo.version}"}"""
      assert(lines.size == 1 && lines.head.contains(serverInfo), output.toString)

  "with a lazy sbt start, starts no sbt at launch and stops none at exit" in:
    for
      first <- gitRepository
      second <- gitRepository
      started <- AtomicRef.init(Set.empty[Path])
      stopped <- AtomicRef.init(Chunk.empty[Path])
      start: Workspaces.Start = path => started.updateAndGet(_ + path).unit
      (output, _) <- Console.withOut(
        Console.withIn(Chunk(initialize))(serve(Chunk(first, second), start, recording(stopped)))
      )
      startedIn <- started.get
      stoppedIn <- stopped.get
    yield assert(
      startedIn.isEmpty && stoppedIn.isEmpty && output.stdOut.contains(""""name":"kometa""""),
      s"$startedIn\n$stoppedIn\n$output"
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

  "lists the tools with their arguments, find-symbol, inspect, get-source, search-text, find-artifact and list-modules as read-only" in:
    val input = Chunk(initialize, initialized, """{"jsonrpc":"2.0","id":2,"method":"tools/list"}""")
    for
      repository <- gitRepository
      (output, _) <- Console.withOut(Console.withIn(input)(serve(Chunk(repository))))
    yield
      val tools = Json.decode[ToolsReply](secondReply(output)).map(_.result.tools)
      val scopedSchema = InputSchema(
        Map("scope" -> Property("string")) ++
          Chunk("path", "workspace", "module", "platform").map(_ -> optionalString).toMap ++ outputArguments,
        required = Chunk("scope")
      )
      val properties = Map(
        "query" -> Property("string"),
        "kinds" -> Property("array"),
        "limit" -> Property("integer"),
        "workspaces" -> Property("array"),
        "artifact" -> optionalString
      )
      val expected = Chunk(
        ListedTool(
          name = "find-symbol",
          inputSchema = InputSchema(properties, required = Chunk("query")),
          annotations = Annotations(readOnlyHint = true)
        ),
        ListedTool(
          name = "inspect",
          inputSchema = InputSchema(
            Map(
              "name" -> Property("string"),
              "module" -> optionalString,
              "limit" -> Property("integer"),
              "workspaces" -> Property("array"),
              "artifact" -> optionalString
            ),
            required = Chunk("name")
          ),
          annotations = Annotations(readOnlyHint = true)
        ),
        ListedTool(
          name = "get-source",
          inputSchema = InputSchema(
            Map(
              "name" -> Property("string"),
              "module" -> optionalString,
              "limit" -> Property("integer"),
              "workspaces" -> Property("array"),
              "docs" -> Property("boolean"),
              "artifact" -> optionalString
            ),
            required = Chunk("name")
          ),
          annotations = Annotations(readOnlyHint = true)
        ),
        ListedTool(
          name = "search-text",
          inputSchema = InputSchema(
            Map(
              "pattern" -> Property("string"),
              "module" -> optionalString,
              "limit" -> Property("integer"),
              "workspaces" -> Property("array"),
              "artifact" -> optionalString
            ),
            required = Chunk("pattern")
          ),
          annotations = Annotations(readOnlyHint = true)
        ),
        ListedTool(
          name = "find-artifact",
          inputSchema = InputSchema(
            Map("query" -> Property("string"), "module" -> optionalString, "workspace" -> optionalString),
            required = Chunk("query")
          ),
          annotations = Annotations(readOnlyHint = true)
        ),
        ListedTool(
          name = "list-modules",
          inputSchema = InputSchema(Map("workspace" -> optionalString), required = Chunk.empty),
          annotations = Annotations(readOnlyHint = true)
        ),
        ListedTool(name = "compile", inputSchema = scopedSchema, annotations = compileAnnotations),
        ListedTool(name = "test", inputSchema = scopedSchema, annotations = compileAnnotations),
        ListedTool(
          name = "import-build",
          inputSchema = InputSchema(Map("workspace" -> optionalString), required = Chunk.empty),
          annotations = compileAnnotations
        ),
        ListedTool(
          name = "run-command",
          inputSchema = InputSchema(
            Map("workspace" -> optionalString, "command" -> Property("string")) ++ outputArguments,
            required = Chunk("command")
          ),
          annotations =
            Annotations(readOnlyHint = false, destructiveHint = Present(true), idempotentHint = Present(false))
        ),
        ListedTool(
          name = "format",
          inputSchema = InputSchema(
            Map("scope" -> Property("string"), "paths" -> Property("array"), "workspace" -> optionalString),
            required = Chunk("scope")
          ),
          annotations = compileAnnotations
        )
      )
      assert(tools == Result.succeed(expected), s"$tools\n$output")
    end for

  "server instructions and tool descriptions do not list workspaces" in:
    val input = Chunk(initialize, initialized, """{"jsonrpc":"2.0","id":2,"method":"tools/list"}""")
    for
      first <- gitRepository
      second <- gitRepository
      (output, _) <- Console.withOut(Console.withIn(input)(serve(Chunk(first, second))))
    yield
      val descriptions = Json.decode[DescribedToolsReply](secondReply(output)).map(_.result.tools.map(_.description))
      val workspaceNames = Chunk(first, second).map(path => path.name.getOrElse(path.toString))
      assert(descriptions.exists(_.nonEmpty) && !workspaceNames.exists(output.stdOut.contains), output.toString)

  private val callsWithoutWorkspace = Chunk(
    ("list-modules", "{}"),
    ("import-build", "{}"),
    ("run-command", """{"command":"help"}"""),
    ("compile", """{"scope":"module","module":"core"}"""),
    ("compile", """{"scope":"all"}"""),
    ("test", """{"scope":"module","module":"core"}"""),
    ("test", """{"scope":"all"}"""),
    ("format", """{"scope":"all"}""")
  )

  "tools use the only workspace when none is specified" in:
    for
      repository <- gitRepository.map(real)
      message = s"Could not start sbt in $repository"
      start: Workspaces.Start = path => Abort.fail(ConnectionFailed(s"Could not start sbt in $path"))
      results <- Kyo.foreach(callsWithoutWorkspace): (tool, arguments) =>
        Console
          .withOut(Console.withIn(toolCall(tool, arguments))(serve(Chunk(repository), start)))
          .map: (output, _) =>
            val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
            val expected = ToolResult(Chunk(TextContent("text", message)), isError = true)
            (tool, result, result == Result.succeed(expected))
    yield assert(results.forall((_, _, matches) => matches), results.toString)

  "tools list workspace names when there are several and none is specified" in:
    for
      first <- gitRepository
      second <- gitRepository
      listing = s"Workspaces: ${first.name.getOrElse("")}, ${second.name.getOrElse("")}."
      results <- Kyo.foreach(callsWithoutWorkspace): (tool, arguments) =>
        Console
          .withOut(Console.withIn(toolCall(tool, arguments))(serve(Chunk(first, second))))
          .map: (output, _) =>
            val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
            val expected = ToolResult(Chunk(TextContent("text", s"Workspace is required. $listing")), isError = true)
            (tool, result, result == Result.succeed(expected))
    yield assert(results.forall((_, _, matches) => matches), results.toString)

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

  "with a cache DB that isn't a database, starts and finds workspace definitions, saying dependencies are unavailable" in:
    for
      repository <- gitRepository
      _ <- write(repository, "src/Alpha.scala", text = "object Alpha:\n  def beta(x: Int): Int = x\n")
      cacheFolder <- UnusableCache.init
      (output, _) <- Console.withOut(
        Console.withIn(findSymbol("""{"query":"beta"}"""))(serveCaching(Chunk(repository), cacheFolder))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val text = result.map(_.content.map(_.text).mkString).getOrElse("")
      val database = DependencyIndex.database(cacheFolder).toString
      assert(result.exists(!_.isError) && text.contains("Alpha.beta"), s"$result\n$output")
      assert(text.contains(database) && text.contains("Delete it"), text)

  "inspect answers from sources before the build loads" in:
    for
      repository <- gitRepository
      _ <- write(repository, "src/Alpha.scala", text = "object Alpha:\n  def beta(x: Int): Int = x\n")
      (output, _) <- Console.withOut(
        Console.withIn(toolCall("inspect", """{"name":"Alpha"}"""))(serve(Chunk(repository)))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val path = s"$repository/src/Alpha.scala"
      val expected = ToolResult(
        Chunk(
          TextContent(
            "text",
            s"""Alpha from sources: the build's classpaths aren't loaded yet. Missing: inherited members and inferred types. Compile the module holding $path, then call inspect again.
               |object Alpha  // $path:1
               |  Members:
               |    def beta(x: Int): Int  // line 2""".stripMargin
          )
        ),
        isError = false
      )
      assert(result == Result.succeed(expected), s"$result\n$output")

  "get-source shows a workspace definition's lines" in:
    for
      repository <- gitRepository
      _ <- write(repository, "src/Alpha.scala", text = "object Alpha:\n  def beta(x: Int): Int =\n    x\n")
      (output, _) <- Console.withOut(
        Console.withIn(toolCall("get-source", """{"name":"Alpha.beta"}"""))(serve(Chunk(repository)))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected = ToolResult(
        Chunk(TextContent("text", s"$repository/src/Alpha.scala:2-3\ndef beta(x: Int): Int =\n  x")),
        isError = false
      )
      assert(result == Result.succeed(expected), s"$result\n$output")

  "find-symbol, inspect, get-source and search-text answer an artifact with workspaces with an error" in:
    val calls = Chunk(
      ("find-symbol", """{"query":"IO","artifact":"org.typelevel::cats-core","workspaces":["kometa"]}"""),
      ("inspect", """{"name":"IO","artifact":"org.typelevel::cats-core","workspaces":["kometa"]}"""),
      ("get-source", """{"name":"IO","artifact":"org.typelevel::cats-core","workspaces":["kometa"]}"""),
      ("search-text", """{"pattern":"IO","artifact":"org.typelevel::cats-core","workspaces":["kometa"]}""")
    )
    for
      repository <- gitRepository
      results <- Kyo.foreach(calls): (tool, arguments) =>
        Console
          .withOut(Console.withIn(toolCall(tool, arguments))(serve(Chunk(repository))))
          .map((output, _) => Json.decode[ToolReply](secondReply(output)).map(_.result))
    yield
      val expected =
        ToolResult(Chunk(TextContent("text", "artifact can't be combined with workspaces.")), isError = true)
      assert(results.forall(_ == Result.succeed(expected)), results.toString)

  "find-artifact answers a rejected query with an error" in:
    for
      repository <- gitRepository
      (output, _) <- Console.withOut(
        Console.withIn(toolCall("find-artifact", """{"query":"org.typelevel:::cats-core"}"""))(serve(Chunk(repository)))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      assert(
        result.exists(reply =>
          reply.isError && reply.content.exists(_.text.startsWith("Bad query: org.typelevel:::cats-core."))
        ),
        s"$result\n$output"
      )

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
      cacheFolder <- Path.run(Path.tempDir("kometa-cache"))
      (output, _) <- Console.withOut(
        Console.withIn(findSymbol("""{"query":"beta"}"""))(
          Scope.run(
            KometaServer.serveStdio(Chunk(folder), SbtStart.OnFirstCall, noStart, noShutdown, cacheFolder)
          )
        )
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val failed = result.exists: toolResult =>
        val text = toolResult.content.map(_.text).mkString
        toolResult.isError && text.startsWith(s"Skipped ${folder.name.getOrElse("")}: git ls-files failed in $folder: ")
      assert(failed, s"$result\n$output")

  "list-modules lists the named workspace's modules from its sbt".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(real)
      _ <- fakeSbt(repository, Chunk(scalaTarget("core", platform = 1)))
      arguments = s"""{"workspace":"${repository.name.getOrElse("")}"}"""
      (output, _) <- Console.withOut(
        Console.withIn(listModules(arguments))(serve(Chunk(repository)))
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
    for
      repository <- gitRepository.map(real)
      (output, _) <- Console.withOut(
        Console.withIn(listModules(s"""{"workspace":"$repository"}"""))(serve(Chunk(repository), failingStart))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected =
        ToolResult(Chunk(TextContent("text", "build.sbt:3: error: not found: value foo")), isError = true)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "compile compiles the module holding the file, given a path relative to the working folder".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(real)
      _ <- write(repository, "core/src/A.scala")
      cwd <- Path.cwd.map(real)
      relative = (Chunk.fill(cwd.parts.size)("..") ++ (repository / "core/src/A.scala").parts).mkString("/")
      sources = s"""{"items":[${sourcesItem("core", repository / "core/src")},
                   |${sourcesItem("other", repository / "other/src")}]}""".stripMargin
      _ <- fakeSbt(
        repository,
        Chunk(scalaTarget("core", platform = 1), scalaTarget("other", platform = 1)),
        sourcesCommand("core", "other") -> FakeSbtServer.answer(sources),
        compileCommand("core") -> status(1)
      )
      (output, _) <- Console.withOut(
        Console.withIn(toolCall("compile", s"""{"scope":"file","path":"$relative"}"""))(serve(Chunk(repository)))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected = ToolResult(Chunk(TextContent("text", "Compiled: 0 errors, 0 warnings")), isError = false)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "compile answers a file outside every workspace with the workspace names" in:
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
        s"$outside/A.scala is outside every workspace. Workspaces: ${repository.name.getOrElse("")}."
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

  "compile with a platform compiles that platform's module of a file shared across platforms".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(real)
      _ <- write(repository, "core/shared/src/A.scala")
      core = sourcesItem("core", repository / "core/shared/src")
      coreJs = sourcesItem("coreJS", repository / "core/shared/src")
      _ <- fakeSbt(
        repository,
        Chunk(scalaTarget("core", platform = 1), scalaTarget("coreJS", platform = 1)),
        sourcesCommand("core", "coreJS") -> FakeSbtServer.answer(s"""{"items":[$core,$coreJs]}"""),
        sourcesCommand("coreJS") -> FakeSbtServer.answer(s"""{"items":[$coreJs]}"""),
        compileCommand("coreJS") -> status(1)
      )
      call = toolCall("compile", s"""{"scope":"file","path":"$repository/core/shared/src/A.scala","platform":"JS"}""")
      (output, _) <- Console.withOut(Console.withIn(call)(serve(Chunk(repository))))
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected = ToolResult(Chunk(TextContent("text", "Compiled: 0 errors, 0 warnings")), isError = false)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "compile with a platform answers a file in no module of that platform with an error".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(real)
      _ <- write(repository, "core/shared/src/A.scala")
      _ <- fakeSbt(
        repository,
        Chunk(scalaTarget("core", platform = 1), scalaTarget("coreJS", platform = 1)),
        sourcesCommand("coreJS") -> FakeSbtServer.answer("""{"items":[]}""")
      )
      file = repository / "core/shared/src/A.scala"
      call = toolCall("compile", s"""{"scope":"file","path":"$file","platform":"js"}""")
      (output, _) <- Console.withOut(Console.withIn(call)(serve(Chunk(repository))))
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val message = s"$file is in no JS module of ${repository.name.getOrElse("")}."
      val expected = ToolResult(Chunk(TextContent("text", message)), isError = true)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "compile compiles the named module and shows up to limit errors sbt published".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(real)
      _ <- fakeSbt(
        repository,
        Chunk(scalaTarget("core", platform = 1), scalaTarget("other", platform = 1)),
        compileCommand("core") -> status(2, publishDiagnostics("A.scala", "boom", "bang"))
      )
      arguments = s"""{"scope":"module","workspace":"${repository.name.getOrElse("")}","module":"core","limit":1}"""
      (output, _) <- Console.withOut(
        Console.withIn(toolCall("compile", arguments))(serve(Chunk(repository)))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val text =
        "Compilation failed: 2 errors, 0 warnings (showing 1 error)\n/work/core/src/main/scala/A.scala:2:3: error: boom"
      val expected = ToolResult(Chunk(TextContent("text", text)), isError = false)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "compile compiles every module of the platform given".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(real)
      _ <- fakeSbt(
        repository,
        Chunk(scalaTarget("core", platform = 1), scalaTarget("coreJS", platform = 2)),
        compileCommand("coreJS") -> status(1)
      )
      arguments = s"""{"scope":"all","workspace":"$repository","platform":"JS"}"""
      (output, _) <- Console.withOut(
        Console.withIn(toolCall("compile", arguments))(serve(Chunk(repository)))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected = ToolResult(Chunk(TextContent("text", "Compiled: 0 errors, 0 warnings")), isError = false)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "compile answers the sbt build with import-build, compiling nothing".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(real)
      sbtBuild = """{"id":{"uri":"file:/work/#work-build"},"displayName":"work-build","tags":[],"languageIds":["scala"],
                   |"dependencies":[],"capabilities":{},"dataKind":"sbt",
                   |"data":{"scalaBuildTarget":{"scalaVersion":"2.12.21","platform":1}}}""".stripMargin
      _ <- fakeSbt(repository, Chunk(scalaTarget("core", platform = 1), sbtBuild))
      arguments = s"""{"scope":"module","workspace":"${repository.name.getOrElse("")}","module":"work-build"}"""
      (output, _) <- Console.withOut(Console.withIn(toolCall("compile", arguments))(serve(Chunk(repository))))
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val message = "work-build is the sbt build; import-build compiles it."
      val expected = ToolResult(Chunk(TextContent("text", message)), isError = true)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "test compiles the named test module, runs all its tests, and shows sbt's errors".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(real)
      logs = Chunk(
        logMessage(messageType = 1, "alpha failed: boom"),
        logMessage(messageType = 3, "+ beta passes"),
        logMessage(messageType = 1, "Failed: Total 2, Failed 1, Errors 0, Passed 1")
      )
      _ <- fakeSbt(
        repository,
        Chunk(scalaTarget("core", platform = 1), scalaTarget("core-test", platform = 1, isTest = true)),
        compileCommand("core-test") -> status(1),
        testCommand("core-test" -> Chunk("*")) -> status(2, logs*)
      )
      arguments = s"""{"scope":"module","workspace":"$repository","module":"core-test"}"""
      (output, _) <- Console.withOut(Console.withIn(toolCall("test", arguments))(serve(Chunk(repository))))
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val text = "Tests failed: 1 error logged\nalpha failed: boom"
      val expected = ToolResult(Chunk(TextContent("text", text)), isError = false)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "test runs the classes and objects the file defines, in its test module".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(real)
      _ <- write(
        repository,
        "core/src/test/AlphaTest.scala",
        text = "package a\n\nclass AlphaTest\nobject Helper\ntrait Shared\n"
      )
      sources = s"""{"items":[${sourcesItem("core", repository / "core/src/main")},
                   |${sourcesItem("core-test", repository / "core/src/test")}]}""".stripMargin
      _ <- fakeSbt(
        repository,
        Chunk(scalaTarget("core", platform = 1), scalaTarget("core-test", platform = 1, isTest = true)),
        sourcesCommand("core", "core-test") -> FakeSbtServer.answer(sources),
        compileCommand("core-test") -> status(1),
        testCommand("core-test" -> Chunk("a.AlphaTest", "a.Helper")) -> status(1)
      )
      arguments = s"""{"scope":"file","path":"$repository/core/src/test/AlphaTest.scala"}"""
      (output, _) <- Console.withOut(Console.withIn(toolCall("test", arguments))(serve(Chunk(repository))))
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected = ToolResult(Chunk(TextContent("text", "Tests passed")), isError = false)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "test answers a file outside test modules with an error, running nothing".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(real)
      _ <- write(repository, "core/src/main/A.scala")
      sources = s"""{"items":[${sourcesItem("core", repository / "core/src/main")}]}"""
      _ <- fakeSbt(
        repository,
        Chunk(scalaTarget("core", platform = 1)),
        sourcesCommand("core") -> FakeSbtServer.answer(sources)
      )
      file = repository / "core/src/main/A.scala"
      (output, _) <- Console.withOut(
        Console.withIn(toolCall("test", s"""{"scope":"file","path":"$file"}"""))(serve(Chunk(repository)))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected = ToolResult(Chunk(TextContent("text", s"$file is in core, not a test module.")), isError = true)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "test answers a module that isn't a test module with the test modules".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(real)
      targets = Chunk(
        scalaTarget("core", platform = 1),
        scalaTarget("other-test", platform = 1, isTest = true),
        scalaTarget("core-test", platform = 1, isTest = true)
      )
      _ <- fakeSbt(repository, targets)
      arguments = s"""{"scope":"module","workspace":"$repository","module":"core"}"""
      (output, _) <- Console.withOut(Console.withIn(toolCall("test", arguments))(serve(Chunk(repository))))
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val message = "core is not a test module. Test modules: core-test, other-test."
      val expected = ToolResult(Chunk(TextContent("text", message)), isError = true)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "test of every module runs only the test modules of the platform given".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(real)
      targets = Chunk(
        scalaTarget("coreJS", platform = 2),
        scalaTarget("core-test", platform = 1, isTest = true),
        scalaTarget("coreJS-test", platform = 2, isTest = true)
      )
      _ <- fakeSbt(
        repository,
        targets,
        compileCommand("coreJS-test") -> status(1),
        testCommand("coreJS-test" -> Chunk("*")) -> status(1)
      )
      arguments = s"""{"scope":"all","workspace":"$repository","platform":"JS"}"""
      (output, _) <- Console.withOut(Console.withIn(toolCall("test", arguments))(serve(Chunk(repository))))
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected = ToolResult(Chunk(TextContent("text", "Tests passed")), isError = false)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "test answers a failed compile with the compile reply and runs no tests".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(real)
      // No test command is served.
      _ <- fakeSbt(
        repository,
        Chunk(scalaTarget("core", platform = 1, isTest = true)),
        compileCommand("core") -> status(2, publishDiagnostics("A.scala", "boom"))
      )
      arguments = s"""{"scope":"module","workspace":"$repository","module":"core"}"""
      (output, _) <- Console.withOut(Console.withIn(toolCall("test", arguments))(serve(Chunk(repository))))
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val text = "Compilation failed: 1 error, 0 warnings\n/work/core/src/main/scala/A.scala:2:3: error: boom"
      val expected = ToolResult(Chunk(TextContent("text", text)), isError = false)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "test shows each failed test from the reports of the classes sbt listed, under either file name".ignoredOnNativeMac in:
    val alpha = junitReport(
      "a.AlphaTest",
      s"""<testcase classname="a.AlphaTest" name="passes"/>
         |<testcase classname="a.AlphaTest" name="fails">
         |<failure message="one is not two" type="java.lang.AssertionError">sbt.internal.worker1.PersistedException: java.lang.AssertionError: [91mone is not two[0m
         |\tat a.AlphaTest.fails(AlphaTest.scala:7)
         |</failure>
         |</testcase>""".stripMargin
    )
    val beta = junitReport(
      "a.BetaTest",
      """<testcase classname="a.BetaTest" name="crashes"><error message="boom" type="java.lang.Error"/></testcase>"""
    )
    for
      repository <- gitRepository.map(real)
      _ <- writeReport(repository, "core/target/test-reports/TEST-a.AlphaTest.xml", alpha, fromRun = true)
      _ <- writeReport(repository, "core/target/test-reports/a.BetaTest.xml", beta, fromRun = true)
      _ <- coreTestSbt(
        repository,
        logMessage(messageType = 1, "failed: total 3, failed 1, errors 1, passed 1, cached 0"),
        logMessage(messageType = 1, "failed tests:"),
        logMessage(messageType = 1, "        a.AlphaTest"),
        logMessage(messageType = 1, "error during tests:"),
        logMessage(messageType = 1, "        a.BetaTest")
      )
      arguments = s"""{"scope":"module","workspace":"$repository","module":"core-test"}"""
      (output, _) <- Console.withOut(Console.withIn(toolCall("test", arguments))(serve(Chunk(repository))))
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val text =
        """Tests failed: 2 failed tests
          |a.AlphaTest > fails: java.lang.AssertionError: one is not two
          |a.BetaTest > crashes: boom""".stripMargin
      val expected = ToolResult(Chunk(TextContent("text", text)), isError = false)
      assert(result == Result.succeed(expected), s"$result\n$output")
    end for

  "test shows sbt's log when a class sbt listed has no report".ignoredOnNativeMac in:
    val alpha = junitReport(
      "a.AlphaTest",
      """<testcase classname="a.AlphaTest" name="fails"><failure message="one is not two"/></testcase>"""
    )
    for
      repository <- gitRepository.map(real)
      _ <- writeReport(repository, "core/target/test-reports/TEST-a.AlphaTest.xml", alpha, fromRun = true)
      _ <- coreTestSbt(
        repository,
        logMessage(messageType = 1, "Failed: Total 3, Failed 2, Errors 0, Passed 1"),
        logMessage(messageType = 1, "Failed tests:"),
        logMessage(messageType = 1, "\\ta.AlphaTest\\n\\ta.BetaTest")
      )
      arguments = s"""{"scope":"module","workspace":"$repository","module":"core-test"}"""
      (output, _) <- Console.withOut(Console.withIn(toolCall("test", arguments))(serve(Chunk(repository))))
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val text = "Tests failed: 2 errors logged\nFailed tests:\n" +
        "\ta.AlphaTest\n\ta.BetaTest"
      val expected = ToolResult(Chunk(TextContent("text", text)), isError = false)
      assert(result == Result.succeed(expected), s"$result\n$output")
    end for

  "test skips reports from before the run".ignoredOnNativeMac in:
    val fresh = junitReport(
      "a.AlphaTest",
      """<testcase classname="a.AlphaTest" name="fails"><failure message="one is not two"/></testcase>"""
    )
    val stale = junitReport(
      "a.AlphaTest",
      """<testcase classname="a.AlphaTest" name="failed before"><failure message="old"/></testcase>"""
    )
    for
      repository <- gitRepository.map(real)
      _ <- writeReport(repository, "core/target/test-reports/TEST-a.AlphaTest.xml", fresh, fromRun = true)
      _ <- writeReport(repository, "core/target/test-reports/a.AlphaTest.xml", stale, fromRun = false)
      _ <- coreTestSbt(
        repository,
        logMessage(messageType = 1, "Failed: Total 1, Failed 1, Errors 0, Passed 0"),
        logMessage(messageType = 1, "Failed tests:"),
        logMessage(messageType = 1, "\\ta.AlphaTest")
      )
      arguments = s"""{"scope":"module","workspace":"$repository","module":"core-test"}"""
      (output, _) <- Console.withOut(Console.withIn(toolCall("test", arguments))(serve(Chunk(repository))))
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val text = "Tests failed: 1 failed test\n" +
        "a.AlphaTest > fails: one is not two"
      val expected = ToolResult(Chunk(TextContent("text", text)), isError = false)
      assert(result == Result.succeed(expected), s"$result\n$output")
    end for

  "test of every module shows each module's failures once when sbt lists the class in each".ignoredOnNativeMac in:
    def failing(message: String): String = junitReport(
      "a.AlphaTest",
      s"""<testcase classname="a.AlphaTest" name="fails"><failure message="$message"/></testcase>"""
    )
    for
      repository <- gitRepository.map(real)
      _ <- writeReport(repository, "core/jvm/target/test-reports/TEST-a.AlphaTest.xml", failing("jvm"), fromRun = true)
      _ <- writeReport(repository, "core/js/target/test-reports/TEST-a.AlphaTest.xml", failing("js"), fromRun = true)
      targets = Chunk(
        scalaTarget("core-test", platform = 1, isTest = true),
        scalaTarget("coreJS-test", platform = 2, isTest = true)
      )
      folders = outputPaths(
        "core-test" -> repository / "core/jvm/target",
        "coreJS-test" -> repository / "core/js/target"
      )
      logs = Chunk(
        logMessage(messageType = 1, "Failed tests:"),
        logMessage(messageType = 1, "\\ta.AlphaTest"),
        logMessage(messageType = 1, "Failed tests:"),
        logMessage(messageType = 1, "\\ta.AlphaTest")
      )
      _ <- fakeSbt(
        repository,
        targets,
        compileCommand("core-test", "coreJS-test") -> status(1),
        outputPathsCommand("core-test", "coreJS-test") -> FakeSbtServer.answer(folders),
        testCommand("core-test" -> Chunk("*"), "coreJS-test" -> Chunk("*")) -> status(2, logs*)
      )
      arguments = s"""{"scope":"all","workspace":"$repository"}"""
      (output, _) <- Console.withOut(Console.withIn(toolCall("test", arguments))(serve(Chunk(repository))))
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val text = "Tests failed: 2 failed tests\na.AlphaTest > fails: jvm\na.AlphaTest > fails: js"
      val expected = ToolResult(Chunk(TextContent("text", text)), isError = false)
      assert(result == Result.succeed(expected), s"$result\n$output")
    end for

  "test answers a request sbt rejects with sbt's message, without kyo's prefix".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(real)
      _ <- fakeSbt(
        repository,
        Chunk(scalaTarget("core-test", platform = 1, isTest = true)),
        compileCommand("core-test") -> status(1),
        testCommand("core-test" -> Chunk("*")) -> Run(Chunk.empty, Left(-32603 -> "(core-test / Test / testOnly) boom"))
      )
      arguments = s"""{"scope":"module","workspace":"$repository","module":"core-test"}"""
      (output, _) <- Console.withOut(Console.withIn(toolCall("test", arguments))(serve(Chunk(repository))))
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected =
        ToolResult(Chunk(TextContent("text", "Tests failed\n(core-test / Test / testOnly) boom")), isError = false)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "test of a file answers No tests ran when its classes' reports are all older than the run".ignoredOnNativeMac in:
    testAlphaFile(reportFromRun = false).map: (result, output) =>
      val expected = ToolResult(Chunk(TextContent("text", "No tests ran")), isError = false)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "test of a file answers Tests passed when sbt wrote one of its classes' reports during the run".ignoredOnNativeMac in:
    testAlphaFile(reportFromRun = true).map: (result, output) =>
      val expected = ToolResult(Chunk(TextContent("text", "Tests passed")), isError = false)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "import-build on a workspace whose sbt isn't running only starts it".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(real)
      socket = repository / "sock"
      // No bspReload is served.
      _ <- FakeSbtServer.serve(socket, sbtCommands(Chunk.empty))
      starts <- AtomicInt.init
      start: Workspaces.Start = path => starts.incrementAndGet.andThen(booting(socket)(path))
      arguments = s"""{"workspace":"${repository.name.getOrElse("")}"}"""
      (output, _) <- Console.withOut(
        Console.withIn(toolCall("import-build", arguments))(serve(Chunk(repository), start))
      )
      startCount <- starts.get
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val text = s"Loaded the sbt build of ${repository.name.getOrElse("")}."
      val expected = ToolResult(Chunk(TextContent("text", text)), isError = false)
      assert(result == Result.succeed(expected) && startCount == 1, s"$result\n$startCount\n$output")

  "import-build answers sbt's error when the build fails to load" in:
    for
      repository <- gitRepository.map(real)
      (output, _) <- Console.withOut(
        Console.withIn(toolCall("import-build", s"""{"workspace":"$repository"}"""))(
          serve(Chunk(repository), failingStart)
        )
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected =
        ToolResult(Chunk(TextContent("text", "build.sbt:3: error: not found: value foo")), isError = true)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "run-command runs the command line in the named workspace and shows its outcome".ignoredOnNativeMac in:
    val done = """{"status":"Done","channelName":"network-3","execId":"kometa-2","exitCode":0}"""
    for
      repository <- gitRepository.map(real)
      _ <- fakeSbt(
        repository,
        Chunk(scalaTarget("core", platform = 1)),
        "core/doc; core/package" -> Run(Chunk(logMessage(messageType = 1, "Own error")), Right(done))
      )
      arguments = s"""{"workspace":"${repository.name.getOrElse("")}","command":"core/doc; core/package"}"""
      (output, _) <- Console.withOut(Console.withIn(toolCall("run-command", arguments))(serve(Chunk(repository))))
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val text = "Command finished: 1 error, 0 warnings\nerror: Own error"
      val expected = ToolResult(Chunk(TextContent("text", text)), isError = false)
      assert(result == Result.succeed(expected), s"$result\n$output")

  "run-command refuses reload, pointing at import-build, without starting sbt" in:
    for
      repository <- gitRepository.map(real)
      starts <- AtomicInt.init
      start: Workspaces.Start = _ => starts.incrementAndGet.unit
      arguments = s"""{"workspace":"$repository","command":"clean; reload"}"""
      (output, _) <- Console.withOut(
        Console.withIn(toolCall("run-command", arguments))(serve(Chunk(repository), start))
      )
      startCount <- starts.get
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected = ToolResult(Chunk(TextContent("text", "reload: use import-build instead.")), isError = true)
      assert(result == Result.succeed(expected) && startCount == 0, s"$result\n$startCount\n$output")

  "run-command cancelled by the client cancels the command in sbt before the server returns".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(real)
      arrived <- Latch.init(1)
      cancelled <- Latch.init(1)
      _ <- fakeSbt(
        repository,
        Chunk(scalaTarget("core", platform = 1)),
        "core/ask" -> Run(
          Chunk.empty,
          Left(-32603 -> "Task cancelled"),
          arrived = arrived.release,
          untilCancelled = true,
          // A slow cancellation, still running when stdin ends.
          onCancel = Async.sleep(100.millis).andThen(cancelled.release)
        )
      )
      call = toolCall("run-command", s"""{"workspace":"$repository","command":"core/ask"}""")
      cancel = """{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":2}}"""
      _ <- Console.withOut(Console.withIn(thenOnce(call, arrived, cancel))(serve(Chunk(repository))))
      notArrived <- arrived.pending
      notCancelled <- cancelled.pending
    yield assert(notArrived == 0 && notCancelled == 0, s"arrived: ${notArrived == 0}, cancelled: ${notCancelled == 0}")

  "format formats each workspace's files in one sbt run of its own and lists those that changed".ignoredOnNativeMac in:
    for
      first <- gitRepository.map(real)
      second <- gitRepository.map(real)
      _ <- write(first, "core/src/A.scala")
      _ <- write(second, "core/src/B.scala")
      _ <- write(second, "core/src/C.scala")
      // Later than the time read before the run, which counts milliseconds.
      reformat = Async
        .sleep(10.millis)
        .andThen(Abort.run[FileSystemException](write(first, "core/src/A.scala", text = "object A\n")).unit)
      _ <- formattingSbt(first, Chunk(first / "core/src/A.scala"), beforeReply = reformat)
      _ <- formattingSbt(second, Chunk(second / "core/src/B.scala", second / "core/src/C.scala"))
      paths = Chunk(first / "core/src/A.scala", second / "core/src/B.scala", second / "core/src/C.scala")
      arguments = paths.map(path => s"\"$path\"").mkString("""{"scope":"files","paths":[""", ",", "]}")
      (output, _) <- Console.withOut(Console.withIn(toolCall("format", arguments))(serve(Chunk(first, second))))
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val text = s"Changed 1 file; re-read before editing:\n$first/core/src/A.scala"
      assert(
        result == Result.succeed(ToolResult(Chunk(TextContent("text", text)), isError = false)),
        s"$result\n$output"
      )

  "format answers missing paths with an error, without starting sbt" in:
    for
      repository <- gitRepository.map(real)
      _ <- write(repository, "A.scala")
      starts <- AtomicInt.init
      start: Workspaces.Start = _ => starts.incrementAndGet.unit
      arguments = s"""{"scope":"files","paths":["$repository/A.scala","$repository/B.scala","$repository/C.scala"]}"""
      (output, _) <- Console.withOut(Console.withIn(toolCall("format", arguments))(serve(Chunk(repository), start)))
      startCount <- starts.get
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val text = s"$repository/B.scala: no such file\n$repository/C.scala: no such file"
      val expected = ToolResult(Chunk(TextContent("text", text)), isError = true)
      assert(result == Result.succeed(expected) && startCount == 0, s"$result\n$startCount\n$output")

  "format of a workspace whose sbt rejects scalafmt names the plugin to add".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(real)
      // Based in the workspace: Kometa refuses an sbt serving another folder.
      build = FileUri.fromPath(repository)
      root = s"""{"id":{"uri":"$build/#root/Compile"},"displayName":"root","baseDirectory":"$build/","tags":[],
                 |"dataKind":"scala","data":{"scalaVersion":"3.9.0","platform":1}}""".stripMargin
      _ <- fakeSbt(repository, Chunk(root))
      arguments = s"""{"scope":"all","workspace":"$repository"}"""
      (output, _) <- Console.withOut(Console.withIn(toolCall("format", arguments))(serve(Chunk(repository))))
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val text = s"${repository.name.getOrElse("")} lacks sbt-scalafmt: add " +
        """addSbtPlugin("org.scalameta" % "sbt-scalafmt" % ...) to project/plugins.sbt."""
      assert(
        result == Result.succeed(ToolResult(Chunk(TextContent("text", text)), isError = false)),
        s"$result\n$output"
      )

  "list-modules reports loading the build while sbt boots, under the client's progress token".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(real)
      socket = repository / "sock"
      _ <- FakeSbtServer.serve(socket, sbtCommands(Chunk(scalaTarget("core", platform = 1))))
      slowStart: Workspaces.Start = path => Async.sleep(1500.millis).andThen(booting(socket)(path))
      call = toolCall("list-modules", s"""{"workspace":"$repository"}""", progressToken = Present("boot"))
      (output, _) <- Console.withOut(Console.withIn(call)(serve(Chunk(repository), slowStart)))
    yield
      val sent = progressSent(output)
      val loading = s"Loading the sbt build of ${repository.name.getOrElse("")}"
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      assert(ticks(sent, "boot") && sent.forall(_.message == loading) && result.exists(!_.isError), output.toString)

  "compile reports sbt's compile progress".ignoredOnNativeMac in:
    val taskStart =
      "build/taskStart" ->
        """{"taskId":{"id":"7","parents":[]},"eventTime":1,"message":"Compiling core",
          |"dataKind":"compile-task","data":{"target":{"uri":"file:/work/#core/Compile"}}}""".stripMargin
    for
      repository <- gitRepository.map(real)
      _ <- fakeSbt(
        repository,
        Chunk(scalaTarget("core", platform = 1)),
        compileCommand("core") -> Run(Chunk(taskStart), Right("""{"statusCode":1}"""), hold = 1500.millis)
      )
      arguments = s"""{"scope":"module","workspace":"$repository","module":"core"}"""
      call = toolCall("compile", arguments, progressToken = Present("compile"))
      (output, _) <- Console.withOut(Console.withIn(call)(serve(Chunk(repository))))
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
      cacheFolder <- Path.run(Path.tempDir("kometa-cache"))
      _ <- Console.withOut(
        Console.withIn(Chunk.empty[String])(
          KometaServer.serve(
            Chunk(first, second),
            SbtStart.OnFirstCall,
            noStart,
            noShutdown,
            logFolder,
            cacheFolder
          )
        )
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

  "at exit, stops the sbt it booted and deletes its client file" in:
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
      stoppedIn.isEmpty && clients == Chunk(other) && !status.contains(".local"),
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

  "refuses an sbt serving another folder, and leaves it running at exit".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(real)
      original = Path("/elsewhere/original")
      targets = Chunk(
        scalaTarget("root", platform = 1, base = Present(original)),
        scalaTarget("core", platform = 1, base = Present(original / "core"))
      )
      _ <- fakeSbt(repository, targets)
      stopped <- AtomicRef.init(Chunk.empty[Path])
      (output, _) <- Console.withOut(
        Console.withIn(listModules(s"""{"workspace":"$repository"}"""))(
          serve(Chunk(repository), shutdown = recording(stopped))
        )
      )
      stoppedIn <- stopped.get
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val message = s"The running sbt serves $original, not $repository. " +
        s"Delete $repository/project/target/active.json, which points at it, then run import-build."
      val expected = ToolResult(Chunk(TextContent("text", message)), isError = true)
      assert(result == Result.succeed(expected) && stoppedIn.isEmpty, s"$result\n$stoppedIn\n$output")

  /** `test` on a file defining `a.AlphaTest`, whose report is from this run or an older one. */
  private def testAlphaFile(reportFromRun: Boolean)(using
      Frame
  ): (Result[DecodeException, ToolResult], Console.Out) < (Async & Scope & Abort[Any]) =
    val report = "core/target/test-reports/TEST-a.AlphaTest.xml"
    for
      repository <- gitRepository.map(real)
      _ <- write(repository, "core/src/test/AlphaTest.scala", text = "package a\n\nclass AlphaTest\n")
      _ <- writeReport(
        repository,
        report,
        junitReport("a.AlphaTest", """<testcase classname="a.AlphaTest" name="passes"/>"""),
        fromRun = reportFromRun
      )
      sources = s"""{"items":[${sourcesItem("core-test", repository / "core/src/test")}]}"""
      _ <- fakeSbt(
        repository,
        Chunk(scalaTarget("core-test", platform = 1, isTest = true)),
        sourcesCommand("core-test") -> FakeSbtServer.answer(sources),
        compileCommand("core-test") -> status(1),
        outputPathsCommand("core-test") -> FakeSbtServer.answer(outputPaths("core-test" -> repository / "core/target")),
        testCommand("core-test" -> Chunk("a.AlphaTest")) -> status(1)
      )
      arguments = s"""{"scope":"file","path":"$repository/core/src/test/AlphaTest.scala"}"""
      (output, _) <- Console.withOut(Console.withIn(toolCall("test", arguments))(serve(Chunk(repository))))
    yield (Json.decode[ToolReply](secondReply(output)).map(_.result), output)
    end for
  end testAlphaFile

  /** Writes `text` to `file`, dated during the run or before it. */
  private def writeReport(repository: Path, file: String, text: String, fromRun: Boolean)(using
      Frame
  ): Unit < (Sync & Abort[FileSystemException]) =
    for
      _ <- write(repository, file, text = text)
      now <- Clock.now
      // An hour ahead stands in for a report sbt writes during the run.
      modified = if fromRun then now + 1.hour else now - 1.hour
      _ <- Path.run((repository / file).setLastModified(modified.toDuration.toMillis))
    yield ()

  // Logs and caches in fresh folders, not the user's; sbt starts on the first call.
  private def serve(
      workspaces: Chunk[Path],
      start: Workspaces.Start = noStart,
      shutdown: Workspaces.Shutdown = noShutdown
  )(using Frame): Unit < (Async & Scope & Abort[FileSystemException]) =
    Path.run(Path.tempDir("kometa-cache")).map(serveCaching(workspaces, _, start, shutdown))

  /** Like `serve`, caching in `cacheFolder`. */
  private def serveCaching(
      workspaces: Chunk[Path],
      cacheFolder: Path,
      start: Workspaces.Start = noStart,
      shutdown: Workspaces.Shutdown = noShutdown
  )(using Frame): Unit < (Async & Scope & Abort[FileSystemException]) =
    Path
      .run(Path.tempDir("kometa-logs"))
      .map(KometaServer.serve(workspaces, SbtStart.OnFirstCall, start, shutdown, _, cacheFolder))

  private val failingStart: Workspaces.Start =
    _ => Abort.fail(ConnectionFailed("build.sbt:3: error: not found: value foo"))

  /** Points active.json at `socket`, as a booting sbt does. */
  private def booting(socket: Path): Workspaces.Start = workspace =>
    Abort.recover[BuildFailure](failure => Abort.fail(ConnectionFailed(failure.message)))(
      FakeSbtServer.activeJson(workspace, socket)
    )

  private def recording(stopped: AtomicRef[Chunk[Path]]): Workspaces.Shutdown =
    path => stopped.updateAndGet(_.append(path)).unit

  /** Boots sbt and serves one `list-modules` on `repository`, then returns the workspaces `shutdown` ran in. */
  private def exitAfterListModules(repository: Path, stopped: AtomicRef[Chunk[Path]])(using
      Frame
  ): Chunk[Path] < (Async & Scope & Abort[FileSystemException]) =
    // A booting sbt writes active.json; no sbt answers this one, which leaves the exit as it is.
    val booting: Workspaces.Start = workspace =>
      Abort.recover[FileSystemException](error => Abort.fail(ConnectionFailed(error.getMessage)))(
        write(workspace, "project/target/active.json", text = "{}")
      )
    Console
      .withOut(
        Console.withIn(listModules(s"""{"workspace":"$repository"}"""))(
          serve(Chunk(repository), booting, recording(stopped))
        )
      )
      .andThen(stopped.get)
  end exitAfterListModules

  private val optionalString = Property(oneOf = Chunk(PropertyType("string"), PropertyType("null")))

  private val outputArguments = Map("limit" -> Property("integer"), "fullMessages" -> Property("boolean"))

  private val compileAnnotations =
    Annotations(readOnlyHint = false, destructiveHint = Present(false), idempotentHint = Present(true))

  // sbt reports real paths; macOS temp folders are symbolic links.
  private def real(path: Path)(using Frame): Path < (Async & Abort[FileSystemException]) =
    Path.runReadOnly(path.realPath)

  /** Serves `commands` on `repository`'s own socket, listing `targets`, and rejects other command lines. */
  private def fakeSbt(repository: Path, targets: Chunk[String], commands: (String, Run)*)(using
      Frame
  ): Unit < (Async & Scope & Abort[Any]) =
    FakeSbtServer.init(repository, sbtCommands(targets, commands*))

  /** An sbt whose `core` holds `core/src` and runs `scalafmtOnly` on exactly `files`, running `beforeReply`. */
  private def formattingSbt(repository: Path, files: Chunk[Path], beforeReply: Unit < Async = Kyo.unit)(using
      Frame
  ): Unit < (Async & Scope & Abort[Any]) =
    fakeSbt(
      repository,
      Chunk(scalaTarget("core", platform = 1)),
      sourcesCommand("core") -> FakeSbtServer.answer(
        s"""{"items":[${sourcesItem("core", repository / "core/src")}]}"""
      ),
      files.map(file => s"\"$file\"").mkString("core/scalafmtOnly ", " ", "") ->
        Run(Chunk.empty, Right("""{"status":"Done","exitCode":0}"""), beforeReply = beforeReply)
    )

  private def sbtCommands(targets: Chunk[String], commands: (String, Run)*): Map[String, Run] =
    Map("bspWorkspaceBuildTargets" -> FakeSbtServer.answer(targets.mkString("""{"targets":[""", ",", "]}"))) ++
      commands

  /** An sbt whose `core-test` compiles, has its output in `core/target`, and fails all its tests, logging `logs`. */
  private def coreTestSbt(repository: Path, logs: (String, String)*)(using Frame): Unit < (Async & Scope & Abort[Any]) =
    fakeSbt(
      repository,
      Chunk(scalaTarget("core-test", platform = 1, isTest = true)),
      compileCommand("core-test") -> status(1),
      outputPathsCommand("core-test") -> FakeSbtServer.answer(outputPaths("core-test" -> repository / "core/target")),
      testCommand("core-test" -> Chunk("*")) -> status(2, logs*)
    )

  private def compileCommand(modules: String*): String =
    modules.map(targetUri).mkString("bspBuildTargetCompile ", " ", "")

  private def sourcesCommand(modules: String*): String =
    modules.map(targetUri).mkString("bspBuildTargetSources ", " ", "")

  private def outputPathsCommand(modules: String*): String =
    modules.map(targetUri).mkString("bspBuildTargetOutputPaths ", " ", "")

  /** `bspBuildTargetTest` with BSP's test params, running each module's classes. */
  private def testCommand(items: (String, Chunk[String])*): String =
    def id(module: String): String = s"""{"uri":"${targetUri(module)}"}"""
    val targets = items.map((module, _) => id(module)).mkString(",")
    val classes = items
      .map: (module, names) =>
        s"""{"target":${id(module)},"classes":[${names.map(name => s"\"$name\"").mkString(",")}]}"""
      .mkString(",")
    s"""bspBuildTargetTest {"targets":[$targets],"dataKind":"scala-test","data":{"testClasses":[$classes]}}"""

  private def targetUri(module: String): String = s"file:/work/#$module/Compile"

  /** A compile or test reply with `statusCode`, after `notifications`. */
  private def status(statusCode: Int, notifications: (String, String)*): Run =
    Run(Chunk.from(notifications), Right(s"""{"statusCode":$statusCode}"""))

  /** A `build/publishDiagnostics` resetting `file` in the `core` module to one error per message. */
  private def publishDiagnostics(file: String, messages: String*): (String, String) =
    val diagnostics = messages
      .map(message => s"""{"range":{"start":{"line":1,"character":2},"end":{"line":1,"character":5}},"severity":1,
           |"source":"sbt","code":"7","message":"$message","relatedInformation":[]}""".stripMargin)
      .mkString("[", ",", "]")
    "build/publishDiagnostics" ->
      s"""{"textDocument":{"uri":"file:/work/core/src/main/scala/$file"},
         |"buildTarget":{"uri":"file:/work/#core/Compile"},"reset":true,
         |"diagnostics":$diagnostics}""".stripMargin

  private def logMessage(messageType: Int, message: String): (String, String) =
    "build/logMessage" -> s"""{"type":$messageType,"message":"$message"}"""

  /** sbt ends `base` with a slash. */
  private def scalaTarget(name: String, platform: Int, base: Maybe[Path] = Absent, isTest: Boolean = false): String =
    val baseDirectory = base.fold("")(folder => s""""baseDirectory":"${FileUri.fromPath(folder)}/",""")
    val tags = if isTest then """["test"]""" else "[]"
    s"""{"id":{"uri":"file:/work/#$name/Compile"},"displayName":"$name",$baseDirectory"tags":$tags,"languageIds":["scala"],
       |"dependencies":[],"capabilities":{},"dataKind":"scala",
       |"data":{"scalaVersion":"3.9.0","platform":$platform}}""".stripMargin

  /** sbt ends `folder` with a slash. */
  private def outputPaths(folders: (String, Path)*): String =
    val items = folders.map: (module, folder) =>
      s"""{"target":{"uri":"file:/work/#$module/Compile"},
         |"outputPaths":[{"uri":"${FileUri.fromPath(folder)}/"}]}""".stripMargin
    items.mkString("""{"items":[""", ",", "]}")

  private def junitReport(className: String, testcases: String): String =
    s"""<?xml version='1.0' encoding='UTF-8'?>
       |<testsuite name="$className">
       |$testcases
       |</testsuite>""".stripMargin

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

  /** `lines`, then `later` once `ready` is released, as a client sends it while a call runs. */
  private def thenOnce(lines: Chunk[String], ready: Latch, later: String): Iterable[String] =
    View.fromIteratorProvider: () =>
      lines.iterator ++ Iterator.fill(1):
        // Unsafe: Console.withIn reads its lines synchronously.
        import AllowUnsafe.embrace.danger
        // Sent even on timeout: only the cancel ends the call, so `serve` returns.
        KyoApp.Unsafe.runAndBlock(30.seconds)(ready.await)
        later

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
final private case class InputSchema(properties: Map[String, Property], required: Chunk[String] = Chunk.empty)
    derives Schema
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

final private case class DescribedToolsReply(result: DescribedToolList) derives Schema
final private case class DescribedToolList(tools: Chunk[DescribedTool]) derives Schema
final private case class DescribedTool(description: String) derives Schema
