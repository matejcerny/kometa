package kometa.server

import kometa.server.domain.{ BuildToolInput, FindSymbolInput, InspectInput, SearchTextInput }
import kyo.*
import kyo.McpHandler.ToolOutcome
import kyo.test.*

/** Speaks MCP over stdio to the Kometa binary at `$KOMETA_BINARY`, skipped when it's unset. Slow, and needs `sbt` and
  * `git` on the `PATH`.
  */
class BinarySmokeTest extends Test[Any]:
  // The binary boots an sbt server; booting several at once overloads the CI runner.
  override def config: RunConfig = super.config.sequential.globallySequential(true)

  private val binary: Maybe[String] = Maybe.fromOption(sys.env.get("KOMETA_BINARY").filter(_.nonEmpty))

  private val toolNames = Chunk(
    "compile",
    "find-artifact",
    "find-symbol",
    "format",
    "get-source",
    "inspect",
    "list-modules",
    "reload-build",
    "run-command",
    "search-text",
    "test"
  )

  private val buildSbt =
    """lazy val root = project
      |  .in(file("."))
      |  .settings(scalaVersion := "3.9.0", libraryDependencies += "org.typelevel" %% "cats-core" % "2.13.0")
      |""".stripMargin

  private val greeterSource =
    """package smoke
      |
      |import cats.Monoid
      |
      |class Greeter(val name: String):
      |  def greet: String = Monoid[String].combine("Hi ", name)
      |""".stripMargin

  private val smokeTest =
    TestBuilder("the binary answers initialize, lists its tools, compiles, and searches").slow.timeout(10.minutes)

  (if binary.isEmpty then smokeTest.ignore("KOMETA_BINARY is unset") else smokeTest) in:
    for
      workspace <- project
      stateFolder <- Path.run(Path.tempDir("kometa-state"))
      cacheFolder <- Path.run(Path.tempDir("kometa-cache"))
      process <- Command(binary.getOrElse(""), "--workspace", workspace.toString)
        .cwd(workspace)
        .envAppend(Map("XDG_STATE_HOME" -> stateFolder.toString, "XDG_CACHE_HOME" -> cacheFolder.toString))
        .pipeStdin
        .inheritStderr
        .spawn
      // Closing the client closes stdin; the binary then stops sbt and exits.
      _ <- Scope.ensure(process.waitFor(1.minute).unit)
      transport <- JsonRpcTransport.fromWire(ProcessWire(process), JsonRpcFramer.lineDelimited)
      client <- McpClient.init(transport, McpInfo("kometa-smoke-test"), McpCapabilities.Client())
      info <- client.serverInfo
      tools <- client.listTools()
      compiled <- call(client, "compile", BuildToolInput(scope = "all"))
      found <- call(client, "find-symbol", FindSymbolInput("Greeter"))
      functor <- Async.timeout(5.minutes)(untilFound(client, FindSymbolInput("Functor", kinds = Chunk("trait"))))
      // After Functor: the background fetch sets the classpaths inspect needs before it indexes the jars.
      inspected <- call(client, "inspect", InspectInput("smoke.Greeter"))
      searched <- call(client, "search-text", SearchTextInput("trait Functor\\["))
    yield
      val greeter = workspace / "src" / "main" / "scala" / "Greeter.scala"
      assert(info.name == "kometa", info.toString)
      assert(tools.isLast && tools.items.map(_.name).sorted == toolNames, tools.toString)
      assert(!compiled(0) && compiled(1).startsWith("Compiled: "), compiled.toString)
      assert(!found(0) && found(1).startsWith(s"class  smoke.Greeter  $greeter:5\n"), found.toString)
      assert(
        !inspected(0) && inspected(1).startsWith("smoke.Greeter from .tasty, module root.\n") &&
          inspected(1).contains("def greet: String  // line 6"),
        inspected.toString
      )
      assert(
        !functor(0) && functor(1).startsWith("trait  cats.Functor  cats-core_3:2.13.0 cats/Functor.scala:"),
        functor.toString
      )
      assert(
        !searched(0) && searched(1).linesIterator.exists(_.startsWith("cats-core_3:2.13.0 cats/Functor.scala:")),
        searched.toString
      )

  /** Whether the tool answered with an error, and its text. */
  private def call[In: Schema](client: McpClient, tool: String, input: In)(using
      Frame
  ): (Boolean, String) < (Async & Abort[McpCallToolRawFailure]) =
    client.callToolRaw(tool, input).map(outcome => (outcome.isError, text(outcome)))

  /** find-symbol's first answer with a match; dependencies are indexed in the background after startup. */
  private def untilFound(client: McpClient, input: FindSymbolInput)(using
      Frame
  ): (Boolean, String) < (Async & Abort[McpCallToolRawFailure]) =
    call(client, "find-symbol", input).map: answer =>
      if answer(1).startsWith("No symbols match") then Async.sleep(1.second).andThen(untilFound(client, input))
      else answer

  private def text(outcome: ToolOutcome): String =
    outcome.content.collect { case McpContent.Text(text, _) => text }.mkString

  /** A fresh git repository holding the fixture build; the binary stops the sbt it boots. */
  private def project(using
      Frame
  ): Path < (Async & Scope & Abort[FileSystemException | CommandException | Process.ExitCode]) =
    for
      // sbt reports real paths; macOS temp dirs sit behind a symlink.
      workspace <- Path.run(Path.tempDir("kometa-smoke").map(_.realPath))
      _ <- Command("git", "init", "-q").cwd(workspace).stdin("").waitForSuccess
      _ <- write(workspace / ".gitignore", "target/\n")
      _ <- write(workspace / "project" / "build.properties", "sbt.version=1.12.9\n")
      _ <- write(workspace / "build.sbt", buildSbt)
      _ <- write(workspace / "src" / "main" / "scala" / "Greeter.scala", greeterSource)
    yield workspace

  private def write(file: Path, text: String)(using Frame): Unit < (Sync & Abort[FileSystemException]) =
    Path.run(file.write(text, Path.WriteOptions(createFolders = true)))

  /** The binary's stdin and stdout. */
  final private class ProcessWire(process: Process) extends JsonRpcWireTransport:
    def send(bytes: Chunk[Byte])(using Frame): Unit < (Async & Abort[Closed]) =
      Sync.Unsafe.defer:
        val stdin = process.unsafe.stdinJava
        stdin.write(bytes.toArray)
        stdin.flush()
    def incoming(using Frame): Stream[Chunk[Byte], Async & Abort[Closed]] =
      Stream(Scope.run(process.stdout.emit)).mapChunk(chunk => Chunk(chunk))
    def close(using Frame): Unit < Async = Sync.Unsafe.defer(process.unsafe.stdinJava.close())
end BinarySmokeTest
