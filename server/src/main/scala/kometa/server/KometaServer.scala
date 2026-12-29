package kometa.server

import kometa.server.domain.SbtStart
import kyo.*

object KometaServer:
  // Kyo's MCP default closes the connection on an unknown notification.
  private val config = McpConfig.default
    .withServerInfo(McpInfo(name = "kometa", version = BuildInfo.version))
    .withJsonRpc(McpConfig.defaultJsonRpcConfig.unknownMethod(JsonRpcUnknownMethodPolicy.minimal))

  /** Serves MCP over stdin and stdout until stdin closes, logging to a file of its own in `logFolder` and caching
    * dependencies' definitions in `cacheFolder`.
    *
    * Indexing starts in the background in every workspace, and deleting old logs in `logFolder`. `sbtStart` says when
    * each workspace's sbt starts.
    */
  def serve(
      workspaces: Chunk[Path],
      sbtStart: SbtStart,
      start: Workspaces.Start,
      shutdown: Workspaces.Shutdown,
      logFolder: Path,
      cacheFolder: Path
  )(using Frame): Unit < (Async & Abort[FileSystemException]) =
    FileLog
      .init(logFolder)
      .map: log =>
        Log.let(log):
          Scope.run:
            for
              _ <- Log.info(s"Serving ${workspaces.mkString(", ")}")
              _ <- Fiber.init(FileLog.deleteOld(logFolder))
              _ <- serveStdio(workspaces, sbtStart, start, shutdown, cacheFolder)
            yield ()

  private[server] def serveStdio(
      folders: Chunk[Path],
      sbtStart: SbtStart,
      start: Workspaces.Start,
      shutdown: Workspaces.Shutdown,
      cacheFolder: Path
  )(using Frame): Unit < (Async & Scope & Abort[FileSystemException]) =
    for
      dependencies <- DependencyIndex.init(cacheFolder)
      workspaces <- Workspaces.init(folders, dependencies, cacheFolder, sbtStart, start, shutdown)
      stdio <- JsonRpcTransport.stdio()
      transport <- DrainingTransport.init(stdio)
      fetcher = ArtifactFetcher.coursier("cs")
      finder = ArtifactFinder.coursier("cs")
      _ <- McpServer.init(transport, config)(
        FindSymbol.handler(workspaces, dependencies, fetcher, finder),
        Inspect.handler(workspaces, dependencies, fetcher, finder),
        GetSource.handler(workspaces, dependencies, fetcher, finder),
        SearchText.handler(workspaces, dependencies, fetcher, finder),
        FindArtifact.handler(workspaces, finder),
        ListModules.handler(workspaces),
        Compile.handler(workspaces),
        Test.handler(workspaces),
        ReloadBuild.handler(workspaces),
        RunCommand.handler(workspaces),
        Format.handler(workspaces)
      )
      _ <- transport.awaitEnd
    yield ()
end KometaServer
