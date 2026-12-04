package kometa.server

import kyo.*

object KometaServer:
  // Kyo's MCP default closes the connection on an unknown notification.
  private val config = McpConfig.default
    .withServerInfo(McpInfo(name = "kometa", version = "0.1.0"))
    .withJsonRpc(McpConfig.defaultJsonRpcConfig.unknownMethod(JsonRpcUnknownMethodPolicy.minimal))

  /** Serves MCP over stdin and stdout until stdin closes, logging to a file of its own in `logFolder`.
    *
    * Indexing and `connector` start in the background in every workspace, and deleting old logs in `logFolder`.
    */
  def serve(
      workspaces: Chunk[WorkspaceFolder],
      connector: Workspaces.Connector,
      start: Workspaces.Start,
      shutdown: Workspaces.Shutdown,
      logFolder: Path
  )(using Frame): Unit < (Async & Abort[FileSystemException]) =
    FileLog
      .init(logFolder)
      .map: log =>
        Log.let(log):
          Scope.run:
            for
              _ <- Log.info(s"Serving ${workspaces.map(_.path).mkString(", ")}")
              _ <- Fiber.init(FileLog.deleteOld(logFolder))
              _ <- serveStdio(workspaces, connector, start, shutdown)
            yield ()

  private[server] def serveStdio(
      folders: Chunk[WorkspaceFolder],
      connector: Workspaces.Connector,
      start: Workspaces.Start,
      shutdown: Workspaces.Shutdown
  )(using
      Frame
  ): Unit < (Async & Scope) =
    for
      workspaces <- Workspaces.init(folders, connector, start, shutdown)
      stdio <- JsonRpcTransport.stdio()
      transport <- DrainingTransport.init(stdio)
      _ <- McpServer.init(transport, config)(
        FindSymbol.handler(workspaces),
        ListModules.handler(workspaces),
        Compile.handler(workspaces),
        Test.handler(workspaces),
        ImportBuild.handler(workspaces)
      )
      _ <- transport.awaitEnd
    yield ()
end KometaServer
