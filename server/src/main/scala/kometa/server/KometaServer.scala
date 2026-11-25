package kometa.server

import kometa.GitFailed
import kometa.GitFiles
import kometa.SymbolIndex
import kometa.bsp.BspClient
import kometa.bsp.BspConnection
import kometa.bsp.ConnectionFailed
import kometa.scala3.Scala3Language
import kyo.*

object KometaServer:
  // Kyo's MCP default closes the connection on an unknown notification.
  private val config = McpConfig.default
    .withServerInfo(McpInfo(name = "kometa", version = "0.1.0"))
    .withJsonRpc(McpConfig.defaultJsonRpcConfig.unknownMethod(JsonRpcUnknownMethodPolicy.minimal))

  /** Serves MCP over stdin and stdout until stdin closes, logging to `.local/state/kometa/` in the workspace.
    *
    * Indexing and `connector` start in the background.
    */
  def serve(workspace: Path, connector: BspClient < (Async & Scope & Abort[JsonRpcError | Closed | ConnectionFailed]))(
      using Frame
  ): Unit < (Async & Abort[GitFailed | FileSystemException]) =
    for
      _ <- GitFiles.list(workspace)
      log <- FileLog.init(workspace / ".local" / "state" / "kometa")
      _ <- Log.let(log)(Log.info(s"Serving $workspace").andThen(Scope.run(serveStdio(workspace, connector))))
    yield ()

  private[server] def serveStdio(
      workspace: Path,
      connector: BspClient < (Async & Scope & Abort[JsonRpcError | Closed | ConnectionFailed])
  )(using Frame): Unit < (Async & Scope) =
    for
      index <- SymbolIndex.init(workspace, Chunk(Scala3Language))
      _ <- BspConnection.init(connector)
      stdio <- JsonRpcTransport.stdio()
      transport <- DrainingTransport.init(stdio)
      _ <- McpServer.init(transport, config)(FindSymbol.handler(index))
      _ <- transport.awaitEnd
    yield ()
end KometaServer
