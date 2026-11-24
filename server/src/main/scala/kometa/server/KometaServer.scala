package kometa.server

import kometa.GitFailed
import kometa.GitFiles
import kyo.*

object KometaServer:
  // Kyo's MCP default closes the connection on an unknown notification.
  private val config = McpConfig.default
    .withServerInfo(McpInfo(name = "kometa", version = "0.1.0"))
    .withJsonRpc(McpConfig.defaultJsonRpcConfig.unknownMethod(JsonRpcUnknownMethodPolicy.minimal))

  /** Serves MCP over stdin and stdout until stdin closes. */
  def serve(workspace: Path)(using Frame): Unit < (Async & Abort[GitFailed]) =
    Scope.run:
      for
        _ <- GitFiles.list(workspace)
        stdio <- JsonRpcTransport.stdio()
        transport <- DrainingTransport.init(stdio)
        _ <- McpServer.init(transport, config)()
        _ <- transport.awaitEnd
      yield ()
end KometaServer
