import sbt.*

object Dependencies:
  val kyoCore = "io.getkyo" %% "kyo-core" % Versions.kyo
  val kyoJsonRpc = "io.getkyo" %% "kyo-jsonrpc" % Versions.kyo
  val kyoMcp = "io.getkyo" %% "kyo-mcp" % Versions.kyo
  val scalameta = "org.scalameta" %% "scalameta" % Versions.scalameta
  val kyoTestApi = "io.getkyo" %% "kyo-test-api" % Versions.kyo % Test
  val kyoTestRunner = "io.getkyo" %% "kyo-test-runner" % Versions.kyo % Test
  // Rewrites dependencies' pre-3.8 lazy vals, which call sun.misc.Unsafe.
  val slothAgent = "org.virtuslab" % "sloth-agent" % Versions.sloth % Test
