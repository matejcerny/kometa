import sbt.*

object Dependencies:
  val catsCore = "org.typelevel" %% "cats-core" % Versions.cats
  // scalameta's Scala 3 POMs omit it; Native's linker needs every class.
  val fastparse = "com.lihaoyi" %% "fastparse" % Versions.fastparse
  val kyoCore = "io.getkyo" %% "kyo-core" % Versions.kyo
  val kyoJsonRpc = "io.getkyo" %% "kyo-jsonrpc" % Versions.kyo
  val kyoMcp = "io.getkyo" %% "kyo-mcp" % Versions.kyo
  val kyoSql = "io.getkyo" %% "kyo-sql" % Versions.kyo
  val kyoSqlSqlite = "io.getkyo" %% "kyo-sql-sqlite" % Versions.kyo
  val kyoSystem = "io.getkyo" %% "kyo-system" % Versions.kyo
  val kyoTestApi = "io.getkyo" %% "kyo-test-api" % Versions.kyo % Test
  val kyoTestRunner = "io.getkyo" %% "kyo-test-runner" % Versions.kyo % Test
  val scalameta = "org.scalameta" %% "scalameta" % Versions.scalameta
  val scalaXml = "org.scala-lang.modules" %% "scala-xml" % Versions.scalaXml
  val tastyQuery = "ch.epfl.scala" %% "tasty-query" % Versions.tastyQuery % Test
end Dependencies
