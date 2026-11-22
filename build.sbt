ThisBuild / organization := "io.github.matejcerny"
ThisBuild / version := "0.1.0-SNAPSHOT"
ThisBuild / scalaVersion := "3.9.0"
ThisBuild / scalacOptions ++= Seq("-deprecation", "-feature", "-Wunused:all", "-Wvalue-discard")
ThisBuild / testFrameworks += new TestFramework("kyo.test.runner.SbtFramework")

addCommandAlias("formatAll", "scalafmtSbt; scalafmtAll")

lazy val root = project
  .in(file("."))
  .aggregate(core, langScala3, buildBsp, server)
  .settings(name := "kometa", publish / skip := true)

lazy val core = project
  .in(file("core"))
  .enablePlugins(JavaAgent)
  .settings(
    name := "kometa-core",
    libraryDependencies ++= Seq(Dependencies.kyoCore, Dependencies.kyoTestApi, Dependencies.kyoTestRunner),
    javaAgents += Dependencies.slothAgent
  )

lazy val langScala3 = project
  .in(file("modules/lang/scala3"))
  .dependsOn(core)
  .settings(
    name := "kometa-lang-scala3",
    libraryDependencies ++= Seq(Dependencies.scalameta)
  )

lazy val buildBsp = project
  .in(file("modules/build/bsp"))
  .dependsOn(core)
  .enablePlugins(JavaAgent)
  .settings(
    name := "kometa-build-bsp",
    libraryDependencies ++= Seq(Dependencies.kyoJsonRpc, Dependencies.kyoTestApi, Dependencies.kyoTestRunner),
    javaAgents += Dependencies.slothAgent
  )

lazy val server = project
  .in(file("server"))
  .dependsOn(core, langScala3, buildBsp)
  .settings(
    name := "kometa-server",
    libraryDependencies ++= Seq(Dependencies.kyoMcp)
  )
