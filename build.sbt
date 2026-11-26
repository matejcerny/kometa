ThisBuild / organization := "io.github.matejcerny"
ThisBuild / version := "0.1.0-SNAPSHOT"
ThisBuild / scalaVersion := "3.9.0"
ThisBuild / scalacOptions ++= Seq(
  "-deprecation",
  "-feature",
  "-Wunused:all",
  "-Wvalue-discard",
  "-Wconf:msg=@nowarn annotation does not suppress any warnings:s"
)
ThisBuild / testFrameworks += new TestFramework("kyo.test.runner.SbtFramework")
// Silences the JDK warning about sun.misc.Unsafe in pre-3.8 Scala lazy vals.
ThisBuild / Test / fork := true
ThisBuild / Test / javaOptions += "--sun-misc-unsafe-memory-access=allow"

addCommandAlias("formatAll", "scalafmtSbt; scalafmtAll")
addCommandAlias("testAll", "test; buildBspIt/test")

lazy val root = project
  .in(file("."))
  .aggregate(core, langScala3, buildBsp, server)
  .settings(name := "kometa", publish / skip := true)

lazy val core = project
  .in(file("core"))
  .settings(
    name := "kometa-core",
    libraryDependencies ++= Seq(
      Dependencies.kyoCore,
      Dependencies.kyoSystem,
      Dependencies.kyoTestApi,
      Dependencies.kyoTestRunner
    )
  )

lazy val langScala3 = project
  .in(file("modules/lang/scala3"))
  .dependsOn(core)
  .settings(
    name := "kometa-lang-scala3",
    libraryDependencies ++= Seq(Dependencies.scalameta, Dependencies.kyoTestApi, Dependencies.kyoTestRunner)
  )

lazy val buildBsp = project
  .in(file("modules/build/bsp"))
  .dependsOn(core)
  .settings(
    name := "kometa-build-bsp",
    libraryDependencies ++= Seq(Dependencies.kyoJsonRpc, Dependencies.kyoTestApi, Dependencies.kyoTestRunner)
  )

lazy val buildBspIt = project
  .in(file("modules/build/bsp-it"))
  .dependsOn(buildBsp)
  .settings(
    name := "kometa-build-bsp-it",
    publish / skip := true,
    libraryDependencies ++= Seq(Dependencies.kyoTestApi, Dependencies.kyoTestRunner)
  )

lazy val server = project
  .in(file("server"))
  .dependsOn(core % "compile->compile;test->test", langScala3, buildBsp % "compile->compile;test->test")
  .settings(
    name := "kometa-server",
    libraryDependencies ++= Seq(Dependencies.kyoMcp, Dependencies.kyoTestApi, Dependencies.kyoTestRunner)
  )
