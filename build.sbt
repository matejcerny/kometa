import Dependencies.*
import Versions.scala3

ThisBuild / organization := "io.github.matejcerny"
ThisBuild / version := "0.1.0-SNAPSHOT"
ThisBuild / scalaVersion := scala3
ThisBuild / scalacOptions ++= Seq(
  "-deprecation",
  "-feature",
  "-Wunused:all",
  "-Wvalue-discard",
  "-Wconf:msg=@nowarn annotation does not suppress any warnings:s"
)

lazy val jvmSettings = Seq(
  testFrameworks += new TestFramework("kyo.test.runner.SbtFramework"),
  Test / fork := true,
  // Silences the JDK warning about sun.misc.Unsafe in pre-3.8 Scala lazy vals.
  Test / javaOptions += "--sun-misc-unsafe-memory-access=allow",
  // Forked tests have sbt on the classpath, which turns on kyo's multi-line errors.
  Test / javaOptions += "-Dkyo.development=false"
)

lazy val nativeSettings = Seq(
  testFrameworks += new TestFramework("kyo.test.runner.NativeFramework"),
  // kyo-net's bundled C calls OpenSSL.
  nativeConfig ~= (config => config.withLinkingOptions(config.linkingOptions ++ Seq("-lssl", "-lcrypto")))
)

Global / concurrentRestrictions += Tags.limit(NativeTags.Link, 1)

addCommandAlias("formatAll", "scalafmtSbt; scalafmtAll")
addCommandAlias("testAll", "test; buildSbtIt/test; buildSbtItNative/test")

lazy val root = project
  .in(file("."))
  .aggregate(Seq(core, langScala3, buildApi, buildSbt, server).flatMap(_.projectRefs) *)
  .settings(name := "kometa", publish / skip := true)

lazy val core = (projectMatrix in file("core"))
  .settings(
    name := "kometa-core",
    libraryDependencies ++= Seq(
      kyoCore,
      kyoSystem,
      kyoTestApi,
      kyoTestRunner
    )
  )
  .jvmPlatform(scalaVersions = Seq(scala3), settings = jvmSettings)
  .nativePlatform(scalaVersions = Seq(scala3), settings = nativeSettings)

lazy val langScala3 = (projectMatrix in file("modules/lang/scala3"))
  .dependsOn(core)
  .settings(
    name := "kometa-lang-scala3",
    libraryDependencies ++= Seq(
      scalameta,
      fastparse,
      kyoTestApi,
      kyoTestRunner
    )
  )
  .jvmPlatform(scalaVersions = Seq(scala3), settings = jvmSettings)
  .nativePlatform(scalaVersions = Seq(scala3), settings = nativeSettings)

lazy val buildApi = (projectMatrix in file("modules/build/api"))
  .dependsOn(core)
  .settings(name := "kometa-build-api", libraryDependencies ++= Seq(kyoCore, kyoSystem))
  .jvmPlatform(scalaVersions = Seq(scala3), settings = jvmSettings)
  .nativePlatform(scalaVersions = Seq(scala3), settings = nativeSettings)

lazy val buildSbt = (projectMatrix in file("modules/build/sbt"))
  .dependsOn(buildApi)
  .settings(
    name := "kometa-build-sbt",
    libraryDependencies ++= Seq(kyoJsonRpc, kyoSystem, kyoTestApi, kyoTestRunner)
  )
  .jvmPlatform(scalaVersions = Seq(scala3), settings = jvmSettings)
  .nativePlatform(scalaVersions = Seq(scala3), settings = nativeSettings)

lazy val buildSbtIt = (projectMatrix in file("modules/build/sbt-it"))
  .dependsOn(server, buildSbt % "test->test")
  .settings(
    name := "kometa-build-sbt-it",
    publish / skip := true,
    libraryDependencies ++= Seq(kyoTestApi, kyoTestRunner)
  )
  .jvmPlatform(scalaVersions = Seq(scala3), settings = jvmSettings)
  .nativePlatform(scalaVersions = Seq(scala3), settings = nativeSettings)

lazy val server = (projectMatrix in file("server"))
  .dependsOn(
    core % "compile->compile;test->test",
    langScala3,
    buildApi,
    buildSbt % "compile->compile;test->test"
  )
  .settings(
    name := "kometa-server",
    Compile / mainClass := Some("kometa.server.Main"),
    libraryDependencies ++= Seq(kyoMcp, scalaXml, kyoTestApi, kyoTestRunner)
  )
  .jvmPlatform(
    scalaVersions = Seq(scala3),
    axisValues = Nil,
    configure = _.enablePlugins(JavaAppPackaging).settings(jvmSettings, executableScriptName := "kometa")
  )
  .nativePlatform(scalaVersions = Seq(scala3), settings = nativeSettings)
