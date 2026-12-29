import Dependencies.*
import Versions.scala3

import scala.util.Properties

ThisBuild / organization := "io.github.matejcerny"
ThisBuild / homepage := Some(uri("https://github.com/matejcerny/kometa"))
ThisBuild / licenses := List(License.MIT)
ThisBuild / scmInfo := Some(
  ScmInfo(uri("https://github.com/matejcerny/kometa"), "scm:git:https://github.com/matejcerny/kometa.git")
)
ThisBuild / developers := List(
  Developer("matejcerny", "Matej Cerny", "cerny.matej@gmail.com", uri("https://github.com/matejcerny"))
)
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
  // Coursier resolves Kometa from the JVM artifacts only.
  publish / skip := true,
  // kyo-net's bundled C calls OpenSSL.
  nativeConfig ~= (config => config.withLinkingOptions(config.linkingOptions ++ Seq("-lssl", "-lcrypto")))
)

// Native resolves service providers at link time; a computed SQLite URL needs the driver listed.
lazy val nativeSqliteSettings = Seq(
  nativeConfig ~= (config =>
    config.withServiceProviders(Map("kyo.db.Backend" -> Seq("kyo.internal.sqlite.SqliteBackendFactory")))
  )
)

Global / concurrentRestrictions += Tags.limit(NativeTags.Link, 1)

lazy val thirdPartyNotices = taskKey[File]("Writes the license texts of the libraries in the binary.")

addCommandAlias("formatAll", "scalafmtSbt; scalafmtAll")
addCommandAlias("testAll", "test; buildSbtIt/test; testEachSuite buildSbtItNative")

// Scala Native runs every suite of a project in one process, so one suite's heap is not freed for the next.
commands += Command.single("testEachSuite"): (state, projectId) =>
  val (stateAfter, suiteNames) = Project.extract(state).runTask(LocalProject(projectId) / Test / definedTestNames, state)
  suiteNames.toList.sorted.map(suiteName => s"$projectId/testOnly $suiteName") ::: stateAfter

lazy val root = project
  .in(file("."))
  .aggregate(
    (Seq(core, langScala3, langJava, tasty, buildApi, buildSbt, server).flatMap(_.projectRefs) ++
      Seq(LocalProject(tastyOracle.id), LocalProject(tastyScala213.id))) *
  )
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

lazy val langJava = (projectMatrix in file("modules/lang/java"))
  .dependsOn(core)
  .settings(name := "kometa-lang-java", libraryDependencies ++= Seq(kyoTestApi, kyoTestRunner))
  .jvmPlatform(scalaVersions = Seq(scala3), settings = jvmSettings)
  .nativePlatform(scalaVersions = Seq(scala3), settings = nativeSettings)

// The tests read TASTy files from core's class folder and from kyo-data's jar.
// Uncached: sbt 2's disk cache would serve another checkout's absolute paths.
def tastyTestFiles(coreProject: Project): Setting[?] =
  Test / envVars ++= Def.uncached(
    Map(
      "KOMETA_CORE_CLASSES" -> (coreProject / Compile / classDirectory).value.toString,
      "KOMETA_KYO_DATA_JAR" -> update.value.allFiles.filter(_.getName.startsWith("kyo-data")).mkString,
      // Scala Native's update also lists scala-library's sources jar.
      "KOMETA_SCALA_LIBRARY_JAR" -> update.value.allFiles
        .filter(file => file.getName.startsWith("scala-library") && !file.getName.endsWith("-sources.jar"))
        .distinct
        .mkString
    )
  )

lazy val tasty = (projectMatrix in file("modules/tasty"))
  .dependsOn(buildApi)
  .settings(
    name := "kometa-tasty",
    libraryDependencies ++= Seq(kyoCore, kyoSystem, kyoTestApi, kyoTestRunner),
    Test / envVars ++= Def.uncached(
      Map(
        "KOMETA_TASTY_TEST_CLASSES" -> (Test / classDirectory).value.toString,
        // `products` compiles them first.
        "KOMETA_SCALA213_CLASSES" -> (tastyScala213 / Compile / products).value.mkString,
        "KOMETA_SCALA213_LIBRARY_JAR" -> (tastyScala213 / update).value.allFiles
          .filter(file => file.getName.startsWith("scala-library") && !file.getName.endsWith("-sources.jar"))
          .distinct
          .mkString
      )
    )
  )
  .jvmPlatform(scalaVersions = Seq(scala3), settings = jvmSettings :+ tastyTestFiles(core.jvm(scala3)))
  .nativePlatform(scalaVersions = Seq(scala3), settings = nativeSettings :+ tastyTestFiles(core.native(scala3)))

// Compares the tasty module's output with tasty-query's, which has no Native build.
lazy val tastyOracle = project
  .in(file("modules/tasty-oracle"))
  .dependsOn(tasty.jvm(scala3))
  .settings(jvmSettings)
  .settings(
    name := "kometa-tasty-oracle",
    scalaVersion := Versions.scala3,
    publish / skip := true,
    libraryDependencies ++= Seq(tastyQuery, kyoTestApi, kyoTestRunner),
    Test / envVars += Def.uncached(
      "KOMETA_ORACLE_CLASSPATH" -> {
        val converter = fileConverter.value
        val classpath = (Compile / managedClasspath).value.map(entry => converter.toPath(entry.data))
        classpath.mkString(java.io.File.pathSeparator)
      }
    ),
    // A classpath of its own: scala-library 2.13 clashes with Scala 3's.
    Test / envVars += Def.uncached(
      "KOMETA_ORACLE_SCALA213_CLASSPATH" -> {
        val converter = fileConverter.value
        val classpath = (tastyScala213 / Test / managedClasspath).value.map(entry => converter.toPath(entry.data))
        classpath.mkString(java.io.File.pathSeparator)
      }
    )
  )

// Scala 2.13 class files for the tasty tests to read.
lazy val tastyScala213 = project
  .in(file("modules/tasty-scala213"))
  .settings(
    name := "kometa-tasty-scala213",
    scalaVersion := Versions.scala213,
    scalacOptions := Nil,
    publish / skip := true,
    // For a macro's implementation.
    libraryDependencies += "org.scala-lang" % "scala-reflect" % scalaVersion.value,
    // A real 2.13 library for the oracle to read.
    libraryDependencies += catsCore % Test,
    // A constant this long needs a ScalaLongSignature: its signature is over 65535 bytes encoded.
    Compile / sourceGenerators += Def.task {
      val file = (Compile / sourceManaged).value / "LongSignature.scala"
      IO.write(file, s"package kometa.scala213\n\nobject LongSignature {\n  final val text = \"${"long " * 12000}\"\n}\n")
      Seq(file)
    }.taskValue
  )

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
  // Each suite boots sbt servers; run them one at a time to limit memory.
  .nativePlatform(
    scalaVersions = Seq(scala3),
    settings = nativeSettings ++ nativeSqliteSettings :+ (Test / parallelExecution := false)
  )

lazy val server = (projectMatrix in file("server"))
  .dependsOn(
    core % "compile->compile;test->test",
    langScala3,
    langJava,
    tasty,
    buildApi,
    buildSbt % "compile->compile;test->test"
  )
  .settings(
    name := "kometa-server",
    Compile / mainClass := Some("kometa.server.Main"),
    Compile / sourceGenerators += Def.task {
      val file = (Compile / sourceManaged).value / "BuildInfo.scala"
      IO.write(file, s"package kometa.server\n\nobject BuildInfo:\n  val version: String = \"${version.value}\"\n")
      Seq(file)
    }.taskValue,
    libraryDependencies ++= Seq(kyoMcp, kyoSql, kyoSqlSqlite, scalaXml, kyoTestApi, kyoTestRunner),
    // The inspect tests read TASTy files from the test classes and from kyo-data's jar, and Scala 2.13 class files.
    Test / envVars ++= Def.uncached(
      Map(
        "KOMETA_SERVER_TEST_CLASSES" -> (Test / classDirectory).value.toString,
        // `products` compiles them first.
        "KOMETA_SCALA213_CLASSES" -> (tastyScala213 / Compile / products).value.mkString,
        "KOMETA_KYO_DATA_JAR" -> update.value.allFiles.filter(_.getName.startsWith("kyo-data")).mkString
      )
    )
  )
  .jvmPlatform(
    scalaVersions = Seq(scala3),
    axisValues = Nil,
    configure = _.enablePlugins(JavaAppPackaging, GraalVMNativeImagePlugin)
      .settings(
        jvmSettings,
        executableScriptName := "kometa",
        GraalVMNativeImage / name := "kometa",
        // GraalVM's default CPU targets exclude older x64 and arm64 machines.
        graalVMNativeImageOptions += "-march=compatibility",
        // kyo's libkyo_sqlite.so uses libm without linking it, so its dlopen needs libm loaded.
        graalVMNativeImageOptions ++= Seq("-H:NativeLinkerOption=-Wl,--push-state,--no-as-needed,-lm,--pop-state")
          .filter(_ => Properties.isLinux),
        thirdPartyNotices := Def.uncached(
          ThirdPartyNotices.write(
            update.value,
            (ThisBuild / baseDirectory).value / "project" / "notices",
            target.value / "THIRD-PARTY-NOTICES.txt"
          )
        )
      )
  )
  .nativePlatform(scalaVersions = Seq(scala3), settings = nativeSettings ++ nativeSqliteSettings)
