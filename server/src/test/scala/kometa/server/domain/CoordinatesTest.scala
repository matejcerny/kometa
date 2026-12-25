package kometa.server.domain

import kyo.test.*

class CoordinatesTest extends Test[Any]:
  private def parsed(value: String): Either[String, String] = Coordinates.parse(value).map(_.value)

  private def rejected(value: String, reason: String): Either[String, String] =
    Left(
      s"Bad artifact: $value. $reason Accepted: org:name:version, org::name:version, org:::name:version; " +
        "the version is optional."
    )

  private def checkRejected(reason: String, values: String*)(using AssertScope): Unit =
    val results = values.map(parsed)
    assert(results == values.map(rejected(_, reason)), results.mkString("\n"))

  "each accepted shape with a version passes through unchanged" in:
    val values = Seq(
      "org.typelevel:cats-core_3:2.10.0",
      "org.typelevel::cats-core:2.10.0",
      "org.typelevel::cats-core:2.10.0+3-1234abcd-SNAPSHOT",
      "org.scala-js:scalajs-dom_sjs1_3:2.8.0",
      "org.scalameta:::semanticdb-scalac:4.9.9"
    )
    val results = values.map(parsed)
    assert(results == values.map(Right(_)), results.mkString("\n"))

  "a missing version becomes latest.release" in:
    val results = Seq("org.typelevel:cats-core_3", "org.typelevel::cats-core", "org.scalameta:::semanticdb-scalac")
      .map(parsed)
    assert(
      results == Seq(
        Right("org.typelevel:cats-core_3:latest.release"),
        Right("org.typelevel::cats-core:latest.release"),
        Right("org.scalameta:::semanticdb-scalac:latest.release")
      ),
      results.mkString("\n")
    )

  "colons matching no accepted shape are rejected" in:
    checkRejected(
      "Its colons match no accepted shape.",
      "org.typelevel",
      "org.typelevel:cats-core_3:2.10.0:sources",
      "org.typelevel:cats-core_3::2.10.0",
      "org.typelevel:::cats-core::2.10.0",
      "org.typelevel::::cats-core:2.10.0",
      "org.typelevel::cats-core:::2.10.0"
    )

  "a platform suffix shorthand is rejected" in:
    checkRejected(
      "For Scala.js or Native, give the full name, e.g. org.scala-js:scalajs-dom_sjs1_3:2.8.0.",
      "org.scala-js::scalajs-dom::2.8.0"
    )

  "an empty part is rejected" in:
    checkRejected(
      "It has an empty part.",
      "",
      ":cats-core_3:2.10.0",
      "org.typelevel::",
      "org.typelevel:cats-core_3:",
      "org.typelevel::cats-core::"
    )

  "a part with other characters is rejected" in:
    checkRejected(
      "Parts may only use letters, digits, `.`, `_`, `-`, and `+`.",
      "org.typelevel: :2.10.0",
      "org.typelevel:cats core:2.10.0",
      " org.typelevel:cats-core_3:2.10.0",
      "org.typelevel:cats-core_3:2.10.0\n",
      "{\"repositories\":[\"file:///tmp/repo\"]}",
      "app:{\"mainClass\":\"Main\"}",
      "org.typelevel:cats-core_3;scalaVersion=3:2.10.0",
      "org.typelevel:cats-core_3:2.10.0@jar"
    )

  "parameters after a comma are rejected" in:
    checkRejected(
      "Parameters after `,` aren't supported.",
      "org.typelevel::cats-core:2.10.0,exclude=org.scala-lang%scala3-library_3",
      "org.typelevel::cats-core:2.10.0,classifier=tests",
      "org.typelevel::cats-core:2.10.0,url=https://example.com/cats-core.jar",
      "org.typelevel::cats-core,intransitive"
    )

  "a value cs could read as an option is rejected" in:
    checkRejected("It starts with `-`.", "-x:y:1", "--repository:https://example.com:1", "--help")

  "coordinates at a version keep their shape, and stay unchanged for a rejected version" in:
    val results = Seq("org.typelevel:cats-core_3", "org.typelevel::cats-core:1.+", "org.scalameta:::semanticdb-scalac")
      .map(value => Coordinates.parse(value).map(_.at("2.10.0").value))
    val rejected = Coordinates.parse("org.typelevel::cats-core:1.+").map(_.at("2.10.0,classifier=tests").value)
    assert(
      results == Seq(
        Right("org.typelevel:cats-core_3:2.10.0"),
        Right("org.typelevel::cats-core:2.10.0"),
        Right("org.scalameta:::semanticdb-scalac:2.10.0")
      ) && rejected == Right("org.typelevel::cats-core:1.+"),
      (results :+ rejected).mkString("\n")
    )

end CoordinatesTest
