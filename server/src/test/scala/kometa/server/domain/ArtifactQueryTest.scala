package kometa.server.domain

import kometa.server.domain.ArtifactQuery.*
import kyo.test.*

class ArtifactQueryTest extends Test[Any]:
  private def rejected(value: String, reason: String): Either[String, ArtifactQuery] =
    Left(
      s"Bad query: $value. $reason Accepted: org.typ (org prefix), org.typelevel: (an org's names), " +
        "org.typelevel:cats-co or org.typelevel::cats-co (a name)."
    )

  private def checkRejected(reason: String, values: String*)(using AssertScope): Unit =
    val results = values.map(ArtifactQuery.parse)
    assert(results == values.map(rejected(_, reason)), results.mkString("\n"))

  "an org prefix" in:
    assert(ArtifactQuery.parse("org.typ") == Right(OrgPrefix("org.typ")))

  "an org with a trailing colon asks for its names" in:
    assert(ArtifactQuery.parse("org.typelevel:") == Right(OrgNames("org.typelevel")))

  "a name with one colon" in:
    assert(
      ArtifactQuery.parse("org.typelevel:cats-core_3") ==
        Right(Name("org.typelevel", "cats-core_3", scalaSuffixed = false))
    )

  "a name with two colons gets a Scala suffix" in:
    assert(
      ArtifactQuery.parse("org.typelevel::cats-co") == Right(Name("org.typelevel", "cats-co", scalaSuffixed = true))
    )

  "a version part is rejected" in:
    checkRejected(
      "A version part isn't supported.",
      "org.typelevel:cats-core_3:2.10.0",
      "org.typelevel::cats-core:2.1",
      "org.typelevel::cats-core:",
      "org.typelevel:cats-core::2.10.0"
    )

  "`:::` is rejected" in:
    checkRejected("`:::` isn't supported; give the full name.", "org.scalameta:::semanticdb-scalac")

  "a comma is rejected" in:
    checkRejected("Parameters after `,` aren't supported.", "org.typelevel::cats-core,exclude=a%b")

  "empty parts are rejected" in:
    checkRejected("It has an empty part.", "", ":cats-core", "::cats-core", "org.typelevel::")

  "characters outside the Coordinates rules are rejected" in:
    checkRejected(
      "Parts may only use letters, digits, `.`, `_`, `-`, and `+`.",
      "org typ",
      "org.typelevel:cats{core",
      "org.typelevel::cats/core",
      "org$:"
    )

  "a leading dash is rejected" in:
    checkRejected("It starts with `-`.", "-e", "-org:name")

  "odd colon runs are rejected" in:
    checkRejected("Its colons match no accepted shape.", "org::::name")
end ArtifactQueryTest
