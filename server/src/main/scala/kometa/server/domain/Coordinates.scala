package kometa.server.domain

/** A library's Coursier coordinates, safe to pass to `cs`, e.g. `org.typelevel::cats-core:2.10.0`. */
private[server] opaque type Coordinates = String

private[server] object Coordinates:
  private val accepted =
    "Accepted: org:name:version, org::name:version, org:::name:version; the version is optional."
  private val withoutVersion = Set(List(":"), List("::"), List(":::"))
  private val withVersion = Set(List(":", ":"), List("::", ":"), List(":::", ":"))
  private val stable = "latest.stable"
  // Keeps out Coursier syntax, e.g. `{` starting an inline app descriptor.
  private[server] val part = "[A-Za-z0-9._+-]+".r

  /** `value` in an accepted shape, with `latest.stable` for a missing version. */
  def parse(value: String): Either[String, Coordinates] =
    val separators = ":+".r.findAllIn(value).toList
    val parts = value.split(":+", -1)
    def rejected(reason: String): Either[String, Coordinates] = Left(s"Bad artifact: $value. $reason $accepted")
    if value.contains(',') then rejected("Parameters after `,` aren't supported.")
    else if value.startsWith("-") then rejected("It starts with `-`.")
    else if parts.exists(_.isEmpty) then rejected("It has an empty part.")
    else if !parts.forall(part.matches) then rejected("Parts may only use letters, digits, `.`, `_`, `-`, and `+`.")
    // Without `--scala-js` or `--native`, cs resolves `::version` to the JVM artifact.
    else if separators == List("::", "::") then
      rejected("For Scala.js or Native, give the full name, e.g. org.scala-js:scalajs-dom_sjs1_3:2.8.0.")
    else if withoutVersion.contains(separators) then Right(s"$value:$stable")
    else if withVersion.contains(separators) then Right(value)
    else rejected("Its colons match no accepted shape.")

  given CanEqual[Coordinates, Coordinates] = CanEqual.derived

  extension (self: Coordinates)
    def value: String = self

    /** These coordinates at `version`, or unchanged when `version` isn't an accepted part. */
    def at(version: String): Coordinates = parse(s"${self.take(self.lastIndexOf(':'))}:$version").getOrElse(self)
end Coordinates
