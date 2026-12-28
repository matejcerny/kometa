package kometa.server.domain

/** What a `find-artifact` query asks for, e.g. `org.typ`, `org.typelevel:` or `org.typelevel::cats-core`. */
private[server] enum ArtifactQuery derives CanEqual:
  /** Orgs starting with `prefix`. */
  case OrgPrefix(prefix: String)

  /** Names published under `org`. */
  case OrgNames(org: String)

  /** Versions of `name`, or names starting with it; `scalaSuffixed` for `::`. */
  case Name(org: String, name: String, scalaSuffixed: Boolean)

private[server] object ArtifactQuery:
  private val accepted =
    "Accepted: org.typ (org prefix), org.typelevel: (an org's names), " +
      "org.typelevel:cats-co or org.typelevel::cats-co (a name)."

  def parse(value: String): Either[String, ArtifactQuery] =
    val separators = ":+".r.findAllIn(value).toList
    val parts = value.split(":+", -1).toList
    def rejected(reason: String): Either[String, ArtifactQuery] = Left(s"Bad query: $value. $reason $accepted")
    if value.contains(',') then rejected("Parameters after `,` aren't supported.")
    else if value.startsWith("-") then rejected("It starts with `-`.")
    else if separators.contains(":::") then rejected("`:::` isn't supported; give the full name.")
    else if separators.sizeIs > 1 && separators.forall(Set(":", "::")) then rejected("A version part isn't supported.")
    else
      (separators, parts) match
        case (Nil, List(prefix))           => checked(prefix, rejected)(OrgPrefix(_))
        case (List(":"), List(org, ""))    => checked(org, rejected)(OrgNames(_))
        case (List(":"), List(org, name))  => checked(org, name, rejected)(Name(_, _, scalaSuffixed = false))
        case (List("::"), List(org, name)) => checked(org, name, rejected)(Name(_, _, scalaSuffixed = true))
        case _ if parts.exists(_.isEmpty)  => rejected("It has an empty part.")
        case _                             => rejected("Its colons match no accepted shape.")
  end parse

  private def checked(
      org: String,
      rejected: String => Either[String, ArtifactQuery]
  )(build: String => ArtifactQuery): Either[String, ArtifactQuery] =
    if org.isEmpty then rejected("It has an empty part.")
    else if !Coordinates.part.matches(org) then rejected(badCharacters)
    else Right(build(org))

  private def checked(
      org: String,
      name: String,
      rejected: String => Either[String, ArtifactQuery]
  )(build: (String, String) => ArtifactQuery): Either[String, ArtifactQuery] =
    if org.isEmpty || name.isEmpty then rejected("It has an empty part.")
    else if !Coordinates.part.matches(org) || !Coordinates.part.matches(name) then rejected(badCharacters)
    else Right(build(org, name))

  private val badCharacters = "Parts may only use letters, digits, `.`, `_`, `-`, and `+`."
end ArtifactQuery
