package kometa.server.domain

/** What an `artifact` input asks to fetch. */
private[server] enum ArtifactRequest derives CanEqual:
  /** Fetched unchanged: coordinates with a version, or a `:::` artifact at `latest.stable`. */
  case Given(coordinates: Coordinates)

  /** A `:` or `::` artifact without a version; `name` has the `_3` that `::` adds. */
  case Unpinned(org: String, name: String)

private[server] object ArtifactRequest:
  /** `value`, if `Coordinates.parse` accepts it. */
  def parse(value: String): Either[String, ArtifactRequest] =
    Coordinates
      .parse(value)
      .map: coordinates =>
        (":+".r.findAllIn(value).toList, value.split(":+").toList) match
          case (List(":"), List(org, name))  => Unpinned(org, name)
          case (List("::"), List(org, name)) => Unpinned(org, s"${name}_3")
          case _                             => Given(coordinates)
