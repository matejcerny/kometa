package kometa.server.domain

/** When each workspace's sbt starts. */
enum SbtStart:
  /** At launch, to fetch the sources jars. */
  case AtLaunch

  /** On the workspace's first build call. */
  case OnFirstCall
