package kometa.server.domain

import kometa.domain.ClassName

/** A test that failed or errored, from sbt's JUnit XML report. */
final case class FailedTest(className: ClassName, name: String, message: String) derives CanEqual
