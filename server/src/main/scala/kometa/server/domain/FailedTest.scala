package kometa.server.domain

/** A test that failed or errored, from sbt's JUnit XML report. */
final case class FailedTest(className: String, name: String, message: String) derives CanEqual
