package kometa.server.domain

/** A workspace's folder name. */
opaque type WorkspaceName = String

object WorkspaceName:
  def apply(value: String): WorkspaceName = value

  given CanEqual[WorkspaceName, WorkspaceName] = CanEqual.derived

  extension (name: WorkspaceName) def value: String = name
