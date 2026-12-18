package kometa.server.domain

import kyo.*
import kyo.schema.doc

private[server] object BuildToolInput:
  val DefaultLimit = 10

private[server] final case class BuildToolInput(
    @doc("file: the module holding path. module: one module. all: every module of a workspace.")
    scope: String,
    @doc("For scope file. Absolute, or relative to Kometa's working folder.") path: Maybe[String] = Absent,
    @doc("For scopes module and all. Name or path of the workspace; omit when there is only one.")
    workspace: Maybe[String] = Absent,
    @doc(
      "For scope module. Module name, as list-modules shows it. With platform, a name without a platform suffix " +
        "is a base name: core with JS is coreJS."
    ) module: Maybe[String] = Absent,
    @doc(
      "For every scope. Only the modules of this platform: JVM, JS or Native. Without it, a file shared across " +
        "platforms uses its JVM module."
    ) platform: Maybe[String] = Absent,
    @doc("For every scope. Most messages to show, errors first.") limit: Int = BuildToolInput.DefaultLimit,
    @doc("For every scope. Show messages in full instead of cut at 2,000 characters.") fullMessages: Boolean = false
) derives Schema
