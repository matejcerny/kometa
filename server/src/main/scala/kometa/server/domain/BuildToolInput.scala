package kometa.server.domain

import kyo.*
import kyo.schema.doc

private[server] object BuildToolInput:
  val DefaultLimit = 10

private[server] final case class BuildToolInput(
    @doc("`file`: module containing `path`; `module`: one module; `all`: workspace modules.") scope: String,
    @doc("For `file`. Absolute or relative to Kometa's working directory.") path: Maybe[String] = Absent,
    @doc("For `module` or `all`. Name or path; omit if only one.") workspace: Maybe[String] = Absent,
    @doc("For `module`. Use a listed name or base name with `platform`.") module: Maybe[String] = Absent,
    @doc("JVM, JS, or Native. Shared files default to JVM.") platform: Maybe[String] = Absent,
    @doc("Max messages, errors first.") limit: Int = BuildToolInput.DefaultLimit,
    @doc("Disable 2,000-character truncation.") fullMessages: Boolean = false
) derives Schema
