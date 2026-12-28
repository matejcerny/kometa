package kometa.server

import kyo.*

object FakeCs:
  /** A `cs` that runs the shell code `answer` when called with `arguments`, and fails otherwise. */
  def apply(arguments: String, answer: String)(using Frame): String < (Async & Scope & Abort[Any]) =
    for
      folder <- Path.run(Path.tempDir("kometa-cs"))
      program = folder / "cs"
      _ <- Path.run(
        program.write(
          s"""#!/bin/sh
             |if [ "$$*" != "$arguments" ]; then echo "Unexpected arguments: $$*" >&2; exit 2; fi
             |$answer
             |""".stripMargin
        )
      )
      _ <- Command("chmod", "+x", program.toString).stdin("").waitForSuccess
    yield program.toString
end FakeCs
