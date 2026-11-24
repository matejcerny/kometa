package kometa.server

import kyo.*
import kyo.test.*

class MainTest extends Test[Any]:
  "without arguments the workspace is the current folder" in:
    for
      workspace <- Main.workspace(Chunk.empty)
      current <- Path.cwd.map(folder => Path.runReadOnly(folder.realPath))
    yield assert(workspace == current, workspace.toString)

  "--workspace names the workspace" in:
    for
      folder <- Path.run(Path.tempDir("kometa-workspace"))
      workspace <- Main.workspace(Chunk("--workspace", folder.toString))
      real <- Path.runReadOnly(folder.realPath)
    yield assert(workspace == real, workspace.toString)

  "a missing folder is refused" in:
    Abort
      .run[FileSystemException](Main.workspace(Chunk("--workspace", "/no/such/kometa/folder")))
      .map(result => assert(result.failure.exists(_.isInstanceOf[FileNotFoundException]), result.toString))

  "any other argument is refused" in:
    Abort
      .run[UsageError](Main.workspace(Chunk("--verbose")))
      .map(result => assert(result.isFailure, result.toString))
end MainTest
