package kometa.server

import kometa.TestRepository.*
import kometa.bsp.BspClient
import kyo.*
import kyo.test.*

class WorkspacesTest extends Test[Any]:
  private val connecting: Workspaces.Connector = _ => Async.never[BspClient]

  "a file belongs to the innermost workspace holding it" in:
    for
      outer <- gitRepository
      inner = outer / "inner"
      _ <- Path.run(inner.mkDir)
      _ <- git(inner, "init", "-q")
      workspaces <- Workspaces.init(Chunk(inner, outer), connecting)
    yield
      val owners = Chunk(inner / "A.scala", outer / "A.scala", outer / "innerSibling" / "A.scala", Path("/A.scala"))
        .map(file => workspaces.containing(file).map(_.path))
      assert(owners == Chunk(Present(inner), Present(outer), Present(outer), Absent), owners.toString)

  "a workspace is named after its folder" in:
    for
      repository <- gitRepository
      workspaces <- Workspaces.init(Chunk(repository), connecting)
    yield
      val names = workspaces.all.map(_.name)
      assert(names == Chunk(repository.name.getOrElse("")), names.toString)
end WorkspacesTest
