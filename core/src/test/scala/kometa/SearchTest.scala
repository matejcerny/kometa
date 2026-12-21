package kometa

import kometa.domain.{
  Artifact,
  Definition,
  DefinitionName,
  JarEntry,
  Kind,
  LineRange,
  Location,
  Signature,
  SourceLine,
  Version
}
import kyo.*
import kyo.test.*

class SearchTest extends Test[Any]:
  private val flatMap = definition("cats.effect.IO.flatMap", Kind.Method)
  private val flatMapOrElse = definition("cats.effect.IO.flatMapOrElse", Kind.Method)
  private val flatten = definition("cats.effect.IO.flatten", Kind.Method)
  private val stackFlatMap = definition("cats.effect.Stack.stackFlatMap", Kind.Method)
  private val flatMapClass = definition("cats.FlatMap", Kind.Trait)
  private val givenOrdering = definition("kometa.given_Ordering_Version", Kind.Given)

  private val all = Chunk(stackFlatMap, flatMapOrElse, flatten, flatMap, flatMapClass, givenOrdering)

  "exact matches come before prefix matches, then contains matches" in:
    val found = Search(all, query = "flatMap", kinds = Set.empty)
    assert(found == Chunk(flatMap, flatMapClass, flatMapOrElse, stackFlatMap), found.toString)

  "matching ignores case" in:
    val found = Search(all, query = "FLATTEN", kinds = Set.empty)
    assert(found == Chunk(flatten), found.toString)

  "the full name matches exactly and as a prefix" in:
    val exact = Search(all, query = "cats.effect.IO.flatten", kinds = Set.empty)
    val prefix = Search(all, query = "cats.effect.IO.", kinds = Set.empty)
    assert(exact == Chunk(flatten), exact.toString)
    assert(prefix == Chunk(flatMapOrElse, flatten, flatMap), prefix.toString)

  "an anonymous given is found by its type arguments" in:
    val found = Search(all, query = "version", kinds = Set.empty)
    assert(found == Chunk(givenOrdering), found.toString)

  "kinds filter the matches" in:
    val found = Search(all, query = "flatMap", kinds = Set(Kind.Trait, Kind.Given))
    assert(found == Chunk(flatMapClass), found.toString)

  "limit keeps the best matches" in:
    val found = Search(all, query = "flatMap", kinds = Set.empty, limit = 2)
    assert(found == Chunk(flatMap, flatMapClass), found.toString)

  "matching case comes first within a rank" in:
    val testValue = definition("kometa.ConnectionTest.workspace", Kind.Val)
    val workspaceClass = definition("kometa.Workspace", Kind.Class)
    val found = Search(Chunk(testValue, workspaceClass), query = "Workspace", kinds = Set.empty)
    assert(found == Chunk(workspaceClass, testValue), found.toString)

  "main sources come before test sources within a rank" in:
    val inTest = definition("kometa.Workspace", Kind.Class, path = "core/src/test/scala/Workspace.scala")
    val inMain = definition("kometa.Workspace", Kind.Class, path = "core/src/main/scala/Workspace.scala")
    val found = Search(Chunk(inTest, inMain), query = "Workspace", kinds = Set.empty)
    assert(found == Chunk(inMain, inTest), found.toString)

  "workspace sources, test sources too, come before dependencies within a rank" in:
    val inDependency = dependency("kometa.Workspace")
    val inTest = definition("kometa.Workspace", Kind.Class, path = "core/src/test/scala/Workspace.scala")
    val found = Search(Chunk(inDependency, inTest), query = "Workspace", kinds = Set.empty)
    assert(found == Chunk(inTest, inDependency), found.toString)

  "a dependency's definition contains the query only in its simple name" in:
    val inPackage = dependency("fs2.io.Watcher")
    val inName = dependency("cats.effect.SyncIO")
    val found = Search(Chunk(inPackage, inName), query = "io", kinds = Set.empty)
    assert(found == Chunk(inName), found.toString)

  "the default limit is 50" in:
    val many = Chunk.from((1 to 60).map(number => definition(s"kometa.Value$number", Kind.Val)))
    val found = Search(many, query = "value", kinds = Set.empty)
    assert(found == many.take(50), found.size.toString)

  private def dependency(name: String): Definition =
    val location =
      Location.Dependency(
        Path("/cats-effect.jar"),
        Artifact("cats-effect_3"),
        Present(Version("3.7.1")),
        JarEntry("IO.scala")
      )
    Definition(
      DefinitionName(name),
      Kind.Class,
      location,
      line = SourceLine(1),
      LineRange(SourceLine(1), SourceLine(1)),
      signature = Signature(name)
    )
  end dependency

  private def definition(name: String, kind: Kind, path: String = "src/A.scala"): Definition =
    Definition(
      DefinitionName(name),
      kind,
      Location.Workspace(Path(path)),
      line = SourceLine(1),
      LineRange(SourceLine(1), SourceLine(1)),
      signature = Signature(name)
    )
end SearchTest
