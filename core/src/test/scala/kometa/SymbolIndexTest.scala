package kometa

import kometa.TestRepository.*
import kyo.*
import kyo.test.*

class SymbolIndexTest extends Test[Any]:
  private val source = "src/A.scala"

  "definitions come from the files a language handles" in:
    for
      repository <- gitRepository
      _ <- write(repository, source, text = "alpha\nbeta")
      _ <- write(repository, "README.md", text = "gamma")
      index <- SymbolIndex.init(repository, Chunk(FakeLanguage))
      snapshot <- index.refresh
    yield
      val expected = Chunk(definition("alpha", line = 1), definition("beta", line = 2))
      assert(snapshot == IndexSnapshot(expected, failedFiles = Chunk.empty), snapshot.toString)

  "a file with the same modified time and size is not re-parsed" in:
    for
      repository <- gitRepository
      _ <- write(repository, source, text = "alpha")
      index <- SymbolIndex.init(repository, Chunk(FakeLanguage))
      _ <- index.refresh
      modified <- lastModified(repository)
      _ <- write(repository, source, text = "omega")
      _ <- setLastModified(repository, modified)
      snapshot <- index.refresh
    yield assert(names(snapshot) == Chunk("alpha"), snapshot.toString)

  "a file is re-parsed when its size or modified time changes" in:
    for
      repository <- gitRepository
      _ <- write(repository, source, text = "alpha")
      index <- SymbolIndex.init(repository, Chunk(FakeLanguage))
      _ <- index.refresh
      modified <- lastModified(repository)
      _ <- write(repository, source, text = "beta")
      _ <- setLastModified(repository, modified)
      resized <- index.refresh
      _ <- write(repository, source, text = "gamm")
      _ <- setLastModified(repository, modified + 2000)
      touched <- index.refresh
    yield
      assert(names(resized) == Chunk("beta"), resized.toString)
      assert(names(touched) == Chunk("gamm"), touched.toString)

  "a file that fails to parse keeps its last good definitions and is named" in:
    for
      repository <- gitRepository
      _ <- write(repository, source, text = "alpha")
      index <- SymbolIndex.init(repository, Chunk(FakeLanguage))
      _ <- index.refresh
      _ <- write(repository, source, text = "broken")
      failed <- index.refresh
      _ <- write(repository, source, text = "beta")
      fixed <- index.refresh
    yield
      val failure = FailedFile(Path(source), ParseError("broken"))
      assert(failed == IndexSnapshot(Chunk(definition("alpha", line = 1)), Chunk(failure)), failed.toString)
      assert(fixed == IndexSnapshot(Chunk(definition("beta", line = 1)), failedFiles = Chunk.empty), fixed.toString)

  "a tracked file deleted from disk is dropped" in:
    for
      repository <- gitRepository
      _ <- write(repository, source, text = "alpha")
      _ <- git(repository, "add", source)
      index <- SymbolIndex.init(repository, Chunk(FakeLanguage))
      _ <- index.refresh
      _ <- Path.run((repository / source).remove)
      snapshot <- index.refresh
    yield assert(snapshot == IndexSnapshot(Chunk.empty, failedFiles = Chunk.empty), snapshot.toString)

  /** One method per line, named by the line's text. */
  private object FakeLanguage extends LanguageModule:
    def handles(path: Path): Boolean = path.name.exists(_.endsWith(".scala"))

    def outline(path: Path, text: String): Chunk[Definition] < Abort[ParseError] =
      if text == "broken" then Abort.fail(ParseError("broken"))
      else Chunk.from(text.linesIterator.zipWithIndex.map((name, index) => definition(name, line = index + 1)))

  private def definition(name: String, line: Int): Definition =
    Definition(name, Kind.Method, Path(source), line, s"def $name")

  private def names(snapshot: IndexSnapshot): Chunk[String] = snapshot.definitions.map(_.name)

  private def lastModified(repository: Path)(using Frame): Long < (Sync & Abort[FileSystemException]) =
    Path.runReadOnly((repository / source).stat).map(_.lastModifiedMs)

  private def setLastModified(repository: Path, epochMs: Long)(using
      Frame
  ): Unit < (Sync & Abort[FileSystemException]) =
    Path.run((repository / source).setLastModified(epochMs))
end SymbolIndexTest
