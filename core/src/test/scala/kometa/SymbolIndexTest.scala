package kometa

import java.util.concurrent.atomic.AtomicInteger
import kometa.TestRepository.*
import kometa.domain.{
  Definition,
  DefinitionName,
  FailedFile,
  GitFailed,
  IndexSnapshot,
  Kind,
  LineRange,
  Location,
  ParseError,
  Signature,
  SourceLine
}
import kyo.*
import kyo.test.*

class SymbolIndexTest extends Test[Any]:
  private val source = "src/A.scala"

  "definitions come from the files a language handles" in:
    for
      repository <- gitRepository
      _ <- write(repository, source, text = "alpha\nbeta")
      _ <- write(repository, "README.md", text = "gamma")
      index <- SymbolIndex.init(repository, handled(repository, FakeLanguage()))
      snapshot <- index.refresh
    yield
      val expected = Chunk(definition("alpha", line = 1), definition("beta", line = 2))
      assert(snapshot == IndexSnapshot(expected, failedFiles = Chunk.empty), snapshot.toString)

  "indexing starts before the first query" in:
    for
      repository <- gitRepository
      _ <- write(repository, source, text = "alpha")
      language = FakeLanguage()
      _ <- SymbolIndex.init(repository, handled(repository, language))
      _ <- awaitParses(language, count = 1)
    yield assert(language.parses.get == 1, language.parses.toString)

  "the first query waits for the indexing started by init" in:
    for
      repository <- gitRepository
      _ <- write(repository, source, text = "alpha")
      // Slow enough that a refresh not waiting would parse the file again.
      language = FakeLanguage(parseMillis = 200)
      index <- SymbolIndex.init(repository, handled(repository, language))
      snapshot <- index.refresh
    yield
      assert(names(snapshot) == Chunk("alpha"), snapshot.toString)
      assert(language.parses.get == 1, language.parses.toString)

  "a file with the same modified time and size is not re-parsed" in:
    for
      repository <- gitRepository
      _ <- write(repository, source, text = "alpha")
      index <- SymbolIndex.init(repository, handled(repository, FakeLanguage()))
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
      index <- SymbolIndex.init(repository, handled(repository, FakeLanguage()))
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

  "a file is re-parsed when its language changes" in:
    for
      repository <- gitRepository
      _ <- write(repository, source, text = "alpha")
      chosen <- AtomicRef.init[LanguageModule](FakeLanguage())
      index <- SymbolIndex.init(repository, chosen.get.map(handled(repository, _)))
      _ <- index.refresh
      _ <- chosen.set(FakeLanguage(prefix = "other."))
      snapshot <- index.refresh
    yield assert(names(snapshot) == Chunk("other.alpha"), snapshot.toString)

  "a file that fails to parse keeps its last good definitions and is named" in:
    for
      repository <- gitRepository
      _ <- write(repository, source, text = "alpha")
      index <- SymbolIndex.init(repository, handled(repository, FakeLanguage()))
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
      index <- SymbolIndex.init(repository, handled(repository, FakeLanguage()))
      _ <- index.refresh
      _ <- Path.run((repository / source).remove)
      snapshot <- index.refresh
    yield assert(snapshot == IndexSnapshot(Chunk.empty, failedFiles = Chunk.empty), snapshot.toString)

  "a tracked file that cannot be inspected keeps its last good definitions and is named" in:
    for
      repository <- gitRepository
      _ <- write(repository, source, text = "alpha")
      _ <- git(repository, "add", source)
      index <- SymbolIndex.init(repository, handled(repository, FakeLanguage()))
      _ <- index.refresh
      // Lets the temporary directory be removed even if the test fails.
      _ <- Scope.ensure(Abort.run(chmod(repository, target = "src", mode = "755")))
      _ <- chmod(repository, target = "src", mode = "000")
      denied <- index.refresh
      _ <- chmod(repository, target = "src", mode = "755")
      restored <- index.refresh
    yield
      val expected = Chunk(definition("alpha", line = 1))
      assert(denied.definitions == expected, denied.toString)
      assert(denied.failedFiles.map(_.path) == Chunk(Path(source)), denied.toString)
      assert(restored == IndexSnapshot(expected, failedFiles = Chunk.empty), restored.toString)

  "a file that cannot be read is retried once access is restored" in:
    for
      repository <- gitRepository
      _ <- write(repository, source, text = "alpha")
      index <- SymbolIndex.init(repository, handled(repository, FakeLanguage()))
      _ <- index.refresh
      _ <- write(repository, source, text = "beta")
      _ <- chmod(repository, target = source, mode = "000")
      denied <- index.refresh
      _ <- chmod(repository, target = source, mode = "644")
      restored <- index.refresh
    yield
      assert(denied.definitions == Chunk(definition("alpha", line = 1)), denied.toString)
      assert(denied.failedFiles.map(_.path) == Chunk(Path(source)), denied.toString)
      val expected = IndexSnapshot(Chunk(definition("beta", line = 1)), failedFiles = Chunk.empty)
      assert(restored == expected, restored.toString)

  /** One method per line, named by `prefix` and the line's text. */
  private class FakeLanguage(parseMillis: Long = 0, prefix: String = "") extends LanguageModule:
    val parses = AtomicInteger()

    def handles(path: Path): Boolean = path.name.exists(_.endsWith(".scala"))

    def outline(path: Path, text: String): Chunk[Definition] < Abort[ParseError] =
      parses.incrementAndGet()
      Thread.sleep(parseMillis)
      if text == "broken" then Abort.fail(ParseError("broken"))
      else Chunk.from(text.linesIterator.zipWithIndex.map((name, index) => definition(prefix + name, line = index + 1)))

  /** git's files that `language` handles, each with `language`. */
  private def handled(repository: Path, language: LanguageModule)(using
      Frame
  ): Chunk[(Path, LanguageModule)] < (Async & Abort[GitFailed]) =
    GitFiles.list(repository).map(_.filter(language.handles).map((_, language)))

  private def definition(name: String, line: Int): Definition =
    Definition(
      DefinitionName(name),
      Kind.Method,
      Location.Workspace(Path(source)),
      SourceLine(line),
      LineRange(SourceLine(line), SourceLine(line)),
      Signature(s"def $name")
    )

  private def names(snapshot: IndexSnapshot): Chunk[String] = snapshot.definitions.map(_.name.value)

  private def awaitParses(language: FakeLanguage, count: Int)(using Frame): Unit < Async =
    if language.parses.get >= count then Kyo.unit
    else Async.sleep(1.millis).andThen(awaitParses(language, count))

  private def lastModified(repository: Path)(using Frame): Long < (Sync & Abort[FileSystemException]) =
    Path.runReadOnly((repository / source).stat).map(_.lastModifiedMs)

  private def setLastModified(repository: Path, epochMs: Long)(using
      Frame
  ): Unit < (Sync & Abort[FileSystemException]) =
    Path.run((repository / source).setLastModified(epochMs))
end SymbolIndexTest
