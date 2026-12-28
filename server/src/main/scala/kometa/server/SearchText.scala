package kometa.server

import java.util.regex.{ Pattern, PatternSyntaxException }
import kometa.domain.{ Artifact, Definition, DefinitionName, JarEntry, Location, ModuleClasspath, SourcesJar }
import kometa.server.domain.{ DependenciesUnavailable, SearchTextInput as Input, TextMatch, TextMatches, Workspace }
import kometa.tasty.Lookup
import kyo.*
import kyo.McpHandler.{ ToolAnnotations, ToolOutcome }

/** Lines matching a regex in dependency sources. */
private[server] object SearchText:
  /** Longer lines show cut around their first match. */
  val maxLineLength = 200

  /** Characters whose escape may fix a pattern that doesn't compile. */
  private val special = "\\()[]{}*+?"

  def handler(
      workspaces: Workspaces,
      dependencies: DependencyIndex,
      fetcher: ArtifactFetcher,
      finder: ArtifactFinder
  )(using
      Frame
  ): McpHandler[Input, ToolOutcome, Nothing] =
    McpHandler.toolRaw[Input](
      name = "search-text",
      description = "Search dependency sources for lines matching a regex.",
      annotations = ToolAnnotations(readOnlyHint = Present(true))
    ): input =>
      input.artifact match
        case Present(artifact) =>
          Progress.run(s"Fetching $artifact")(_ => inArtifact(artifact, fetcher, finder, dependencies, input))
        case Absent =>
          Kyo
            .foreach(input.workspaces)(nameOrPath => workspaces.find(nameOrPath).map(_.toRight(nameOrPath)))
            .map: found =>
              val (unknown, named) = found.partitionMap(identity)
              if unknown.nonEmpty then ToolOutcome.error(workspaces.unknown(unknown))
              else
                val covered = if named.isEmpty then workspaces.all else workspaces.all.filter(named.contains)
                Progress.run(s"Searching ${covered.map(_.name).mkString(", ")}")(_ =>
                  search(covered, dependencies, input)
                )

  /** Searches only `artifact`'s sources jar, indexing it when it matches. */
  def inArtifact(
      artifact: String,
      fetcher: ArtifactFetcher,
      finder: ArtifactFinder,
      dependencies: DependencyIndex,
      input: Input
  )(using
      Frame
  ): ToolOutcome < Async =
    val combined = Chunk("module" -> input.module.nonEmpty, "workspaces" -> input.workspaces.nonEmpty)
      .collect { case (name, true) => name }
    withPattern(input): pattern =>
      ArtifactSources
        .sourcesJar(artifact, combined, fetcher, finder)
        .map:
          case Left(problem) => ToolOutcome.error(problem)
          case Right(jar)    => scan(Chunk(jar), pattern, input, dependencies.await(_, _))
  end inArtifact

  /** Searches `covered`'s sources jars, only those on `input`'s module's classpath when it names one. */
  def search(covered: Chunk[Workspace], dependencies: DependencyIndex, input: Input)(using
      Frame
  ): ToolOutcome < Async =
    withPattern(input): pattern =>
      for
        // Workspaces may list the same jars.
        jars <- Kyo.foreach(covered)(_.sourcesJars.get).map(_.flatten.distinct)
        classpaths <- Kyo.foreach(covered)(_.classpaths.get).map(_.flatten)
        outcome <- onClasspath(jars, classpaths, input.module) match
          case Left(problem)   => Kyo.lift(ToolOutcome.error(problem))
          case Right(searched) => scan(searched, pattern, input, dependencies.await(_, _))
      yield outcome

  /** `jars`, or those whose binary is on `module`'s classpath. */
  private def onClasspath(
      jars: Chunk[SourcesJar],
      classpaths: Chunk[ModuleClasspath],
      module: Maybe[String]
  ): Either[String, Chunk[SourcesJar]] =
    module match
      case Absent     => Right(jars)
      case Present(_) =>
        Inspect
          .ordered(classpaths.filterNot(_.module.isSbtBuild).distinct, module)
          .map: named =>
            val binaries = named.flatMap(_.classpath)
            jars.filter(jar => binaries.exists(Lookup.isBinary(jar.path, _)))

  /** `use`'s answer for `input`'s pattern, or an error when it doesn't compile. */
  private def withPattern(input: Input)(use: Pattern => ToolOutcome < Async)(using Frame): ToolOutcome < Async =
    Result
      .catching[PatternSyntaxException](Pattern.compile(input.pattern))
      .foldOrThrow(use, error => ToolOutcome.error(s"Bad pattern: ${error.getDescription}. ${escaping(input.pattern)}"))

  /** How to escape `pattern`, naming a character whose escape makes it compile when there is one. */
  private def escaping(pattern: String): String =
    special
      .find(character => pattern.contains(character) && compiles(pattern.replace(s"$character", s"\\$character")))
      .fold("Escape regex characters with `\\` to match them literally, e.g. `\\(` for `(`.")(character =>
        s"To match `$character` literally, escape it as `\\$character`."
      )

  private def compiles(pattern: String): Boolean =
    Result.catching[PatternSyntaxException](Pattern.compile(pattern)).isSuccess

  /** Scans `jars`, waiting with `definitions` only for the entries of the matches shown; without their symbols when
    * dependencies are unavailable.
    */
  private def scan(
      jars: Chunk[SourcesJar],
      pattern: Pattern,
      input: Input,
      definitions: (SourcesJar, Set[JarEntry]) => Chunk[Definition] < (Async & Abort[DependenciesUnavailable])
  )(using Frame): ToolOutcome < Async =
    if jars.isEmpty then ToolOutcome.ok(McpContent.Text("No dependency sources jars to search."))
    else
      Abort.recover[TextScan.TooSlow | TextScan.TooDeep](failed(input.pattern, _)):
        for
          found <- TextScan.scan(jars, pattern, input.limit)
          matched = found.matches.groupMap(_.location.jar)(_.location.entry).view.mapValues(_.toSet).toMap
          (byFile, notes) <- Abort.recover[DependenciesUnavailable](problem =>
            (Map.empty[Location, Chunk[Definition]], Chunk(problem.message))
          ):
            Async
              .foreach(jars.filter(jar => matched.contains(jar.path)))(jar => definitions(jar, matched(jar.path)))
              .map(indexed => (indexed.flatten.groupBy(_.location), Chunk.empty[String]))
        yield ToolOutcome.ok(McpContent.Text(render(input.pattern, found, byFile, notes)))

  /** The error for `pattern` failing to match a line. */
  private def failed(pattern: String, failure: TextScan.TooSlow | TextScan.TooDeep): ToolOutcome =
    failure match
      case _: TextScan.TooSlow =>
        ToolOutcome.error(
          s"""Pattern "$pattern" is too slow: one line took too long to match. """ +
            "Simplify it, e.g. drop a leading `.*` or nested repeats like `(a+)+`."
        )
      case _: TextScan.TooDeep =>
        ToolOutcome.error(
          s"""Pattern "$pattern" is too complex: matching one line overflowed the stack. """ +
            "Repeat a character class instead of alternatives, e.g. `[\\w.]+` instead of `(\\w|\\.)+`."
        )

  private def render(
      pattern: String,
      found: TextMatches,
      byFile: Map[Location, Chunk[Definition]],
      notes: Chunk[String]
  ): String =
    val lines = collapsed(found.matches, byFile).map: (matched, symbol, copies) =>
      val place = FindSymbol.place(matched.location, matched.line, copies)
      val shownSymbol = symbol.fold("")(name => s" in ${name.value}")
      s"$place$shownSymbol\n        ${cut(matched.text, matched.matchStart).strip}"
    val more =
      if found.more == 0 then Chunk.empty
      else Chunk(s"… ${found.more} more matching ${if found.more == 1 then "line" else "lines"}, raise limit")
    if lines.isEmpty && more.isEmpty then s"""No lines match "$pattern".""" else (lines ++ more ++ notes).mkString("\n")

  /** `line`, or its `maxLineLength` characters from a little before `matchStart` when longer. */
  private def cut(line: String, matchStart: Int): String =
    if line.length <= maxLineLength then line
    else
      val start = (matchStart - maxLineLength / 4).max(0).min(line.length - maxLineLength)
      val end = start + maxLineLength
      (if start > 0 then "…" else "") + line.substring(start, end) + (if end < line.length then "…" else "")

  /** What makes matches copies of each other. */
  private type CopyKey = (Artifact, JarEntry, Maybe[DefinitionName], String)

  /** Each match with its symbol, followed by the same lines of other versions of its artifact. */
  private def collapsed(
      matches: Chunk[TextMatch],
      byFile: Map[Location, Chunk[Definition]]
  ): Chunk[(TextMatch, Maybe[DefinitionName], Chunk[Location.Dependency])] =
    val symbols = matches.map(matched => matched -> enclosing(matched, byFile.getOrElse(matched.location, Chunk.empty)))
    def copyKey(matched: TextMatch, symbol: Maybe[DefinitionName]): CopyKey =
      (matched.location.artifact, matched.location.entry, symbol, matched.text)
    // The n-th same-key match in a jar pairs with the n-th in each other jar.
    val ordinals: Map[TextMatch, Int] = symbols
      .groupBy((matched, symbol) => (copyKey(matched, symbol), matched.location.jar))
      .values
      .flatMap(_.map(_._1).zipWithIndex)
      .toMap
    def key(matched: TextMatch, symbol: Maybe[DefinitionName]): (CopyKey, Int) =
      (copyKey(matched, symbol), ordinals(matched))
    val byKey = symbols.groupBy(key)
    symbols
      .distinctBy(key)
      .map: (first, symbol) =>
        val copies = byKey(key(first, symbol)).drop(1).map(_._1.location)
        (first, symbol, copies)
  end collapsed

  /** The innermost of `definitions` whose lines contain `matched`'s line. */
  private def enclosing(matched: TextMatch, definitions: Chunk[Definition]): Maybe[DefinitionName] =
    val line = matched.line.value
    val containing =
      definitions.filter(definition => definition.lines.first.value <= line && line <= definition.lines.last.value)
    // On a tie, a nested definition's name is longer than its owner's.
    Maybe
      .fromOption(
        containing.minByOption(definition =>
          (definition.lines.last.value - definition.lines.first.value, -definition.name.value.length)
        )
      )
      .map(_.name)
end SearchText
