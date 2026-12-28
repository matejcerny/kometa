package kometa.server

import java.util.regex.Pattern
import kometa.domain.{ BuildFailure, Module, ModuleName, Platform, ScalaVersion }
import kometa.server.domain.{ ArtifactQuery, FetchFailed, FindArtifactInput as Input, LatestVersions, Workspace }
import kyo.*
import kyo.McpHandler.{ ToolAnnotations, ToolOutcome }

/** Published orgs, names, and latest versions, looked up with `cs`. */
private[server] object FindArtifact:
  /** Longer lists of orgs or names show cut. */
  val maxLines = 50

  // Platform, Scala version, then sbt version, e.g. `_sjs1_3`, `_3.0.0-RC1` or `_2.12_1.0`.
  private val suffixed =
    """(.+?)(_(?:(?:sjs|native)[0-9.]+(?:-[A-Za-z0-9]+)?_|sbt2_)?(?:3|\d+\.\d+(?:\.\d+)?(?:-[A-Za-z0-9]+)?)(?:_\d+\.\d+)?)""".r

  private val sbtMajor = """(?m)^\s*sbt\.version\s*=\s*(\d+)""".r

  /** What a `::` name ends with. */
  private enum Suffix:
    /** E.g. `_3` or `_2.13`; empty for a `:` name. */
    case Exact(value: String)

    /** The newest published `_<platform><version>_<scala>`, e.g. `_native0.5_3`: the classpath shows no version. */
    case Newest(platform: String, scala: String)

  def handler(workspaces: Workspaces, finder: ArtifactFinder)(using Frame): McpHandler[Input, ToolOutcome, Nothing] =
    McpHandler.toolRaw[Input](
      name = "find-artifact",
      description = "Find published library orgs, names, or latest versions, and the versions modules use.",
      annotations = ToolAnnotations(readOnlyHint = Present(true))
    ): input =>
      answer(input, workspaces, finder)

  /** What `finder` publishes for `input`'s query, or the error to answer; a name also gets the versions in use. */
  def answer(input: Input, workspaces: Workspaces, finder: ArtifactFinder)(using Frame): ToolOutcome < Async =
    val query = input.query
    Progress.run(s"Looking up $query"): progress =>
      ArtifactQuery.parse(query) match
        case Left(problem)                          => ToolOutcome.error(problem)
        case Right(ArtifactQuery.OrgPrefix(prefix)) =>
          replied(finder.complete(prefix).map(listed(query, Chunk.empty, _)))
        case Right(ArtifactQuery.OrgNames(org)) =>
          replied(finder.complete(s"$org:").map(names => listed(query, Chunk.empty, grouped(names))))
        case Right(ArtifactQuery.Name(org, name, scalaSuffixed)) =>
          covered(input.workspace, workspaces).map:
            case Left(problem)  => ToolOutcome.error(problem)
            case Right(inScope) =>
              def found(suffix: Suffix): ToolOutcome < Async =
                replied(
                  versions(query, org, name, suffix, finder).map(text =>
                    inUse(inScope, org, name).map(withUses(text, _))
                  )
                )
              if scalaSuffixed then withSuffix(input, workspaces, progress)(found) else found(Suffix.Exact(""))
  end answer

  /** Every workspace, or only the one named. */
  private def covered(nameOrPath: Maybe[String], workspaces: Workspaces)(using
      Frame
  ): Either[String, Chunk[Workspace]] < Sync =
    nameOrPath match
      case Absent     => Right(workspaces.all)
      case Present(_) => workspaces.select(nameOrPath).map(_.map(Chunk(_)))

  /** Runs `use` with the suffix `::` adds: `_3`, or that of `input`'s module, asking sbt when saved data lacks it. */
  private def withSuffix(input: Input, workspaces: Workspaces, progress: Progress)(use: Suffix => ToolOutcome < Async)(
      using Frame
  ): ToolOutcome < Async =
    input.module match
      case Absent        => use(Suffix.Exact("_3"))
      case Present(name) =>
        workspaces
          .select(input.workspace)
          .map:
            case Left(problem)    => ToolOutcome.error(problem)
            case Right(workspace) =>
              saved(workspace, ModuleName(name)).map:
                case Present(suffix) => use(suffix)
                case Absent          =>
                  workspaces.calling:
                    Abort.recover[BuildFailure](failure => ToolOutcome.error(failure.message)):
                      progress
                        .update(s"Loading the sbt build of ${workspace.name}")
                        .andThen(fromSbt(workspace, ModuleName(name)))
                        .map:
                          case Left(problem) => ToolOutcome.error(problem)
                          case Right(suffix) => progress.update(s"Looking up ${input.query}").andThen(use(suffix))

  /** The suffix of module `name`, from `workspace`'s sbt. */
  private def fromSbt(workspace: Workspace, name: ModuleName)(using
      Frame
  ): Either[String, Suffix] < (Async & Abort[BuildFailure]) =
    workspace.listing.modules.map: modules =>
      BuildTool.named(modules, name, platform = Absent).map(_.head) match
        case Left(problem)                      => Left(problem)
        case Right(module) if module.isSbtBuild => sbtPlugin(workspace.path).map(Right(_))
        case Right(module)                      =>
          // The first listing loads the build's sources.
          Kyo
            .zip(workspace.buildSources.get, workspace.classpaths.get)
            .map: (build, classpaths) =>
              val jars = classpaths.find(_.module.id == module.id).fold(Chunk.empty[Path])(_.classpath)
              build
                .flatMap(sources => Maybe.fromOption(sources.modules.find(_.module == module.id)))
                .map(found => suffixOf(module, found.scalaVersion, jars))
                .toRight(s"The build Kometa loaded lacks $name. Run import-build, then try again.")

  /** sbt 2 plugins end with `_sbt2_3`, sbt 1 plugins with `_2.12_1.0`. */
  private def sbtPlugin(workspace: Path)(using Frame): Suffix < Sync =
    val properties = workspace / "project" / "build.properties"
    Abort
      .recover[FileSystemException](_ => "")(Path.runReadOnly(properties.read))
      .map: text =>
        sbtMajor.findFirstMatchIn(text).map(_.group(1)) match
          case Some("2") => Suffix.Exact("_sbt2_3")
          case _         => Suffix.Exact("_2.12_1.0")

  /** `text` and the versions in use under `In use:`, when any are. */
  private def withUses(text: String, uses: Chunk[String]): String =
    if uses.isEmpty then text else (Chunk(text, "In use:") ++ uses.map(use => s"  $use")).mkString("\n")

  /** The versions of `org`'s `name`, in any suffix variant, that `covered`'s modules compile against, e.g.
    * `io.getkyo:kyo-core_3:0.18.0 in kometa: core, core-test`.
    */
  private def inUse(covered: Chunk[Workspace], org: String, name: String)(using Frame): Chunk[String] < Sync =
    val base = baseName(name)
    val orgFolders = Chunk.from(org.split('.'))
    Kyo
      .foreach(covered): workspace =>
        workspace.classpaths.get.map: classpaths =>
          for
            classpath <- classpaths
            jar <- classpath.classpath
            artifact <- used(jar, orgFolders, base).toChunk
          yield ((s"$org:$artifact", workspace.name.value), classpath.module.name.value)
      .map: found =>
        Chunk
          .from(found.flatten.groupMap(_._1)(_._2).toSeq.sortBy(_._1))
          .map:
            case ((artifact, workspace), modules) =>
              s"$artifact in $workspace: ${modules.distinct.sorted.mkString(", ")}"
  end inUse

  /** `artifact:version` of `jar`, in Coursier's cache layout, when it is in `orgFolders` with base name `base`. */
  private def used(jar: Path, orgFolders: Chunk[String], base: String): Maybe[String] =
    val parts = jar.parts
    parts.takeRight(3) match
      case Seq(artifact, version, file)
          if file == s"$artifact-$version.jar" && parts.dropRight(3).endsWith(orgFolders) &&
            baseName(artifact) == base =>
        Present(s"$artifact:$version")
      case _ => Absent

  /** `name` without its Scala suffix. */
  private def baseName(name: String): String =
    name match
      case suffixed(base, _) => base
      case unsuffixed        => unsuffixed

  /** The suffix of module `name`, from `workspace`'s saved classpaths and sources. */
  private def saved(workspace: Workspace, name: ModuleName)(using Frame): Maybe[Suffix] < Sync =
    Kyo
      .zip(workspace.classpaths.get, workspace.buildSources.get)
      .map: (classpaths, build) =>
        val sources = build.fold(workspace.savedSources)(_.modules)
        Maybe
          .fromOption(classpaths.find(_.module.name == name))
          .flatMap(classpath =>
            Maybe
              .fromOption(sources.find(_.module == classpath.module.id))
              .map(found => suffixOf(classpath.module, found.scalaVersion, classpath.classpath))
          )

  /** `module`'s suffix; a Scala.js or Native one takes its platform version from `jars`, its classpath. */
  private def suffixOf(module: Module, scalaVersion: ScalaVersion, jars: Chunk[Path]): Suffix =
    val scala = binary(scalaVersion)
    module.platform match
      case Platform.Jvm    => Suffix.Exact(s"_$scala")
      case Platform.Js     => onClasspath(jars, "sjs", scala)
      case Platform.Native => onClasspath(jars, "native", scala)

  /** The `_<platform><version>_<scala>` the first such jar of `jars` has, else the newest published. */
  private def onClasspath(jars: Chunk[Path], platform: String, scala: String): Suffix =
    val variant = s".+(_$platform\\d+(?:\\.\\d+)*_${Pattern.quote(scala)})-.+\\.jar".r
    jars
      .map(_.name)
      .collectFirst { case Present(variant(suffix)) => suffix }
      .fold(Suffix.Newest(platform, scala))(Suffix.Exact(_))

  /** `3` for Scala 3, else the major and minor version, e.g. `2.13`. */
  private def binary(scalaVersion: ScalaVersion): String =
    if scalaVersion.value.startsWith("3.") then "3" else scalaVersion.value.split('.').take(2).mkString(".")

  /** The latest versions of `org`'s `name` with `suffix`, or the names starting with `name` when none are published. */
  private def versions(query: String, org: String, name: String, suffix: Suffix, finder: ArtifactFinder)(using
      Frame
  ): String < (Async & Abort[FetchFailed]) =
    suffix match
      case Suffix.Exact(value)            => latestOf(query, org, name, value, finder)
      case Suffix.Newest(platform, scala) =>
        finder
          .complete(s"$org:$name")
          .map: names =>
            newest(names, name, platform, scala) match
              case Present(found) => latestOf(query, org, name, found, finder)
              case Absent         =>
                listed(
                  query,
                  Chunk(s"No ${name}_$platform…_$scala published. Names starting with $name:"),
                  grouped(names)
                )

  /** The suffix of the newest `_<platform><version>_<scala>` variant of `name` among `names`. */
  private def newest(names: Chunk[String], name: String, platform: String, scala: String): Maybe[String] =
    val variant = s"${Pattern.quote(name)}(_$platform(\\d+(?:\\.\\d+)*)_${Pattern.quote(scala)})".r
    val found = names.collect:
      case variant(suffix, version) => (suffix, version.split('.').map(_.toIntOption.getOrElse(0)).toList)
    Maybe.fromOption(found.maxByOption(_._2)(using Ordering.Implicits.seqOrdering)).map(_._1)

  /** The latest versions of `org`'s `name` with `suffix`, as coordinates; `::` stays only where it means `_3`. */
  private def latestOf(query: String, org: String, name: String, suffix: String, finder: ArtifactFinder)(using
      Frame
  ): String < (Async & Abort[FetchFailed]) =
    val shown = if suffix.isEmpty || suffix == "_3" then query else s"$org:$name$suffix"
    val full = s"$name$suffix"
    finder
      .latestVersions(org, full)
      .map:
        case LatestVersions.Stable(stable, newerPreRelease) =>
          val newer = newerPreRelease.map(version => s"Pre-releases also exist, newest ${version.value}.")
          (Chunk(s"$shown:${stable.value}") ++ newer.toChunk).mkString("\n")
        case LatestVersions.PreReleasesOnly(newest) =>
          s"$shown:${newest.value}\nNo stable version; this is the newest pre-release."
        case LatestVersions.NoVersions =>
          val heading = Chunk(s"No versions of $shown. Names starting with $name:")
          finder
            .complete(s"$org:$name")
            .map: names =>
              if names.contains(full) then
                s"$shown exists, but cs found no versions of it. A repository may be unreachable."
              else listed(query, heading, grouped(names))
  end latestOf

  /** `lines` under `heading`, cut at `maxLines`, or that nothing matches `query`. */
  private def listed(query: String, heading: Chunk[String], lines: Chunk[String]): String =
    val more = lines.size - maxLines
    val shown = if more > 0 then lines.take(maxLines) :+ s"… $more more; give a longer query." else lines
    if lines.isEmpty then s"Nothing published matches $query. cs also finds nothing when a repository is unreachable."
    else (heading ++ shown).mkString("\n")

  /** `names` by base name, in order, each with its Scala suffixes, e.g. `kyo-core: _3, _sjs1_3`. */
  private def grouped(names: Chunk[String]): Chunk[String] =
    val split = names.map:
      case suffixed(base, suffix) => (base, suffix)
      case name                   => (name, "")
    // An unsuffixed name stays apart from suffixed ones of the same base.
    val suffixes = split.groupMap((base, suffix) => (base, suffix.nonEmpty))(_._2)
    split
      .map((base, suffix) => (base, suffix.nonEmpty))
      .distinct
      .map:
        case (base, true)  => s"$base: ${suffixes((base, true)).mkString(", ")}"
        case (base, false) => base

  /** `reply` as the answer, or `cs`'s error. */
  private def replied(reply: String < (Async & Abort[FetchFailed]))(using Frame): ToolOutcome < Async =
    Abort.recover[FetchFailed](failed => ToolOutcome.error(failed.message))(
      reply.map(text => ToolOutcome.ok(McpContent.Text(text)))
    )
end FindArtifact
