package kometa.sbt

import kometa.Position
import kyo.*

/** BSP wire messages sbt's `bsp*` commands answer with. Field names match the BSP spec; fields Kometa doesn't read are
  * not modelled.
  */
private[sbt] object Protocol:

  final case class BuildTarget(
      id: BuildTargetId,
      displayName: Maybe[String] = Absent,
      baseDirectory: Maybe[String] = Absent,
      tags: Chunk[String] = Chunk.empty,
      dataKind: Maybe[String] = Absent,
      data: Maybe[Structure.Value] = Absent
  ) derives Schema

  final case class WorkspaceBuildTargetsResult(targets: Chunk[BuildTarget]) derives Schema

  /** `data` of a build target with `dataKind` "scala". */
  final case class ScalaBuildTarget(scalaVersion: String, platform: Int) derives Schema

  /** `data` of a build target with `dataKind` "sbt". */
  final case class SbtBuildTarget(scalaBuildTarget: ScalaBuildTarget) derives Schema

  /** `kind`: 1 for a file, 2 for a directory. */
  final case class SourceItem(uri: String, kind: Int, generated: Boolean) derives Schema

  final case class SourcesItem(target: BuildTargetId, sources: Chunk[SourceItem]) derives Schema

  final case class SourcesResult(items: Chunk[SourcesItem]) derives Schema

  final case class DependencySourcesItem(target: BuildTargetId, sources: Chunk[String]) derives Schema

  final case class DependencySourcesResult(items: Chunk[DependencySourcesItem]) derives Schema

  final case class OutputPathItem(uri: String) derives Schema

  final case class OutputPathsItem(target: BuildTargetId, outputPaths: Chunk[OutputPathItem]) derives Schema

  final case class OutputPathsResult(items: Chunk[OutputPathsItem]) derives Schema

  final case class TextDocumentIdentifier(uri: String) derives Schema

  given Schema[Position] = Schema.derived

  final case class Range(start: Position, end: Position) derives Schema

  final case class Diagnostic(range: Range, severity: Maybe[Int] = Absent, message: String) derives Schema

  final case class PublishDiagnosticsParams(
      textDocument: TextDocumentIdentifier,
      buildTarget: BuildTargetId,
      diagnostics: Chunk[Diagnostic],
      reset: Boolean
  ) derives Schema
end Protocol
