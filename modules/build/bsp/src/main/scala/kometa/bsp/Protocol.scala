package kometa.bsp

import kometa.Position
import kyo.*

/** BSP wire messages. Field names match the BSP spec; fields Kometa doesn't read are not modelled. */
private[bsp] object Protocol:
  val bspVersion = "2.1.0"

  final case class BuildClientCapabilities(languageIds: List[String]) derives Schema

  final case class InitializeBuildParams(
      displayName: String,
      version: String,
      bspVersion: String,
      rootUri: String,
      capabilities: BuildClientCapabilities
  ) derives Schema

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

  final case class SourcesParams(targets: Chunk[BuildTargetId]) derives Schema

  /** `kind`: 1 for a file, 2 for a directory. */
  final case class SourceItem(uri: String, kind: Int, generated: Boolean) derives Schema

  final case class SourcesItem(target: BuildTargetId, sources: Chunk[SourceItem]) derives Schema

  final case class SourcesResult(items: Chunk[SourcesItem]) derives Schema

  final case class OutputPathsParams(targets: Chunk[BuildTargetId]) derives Schema

  final case class OutputPathItem(uri: String) derives Schema

  final case class OutputPathsItem(target: BuildTargetId, outputPaths: Chunk[OutputPathItem]) derives Schema

  final case class OutputPathsResult(items: Chunk[OutputPathsItem]) derives Schema

  final case class CompileParams(targets: Chunk[BuildTargetId], originId: String) derives Schema

  final case class CompileResult(statusCode: Int) derives Schema

  final case class TestParams(
      targets: Chunk[BuildTargetId],
      originId: String,
      dataKind: String,
      data: ScalaTestParams
  ) derives Schema

  final case class ScalaTestParams(testClasses: Chunk[TestClasses]) derives Schema

  final case class TestResult(statusCode: Int) derives Schema

  final case class TextDocumentIdentifier(uri: String) derives Schema

  given Schema[Position] = Schema.derived

  final case class Range(start: Position, end: Position) derives Schema

  final case class Diagnostic(range: Range, severity: Maybe[Int] = Absent, message: String) derives Schema

  final case class TaskId(id: String) derives Schema

  final case class TaskStartParams(
      taskId: TaskId,
      message: Maybe[String] = Absent,
      dataKind: Maybe[String] = Absent,
      data: Maybe[Structure.Value] = Absent
  ) derives Schema

  /** `data` of a task start with `dataKind` "compile-task". */
  final case class CompileTask(target: BuildTargetId) derives Schema

  final case class TaskProgressParams(
      taskId: TaskId,
      message: Maybe[String] = Absent,
      progress: Maybe[Long] = Absent,
      total: Maybe[Long] = Absent
  ) derives Schema

  final case class TaskFinishParams(taskId: TaskId, message: Maybe[String] = Absent) derives Schema

  /** `type`: 1 error, 2 warning, 3 info, 4 log. */
  final case class LogMessageParams(`type`: Int, message: String) derives Schema

  final case class PublishDiagnosticsParams(
      textDocument: TextDocumentIdentifier,
      buildTarget: BuildTargetId,
      diagnostics: Chunk[Diagnostic],
      reset: Boolean
  ) derives Schema
end Protocol
