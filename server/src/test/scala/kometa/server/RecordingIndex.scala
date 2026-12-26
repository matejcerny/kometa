package kometa.server

import kometa.domain.{ Definition, JarEntry, Kind, SourcesJar }
import kometa.server.domain.{ DependenciesUnavailable, DependencyMatches }
import kyo.*
import kyo.Path.PathStat

/** `underlying`, noting the entries requested. */
final class RecordingIndex private (
    underlying: DependencyIndex,
    val requested: AtomicRef[Chunk[(SourcesJar, Set[JarEntry])]],
    beforePinnedRead: Unit < (Async & Abort[DependenciesUnavailable])
) extends DependencyIndex:
  def search(jars: Chunk[SourcesJar], query: String, kinds: Set[Kind], limit: Int)(using
      Frame
  ): DependencyMatches < Async =
    underlying.search(jars, query, kinds, limit)
  def awaitSearch(jar: SourcesJar, query: String, kinds: Set[Kind], limit: Int)(using
      Frame
  ): Chunk[Definition] < (Async & Abort[DependenciesUnavailable]) =
    underlying.awaitSearch(jar, query, kinds, limit)
  def namedAt(jars: Chunk[SourcesJar], name: String)(using Frame): DependencyIndex.Named < Async =
    underlying.namedAt(jars, name)
  def definitionsAt(jar: SourcesJar, stamp: PathStat, entries: Set[JarEntry])(using
      Frame
  ): Maybe[Chunk[Definition]] < (Async & Abort[DependenciesUnavailable]) =
    requested
      .updateAndGet(_.append((jar, entries)))
      .andThen(beforePinnedRead)
      .andThen(
        underlying.definitionsAt(jar, stamp, entries)
      )
  def awaitNamed(jar: SourcesJar, name: String)(using
      Frame
  ): Chunk[Definition] < (Async & Abort[DependenciesUnavailable]) =
    underlying.awaitNamed(jar, name)
  def types(jars: Chunk[SourcesJar], fullNames: Set[String])(using Frame): DependencyMatches < Async =
    underlying.types(jars, fullNames)
  def awaitTypes(jar: SourcesJar, fullNames: Set[String])(using
      Frame
  ): Chunk[Definition] < (Async & Abort[DependenciesUnavailable]) =
    underlying.awaitTypes(jar, fullNames)
  def index(jars: Chunk[SourcesJar])(using Frame): Unit < Async = underlying.index(jars)
  def await(jar: SourcesJar, entries: Set[JarEntry])(using
      Frame
  ): Chunk[Definition] < (Async & Abort[DependenciesUnavailable]) =
    requested.updateAndGet(_.append((jar, entries))).andThen(underlying.await(jar, entries))
end RecordingIndex

object RecordingIndex:
  def init(underlying: DependencyIndex, beforePinnedRead: Unit < (Async & Abort[DependenciesUnavailable]) = Kyo.unit)(
      using Frame
  ): RecordingIndex < Sync =
    AtomicRef.init(Chunk.empty[(SourcesJar, Set[JarEntry])]).map(new RecordingIndex(underlying, _, beforePinnedRead))
