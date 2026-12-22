package kometa.server.domain

import kometa.domain.{ DefinitionName, JarEntry, Kind, Signature, SourceLine }
import kyo.*

private[server] final case class CachedDefinition(
    name: DefinitionName,
    kind: Kind,
    entry: JarEntry,
    line: SourceLine,
    firstLine: SourceLine,
    lastLine: SourceLine,
    signature: Signature
) derives Schema

private[server] object CachedDefinition:
  given Schema[DefinitionName] = Schema.stringSchema.transform[DefinitionName](DefinitionName(_))(_.value)
  given Schema[JarEntry] = Schema.stringSchema.transform[JarEntry](JarEntry(_))(_.value)
  given Schema[Signature] = Schema.stringSchema.transform[Signature](Signature(_))(_.value)
  given Schema[SourceLine] = Schema.intSchema.transform[SourceLine](SourceLine(_))(_.value)
