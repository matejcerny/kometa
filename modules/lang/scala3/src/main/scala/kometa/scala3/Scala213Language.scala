package kometa.scala3

import kometa.LanguageModule
import kometa.domain.{ Definition, Location, ParseError, Signature }
import kyo.*
import scala.meta.{ Stat, * }

/** Scala 2.13 sources, outlined by scalameta. */
object Scala213Language extends LanguageModule:
  def handles(path: Path): Boolean = Scala3Language.handles(path)

  def outline(path: Path, text: String): Chunk[Definition] < Abort[ParseError] =
    Abort.get(Scala3Language.outlineScala213(Location.Workspace(path), text))

  /** The names in each term parameter clause of an outlined method, constructor or class; Absent when it doesn't parse.
    */
  def paramNames(signature: Signature): Maybe[Chunk[Chunk[String]]] =
    parsed(signature).map:
      case method: Decl.Def            => clauses(method.paramClauses)
      case method: Defn.Def            => clauses(method.paramClauses)
      case constructor: Ctor.Secondary => clauses(constructor.paramClauses)
      case classDefinition: Defn.Class => clauses(classDefinition.ctor.paramClauses)
      case _                           => Chunk.empty

  /** Whether an outlined definition is `private` or `private[x]`, not counting a class's constructor; false when it
    * doesn't parse.
    */
  def isPrivate(signature: Signature): Boolean =
    parsed(signature).exists:
      case definition: Stat.WithMods => hasPrivate(definition.mods)
      case _                         => false

  /** Whether an outlined class's constructor or a secondary constructor is `private` or `private[x]`; false when it
    * doesn't parse.
    */
  def isPrivateConstructor(signature: Signature): Boolean =
    parsed(signature).exists:
      case classDefinition: Defn.Class => hasPrivate(classDefinition.ctor.mods)
      case constructor: Ctor.Secondary => hasPrivate(constructor.mods)
      case _                           => false

  private def hasPrivate(mods: Seq[Mod]): Boolean =
    mods.exists:
      case _: Mod.Private => true
      case _              => false

  private def parsed(signature: Signature): Maybe[Stat] =
    def parsedAs(text: String, dialect: Dialect): Maybe[Stat] =
      Maybe.fromOption(dialect(Input.String(text)).parse[Stat].toOption)
    // Source3 only as a retry: it parses some plain 2.13 code differently.
    def parsedIn(text: String): Maybe[Stat] =
      parsedAs(text, dialects.Scala213).orElse(parsedAs(text, dialects.Scala213Source3))
    // A constructor needs a body to parse.
    parsedIn(signature.value).orElse(parsedIn(s"${signature.value} = this()"))

  private def clauses(params: Seq[Term.ParamClause]): Chunk[Chunk[String]] =
    Chunk.from(params).map(clause => Chunk.from(clause.values).map(_.name.value))
end Scala213Language
