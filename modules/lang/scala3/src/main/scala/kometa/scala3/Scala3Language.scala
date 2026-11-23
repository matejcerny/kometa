package kometa.scala3

import kometa.*
import kyo.*
import scala.meta.*
import scala.meta.Stat

/** Scala 3 sources, outlined by scalameta. */
object Scala3Language extends LanguageModule:
  def handles(path: Path): Boolean = path.name.exists(_.endsWith(".scala"))

  def outline(path: Path, text: String): Chunk[Definition] < Abort[ParseError] =
    dialects.Scala3(Input.String(text)).parse[Source] match
      case Parsed.Success(source) => Chunk.from(source.stats.flatMap(definitions(path, owner = "", _)))
      case error: Parsed.Error    =>
        Abort.fail(ParseError(s"${error.pos.startLine + 1}:${error.pos.startColumn + 1}: ${error.message}"))

  /** @param owner
    *   the enclosing package or definition, empty at the top level
    */
  private def definitions(path: Path, owner: String, stat: Stat): List[Definition] =
    def define(name: Name, kind: Kind, header: Tree): Definition =
      Definition(qualify(owner, name.value), kind, path, name.pos.startLine + 1, signature(header))

    def withMembers(name: Name, kind: Kind, header: Tree, template: Template): List[Definition] =
      define(name, kind, header) :: template.body.stats.flatMap(definitions(path, qualify(owner, name.value), _))

    stat match
      case packageClause: Pkg =>
        packageClause.body.stats.flatMap(definitions(path, qualify(owner, packageName(packageClause.ref)), _))
      case packageObject: Pkg.Object =>
        val header = packageObject.copy(mods = plain(packageObject.mods), templ = this.header(packageObject.templ))
        withMembers(packageObject.name, Kind.Object, header, packageObject.templ)
      case singleton: Defn.Object =>
        val header = singleton.copy(mods = plain(singleton.mods), templ = this.header(singleton.templ))
        withMembers(singleton.name, Kind.Object, header, singleton.templ)
      case classDefinition: Defn.Class =>
        val header =
          classDefinition.copy(mods = plain(classDefinition.mods), templ = this.header(classDefinition.templ))
        withMembers(classDefinition.name, Kind.Class, header, classDefinition.templ)
      case traitDefinition: Defn.Trait =>
        val header =
          traitDefinition.copy(mods = plain(traitDefinition.mods), templ = this.header(traitDefinition.templ))
        withMembers(traitDefinition.name, Kind.Trait, header, traitDefinition.templ)
      case enumDefinition: Defn.Enum =>
        val header = enumDefinition.copy(mods = plain(enumDefinition.mods), templ = this.header(enumDefinition.templ))
        withMembers(enumDefinition.name, Kind.Enum, header, enumDefinition.templ)
      case enumCase: Defn.EnumCase =>
        List(define(enumCase.name, Kind.EnumCase, enumCase.copy(mods = plain(enumCase.mods))))
      case enumCases: Defn.RepeatedEnumCase =>
        enumCases.cases.map(name =>
          define(name, Kind.EnumCase, enumCases.copy(mods = plain(enumCases.mods), cases = List(name)))
        )
      case instance: Defn.Given if isNamed(instance.name) =>
        val header = instance.copy(mods = plain(instance.mods), templ = this.header(instance.templ))
        withMembers(instance.name, Kind.Given, header, instance.templ)
      case instance: Defn.GivenAlias if isNamed(instance.name) =>
        List(define(instance.name, Kind.Given, instance.copy(mods = plain(instance.mods), body = unimplemented)))
      case instance: Decl.Given if isNamed(instance.name) =>
        List(define(instance.name, Kind.Given, instance.copy(mods = plain(instance.mods))))
      case method: Defn.Def =>
        List(define(method.name, Kind.Method, method.copy(mods = plain(method.mods), body = unimplemented)))
      case method: Decl.Def => List(define(method.name, Kind.Method, method.copy(mods = plain(method.mods))))
      case value: Defn.Val  =>
        value.pats.flatMap: pat =>
          val header = value.copy(mods = plain(value.mods), pats = List(pat), rhs = unimplemented)
          patternNames(pat).map(define(_, Kind.Val, header))
      case value: Decl.Val =>
        value.pats.flatMap: pat =>
          patternNames(pat).map(define(_, Kind.Val, value.copy(mods = plain(value.mods), pats = List(pat))))
      case variable: Defn.Var =>
        variable.pats.flatMap: pat =>
          val header = variable.copy(mods = plain(variable.mods), pats = List(pat), rhs = Some(unimplemented))
          patternNames(pat).map(define(_, Kind.Var, header))
      case variable: Decl.Var =>
        variable.pats.flatMap: pat =>
          patternNames(pat).map(define(_, Kind.Var, variable.copy(mods = plain(variable.mods), pats = List(pat))))
      case alias: Defn.Type => List(define(alias.name, Kind.Type, alias.copy(mods = plain(alias.mods))))
      case alias: Decl.Type => List(define(alias.name, Kind.Type, alias.copy(mods = plain(alias.mods))))
      case _                => Nil
    end match
  end definitions

  private def unimplemented: Term = Term.Name("???")

  private def header(template: Template): Template = template.copy(self = Self(Name.Anonymous(), None), stats = Nil)

  private def plain(mods: List[Mod]): List[Mod] = mods.filterNot(_.is[Mod.Annot])

  private def isNamed(name: Name): Boolean = !name.is[Name.Anonymous]

  private def patternNames(pat: Pat): List[Term.Name] = pat.collect:
    case variable: Pat.Var => variable.name

  /** Copied trees are reprinted without comments; match types still span several lines. */
  private def signature(header: Tree): String =
    header.syntax.replaceAll("\\s*\\n\\s*", " ").stripSuffix(" = ???").stripSuffix(" with {}")

  private def packageName(ref: Term): String = ref match
    case Term.Select(qualifier, name) => qualify(packageName(qualifier), name.value)
    case name: Term.Name              => name.value
    case other                        => other.syntax

  private def qualify(owner: String, name: String): String = if owner.isEmpty then name else s"$owner.$name"
end Scala3Language
