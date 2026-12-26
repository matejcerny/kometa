package kometa.scala3

import kometa.*
import kometa.domain.*
import kyo.*
import scala.annotation.tailrec
import scala.meta.{ Stat, * }
import scala.util.control.Exception.catching

/** Scala 3 sources, outlined by scalameta. */
object Scala3Language extends LanguageModule:
  /** Skips scripts, `.sbt` files and the sbt build in `project/`. */
  def handles(path: Path): Boolean =
    path.name.exists(_.endsWith(".scala")) && !path.parts.headOption.contains("project")

  /** Retries a file Scala 3 rejects as Scala 2.13, failing with Scala 3's error. */
  def outline(path: Path, text: String): Chunk[Definition] < Abort[ParseError] =
    val location = Location.Workspace(path)
    val outlined = outlineAs(location, text, dialects.Scala3) match
      case Left(error) => outlineScala213(location, text).left.map(_ => error)
      case parsed      => parsed
    Abort.get(outlined)

  /** Parses Scala 2 artifacts' entries as Scala 2, everything else as Scala 3. */
  def outline(location: Location, text: String): Either[ParseError, Chunk[Definition]] =
    if isScala2(location) then outlineScala213(location, text) else outlineAs(location, text, dialects.Scala3)

  /** Retries a file Scala 2.13 rejects with `-Xsource:3` syntax, failing with Scala 2.13's error. */
  private[scala3] def outlineScala213(location: Location, text: String): Either[ParseError, Chunk[Definition]] =
    // Not Source3 first: it parses some plain 2.13 code differently.
    outlineAs(location, text, dialects.Scala213) match
      case Left(error) => outlineAs(location, text, dialects.Scala213Source3).left.map(_ => error)
      case parsed      => parsed

  private def outlineAs(
      location: Location,
      text: String,
      dialect: Dialect
  ): Either[ParseError, Chunk[Definition]] =
    // Scalameta's parser and printer recurse once per nesting level.
    catching(classOf[StackOverflowError])
      .opt(parse(location, text, dialect))
      .getOrElse(Left(ParseError("nested too deeply")))

  private val scala2Suffix = """.*_2\.\d+""".r

  /** Scala 2's own jars have no `_2.x` suffix. */
  private val scala2Jars = Set("scala-library", "scala-reflect", "scala-compiler")

  // Scala 2.13 syntax also parses every 2.12 jar we tried.
  private def isScala2(location: Location): Boolean = location match
    case Location.Dependency(_, artifact, version, _) =>
      scala2Suffix.matches(artifact.value) || (scala2Jars(artifact.value) && version.exists(_.value.startsWith("2.")))
    case _ => false

  @tailrec
  private def parse(location: Location, text: String, dialect: Dialect): Either[ParseError, Chunk[Definition]] =
    val input = Input.String(text)
    val parsed = dialect(input).parse[Source] match
      // Capture checking's `^` types parse only with future syntax.
      case _: Parsed.Error if dialect == dialects.Scala3 && text.contains("language.experimental.") =>
        dialects.Scala3Future(input).parse[Source]
      case other => other
    parsed match
      case Parsed.Success(source) =>
        Right(Chunk.from(withLines(source.stats).flatMap(definitions(location, owner = "", _, _)(using dialect))))
      case error: Parsed.Error =>
        deeperColonBody(text, error) match
          case Present(fixed) => parse(location, fixed, dialect)
          case Absent         =>
            Left(ParseError(s"${error.pos.startLine + 1}:${error.pos.startColumn + 1}: ${error.message}"))
  end parse

  /** Scalameta wants a colon body deeper than its leading-dot line; dotc doesn't. */
  private def deeperColonBody(text: String, error: Parsed.Error): Maybe[String] =
    def indent(line: String): Int = line.takeWhile(_.isWhitespace).length
    val lines = text.split("\n", -1).toVector
    val colonLine = error.pos.startLine
    val dotIndent = indent(lines(colonLine))
    val statementIndent =
      lines.take(colonLine).reverseIterator.find(line => !line.isBlank && !line.trim.startsWith(".")).map(indent)
    val following = lines.drop(colonLine + 1)
    val bodyIndent = following.find(!_.isBlank).fold(0)(indent)
    val applies = error.message == "expected fewer-braces method body" && lines(colonLine).trim.startsWith(".") &&
      statementIndent.exists(start => start < bodyIndent && bodyIndent <= dotIndent)
    Maybe.when(applies):
      val (body, rest) = following.span(line => line.isBlank || indent(line) >= bodyIndent)
      val shift = " " * (dotIndent + 2 - bodyIndent)
      (lines.take(colonLine + 1) ++ body.map(line => if line.isBlank then line else shift + line) ++ rest)
        .mkString("\n")
  end deeperColonBody

  /** Each statement but `end` markers, with its lines up to a following `end` marker. */
  private def withLines(stats: List[Stat]): List[(Stat, LineRange)] =
    val following = stats.drop(1).map(Present(_)) :+ Absent
    stats
      .zip(following)
      .collect:
        case (stat, next) if !stat.is[Term.EndMarker] =>
          stat -> lineRange(stat, last = next.filter(_.is[Term.EndMarker]).getOrElse(stat))

  private def lineRange(first: Tree, last: Tree): LineRange =
    LineRange(SourceLine(first.pos.startLine + 1), SourceLine(last.pos.endLine + 1))

  /** @param owner
    *   the enclosing package or definition, empty at the top level
    * @param lines
    *   `stat`'s
    */
  private def definitions(location: Location, owner: String, stat: Stat, lines: LineRange)(using
      Dialect
  ): List[Definition] =
    def define(name: Name, kind: Kind, header: Tree): Definition = defineAs(name.value, name, kind, header)

    def defineAs(simpleName: String, name: Name, kind: Kind, header: Tree): Definition =
      Definition(
        DefinitionName(qualify(owner, simpleName)),
        kind,
        location,
        SourceLine(name.pos.startLine + 1),
        lines,
        Signature(signature(header))
      )

    def members(simpleName: String, template: Template): List[Definition] =
      withLines(template.body.stats).flatMap(definitions(location, qualify(owner, simpleName), _, _))

    def withMembers(name: Name, kind: Kind, header: Tree, template: Template): List[Definition] =
      define(name, kind, header) :: members(name.value, template)

    /** Like `withMembers`, with the constructor's fields: its `val`s, `var`s and a case class's first clause. */
    def withFields(
        name: Name,
        kind: Kind,
        header: Tree,
        constructor: Ctor.Primary,
        isCase: Boolean,
        template: Template
    ): List[Definition] =
      val fields = constructor.paramClauses.toList.zipWithIndex.flatMap: (clause, index) =>
        clause.values.flatMap: param =>
          val mods = plain(param.mods)
          val declared = mods.exists(mod => mod.is[Mod.ValParam] || mod.is[Mod.VarParam])
          Option.when(declared || isCase && index == 0):
            val kind = if mods.exists(_.is[Mod.VarParam]) then Kind.Var else Kind.Val
            val header = param.copy(mods = if declared then mods else mods :+ Mod.ValParam(), default = None)
            Definition(
              DefinitionName(qualify(qualify(owner, name.value), param.name.value)),
              kind,
              location,
              SourceLine(param.name.pos.startLine + 1),
              lineRange(param, param),
              Signature(signature(header))
            )
      define(name, kind, header) :: fields ++ members(name.value, template)
    end withFields

    stat match
      case packageClause: Pkg =>
        withLines(packageClause.body.stats)
          .flatMap(definitions(location, qualify(owner, packageName(packageClause.ref)), _, _))
      case packageObject: Pkg.Object =>
        val header = packageObject.copy(mods = plain(packageObject.mods), templ = this.header(packageObject.templ))
        withMembers(packageObject.name, Kind.Object, header, packageObject.templ)
      case singleton: Defn.Object =>
        val header = singleton.copy(mods = plain(singleton.mods), templ = this.header(singleton.templ))
        withMembers(singleton.name, Kind.Object, header, singleton.templ)
      case classDefinition: Defn.Class =>
        val header =
          classDefinition.copy(mods = plain(classDefinition.mods), templ = this.header(classDefinition.templ))
        val isCase = classDefinition.mods.exists(_.is[Mod.Case])
        withFields(classDefinition.name, Kind.Class, header, classDefinition.ctor, isCase, classDefinition.templ)
      case traitDefinition: Defn.Trait =>
        val header =
          traitDefinition.copy(mods = plain(traitDefinition.mods), templ = this.header(traitDefinition.templ))
        withFields(
          traitDefinition.name,
          Kind.Trait,
          header,
          traitDefinition.ctor,
          isCase = false,
          traitDefinition.templ
        )
      case enumDefinition: Defn.Enum =>
        val header = enumDefinition.copy(mods = plain(enumDefinition.mods), templ = this.header(enumDefinition.templ))
        withFields(enumDefinition.name, Kind.Enum, header, enumDefinition.ctor, isCase = false, enumDefinition.templ)
      case enumCase: Defn.EnumCase =>
        val header = enumCase.copy(mods = plain(enumCase.mods), inits = enumCase.inits.map(withoutArguments))
        List(define(enumCase.name, Kind.EnumCase, header))
      case enumCases: Defn.RepeatedEnumCase =>
        enumCases.cases.map(name =>
          define(name, Kind.EnumCase, enumCases.copy(mods = plain(enumCases.mods), cases = List(name)))
        )
      case instance: Defn.Given =>
        val inits = instance.templ.inits.map(init => withoutArguments(init).copy(tpe = reparsed(init.tpe)))
        val simpleName = givenName(instance.name, inits.map(_.tpe))
        val header = instance.copy(mods = plain(instance.mods), templ = this.header(instance.templ).copy(inits = inits))
        defineAs(simpleName, instance.name, Kind.Given, header) :: members(simpleName, instance.templ)
      case instance: Defn.GivenAlias =>
        val decltpe = reparsed(instance.decltpe)
        val header = instance.copy(mods = plain(instance.mods), decltpe = decltpe, body = unimplemented)
        List(defineAs(givenName(instance.name, List(decltpe)), instance.name, Kind.Given, header))
      case instance: Decl.Given =>
        List(define(instance.name, Kind.Given, instance.copy(mods = plain(instance.mods))))
      case instance: Decl.GivenAnonymous =>
        val decltpe = reparsed(instance.decltpe)
        val header = instance.copy(mods = plain(instance.mods), decltpe = decltpe)
        List(defineAs(givenName(instance.name, List(decltpe)), instance.name, Kind.Given, header))
      case group: Defn.ExtensionGroup =>
        val clause = group.paramClauseGroup.map(signature).mkString
        val stats = group.body match
          case block: Term.Block => block.stats
          case method            => List(method)
        // A lone method's lines include the extension clause.
        val methods = withLines(stats) match
          case List((method, _)) => List(method -> lines)
          case several           => several
        methods
          .flatMap(definitions(location, owner, _, _))
          .map(method =>
            method.copy(kind = Kind.Extension, signature = Signature(s"extension $clause ${method.signature}"))
          )
      case method: Defn.Def =>
        List(define(method.name, Kind.Method, method.copy(mods = plain(method.mods), body = unimplemented)))
      case method: Decl.Def            => List(define(method.name, Kind.Method, method.copy(mods = plain(method.mods))))
      case constructor: Ctor.Secondary =>
        // Copies reprint without the clauses' line breaks.
        val clauses = constructor.paramClauses.map(clause => clause.copy(values = clause.values).syntax)
        val header = plain(constructor.mods).map(_.syntax) :+ s"def this${clauses.mkString}"
        List(
          Definition(
            DefinitionName(qualify(owner, "this")),
            Kind.Method,
            location,
            SourceLine(constructor.name.pos.startLine + 1),
            lines,
            Signature(normalized(header.mkString(" ")))
          )
        )
      case value: Defn.Val =>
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

  private def header(template: Template): Template =
    template.copy(self = Self(Name.Anonymous(), None), stats = Nil, inits = template.inits.map(withoutArguments))

  /** Arguments are bodies; a lambda's statements would join into invalid code. */
  private def withoutArguments(init: Init): Init = init.copy(tpe = init.tpe, name = init.name, argClauses = Nil)

  private def plain(mods: List[Mod]): List[Mod] = mods.filterNot(_.is[Mod.Annot])

  /** Scalameta misparses wildcards in anonymous givens; the type alone parses right. */
  private def reparsed(tpe: Type): Type =
    dialects.Scala3(Input.String(tpe.pos.text)).parse[Type].toOption.getOrElse(tpe)

  /** Mirrors `inventGivenName` in the compiler's `Desugar.scala`. */
  private def givenName(name: Name, implemented: List[Type]): String =
    if name.is[Name.Anonymous] then implemented.map(typeName(_, withArguments = true)).mkString("given_", "_", "")
    else name.value

  private def typeName(tree: Tree, withArguments: Boolean): String =
    def arguments(types: List[Type]): String = types.map(typeName(_, withArguments = false)).mkString("_")
    tree match
      case name: Type.Name                                  => name.value
      case param: Type.Param                                => param.name.value
      case select: Type.Select                              => select.name.value
      case project: Type.Project                            => project.name.value
      case Type.Singleton(Term.Name(value))                 => s"${value}_type"
      case Type.Singleton(Term.Select(_, Term.Name(value))) => s"${value}_type"
      case applied: Type.Apply if withArguments             =>
        s"${typeName(applied.tpe, withArguments)}_${arguments(applied.argClause.values)}"
      case infix: Type.ApplyInfix =>
        if withArguments then s"${infix.op.value}_${arguments(List(infix.lhs, infix.rhs))}" else infix.op.value
      case lambda: Type.Lambda    => typeName(lambda.tpe, withArguments)
      case tuple: Type.Tuple      => arguments(tuple.args)
      case param: Type.TypedParam => typeName(param.typ, withArguments)
      case function: Type.ParamFunctionType if function.paramClause.values.nonEmpty =>
        if withArguments then s"${arguments(function.paramClause.values)}_to_${typeName(function.res, withArguments)}"
        else "Function"
      case other => other.children.iterator.map(typeName(_, withArguments)).find(_.nonEmpty).getOrElse("")
    end match
  end typeName

  private def patternNames(pat: Pat): List[Term.Name] = pat.collect:
    case variable: Pat.Var => variable.name

  /** Copied trees are reprinted without comments; match types still span several lines. */
  private def signature(header: Tree)(using Dialect): String = normalized(header.syntax)

  private def normalized(text: String): String =
    text
      .replaceAll("\\s*\\n\\s*", " ")
      // Scalameta's printer doubles the space before a `?` that follows `?, `.
      .replace(",  ?", ", ?")
      .stripSuffix(" = ???")
      .stripSuffix(" with {}")

  private def packageName(ref: Term): String = ref match
    case Term.Select(qualifier, name) => qualify(packageName(qualifier), name.value)
    case name: Term.Name              => name.value
    case other                        => other.syntax

  private def qualify(owner: String, name: String): String = if owner.isEmpty then name else s"$owner.$name"
end Scala3Language
