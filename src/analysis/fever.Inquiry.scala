                                                                                                  /*
┏━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓
┃                                                                                                  ┃
┃                                 ╭───╮╭───╮                                                       ┃
┃                                 │   ││   │                                                       ┃
┃                                 │   │╰───╯                                                       ┃
┃                                 │   │╭───╮╭───╮╌────╮╭─────────╮                                 ┃
┃                                 │   ││   ││   ╭──╮  ││   ╭─╮   │                                 ┃
┃                                 │   ││   ││   │  ╰──╯│   │ │   │                                 ┃
┃                                 │   ││   ││   │      │   │ │   │                                 ┃
┃                                 │   ││   ││   │      │   ╰─╯   │                                 ┃
┃                                 ╰───╯╰───╯╰───╯      ╰─────╌╰──╯                                 ┃
┃                                                                                                  ┃
┃    LIRA, version 0.1.0.                                                                          ┃
┃    © Copyright 2026 Jon Pretty, Propensive OÜ.                                                   ┃
┃                                                                                                  ┃
┃    The primary distribution site is:                                                             ┃
┃                                                                                                  ┃
┃        https://lira.nexus/                                                                       ┃
┃                                                                                                  ┃
┃    Licensed under the Apache License, Version 2.0 (the "License"); you may not use this file     ┃
┃    except in compliance with the License. You may obtain a copy of the License at                ┃
┃                                                                                                  ┃
┃        https://www.apache.org/licenses/LICENSE-2.0                                               ┃
┃                                                                                                  ┃
┃    Unless required by applicable law or agreed to in writing,  software distributed under the    ┃
┃    License is distributed on an "AS IS" BASIS,  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND,    ┃
┃    either express or implied. See the License for the specific language governing permissions    ┃
┃    and limitations under the License.                                                            ┃
┃                                                                                                  ┃
┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛
                                                                                                  */
package fever

import scala.collection.mutable.ArrayBuffer
import scala.util.control.NonFatal

import dotty.tools.dotc.CompilationUnit
import dotty.tools.dotc.ast.{NavigateAST, tpd, untpd}
import dotty.tools.dotc.core.*, Contexts.Context, NameOps.*
import dotty.tools.dotc.core.Symbols.{NoSymbol, Symbol}
import dotty.tools.dotc.interactive.{Completion, Interactive as Navigation}
import dotty.tools.dotc.parsing.Parsers
import dotty.tools.dotc.printing.RefinedPrinter
import dotty.tools.dotc.reporting.{Diagnostic, StoreReporter}
import dotty.tools.dotc.util.{Signatures, SourceFile, SourcePosition, Spans}

import soundness.*

import alphabets.hexLowerCase
import providers.soundnessProvider

// What is asked about a name in a typed text (the master design, §4.3, §4.7): what it names,
// where that is defined, and where else it is named. Everything here is read from the typed
// tree of a run which finished, on the session's thread, under that run's context.
//
// **Which name.** The innermost tree at an offset which is a name, if the offset is within
// the name itself: a definition's own name, a pattern's binder, an identifier, or what is
// selected. A place which is not a name is no symbol's, and nothing is guessed of it.
//
// **An address** (§4.3) is Fuel's: a member of a type follows `#`, and one of a term or a
// package `.`, as the outline writes it from the source alone (`Outline`). What is within a
// method, or is a parameter, has none, and is known by its name. A definition at the top of a
// source is addressed as its package's. An object's class is its object.
//
// **What may be written** at an offset is the compiler's own answer (`Completion`), from the
// tree as it was typed: what is in scope, or the members of what is before the dot, with the
// extensions and conversions which apply. Each is a candidate and a subject, so that another
// tool may say more of it; several declarations of one name are one candidate, which is the
// first of them. They are ranked by how near they are to where they would be written
// (`nearness`), and by their labels among those which are as near.
//
// **What is shown which is not written** (`inlayHint`), within an extent: the type of a
// value or a method which has none written, after its name or its parameters; the name of
// the parameter an argument is given to, before the argument, where the argument is within
// parentheses, is not named there and is not a name the same as the parameter's; and the
// givens an application was supplied with, after it, each by its name, or by its type if
// its name is one the compiler made. A type is shown without the packages and the objects
// its names are within. Each is checked against the text: a definition's name is to be
// written where its tree says, and an argument to follow a bracket or a comma, so that
// what the compiler made for itself is not shown as if it were written. Within the
// expansion of an inline call, only what is written at the call is shown. Nothing is shown
// of what is within a mask, nor the type of a definition which a mask is within, since
// that was not typed as it is written. What capture checking infers is not known to the
// typer.
//
// **Which declaration** of several of a name is a short hash of its erased signature, in
// the form degustation writes from TASTy (`Erasure.signature`): the erased types of its
// parameters, a number for each clause of type parameters, and its erased result, after its
// `@targetName` if it has another. Every method has one.
object Inquiry:
  // The kinds of what is shown which is not written.
  val typeHint: Text = t"type"
  val parameterHint: Text = t"parameter"
  val givenHint: Text = t"given"

  // What has no type to be shown, though none is written of it.
  private val untyped: Flags.FlagSet =
    Flags.Synthetic | Flags.Artifact | Flags.Module | Flags.Param

  // A type as it is written where what it names is in scope: without the packages and the
  // objects its names are within, which the address of each says (§4.3).
  private class Brief(context: Context) extends RefinedPrinter(context):
    override def isOmittablePrefix(symbol: Symbol): Boolean =
      symbol.is(Flags.Package)(using context) ||
        (symbol.is(Flags.Module)(using context) && symbol.isStatic(using context)) ||
        super.isOmittablePrefix(symbol)

  // The same, with each name in it between marks which say which of `named` it is of, so
  // that what is shown can be told apart into its names and the rest.
  private class Marked(context: Context) extends Brief(context):
    val named: ArrayBuffer[Symbol] = ArrayBuffer()

    override protected def selectionString(kind: Types.NamedType): String =
      val text: String = super.selectionString(kind)
      val symbol: Symbol = kind.symbol(using context)

      if !symbol.exists then text else
        named += symbol
        s"${Inquiry.opening}${named.length - 1}${Inquiry.middle}$text${Inquiry.closing}"

  // Three characters which are in no name, and are nobody's to write.
  private val opening: Char = '\uE000'
  private val middle: Char = '\uE001'
  private val closing: Char = '\uE002'

  // A piece of what is shown which is not written: its text, and what it names, if it
  // names something.
  case class Piece(text: String, symbol: Symbol = NoSymbol)

  // What a hint is made of: its pieces; and after them, those of a type, which are made
  // when they are asked for.
  case class Made(pieces: scala.List[Piece], kind: Optional[Types.Type] = Unset)

  // What is shown of a tree: the subjects, and each hint with what it is made of.
  case class Hints
    ( subjects: scala.List[pyrocosm.Subject], hints: scala.List[(pyrocosm.Inlay, Made)] )

  // What is shown within an extent, as it is answered; and what each hint is made of, which
  // its reference finds: it is the tag, a dot, and the hint's place among these.
  case class Shown(tag: Text, said: pyrocosm.Inlays, made: scala.List[Made]):
    def apply(reference: Text): Optional[Made] = Inquiry.place(tag, reference, made)

  // What a reference finds among the things an answer was of: nothing, if it is of another.
  private def place[thing](tag: Text, reference: Text, things: scala.List[thing])
  :   Optional[thing] =

    val dot: Int = reference.s.lastIndexOf('.')

    if dot < 0 || reference.s.substring(0, dot).nn != tag.s then Unset else
      val index: Int = reference.s.substring(dot + 1).nn.toIntOption.getOrElse(-1)
      if index < 0 || index >= things.length then Unset else things(index)

  // A name of the text: what it names, the tree it is, its extent, whether it is where the
  // symbol is defined, and the trees it is within, itself first.
  case class Named
    ( symbol:     Symbol,
      tree:       tpd.Tree,
      extent:     Extent,
      definition: Boolean,
      path:       scala.List[tpd.Tree] )

  // What a candidate which was offered is of, and whether it is the only one of its name.
  case class Offered(symbol: Symbol, single: Boolean)

  // What may be written at a place, as it is answered; and what each candidate which has a
  // reference is of, which the reference finds: it is the offer's tag, a dot, and the
  // candidate's place among these.
  case class Offer(tag: Text, said: pyrocosm.Candidates, offered: scala.List[Offered]):
    def apply(reference: Text): Optional[Offered] = Inquiry.place(tag, reference, offered)

  // The basis of a place in another source: a version of a buffer, or a text's digest.
  case class Basis(version: Optional[Int] = Unset, digest: Optional[Text] = Unset)

  // What is known of the module's other sources, by their paths: what text a place in one is
  // of; and one's tree as it is parsed, which is asked for when the compiler has not placed
  // something at the top of it.
  trait Sources:
    def basis(path: Text): Optional[Basis]
    def parsed(path: Text): Optional[untpd.Tree]

  // An object and its class are one thing to whoever reads the source; and what stands for
  // a class where it is applied as if it had a companion is the class.
  private def proper(symbol: Symbol)(using Context): Symbol =
    def proxy: Boolean = symbol.isAllOf(Flags.ConstructorProxyModule)

    if !symbol.exists then symbol
    else if proxy && symbol.companionClass.exists then symbol.companionClass
    else if symbol.is(Flags.ModuleClass) && symbol.sourceModule.exists then symbol.sourceModule
    else symbol

  // What a tree names: its symbol; and where a class is applied as if it had a companion,
  // and its type's arguments are inferred, the typer gives its name that type and no symbol,
  // so there it is the type's.
  private def meant(tree: tpd.Tree)(using Context): Symbol =
    if tree.symbol.exists || !tree.isType || tree.tpe.isErroneous then proper(tree.symbol)
    else proper(tree.tpe.typeSymbol)

  def named(root: tpd.Tree, offset: Int)(using Context): Optional[Named] =
    val path: scala.List[tpd.Tree] = Navigation.pathTo(root, Spans.Span(offset))

    def at(tree: tpd.Tree, span: Spans.Span, definition: Boolean): Optional[Named] =
      val symbol: Symbol = meant(tree)

      if !span.exists || span.start > offset || span.end < offset || !symbol.exists then Unset
      else Named(symbol, tree, Extent(span.start, span.end), definition, path)

    if path.isEmpty then Unset else path.head match
      case tree: tpd.NamedDefTree => at(tree, tree.nameSpan, true)
      case tree: tpd.Ident        => at(tree, tree.span, false)
      case tree: tpd.Select       => at(tree, tree.nameSpan, false)
      case tree: tpd.Import       => imported(tree, offset, path)
      case _                      => Unset

  // The names of an import which are written, each with what it brings in and where it is
  // written: the type of that name in what is imported from, if there is one, and then the
  // terms, since a class and its companion are brought in together, and so are the
  // declarations of an overloaded method; and the name itself, and the one it is given.
  private def brought(tree: tpd.Import)(using Context)
  :   scala.List[(scala.List[Symbol], scala.List[Spans.Span])] =

    tree.selectors.filter(!_.isWildcard).map: selector =>
      val symbols: scala.List[Symbol] =
        try
          val site: Types.Type = tree.expr.tpe
          val kind: Symbol = site.member(selector.name.toTypeName).symbol
          val terms: scala.List[Symbol] = site.member(selector.name).alternatives.map(_.symbol)
          (kind :: terms).filter(_.exists).map(proper(_)).distinct
        catch case NonFatal(error) => scala.Nil

      (symbols, scala.List(selector.imported.span, selector.renamed.span).filter(_.exists))

  // A name in an import is of what it brings in, which the typer has not written there: the
  // type, if there is one, since it is the class which is meant and not its companion; and
  // of an overloaded method the first. The name it is given there is of the same thing.
  private def imported(tree: tpd.Import, offset: Int, path: scala.List[tpd.Tree])
    ( using Context )
  :   Optional[Named] =

    val found: scala.List[Named] = brought(tree).flatMap: (symbols, spans) =>
      spans.find { span => span.start <= offset && offset <= span.end }.toList.flatMap: span =>
        symbols.headOption.toList.map: symbol =>
          Named(symbol, tree, Extent(span.start, span.end), false, path)

    found.headOption.getOrElse(Unset)

  private def classed(symbol: Symbol)(using Context): pyrocosm.Sort =
    if symbol.is(Flags.ModuleClass) then pyrocosm.Sort.Object
    else if symbol.is(Flags.Trait) then pyrocosm.Sort.Trait
    else if symbol.is(Flags.Enum) && symbol.is(Flags.Case) then pyrocosm.Sort.EnumCase
    else if symbol.is(Flags.Enum) then pyrocosm.Sort.Enum
    else pyrocosm.Sort.Class

  private def abstracted(symbol: Symbol)(using Context): pyrocosm.Sort =
    if symbol.is(Flags.Param) then pyrocosm.Sort.TypeParameter
    else if symbol.is(Flags.Opaque) then pyrocosm.Sort.OpaqueType
    else pyrocosm.Sort.Type

  private def valued(symbol: Symbol)(using Context): pyrocosm.Sort =
    if symbol.is(Flags.Module) then pyrocosm.Sort.Object
    else if symbol.is(Flags.Enum) && symbol.is(Flags.Case) then pyrocosm.Sort.EnumCase
    else if symbol.is(Flags.Given) then pyrocosm.Sort.Given
    else if symbol.isConstructor then pyrocosm.Sort.Constructor
    else if symbol.is(Flags.Method) then pyrocosm.Sort.Def
    else if symbol.is(Flags.Param) then pyrocosm.Sort.Parameter
    else if symbol.is(Flags.Mutable) then pyrocosm.Sort.Var
    else pyrocosm.Sort.Val

  def sort(symbol: Symbol)(using Context): pyrocosm.Sort =
    if symbol.is(Flags.Package) then pyrocosm.Sort.Package
    else if symbol.isClass then classed(symbol)
    else if symbol.isType then abstracted(symbol)
    else valued(symbol)

  def name(symbol: Symbol)(using Context): Text =
    symbol.name.stripModuleClassSuffix.decode.toString.tt

  // How the address of a member of `owner` begins: nothing, if it has none.
  private def stem(owner: Symbol)(using Context): Optional[Text] =
    if !owner.exists then Unset
    else if owner.isRoot || owner.isEmptyPackage then t""
    else if owner.is(Flags.Package) then t"${owner.fullName.toString.tt}."
    else if !owner.isClass then Unset
    else if owner.isPackageObject then stem(owner.owner)
    else
      val mark: Text = if owner.is(Flags.ModuleClass) then t"." else t"#"
      stem(owner.owner).let(_ + name(owner) + mark)

  def key(symbol: Symbol)(using Context): Optional[Text] =
    if !symbol.exists || symbol.is(Flags.Param) then Unset
    else if symbol.is(Flags.Package) then symbol.fullName.toString.tt
    else if symbol.isConstructor then key(symbol.owner)
    else stem(symbol.owner).let(_ + name(symbol))

  def digest(text: Text): Text = pyrocosm.Counsels.payload(text).digest[Blake3].serialize[Hex]

  def overload(symbol: Symbol)(using Context): Optional[Text] =
    if !symbol.exists || !symbol.is(Flags.Method) then Unset else
      try
        val signature = symbol.signature
        val parameters: String = signature.paramsSig.map(_.toString).mkString(",")
        val target: String = symbol.targetName.toString
        val prefix: String = if target == symbol.name.toString then "" else "["+target+"]"
        digest((prefix+"("+parameters+")"+signature.resSig.toString).tt).keep(12)
      catch case NonFatal(error) => Unset

  def subject(ordinal: Int, named: Named)(using Context): pyrocosm.Subject =
    val key: Optional[Text] = Inquiry.key(named.symbol)

    pyrocosm.Subject
      ( ordinal  = ordinal,
        sort     = sort(named.symbol),
        role     = if named.definition then pyrocosm.Role.Definition else pyrocosm.Role.Use,
        key      = key,
        overload = overload(named.symbol),
        name     = if key.present then Unset else name(named.symbol),
        start    = named.extent.start,
        end      = named.extent.end )

  // The tree whose type is that of the name as it is used: the whole of the application it
  // is the function of, so that a method's name has the type of its result here.
  private def applied(named: Named): tpd.Tree =
    var tree: tpd.Tree = named.tree
    var rest: scala.List[tpd.Tree] = named.path.tail
    var more: Boolean = true

    while more && !rest.isEmpty do
      rest.head match
        case parent: tpd.Apply if parent.fun eq tree     => tree = parent
        case parent: tpd.TypeApply if parent.fun eq tree => tree = parent
        case _                                           => more = false

      rest = rest.tail

    tree

  private def shown(tpe: Types.Type)(using Context): Text =
    if tpe.isErroneous then t"" else try tpe.show.tt catch case NonFatal(error) => t""

  // The type of a name as it is used, as Scala code: nothing for a type or a package. A
  // name in an import is not used there, and has the type it is declared with.
  def typed(named: Named)(using Context): Text =
    def declared: Boolean = named.definition || named.tree.match
      case _: tpd.Import => true
      case _             => false

    if named.symbol.isType || named.symbol.is(Flags.Package) then t""
    else if declared then shown(named.symbol.info.finalResultType.widenExpr)
    else shown(applied(named).tpe.widenTermRefExpr)

  // A symbol's declaration, as Scala code: of a class, what it is, its name and its type
  // parameters, without what it extends.
  def signature(symbol: Symbol)(using Context): Text =
    try
      if symbol.is(Flags.Package) then t"package ${symbol.fullName.toString.tt}"
      else if symbol.is(Flags.Module) then t"object ${name(symbol)}"
      else if !symbol.isClass then symbol.showDcl.tt
      else
        val word: Text =
          if symbol.is(Flags.Trait) then t"trait"
          else if symbol.is(Flags.Enum) && !symbol.is(Flags.Case) then t"enum"
          else if symbol.is(Flags.Case) then t"case class"
          else t"class"

        val parameters: scala.List[String] = symbol.typeParams.map(_.name.toString)
        val listed: String = if parameters.isEmpty then "" else parameters.mkString("[", ", ", "]")
        t"$word ${name(symbol)}${listed.tt}"
    catch case NonFatal(error) => name(symbol)

  // The archive a symbol was read from, by its name: nothing for one of a source. A file
  // within an archive is written as the archive's path and then its own, in brackets.
  def origin(symbol: Symbol)(using Context): Optional[Text] =
    try
      Optional(symbol.topLevelClass.associatedFile).let: file =>
        val written: String = file.toString
        val end: Int = written.indexOf(".jar(")

        if end < 0 then Unset else
          val start: Int = written.lastIndexOf('/', end) + 1
          written.substring(start, end).nn.tt
    catch case NonFatal(error) => Unset

  def hover(root: tpd.Tree, offset: Int)(using Context): pyrocosm.Hover =
    named(root, offset).lay(pyrocosm.Hover(Nil)): named =>
      pyrocosm.Hover
        ( subjects  = List(subject(0, named)),
          signature = signature(named.symbol),
          typed     = typed(named),
          start     = named.extent.start,
          end       = named.extent.end,
          origin    = origin(named.symbol) )

  private def dotted(tree: untpd.Tree): String = tree match
    case tree: untpd.Ident  => if tree.name.isEmpty then "" else tree.name.toString
    case tree: untpd.Select => dotted(tree.qualifier)+"."+tree.name.toString
    case _                  => ""

  // Where a definition at the top of a package is, in a source as it is parsed: the whole
  // of it, and its name.
  private def atop(tree: untpd.Tree, pack: String, wanted: String)(using Context)
  :   Optional[(Spans.Span, Spans.Span)] =

    var found: Optional[(Spans.Span, Spans.Span)] = Unset

    def within(tree: untpd.Tree, prefix: String): Unit = tree match
      case tree: untpd.PackageDef =>
        val name: String = dotted(tree.pid)
        val joined: String = if prefix.isEmpty || name.isEmpty then prefix+name else prefix+"."+name
        tree.stats.foreach(within(_, joined))

      case tree: untpd.MemberDef =>
        if found.absent && prefix == pack && tree.name.toString == wanted && tree.span.exists
        then found = (tree.span, tree.nameSpan)

      case _ =>
        ()

    within(tree, "")
    found

  // Where a symbol is defined, if that is in a source which can be read: the extent of its
  // name, and of the whole definition. The compiler has kept the tree of what it has typed,
  // which says both; of a source it has only read it says where a member's name begins;
  // and of what is at the top of such a source it says nothing, and the source's own parse
  // is asked. `here` is the source being asked about, which is not named.
  private def site(ordinal: Int, symbol: Symbol, here: String, sources: Sources)(using Context)
  :   Optional[pyrocosm.Site] =

    // An object's value is placed where the whole of the object begins, and its class where
    // its name is: so an object is found by its class.
    val placed: Symbol =
      if symbol.exists && symbol.is(Flags.Module) && symbol.moduleClass.exists
      then symbol.moduleClass
      else symbol

    val source = placed.source

    if !placed.exists || !source.exists then Unset else
      val path: String = source.file.nn.path
      val wanted: Text = name(symbol)
      val tree: tpd.Tree = placed.defTree
      val kept: Boolean = !tree.isEmpty && tree.span.exists && (tree.source eq source)
      val owner: Symbol = if placed.owner.isPackageObject then placed.owner.owner else placed.owner

      val extents: Optional[(Spans.Span, Spans.Span)] = tree match
        case tree: tpd.NamedDefTree if kept && tree.nameSpan.exists =>
          (tree.span, tree.nameSpan)

        case _ =>
          if placed.span.exists then (placed.span, Spans.Span(placed.span.point))
          else if !owner.is(Flags.Package) then Unset
          else
            val pack: String = if owner.isEmptyPackage then "" else owner.fullName.toString
            sources.parsed(path.tt).let(atop(_, pack, wanted.s))

      extents.let: (whole, naming) =>
        val start: Int = naming.start
        val end: Int = (start + wanted.length).min(source.length)

        val outer: Extent =
          if whole.start <= start && whole.end >= end then Extent(whole.start, whole.end)
          else Extent(start, end)

        if path == here then pyrocosm.Site(ordinal, outer.start, outer.end, start, end)
        else if !java.nio.file.Paths.get(path).nn.isAbsolute then Unset
        else sources.basis(path.tt).let: basis =>
          pyrocosm.Site
            ( ordinal, outer.start, outer.end, start, end, path.tt, basis.version, basis.digest )

  // What a name's type is: its class, or the type it is an alias of.
  private def typal(named: Named)(using Context): Symbol =
    val tpe: Types.Type =
      if named.symbol.isType then named.symbol.typeRef
      else if named.definition then named.symbol.info.finalResultType.widenExpr
      else applied(named).tpe.widenTermRefExpr

    if tpe.isErroneous then NoSymbol else proper(tpe.typeSymbol)

  def sites
    ( root: tpd.Tree, offset: Int, typal: Boolean, here: String, sources: Sources )
    ( using Context )
  :   pyrocosm.Sites =

    named(root, offset).lay(pyrocosm.Sites(Nil, Nil)): named =>
      val target: Symbol = if typal then Inquiry.typal(named) else named.symbol

      pyrocosm.Sites
        ( subjects = List(subject(0, named)),
          sites    = site(0, target, here, sources).lay(Nil)(List(_)),
          start    = named.extent.start,
          end      = named.extent.end )

  // Every place in the source the symbol at an offset is named: where it is defined or
  // assigned to is a write, another use of a value a read, and of a type, or of anything
  // where it is imported, neither.
  //
  // A text with masks is typed in parts: the document's tree, in which something stands for
  // each mask, and each mask's text, typed in its place. `masks` are the extents of the
  // masks; `within` is the mask the offset is in, if it is in one, and `others` the rest. A
  // name is looked for in all of them, and what stands for a mask is not a use of anything.
  def marks
    ( root:   tpd.Tree,
      offset: Int,
      masks:  List[(Int, Int)]  = Nil,
      within: Optional[Apart]   = Unset,
      others: scala.List[Apart] = scala.Nil )
    ( using context: Context )
  :   pyrocosm.Marks =

    val named: Optional[Named] =
      within.lay(Inquiry.named(root, offset)): apart =>
        Inquiry.named(apart.root, offset)(using apart.context)

    named.lay(pyrocosm.Marks(Nil)): named =>
      def hidden(mark: pyrocosm.Mark): Boolean =
        masks.stdlib.exists: (start, end) => mark.start <= end && start <= mark.end

      val whole: scala.List[pyrocosm.Mark] =
        uses(named.symbol, root, context.compilationUnit.source).filter(!hidden(_))

      val parts: scala.List[pyrocosm.Mark] =
        (within.lay(scala.Nil)(scala.List(_)) ::: others).flatMap: apart =>
          uses(named.symbol, apart.root, apart.source)(using apart.context)

      val sorted: scala.List[pyrocosm.Mark] = (whole ::: parts).distinct.sortBy(_.start)
      pyrocosm.Marks(List.from(sorted))

  // Where a symbol is named in a tree whose text is `source`.
  private def uses(symbol: Symbol, root: tpd.Tree, source: SourceFile)(using Context)
  :   scala.List[pyrocosm.Mark] =

    val found: ArrayBuffer[pyrocosm.Mark] = ArrayBuffer()

    def mark(span: Spans.Span, access: pyrocosm.Access): Unit =
      if span.exists && span.end > span.start
      then found += pyrocosm.Mark(span.start, span.end, access)

    def usage: pyrocosm.Access =
      if symbol.isType || symbol.is(Flags.Package) then pyrocosm.Access.Plain
      else pyrocosm.Access.Read

    def defined: pyrocosm.Access =
      if symbol.isType then pyrocosm.Access.Plain else pyrocosm.Access.Write

    def same(tree: tpd.Tree): Boolean =
      (tree.source eq source) && tree.span.exists && !tree.span.isSynthetic && meant(tree) == symbol

    val traverser: tpd.TreeTraverser = new tpd.TreeTraverser:
      def traverse(tree: tpd.Tree)(using Context): Unit =
        tree match
          case tree: tpd.Assign =>
            tree.lhs match
              case lhs: tpd.Ident if same(lhs)  => mark(lhs.span, pyrocosm.Access.Write)
              case lhs: tpd.Select if same(lhs) => mark(lhs.nameSpan, pyrocosm.Access.Write)
              case _                            => ()

            tree.lhs match
              case lhs: tpd.Select => traverse(lhs.qualifier)
              case _               => ()

            traverse(tree.rhs)

          case tree: tpd.NamedDefTree =>
            if same(tree) then mark(tree.nameSpan, defined)
            traverseChildren(tree)

          case tree: tpd.Ident =>
            if same(tree) then mark(tree.span, usage)

          case tree: tpd.Select =>
            if same(tree) then mark(tree.nameSpan, usage)
            traverseChildren(tree)

          // A name in an import is of the symbol too, though the typer has not said so.
          case tree: tpd.Import =>
            if tree.source eq source then brought(tree).foreach: (symbols, spans) =>
              if symbols.contains(symbol) then spans.foreach(mark(_, pyrocosm.Access.Plain))

            traverse(tree.expr)

          case _ =>
            traverseChildren(tree)

    traverser.traverse(root)
    found.toList

  private def deprecated(symbol: Symbol)(using Context): Boolean =
    try symbol.isDeprecated catch case NonFatal(error) => false

  // How near a thing which may be written is to where it would be, the nearest least: what
  // is local to a method, or a parameter; what the thing before the dot declares itself, or
  // a class the place is within; what those inherit; what an extension or a conversion
  // gives, and what else is in scope which a package does not hold; what a package holds;
  // and last what everything has, as `Any` and `Object` give it, which is seldom what is
  // meant. What is deprecated is after everything which is not.
  private def nearness
    ( symbol: Symbol, receiver: Optional[Symbol], within: scala.List[Symbol] )
    ( using Context )
  :   Int =

    def universal(owner: Symbol): Boolean =
      val all = Symbols.defn
      owner == all.AnyClass || owner == all.ObjectClass || owner == all.AnyValClass ||
        owner == all.MatchableClass

    try
      val owner: Symbol = symbol.owner
      val homes: scala.List[Symbol] = receiver.lay(within)(scala.List(_))
      def packed: Boolean = owner.is(Flags.Package) || owner.isPackageObject

      if !symbol.exists then 4
      else if deprecated(symbol) then 6
      else if universal(owner) then 5
      else if symbol.is(Flags.Param) || (owner.exists && owner.isTerm) then 0
      else if homes.contains(owner) then 1
      else if homes.exists(_.derivesFrom(owner)) then 2
      else if packed && receiver.absent then 4
      else 3
    catch case NonFatal(error) => 4

  // The words of the language, by where each may be written. One which begins a declaration
  // may be written where a statement may; some of those only among a class's members. One
  // which begins an expression, wherever an expression may be; and one which goes on from
  // an expression, after it.
  private val declaring: scala.List[String] =
    scala.List
      ( "def", "val", "var", "given", "type", "class", "trait", "object", "import", "lazy",
        "inline", "transparent", "final", "case", "extension", "end", "sealed", "abstract",
        "implicit" )

  private val belonging: scala.List[String] =
    scala.List
      ( "enum", "export", "private", "protected", "override", "opaque", "open", "infix",
        "erased", "tracked" )

  private val beginning: scala.List[String] =
    scala.List("if", "while", "for", "try", "new", "throw", "true", "false", "null")

  private val following: scala.List[String] =
    scala.List("match", "else", "then", "do", "yield", "catch", "finally")

  // The words which may be written at an offset where `written` has been so far, which is
  // at least a letter: a word is offered once it has been begun. Where it is, is read from
  // the tree, the innermost first: after a dot, and where a type or a pattern is, no word
  // is offered; nor at the top of a source, or where the text does not parse, of which
  // there is no tree to go by.
  private def words(path: scala.List[tpd.Tree], offset: Int, start: Int, source: SourceFile)
  :   scala.List[String] =

    val text: String = source.textContent
    val begun: Boolean = start >= 0 && start < offset && offset <= text.length
    val written: String = if begun then text.substring(start, offset).nn else ""

    def spaced(from: Int): Boolean =
      var index: Int = from
      while index < start && java.lang.Character.isWhitespace(text.charAt(index)) do index += 1
      from <= start && index == start

    def patterned: Boolean = path.exists:
      case tree: tpd.CaseDef => tree.pat.span.exists && tree.pat.span.contains(Spans.Span(offset))
      case _                 => false

    def method: Boolean = path.exists:
      case tree: tpd.DefDef => true
      case _                => false

    def classed: Boolean = path.exists:
      case tree: tpd.Template => true
      case _                  => false

    // What may begin an expression here: some words only within what they are about.
    def expressing: scala.List[String] =
      val returning: scala.List[String] = if method then scala.List("return") else scala.Nil
      val own: scala.List[String] = if classed then scala.List("this", "super") else scala.Nil
      beginning ::: returning ::: own

    // What a name which stands where a statement or an expression does may be instead, by
    // what it stands in: the first thing about it which is not a block.
    def standing(rest: scala.List[tpd.Tree], block: Boolean): scala.List[String] =
      def stated: scala.List[String] = declaring.filter(_ != "case") ::: expressing

      rest.headOption match
        case Some(tree: tpd.Block)      => standing(rest.tail, true)
        case Some(tree: tpd.Template)   => declaring ::: belonging ::: expressing
        case Some(tree: tpd.PackageDef) => (declaring ::: belonging).filter(_ != "override")
        case Some(tree: tpd.CaseDef)    => declaring ::: expressing
        case Some(tree: tpd.DefDef)     => stated
        case Some(tree: tpd.ValDef)     => stated
        case _                          => if block then stated else expressing

    val offered: scala.List[String] =
      if !begun || patterned then scala.Nil else path.headOption match
        case Some(tree: tpd.Select) =>
          val after: Int = if tree.qualifier.span.exists then tree.qualifier.span.end else -1
          if after >= 0 && !tree.isType && spaced(after) then following else scala.Nil

        case Some(tree: tpd.Ident) =>
          if tree.isType || !tree.span.exists || tree.span.start != start then scala.Nil
          else standing(path.tail, false)

        case _ =>
          scala.Nil

    offered.filter: word => word.startsWith(written) && word != written

  // What the compiler finds may be written at an offset of the document as it was typed:
  // the trees the place is within, the text, where what has been written of a name begins,
  // and the names.
  private def whole(offset: Int)(using context: Context)
  :   (scala.List[tpd.Tree], SourceFile, Int, scala.List[Completion]) =

    val source: SourceFile = context.compilationUnit.source
    val (start, found) = Completion.completions(SourcePosition(source, Spans.Span(offset)))

    val path: scala.List[tpd.Tree] =
      try Navigation.pathTo(context.compilationUnit.tpdTree, Spans.Span(offset))
      catch case NonFatal(error) => scala.Nil

    (path, source, start, found)

  // What is within a mask, typed apart from the rest (doc/lsp.md §4.4): its tree, as the
  // parser has it and as it is typed, whose offsets are the document's; the trees of the
  // document the mask is within, the innermost first; the text as it is written, which the
  // compiler was not given; the context it was typed in; and how far the text is as the
  // parser read it, which is to the first thing it made nothing of: what follows that is
  // whatever the parser went on with.
  class Apart
    ( val root:    tpd.Tree,
      val parsed:  untpd.Tree,
      val outer:   scala.List[tpd.Tree],
      val source:  SourceFile,
      val context: Context,
      val sound:   Int )

  // The text of a mask is parsed by itself, with whatever the parser makes of it, and typed
  // in place: in the context the document's tree gives where the mask is, against the type
  // the mask stands for, if it stands for one. Nothing of it is kept by the compiler: what
  // it defines is local to it, whatever it is written among, and what the typer says of it
  // is not said. `root` is the document's tree, which was typed of the text with its masks
  // filled, and `written` the text as it is. Nothing, if the parser makes nothing of it.
  def apart(root: tpd.Tree, written: Text, mask: Masks.Mask)(using context: Context)
  :   Optional[Apart] =

    val text: String = written.s
    val filled: String = context.compilationUnit.source.textContent
    val limit: Int = mask.extent.end.min(text.length)
    var first: Int = mask.extent.start
    while first < limit && java.lang.Character.isWhitespace(text.charAt(first)) do first += 1

    // How far the line an offset is on is indented.
    def indent(offset: Int): Int =
      val start: Int = text.lastIndexOf('\n', offset - 1) + 1
      var index: Int = start
      def blank: Boolean = text.charAt(index) == ' ' || text.charAt(index) == '\t'
      while index < text.length && blank do index += 1
      index - start

    def inside(tree: tpd.Tree): Boolean =
      tree.span.exists && tree.span.start >= mask.extent.start && tree.span.end <= mask.extent.end

    // The trees a mask is within, where something stands for it: those about what stands.
    def stood: (Optional[tpd.Tree], scala.List[tpd.Tree]) =
      val path: scala.List[tpd.Tree] = Navigation.pathTo(root, Spans.Span(mask.extent.start))
      val standing: scala.List[tpd.Tree] = path.takeWhile(inside(_))
      (Optional(standing.lastOption.orNull), path.drop(standing.length))

    // And where nothing does, since a mask of whole statements is filled with nothing: it
    // is within the innermost thing before it which is indented less than it is, and
    // within that thing's block, if it is in line with one.
    def lain: scala.List[tpd.Tree] =
      var before: Int = mask.extent.start.min(filled.length) - 1
      while before >= 0 && java.lang.Character.isWhitespace(filled.charAt(before)) do before -= 1
      val chain: scala.List[tpd.Tree] = Navigation.pathTo(root, Spans.Span(before.max(0)))
      val depth: Int = indent(first)

      val index: Int = chain.indexWhere: tree =>
        tree.span.exists && !inside(tree) && indent(tree.span.start) < depth

      def packaged: scala.List[tpd.Tree] = chain.dropWhile:
        case tree: tpd.PackageDef => false
        case _                    => true

      val about: scala.List[tpd.Tree] = if index < 0 then packaged else chain.drop(index)
      def level(tree: tpd.Tree): Boolean = tree.span.exists && indent(tree.span.start) == depth

      val block: Optional[tpd.Tree] = about.headOption match
        case Some(tree: tpd.TypeDef) =>
          tree.rhs match
            case template: tpd.Template => template
            case _                      => Unset

        case Some(tree: tpd.ValOrDefDef) =>
          tree.rhs match
            case block: tpd.Block if level(block) => block
            case _                                => Unset

        case _ =>
          Unset

      val aligned: Optional[tpd.Tree] = if index <= 0 then Unset else chain(index - 1) match
        case block: tpd.Block if level(block) => block
        case _                                => Unset

      aligned.or(block).lay(about)(_ :: about)

    val (standing, outer) = if mask.named then stood else (Unset, lain)
    val source: SourceFile = SourceFile.virtual(context.compilationUnit.source.file.nn.path, text)
    val unit: CompilationUnit = CompilationUnit(source, false)

    // The parser is begun where the mask's text begins, and ends where the mask does: as
    // the members of a class, as what a package holds, or as the statements of a block,
    // by what the mask lies in.
    // A name alone is nothing a package may hold, and is read as a statement is, so that
    // what it may be the beginning of can be said.
    val heard: StoreReporter = StoreReporter(null)

    val parsed: scala.List[untpd.Tree] =
      given parsing: Context = context.fresh.setReporter(heard).setCompilationUnit(unit)

      def parser: Parsers.Parser = Parsers.Parser(source, first, limit)

      outer.headOption match
        case Some(tree: tpd.Template) if !mask.named =>
          parser.templateStatSeq()(1)

        case Some(tree: tpd.PackageDef) if !mask.named =>
          val held: scala.List[untpd.Tree] = parser.topStatSeq()
          if held.isEmpty then parser.blockStatSeq() else held

        case _ =>
          parser.blockStatSeq()

    if first >= limit || parsed.isEmpty then Unset else
      val closing: Boolean = !parsed.last.isDef && parsed.last.match
        case tree: untpd.ImportOrExport => false
        case _                          => true

      val block: untpd.Tree =
        given parsing: Context = context.fresh.setCompilationUnit(unit)

        val made: untpd.Tree =
          if closing then untpd.Block(parsed.init, parsed.last)
          else untpd.Block(parsed, untpd.EmptyTree)

        made.withSpan(Spans.Span(first, limit))

      // The type which is wanted of it: the declared type of the definition whose whole
      // body it is, or the type which was carried for it.
      val wanted: Types.Type = standing.lay(Types.WildcardType: Types.Type): standing =>
        outer.headOption match
          case Some(tree: tpd.ValOrDefDef) if tree.rhs eq standing =>
            tree.tpt.tpe

          case _ =>
            standing match
              case typed: tpd.Typed => typed.tpt.tpe
              case _                => Types.WildcardType

      val around: Context = Navigation.contextOfPath(standing.or(tpd.EmptyTree) :: outer)

      // What it defines is entered where the context's owner says, which is into a class if
      // that is a class: so it is typed as something local, of an owner which is none.
      val owner: Symbol =
        if around.owner.isClass then Symbols.newLocalDummy(around.owner)(using around)
        else around.owner

      val typing: Context =
        around.fresh.setOwner(owner).setNewScope.setNewTyperState().setFreshGADTBounds
        . setReporter(StoreReporter(null)).setSource(source).withPhase(Phases.typerPhase)

      val faults: scala.List[Int] = heard.allErrors.map(_.pos).filter(_.exists).map(_.start)
      val sound: Int = if !heard.hasErrors then limit else faults.minOption.getOrElse(first)
      val typed: tpd.Tree = typing.typer.typedExpr(block, wanted)(using typing)
      Apart(typed, block, standing.lay(outer)(_ :: outer), source, typing, sound)

  // What the typer said of a mask's text, typed in its place, which is to be believed
  // (doc/lsp.md §4.7): what is within a statement of it which is whole, and is not its
  // last. A statement is whole which ends before the first thing the parser made nothing
  // of, since what follows that is whatever the parser went on with; and the last is the
  // one whose type is the mask's, which may be a type that was only carried for it, and no
  // fault of the text's if it is another. What is said is taken from the mask's reporter,
  // and is not there again.
  def remarked(apart: Apart): scala.List[Diagnostic] =
    val whole: scala.List[Spans.Span] = apart.parsed match
      case block: untpd.Block =>
        block.stats.map(_.span).filter: span => span.exists && span.end < apart.sound

      case _ =>
        scala.Nil

    val said: scala.List[Diagnostic] = apart.context.reporter.removeBufferedMessages

    said.filter: diagnostic =>
      val position = diagnostic.pos

      position.exists && (position.source eq apart.source) && whole.exists: span =>
        span.start <= position.start && position.end <= span.end

  // What may be written at an offset: the extent it replaces, which is what has been typed
  // of a name there, and each candidate: the names, and the words of the language, which
  // are as near as what the class declares.
  def candidates(offset: Int, tag: Text, apart: Optional[Apart] = Unset)(using context: Context)
  :   Offer =

    val span: Spans.Span = Spans.Span(offset)

    // The trees the place is within, the innermost first, and what the compiler finds may
    // be written there: of the document's own tree, or, within a mask, of the mask's text
    // typed apart, which the trees about the mask go on from.
    val (path, source, start, found) = apart.lay(whole(offset)): apart =>
      val position: SourcePosition = SourcePosition(apart.source, span)
      val inner: scala.List[tpd.Tree] = Navigation.pathTo(apart.root, span)(using apart.context)
      val typed: scala.List[tpd.Tree] = inner ::: apart.outer

      val untyped: scala.List[untpd.Tree] =
        NavigateAST.pathTo(span, scala.List(apart.parsed), true)(using apart.context).collect:
          case tree: untpd.Tree => tree

      val within: Context =
        Navigation.contextOfPath(inner)(using apart.context).withPhase(Phases.typerPhase)

      val mode = Completion.completionMode(untyped, position)
      val prefix: String = Completion.completionPrefix(untyped, position)(using within)

      val raw =
        Completion.rawCompletions(position, mode, prefix, typed, untyped)(using within)

      val (start, found) = Completion.postProcessCompletions(untyped, raw, prefix)(using within)
      (typed, apart.source, start, found)

    val receiver: Optional[Symbol] = path.headOption match
      case Some(tree: tpd.Select) =>
        val symbol: Symbol =
          try tree.qualifier.tpe.widenDealias.classSymbol catch case NonFatal(error) => NoSymbol

        if symbol.exists then symbol else Unset

      case _ =>
        Unset

    val within: scala.List[Symbol] = path.collect:
      case tree: tpd.TypeDef if tree.symbol.exists && tree.symbol.isClass => tree.symbol

    def near(completion: Completion): Int =
      if completion.symbols.isEmpty then 4
      else completion.symbols.map(nearness(_, receiver, within)).min

    val named: scala.List[(Int, String, Optional[Completion])] = found.map: completion =>
      (near(completion), completion.label, completion)

    val worded: scala.List[(Int, String, Optional[Completion])] =
      try words(path, offset, start, source).map((1, _, Unset))
      catch case NonFatal(error) => scala.Nil

    val ordered: scala.List[(Int, String, Optional[Completion])] =
      (named ::: worded).sortBy: (near, label, completion) => (near, label, completion.present)

    val subjects: ArrayBuffer[pyrocosm.Subject] = ArrayBuffer()
    val candidates: ArrayBuffer[pyrocosm.Candidate] = ArrayBuffer()
    val offered: ArrayBuffer[Offered] = ArrayBuffer()

    def word(label: String): Unit =
      val rank: Int = candidates.length
      candidates += pyrocosm.Candidate(label.tt, pyrocosm.Sort.Keyword, label.tt, rank)

    def entry(completion: Completion): Unit =
      val ordinal: Int = candidates.length
      val first: Symbol = if completion.symbols.isEmpty then NoSymbol else completion.symbols.head
      val symbol: Symbol = proper(first)
      val single: Boolean = completion.symbols.length == 1
      val key: Optional[Text] = if symbol.exists then Inquiry.key(symbol) else Unset
      val overload: Optional[Text] = if single then Inquiry.overload(symbol) else Unset
      val sort: pyrocosm.Sort = if symbol.exists then Inquiry.sort(symbol) else pyrocosm.Sort.Val

      val reference: Optional[Text] =
        if symbol.exists then t"$tag.${offered.length.toString.tt}" else Unset

      if symbol.exists then
        offered += Offered(symbol, single)

        subjects +=
          pyrocosm.Subject
            ( ordinal  = ordinal,
              sort     = sort,
              role     = pyrocosm.Role.Use,
              key      = key,
              overload = overload,
              name     = if key.present then Unset else name(symbol) )

      candidates +=
        pyrocosm.Candidate
          ( label      = completion.label.tt,
            sort       = sort,
            insert     = completion.label.tt,
            rank       = ordinal,
            ordinal    = if symbol.exists then ordinal else Unset,
            signature  = completion.description.tt,
            key        = key,
            overload   = overload,
            deprecated = symbol.exists && deprecated(symbol),
            reference  = reference )

    ordered.foreach: (near, label, completion) => completion.lay(word(label))(entry(_))

    // The receiver's type is a subject of its own, after the candidates', by which another
    // tool may offer what is not in scope here.
    val receiving: Optional[Int] = receiver.let: symbol =>
      val ordinal: Int = candidates.length
      val key: Optional[Text] = Inquiry.key(symbol)

      subjects +=
        pyrocosm.Subject
          ( ordinal = ordinal,
            sort    = sort(symbol),
            role    = pyrocosm.Role.Use,
            key     = key,
            name    = if key.present then Unset else name(symbol) )

      ordinal

    val importsAt: Optional[Int] =
      try importing(context.compilationUnit.tpdTree) catch case NonFatal(error) => Unset

    val said: pyrocosm.Candidates =
      pyrocosm.Candidates
        ( start      = start.min(offset),
          end        = offset,
          partial    = false,
          candidates = List.from(candidates),
          subjects   = List.from(subjects),
          receiver   = receiving,
          importsAt  = importsAt )

    Offer(tag, said, offered.toList)

  // Where a line which imports something may be put in a source, which is where a line
  // begins: after the last of the imports its statements begin with; or else after its
  // package clause; or else before its first statement, and the lines of comment directly
  // above that, which go with it. Nothing, if there is no line there to begin.
  def importing(root: tpd.Tree)(using context: Context): Optional[Int] =
    val text: String = context.compilationUnit.source.textContent

    def after(offset: Int): Optional[Int] =
      val end: Int = text.indexOf('\n', offset)
      if end < 0 then Unset else end + 1

    def begun(offset: Int): Int = text.lastIndexOf('\n', offset - 1) + 1

    def above(start: Int): Int =
      if start == 0 then 0 else
        val previous: Int = begun(start - 1)
        val line: String = text.substring(previous, start - 1).nn.trim.nn
        val opened: Boolean = line.startsWith("//") || line.startsWith("/*")
        if opened || line.startsWith("*") || line.endsWith("*/") then above(previous) else start

    def within(tree: tpd.Tree): Optional[Int] = tree match
      case tree: tpd.PackageDef =>
        val stats: scala.List[tpd.Tree] = tree.stats.filter(_.span.exists)

        val imports: scala.List[tpd.Tree] = stats.takeWhile:
          case _: tpd.Import => true
          case _             => false

        stats.headOption match
          case Some(inner: tpd.PackageDef) =>
            within(inner)

          case first =>
            if !imports.isEmpty then after(imports.last.span.end)
            else if tree.pid.span.exists && !tree.pid.symbol.isEmptyPackage
            then after(tree.pid.span.end)
            else Optional(first.orNull).let: first => above(begun(first.span.start))

      case _ =>
        Unset

    within(root)

  // More of a candidate which was offered (`completionItem/resolve`): its symbol is the one
  // subject, which has no extent, since it is not written yet; its declaration; the type it
  // is declared with, which a type, a package or an object has not; and where it is from.
  // Of several of one name the first is shown, and none is said to be the one.
  def picked(offered: Offered)(using Context): pyrocosm.Hover =
    val symbol: Symbol = offered.symbol
    val key: Optional[Text] = Inquiry.key(symbol)

    val subject: pyrocosm.Subject =
      pyrocosm.Subject
        ( ordinal  = 0,
          sort     = sort(symbol),
          role     = pyrocosm.Role.Use,
          key      = key,
          overload = if offered.single then overload(symbol) else Unset,
          name     = if key.present then Unset else name(symbol) )

    val typed: Text =
      if symbol.isType || symbol.is(Flags.Package) || symbol.is(Flags.Module) then t""
      else shown(symbol.info.finalResultType.widenExpr)

    pyrocosm.Hover
      ( subjects  = List(subject),
        signature = signature(symbol),
        typed     = typed,
        origin    = origin(symbol) )

  // What is shown within an extent of a text which is not written there. `masks` are the
  // extents of the text which were not typed as they are written. The tree is the
  // document's, unless it is of `apart`, the text of a mask typed in its place: of which
  // nothing is shown that is of anything which reaches what is not as it is written.
  def inlays
    ( root:  tpd.Tree,
      start: Int,
      end:   Int,
      masks: List[(Int, Int)],
      apart: Optional[SourceFile] = Unset )
    ( using context: Context )
  :   Hints =

    val found: ArrayBuffer[(pyrocosm.Inlay, Made)] = ArrayBuffer()
    val source: SourceFile = apart.or(context.compilationUnit.source)
    val text: String = source.textContent

    def hidden(from: Int, to: Int): Boolean =
      masks.stdlib.exists: (start, end) => from <= end && start <= to

    // The extents of the calls whose expansions are being read: what is within an expansion
    // is of the text only where the call is written, and anything else was written for
    // every call there is, and is shown where it is defined.
    val calls: ArrayBuffer[Spans.Span] = ArrayBuffer()

    val subjects: ArrayBuffer[pyrocosm.Subject] = ArrayBuffer()
    val ordinals: scala.collection.mutable.HashMap[Symbol, Int] = scala.collection.mutable.HashMap()

    // The number of the subject a symbol is: one for each, however many hints are of it.
    def subject(symbol: Symbol): Optional[Int] =
      val meant: Symbol = proper(symbol)

      def added: Int =
        val key: Optional[Text] = Inquiry.key(meant)

        subjects +=
          pyrocosm.Subject
            ( ordinal  = subjects.length,
              sort     = sort(meant),
              role     = pyrocosm.Role.Use,
              key      = key,
              overload = overload(meant),
              name     = if key.present then Unset else name(meant) )

        subjects.length - 1

      if !meant.exists then Unset else ordinals.getOrElseUpdate(meant, added)

    // A hint, and what it is of, if it is of one thing: a type which is not written, of the
    // type; a parameter's name, of the method whose parameter it is; and what was given, of
    // the given, or the first of them.
    // And what it is made of, which is asked for when more is to be said of it.
    def hint(offset: Int, kind: Text, before: Boolean, of: => Symbol, made: => Made)
      ( label: => String )
    :   Unit =

      val shown: Boolean =
        start <= offset && offset <= end && !hidden(offset, offset) &&
          calls.forall: call => call.start <= offset && offset <= call.end

      if shown then
        try
          val text: Text = label.tt
          found += ((pyrocosm.Inlay(offset, text, kind, before, subject(of)), made))
        catch case NonFatal(error) => ()

    def written(tree: tpd.Tree): Boolean =
      (tree.source eq source) && tree.span.exists && !tree.span.isSynthetic

    val brief: Brief = Brief(context)
    def shown(kind: Types.Type): String = kind.toText(brief).mkString(Int.MaxValue)

    // Whether a definition's name is written where the tree says: what the compiler made
    // for itself has a place there too, and another name.
    def titled(tree: tpd.ValOrDefDef): Boolean =
      val span: Spans.Span = tree.nameSpan
      val name: String = tree.symbol.name.decode.toString

      span.exists && !span.isZeroExtent && span.end <= text.length &&
        text.substring(span.start, span.end).nn.replace("`", "") == name

    // A type which is not written has a place and no length.
    def inferred(tree: tpd.ValOrDefDef): Boolean =
      written(tree) && tree.tpt.span.exists && tree.tpt.span.isZeroExtent && titled(tree) &&
        !tree.symbol.isOneOf(Inquiry.untyped) && !tree.symbol.isAllOf(Flags.EnumCase) &&
        !hidden(tree.span.start, tree.span.end)

    def typed(tree: tpd.ValOrDefDef, offset: Int): Unit =
      def kind: Symbol = if tree.tpt.tpe.isErroneous then NoSymbol else tree.tpt.tpe.typeSymbol

      def made: Made = Made(scala.List(Piece(": ")), tree.tpt.tpe)

      if apart.absent || !tree.tpt.tpe.isErroneous
      then hint(offset, Inquiry.typeHint, false, kind, made)(": "+shown(tree.tpt.tpe))

    // What an argument which was not written is: the given it refers to, or is made by.
    def giver(tree: tpd.Tree): Symbol = tree match
      case tree: tpd.Apply     => giver(tree.fun)
      case tree: tpd.TypeApply => giver(tree.fun)
      case tree: tpd.Typed     => giver(tree.expr)
      case tree: tpd.Block     => giver(tree.expr)
      case tree: tpd.Inlined   => giver(tree.call)
      case tree: tpd.RefTree   => tree.symbol
      case _                   => NoSymbol

    // What a given is shown as: its name, or its type if the name it has is one the
    // compiler made, as that of a parameter of a context function is.
    def supply(tree: tpd.Tree): Piece =
      val name: String = giver(tree).name.decode.toString
      if name.indexOf('$') < 0 then Piece(name, giver(tree)) else Piece(shown(tree.tpe.widen))

    def provided(tree: tpd.Tree): Boolean =
      tree.span.exists && tree.span.isSynthetic && giver(tree).exists &&
        giver(tree).isOneOf(Flags.GivenOrImplicit)

    def after(offset: Int): Int =
      var index: Int = offset
      def blank: Boolean = java.lang.Character.isWhitespace(text.charAt(index))
      while index < text.length && blank do index += 1
      index

    // Whether an argument is named where it is written: it follows `=`, which is not the
    // end of an operator.
    def named(offset: Int): Boolean =
      var index: Int = offset - 1
      while index >= 0 && java.lang.Character.isWhitespace(text.charAt(index)) do index -= 1

      index > 0 && text.charAt(index) == '=' &&
        (java.lang.Character.isJavaIdentifierPart(text.charAt(index - 1)) ||
          java.lang.Character.isWhitespace(text.charAt(index - 1)) || text.charAt(index - 1) == '`')

    // An argument which says no more than the parameter's name would: it is named, or is
    // a name which is the parameter's.
    def alike(tree: tpd.Tree, name: String): Boolean = tree match
      case tree: tpd.NamedArg => true
      case tree: tpd.RefTree  => tree.name.decode.toString == name
      case _                  => false

    // Whether an argument is written where one is: it follows the bracket which begins the
    // arguments, or the comma which ends another.
    def placed(offset: Int): Boolean =
      var index: Int = offset - 1
      while index >= 0 && java.lang.Character.isWhitespace(text.charAt(index)) do index -= 1
      index >= 0 && (text.charAt(index) == '(' || text.charAt(index) == ',')

    def parameters(tree: tpd.Apply): Unit =
      val method: Symbol = tree.fun.symbol
      val begun: Int = if tree.fun.span.exists then tree.fun.span.end else 0

      val whole: Boolean = apart.absent || !hidden(tree.span.start, tree.span.end)

      val plain: Boolean =
        whole && written(tree) && written(tree.fun) && method.exists &&
          !method.is(Flags.JavaDefined) && after(begun) < text.length &&
          text.charAt(after(begun)) == '('

      if plain then tree.fun.tpe.widen match
        case kind: Types.MethodType =>
          kind.paramNames.lazyZip(tree.args).foreach: (parameter, argument) =>
            val name: String = parameter.decode.toString

            val told: Boolean =
              written(argument) && name.indexOf('$') < 0 && !alike(argument, name) &&
                argument.span.start > begun && placed(argument.span.start) &&
                !named(argument.span.start)

            def at: Int = argument.span.start

            def meant: Symbol =
              method.paramSymss.flatten.find(_.name == parameter).getOrElse(NoSymbol)

            def made: Made = Made(scala.List(Piece(name, meant), Piece(" = ")))
            if told then hint(at, Inquiry.parameterHint, true, method, made)(name+" = ")

        case _ =>
          ()

    // An application whose arguments were all given, and not written: its own extent is
    // that of what it applies, which is to be written here.
    def supplied(tree: tpd.Apply): Boolean =
      (tree.source eq source) && tree.span.exists && !tree.span.isZeroExtent &&
        (apart.absent || !hidden(tree.span.start, tree.span.end)) && !tree.args.isEmpty &&
        tree.args.forall(provided)

    val told: java.util.IdentityHashMap[tpd.Tree, Unit] = java.util.IdentityHashMap()

    // Every clause which was given to one thing is shown as one, in the order of the clauses.
    def givens(tree: tpd.Apply): Unit =
      if supplied(tree) && !told.containsKey(tree) then
        var clauses: scala.List[scala.List[Piece]] = scala.Nil
        var first: Symbol = NoSymbol
        var inner: tpd.Tree = tree
        var more: Boolean = true

        while more do
          inner match
            case apply: tpd.Apply if supplied(apply) =>
              told.put(apply, ())
              val names: scala.List[Piece] = apply.args.map(supply(_))

              val clause: scala.List[Piece] =
                Piece("(using ") :: names.flatMap(scala.List(Piece(", "), _)).drop(1) :::
                  scala.List(Piece(")"))

              clauses = clause :: clauses
              first = giver(apply.args.head)
              inner = apply.fun

            case _ =>
              more = false

        val pieces: scala.List[Piece] = clauses.flatten
        def label: String = pieces.map(_.text).mkString

        if written(inner)
        then hint(tree.span.end, Inquiry.givenHint, false, first, Made(pieces))(label)

    val traverser: tpd.TreeTraverser = new tpd.TreeTraverser:
      def traverse(tree: tpd.Tree)(using Context): Unit =
        tree match
          case tree: tpd.ValDef =>
            if inferred(tree) then typed(tree, tree.nameSpan.end)

          case tree: tpd.DefDef =>
            val shown: Boolean =
              inferred(tree) && tree.tpt.span.start >= tree.nameSpan.end &&
                !tree.symbol.isConstructor

            if shown then typed(tree, tree.tpt.span.start)

          case tree: tpd.Apply =>
            parameters(tree)
            givens(tree)

          case _ =>
            ()

        tree match
          case tree: tpd.Inlined if tree.span.exists =>
            calls += tree.span
            traverseChildren(tree)
            calls.remove(calls.length - 1)

          case _ =>
            traverseChildren(tree)

    traverser.traverse(root)
    Hints(subjects.toList, found.toList)

  // What is shown of a document and of a part of it which was typed apart, as one: a
  // subject which both have is one subject.
  def joined(whole: Hints, part: Hints): Hints =
    val subjects: ArrayBuffer[pyrocosm.Subject] = ArrayBuffer.from(whole.subjects)

    def alike(left: pyrocosm.Subject, right: pyrocosm.Subject): Boolean =
      left.copy(ordinal = 0) == right.copy(ordinal = 0)

    val ordinals: scala.collection.immutable.Map[Int, Int] =
      part.subjects.map: subject =>
        val index: Int = subjects.indexWhere(alike(_, subject))

        if index >= 0 then subject.ordinal -> subjects(index).ordinal else
          subjects += subject.copy(ordinal = subjects.length)
          subject.ordinal -> (subjects.length - 1)

      . toMap

    val moved: scala.List[(pyrocosm.Inlay, Made)] = part.hints.map: (inlay, made) =>
      (inlay.copy(ordinal = inlay.ordinal.let(ordinals(_))), made)

    Hints(subjects.toList, whole.hints ::: moved)

  // What is shown, as it is answered: each hint once, in the order of the text, and each
  // with a reference by which more is asked of it, which is `tag`, a dot, and its place.
  def shown(tag: Text, hints: Hints): Shown =
    val ordered: scala.List[(pyrocosm.Inlay, Made)] =
      hints.hints.distinctBy(_(0)).sortBy: (inlay, made) =>
        (inlay.offset, !inlay.before, inlay.kind.s)

    val said: scala.List[pyrocosm.Inlay] = ordered.zipWithIndex.map:
      case ((inlay, made), index) => inlay.copy(reference = t"$tag.${index.toString.tt}")

    Shown(tag, pyrocosm.Inlays(List.from(hints.subjects), List.from(said)), ordered.map(_(1)))

  // More of a hint: what it shows, in parts, each of which names something being a subject,
  // with where that is defined, if it is in a source which can be read. What a type shows
  // is told apart by writing it again with its names marked: if that is not what was
  // shown, the type is one part which names nothing, and nothing is guessed of it.
  // `here` is the source being asked about. (Not yet the edits which write a type into
  // the source: its names are to be known to mean there what they mean here.)
  def detailed(made: Made, here: String, sources: Sources)(using context: Context)
  :   pyrocosm.Inlaid =

    val typed: scala.List[Piece] = made.kind.lay(scala.Nil): kind =>
      val plain: String = kind.toText(Brief(context)).mkString(Int.MaxValue)
      val marked: Marked = Marked(context)
      val text: String = kind.toText(marked).mkString(Int.MaxValue)
      val pieces: ArrayBuffer[Piece] = ArrayBuffer()
      var index: Int = 0

      while index < text.length do
        val begun: Int = text.indexOf(opening, index)
        val named: Int = if begun < 0 then -1 else text.indexOf(middle, begun)
        val ended: Int = if named < 0 then -1 else text.indexOf(closing, named)

        if ended < 0 then
          pieces += Piece(text.substring(index).nn)
          index = text.length
        else
          if begun > index then pieces += Piece(text.substring(index, begun).nn)
          val number: Int = text.substring(begun + 1, named).nn.toIntOption.getOrElse(-1)
          val symbol: Symbol = if number < 0 then NoSymbol else marked.named(number)
          pieces += Piece(text.substring(named + 1, ended).nn, symbol)
          index = ended + 1

      val whole: Boolean = pieces.map(_.text).mkString == plain
      if whole then pieces.toList else scala.List(Piece(plain))

    val subjects: ArrayBuffer[pyrocosm.Subject] = ArrayBuffer()
    val sites: ArrayBuffer[pyrocosm.Site] = ArrayBuffer()
    val ordinals: scala.collection.mutable.HashMap[Symbol, Int] = scala.collection.mutable.HashMap()

    def subject(symbol: Symbol): Optional[Int] =
      val meant: Symbol = proper(symbol)

      def added: Int =
        val key: Optional[Text] = Inquiry.key(meant)
        val ordinal: Int = subjects.length

        subjects +=
          pyrocosm.Subject
            ( ordinal  = ordinal,
              sort     = sort(meant),
              role     = pyrocosm.Role.Use,
              key      = key,
              overload = overload(meant),
              name     = if key.present then Unset else name(meant) )

        try site(ordinal, meant, here, sources).let(sites += _)
        catch case NonFatal(error) => ()

        ordinal

      if !meant.exists then Unset else ordinals.getOrElseUpdate(meant, added)

    // What names nothing, one piece after another, is one part.
    val parts: ArrayBuffer[pyrocosm.Part] = ArrayBuffer()

    (made.pieces ::: typed).foreach: piece =>
      val ordinal: Optional[Int] = subject(piece.symbol)
      val joins: Boolean = ordinal.absent && !parts.isEmpty && parts.last.ordinal.absent

      if !joins then parts += pyrocosm.Part(piece.text.tt, ordinal) else
        parts(parts.length - 1) = pyrocosm.Part(t"${parts.last.text}${piece.text}")

    pyrocosm.Inlaid(List.from(subjects), List.from(parts), List.from(sites))

  // The declarations the call at an offset may be of (`signatureHelp`), which are the
  // compiler's own answer: each as it is shown, with the extent of each parameter within
  // that, type parameters among them; which of them the call is of, as far as it is typed;
  // and which parameter the offset is at. None, if the offset is in no call.
  def alternatives(root: tpd.Tree, offset: Int)(using Context): pyrocosm.Alternatives =
    val span: Spans.Span = Spans.Span(offset)
    val path: scala.List[tpd.Tree] = Navigation.pathTo(root, span)
    val (argument, active, signatures) = Signatures.signatureHelp(path, span)
    val subjects: ArrayBuffer[pyrocosm.Subject] = ArrayBuffer()
    val alternatives: ArrayBuffer[pyrocosm.Alternative] = ArrayBuffer()

    signatures.foreach: signature =>
      val ordinal: Int = alternatives.length
      val label: java.lang.StringBuilder = java.lang.StringBuilder(signature.name)
      val slots: ArrayBuffer[pyrocosm.Slot] = ArrayBuffer()

      signature.paramss.foreach: clause =>
        val typal: Boolean = !clause.isEmpty && clause.head.match
          case parameter: Signatures.TypeParam => true
          case _                               => false

        label.append(if typal then "[" else "(")
        var first: Boolean = true

        clause.foreach: parameter =>
          if !first then label.append(", ")
          first = false
          val start: Int = label.length
          label.append(parameter.show)

          val name: String = parameter match
            case parameter: Signatures.MethodParam => parameter.name
            case parameter                         => parameter.show

          slots += pyrocosm.Slot(name.tt, start, label.length)

        label.append(if typal then "]" else ")")

      signature.returnType.foreach: result =>
        label.append(": ")
        label.append(result)

      val symbol: Symbol =
        if signature.denot.isEmpty then NoSymbol else proper(signature.denot.get.symbol)

      val key: Optional[Text] = if symbol.exists then Inquiry.key(symbol) else Unset

      subjects +=
        pyrocosm.Subject
          ( ordinal  = ordinal,
            sort     = if symbol.exists then sort(symbol) else pyrocosm.Sort.Def,
            role     = pyrocosm.Role.Use,
            key      = key,
            overload = overload(symbol),
            name     = if key.present then Unset else signature.name.tt )

      alternatives += pyrocosm.Alternative(ordinal, label.toString.tt, List.from(slots))

    pyrocosm.Alternatives
      ( List.from(subjects), List.from(alternatives), active.max(0), argument.max(0) )
