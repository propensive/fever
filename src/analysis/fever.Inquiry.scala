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

import dotty.tools.dotc.ast.{tpd, untpd}
import dotty.tools.dotc.core.*, Contexts.Context, NameOps.*
import dotty.tools.dotc.core.Symbols.{NoSymbol, Symbol}
import dotty.tools.dotc.interactive.{Completion, Interactive as Navigation}
import dotty.tools.dotc.util.{Signatures, SourcePosition, Spans}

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
// first of them. They are in the order of their labels, which is all the rank there is yet.
//
// **Which declaration** of several of a name is a short hash of its erased signature, in
// the form degustation writes from TASTy (`Erasure.signature`): the erased types of its
// parameters, a number for each clause of type parameters, and its erased result, after its
// `@targetName` if it has another. Every method has one.
object Inquiry:
  // A name of the text: what it names, the tree it is, its extent, whether it is where the
  // symbol is defined, and the trees it is within, itself first.
  case class Named
    ( symbol:     Symbol,
      tree:       tpd.Tree,
      extent:     Extent,
      definition: Boolean,
      path:       scala.List[tpd.Tree] )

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

  def named(root: tpd.Tree, offset: Int)(using Context): Optional[Named] =
    val path: scala.List[tpd.Tree] = Navigation.pathTo(root, Spans.Span(offset))

    def at(tree: tpd.Tree, span: Spans.Span, definition: Boolean): Optional[Named] =
      val symbol: Symbol = proper(tree.symbol)

      if !span.exists || span.start > offset || span.end < offset || !symbol.exists then Unset
      else Named(symbol, tree, Extent(span.start, span.end), definition, path)

    if path.isEmpty then Unset else path.head match
      case tree: tpd.NamedDefTree => at(tree, tree.nameSpan, true)
      case tree: tpd.Ident        => at(tree, tree.span, false)
      case tree: tpd.Select       => at(tree, tree.nameSpan, false)
      case _                      => Unset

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

  // The type of a name as it is used, as Scala code: nothing for a type or a package.
  def typed(named: Named)(using Context): Text =
    if named.symbol.isType || named.symbol.is(Flags.Package) then t""
    else if named.definition then shown(named.symbol.info.finalResultType.widenExpr)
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
        val end: Int = (start + wanted.length).min(source.content().length)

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
  // assigned to is a write, another use of a value a read, and of a type neither.
  def marks(root: tpd.Tree, offset: Int)(using context: Context): pyrocosm.Marks =
    named(root, offset).lay(pyrocosm.Marks(Nil)): named =>
      val found: ArrayBuffer[pyrocosm.Mark] = ArrayBuffer()
      val source = context.compilationUnit.source

      def mark(span: Spans.Span, access: pyrocosm.Access): Unit =
        if span.exists && span.end > span.start
        then found += pyrocosm.Mark(span.start, span.end, access)

      def usage: pyrocosm.Access =
        if named.symbol.isType || named.symbol.is(Flags.Package) then pyrocosm.Access.Plain
        else pyrocosm.Access.Read

      def defined: pyrocosm.Access =
        if named.symbol.isType then pyrocosm.Access.Plain else pyrocosm.Access.Write

      def same(tree: tpd.Tree): Boolean =
        (tree.source eq source) && tree.span.exists && !tree.span.isSynthetic &&
          proper(tree.symbol) == named.symbol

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

            case _ =>
              traverseChildren(tree)

      traverser.traverse(root)
      val sorted: scala.List[pyrocosm.Mark] = found.toList.distinct.sortBy(_.start)
      pyrocosm.Marks(List.from(sorted))

  private def deprecated(symbol: Symbol)(using Context): Boolean =
    try symbol.isDeprecated catch case NonFatal(error) => false

  // What may be written at an offset: the extent it replaces, which is what has been typed
  // of a name there, and each candidate.
  def candidates(offset: Int)(using context: Context): pyrocosm.Candidates =
    val position: SourcePosition =
      SourcePosition(context.compilationUnit.source, Spans.Span(offset))

    val (start, found) = Completion.completions(position)
    val ordered: scala.List[Completion] = found.sortBy(_.label)
    val subjects: ArrayBuffer[pyrocosm.Subject] = ArrayBuffer()
    val candidates: ArrayBuffer[pyrocosm.Candidate] = ArrayBuffer()

    ordered.foreach: completion =>
      val ordinal: Int = candidates.length
      val first: Symbol = if completion.symbols.isEmpty then NoSymbol else completion.symbols.head
      val symbol: Symbol = proper(first)
      val single: Boolean = completion.symbols.length == 1
      val key: Optional[Text] = if symbol.exists then Inquiry.key(symbol) else Unset
      val overload: Optional[Text] = if single then Inquiry.overload(symbol) else Unset
      val sort: pyrocosm.Sort = if symbol.exists then Inquiry.sort(symbol) else pyrocosm.Sort.Val

      if symbol.exists then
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
            deprecated = symbol.exists && deprecated(symbol) )

    pyrocosm.Candidates
      ( start      = start.min(offset),
        end        = offset,
        partial    = false,
        candidates = List.from(candidates),
        subjects   = List.from(subjects) )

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
