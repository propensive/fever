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

import dotty.tools.dotc.*, ast.untpd, core.*, util.Spans.Span

import soundness.*

// What the untyped tree of a document says of its shape (doc/lsp.md §3.1): the definitions in
// it, and the parts of it which fold. It is plain data, made on the parser's thread when the
// document is parsed, and is what answers `documentSymbol` and `foldingRange` (the master
// design, §4.7). Definitions within a body are not among them: an outline is of members.
object Outline:
  enum Sort:
    case Package, Object, Class, Trait, Enum, Case, Method, Value, Variable, Type, Given,
      Extension

  // A definition: its place among the others (`ordinal`, and `parent`'s), its name, what
  // follows its name in the source up to its body (`detail`), the extent of the whole of it
  // and of its name, and its address (`key`), as far as the source alone tells it: a member
  // of a type follows `#`, and one of a term or a package `.` (the master design, §4.3).
  // Which of several of one name it is, is not known before typing; nor has a definition
  // without a name, or within one, any address.
  case class Item
    ( ordinal:    Int,
      parent:     Optional[Int],
      name:       Text,
      detail:     Text,
      sort:       Sort,
      extent:     Extent,
      naming:     Extent,
      key:        Optional[Text],
      deprecated: Boolean )

  // What a definition is a member of: its ordinal, if it is in the outline, and how its
  // members' addresses begin: `stem` for those which are its own, and `beside` for those
  // which the source writes within it but which belong to its companion, as an enumeration's
  // cases do.
  private case class Owner(ordinal: Optional[Int], stem: Optional[Text], beside: Optional[Text]):
    def key(name: Text, sort: Sort): Optional[Text] =
      (if sort == Sort.Case then beside else stem).let(_ + name)

    def within(item: Item, mark: Text): Owner =
      Owner(item.ordinal, item.key.let(_ + mark), item.key.let(_ + t"."))

  enum Folding:
    case Comment, Imports, Region

  case class Fold(extent: Extent, sort: Folding)

  // No more of a definition's source than this is its detail.
  private val brevity: Int = 96

  // No more of the source of a definition which has no name than this is what it is called.
  private val terseness: Int = 48

  // The outline of a tree, which is of `revision`'s text; or, if `masks` are given, of that
  // text with them filled, a definition which ends in one reaching then to the mask's end.
  def apply
    ( revision: Revision, tree: untpd.Tree, comments: List[Extent], masks: List[Masks.Mask] )
    ( using Contexts.Context )
  :   Outline =

    val source: String = revision.text.s
    val items: ArrayBuffer[Item] = ArrayBuffer()
    val folds: ArrayBuffer[Fold] = ArrayBuffer()

    def extent(span: Span): Extent =
      if !span.exists then Extent(0, 0)
      else masks.fuse(Extent(span.start, span.end))(next.stretch(state))

    // The source from `start` to `end`, on one line and no longer than a detail may be.
    def excerpt(start: Int, end: Int): Text =
      if start >= end || start < 0 || end > source.length then t"" else
        val words = source.substring(start, end).nn.trim.nn.split("\\s+").nn
        val joined = String.join(" ", words*).nn

        if joined.length <= brevity then joined.tt
        else (joined.substring(0, brevity - 1).nn + "…").tt

    def deprecated(mods: untpd.Modifiers): Boolean =
      mods.annotations.exists: annotation =>
        val span = annotation.span
        span.exists && excerpt(span.start, span.end).s.contains("deprecated")

    def add
      ( owner: Owner, name: Text, detail: Text, sort: Sort, whole: Span, naming: Span,
        key: Optional[Text], old: Boolean )
    :   Item =

      val ordinal = items.length
      val parent = owner.ordinal
      val item = Item(ordinal, parent, name, detail, sort, extent(whole), extent(naming), key, old)
      items += item
      item

    // What is written between a definition's name and its body: its parameters and its type.
    def signature(naming: Span, body: untpd.Tree, whole: Span): Text =
      if !naming.exists then t"" else
        val end =
          if body.span.exists && body.span.start > naming.end then body.span.start else whole.end

        val text = excerpt(naming.end, end).s

        if !text.endsWith("=") && !text.endsWith(":") then text.tt
        else text.substring(0, text.length - 1).nn.trim.nn.tt

    // How a definition begins: its source from `start` to where its body does, without the
    // mark which opens the body, and no longer than a name may be.
    def heading(start: Int, end: Int): Text =
      val text = excerpt(start, end).s
      val marks = scala.List(":", "{}", "{", "=", " with")

      val bare = marks.find(text.endsWith(_)) match
        case Some(mark) => text.substring(0, text.length - mark.length).nn.trim.nn
        case None       => text

      if bare.length <= terseness then bare.tt else (bare.substring(0, terseness - 1).nn + "…").tt

    // A definition with no name, as a given may be, is named by how it begins, which is what
    // is written of it before `body`.
    def entitled(tree: untpd.MemberDef, owner: Owner, sort: Sort, detail: Text, body: Int): Item =
      val span = tree.span
      val old = deprecated(tree.mods)

      if !tree.name.isEmpty then
        val name = tree.name.toString.tt
        add(owner, name, detail, sort, span, tree.nameSpan, owner.key(name, sort), old)
      else
        val end = if body > span.start && body < span.end then body else span.end
        add(owner, heading(span.start, end), t"", sort, span, tree.nameSpan, Unset, old)

    def named(tree: untpd.MemberDef, owner: Owner, sort: Sort, body: untpd.Tree): Item =
      val begun = if body.span.exists then body.span.start else tree.span.end
      entitled(tree, owner, sort, signature(tree.nameSpan, body, tree.span), begun)

    // A class's detail is its type parameters and its constructor's parameters, which is what
    // its constructor's extent is of, if it has any: the constructor of a class which has
    // none, and of an object, has an extent all the same, which reaches the next token.
    def templated(tree: untpd.MemberDef, owner: Owner, sort: Sort, template: untpd.Template)
    :   Item =

      val naming = tree.nameSpan
      val constructor = template.constr.span
      val written = template.constr.paramss.nonEmpty

      val detail =
        if written && naming.exists && constructor.exists && constructor.end > naming.end
        then excerpt(naming.end, constructor.end)
        else t""

      val begun =
        template.body.find(_.span.exists).map(_.span.start).getOrElse(tree.span.end)

      entitled(tree, owner, sort, detail, begun)

    def members(trees: scala.List[untpd.Tree], owner: Owner): Unit =
      trees.foreach(member(_, owner))

    def member(tree: untpd.Tree, owner: Owner): Unit = tree match
      case tree: untpd.PackageDef =>
        val name = tree.pid.show.tt

        if name == t"<empty>" then members(tree.stats, owner) else
          val key = owner.key(name, Sort.Package)
          val item = add(owner, name, t"", Sort.Package, tree.span, tree.pid.span, key, false)
          members(tree.stats, owner.within(item, t"."))

      case tree: untpd.ModuleDef =>
        val sort =
          if tree.mods.is(Flags.Given) then Sort.Given
          else if tree.mods.isEnumCase then Sort.Case
          else Sort.Object

        members(tree.impl.body, owner.within(templated(tree, owner, sort, tree.impl), t"."))

      case tree: untpd.TypeDef =>
        tree.rhs match
          case template: untpd.Template =>
            val sort =
              if tree.mods.is(Flags.Given) then Sort.Given
              else if tree.mods.isEnumCase then Sort.Case
              else if tree.mods.isEnumClass then Sort.Enum
              else if tree.mods.is(Flags.Trait) then Sort.Trait
              else Sort.Class

            members(template.body, owner.within(templated(tree, owner, sort, template), t"#"))

          case other =>
            named(tree, owner, Sort.Type, other)

      case tree: untpd.DefDef =>
        if tree.name != StdNames.nme.CONSTRUCTOR then
          val sort = if tree.mods.is(Flags.Given) then Sort.Given else Sort.Method
          named(tree, owner, sort, tree.rhs)

      case tree: untpd.ValDef =>
        val sort =
          if tree.mods.is(Flags.Given) then Sort.Given
          else if tree.mods.isEnumCase then Sort.Case
          else if tree.mods.is(Flags.Mutable) then Sort.Variable
          else Sort.Value

        named(tree, owner, sort, tree.rhs)

      case tree: untpd.PatDef =>
        val sort =
          if tree.mods.isEnumCase then Sort.Case
          else if tree.mods.is(Flags.Mutable) then Sort.Variable
          else Sort.Value

        val old = deprecated(tree.mods)

        def binding(name: Text, naming: Span): Unit =
          add(owner, name, t"", sort, tree.span, naming, owner.key(name, sort), old)

        // Each name a pattern binds is a definition: `val (left, right) = …` is two.
        def bound(pattern: untpd.Tree): Unit = pattern match
          case pattern: untpd.Ident =>
            if pattern.name != StdNames.nme.WILDCARD
            then binding(pattern.name.toString.tt, pattern.span)

          case pattern: untpd.Bind =>
            binding(pattern.name.toString.tt, pattern.nameSpan)
            bound(pattern.body)

          case untpd.Tuple(patterns)    => patterns.foreach(bound(_))
          case untpd.Parens(pattern)    => bound(pattern)
          case untpd.Typed(pattern, _)  => bound(pattern)
          case untpd.Apply(_, patterns) => patterns.foreach(bound(_))
          case _                        => ()

        tree.pats.foreach(bound(_))

      // An extension's methods are members of what the extension is within, not of it.
      case tree: untpd.ExtMethods =>
        val head = tree.methods.headOption.map(_.span.start).getOrElse(tree.span.end)
        val name = excerpt(tree.span.start, head)
        val naming = Span(tree.span.start)
        val item = add(owner, name, t"", Sort.Extension, tree.span, naming, Unset, false)
        members(tree.methods, owner.copy(ordinal = item.ordinal))

      case untpd.Thicket(trees) =>
        members(trees, owner)

      case _ =>
        ()

    // A fold is of something which is on more lines than one; and of several which are on the
    // same lines, the first found, which is the outermost, is the one kept.
    val folded: scala.collection.mutable.HashSet[Long] = scala.collection.mutable.HashSet()

    def fold(start: Int, end: Int, sort: Folding): Unit =
      if start >= 0 && end <= source.length && start < end then
        val first = revision.line(start)
        val last = revision.line(end)

        if last > first && folded.add(first.toLong << 32 | last) then
          folds += Fold(Extent(start, end), sort)

    def region(span: Span): Unit =
      if span.exists then
        val whole = extent(span)
        fold(whole.start, whole.end, Folding.Region)

    // A run of imports which follow each other folds as one.
    def imports(trees: scala.List[untpd.Tree]): Unit =
      var start = -1
      var end = -1

      def close(): Unit =
        if start >= 0 then fold(start, end, Folding.Imports)
        start = -1

      trees.foreach:
        case tree: untpd.Import if tree.span.exists =>
          if start < 0 then start = tree.span.start
          end = tree.span.end

        case _ =>
          close()

      close()

    val regions = new untpd.UntypedTreeTraverser:
      def traverse(tree: untpd.Tree)(using Contexts.Context): Unit =
        tree match
          case tree: untpd.PackageDef => imports(tree.stats)
          case tree: untpd.Template   => imports(tree.body)
          case tree: untpd.Block      => imports(tree.stats); region(tree.span)

          case _: untpd.MemberDef | _: untpd.ModuleDef | _: untpd.ExtMethods => region(tree.span)
          case _: untpd.Match | _: untpd.CaseDef | _: untpd.If               => region(tree.span)
          case _: untpd.ParsedTry | _: untpd.ForYield | _: untpd.ForDo       => region(tree.span)
          case _: untpd.WhileDo | _: untpd.Function                          => region(tree.span)

          case _ =>
            ()

        traverseChildren(tree)

    // A comment of several lines folds; so do line comments on lines which follow each other
    // with nothing but space between them.
    def commentary(): Unit =
      var start = -1
      var end = -1

      def close(): Unit =
        if start >= 0 then fold(start, end, Folding.Comment)
        start = -1

      comments.each: comment =>
        val adjoining =
          start >= 0 && revision.line(comment.start) == revision.line(end) + 1 &&
            source.substring(end, comment.start).nn.isBlank

        if !adjoining then close()
        if start < 0 then start = comment.start
        end = comment.end

      close()

    member(tree, Owner(Unset, t"", t""))
    regions.traverse(tree)
    commentary()

    new Outline(List.from(items), List.from(folds.sortBy(_.extent.start)))

  // The extents which enclose an offset, the innermost first: the token it is in or beside,
  // then each tree about it, then the whole text; each encloses the one before it. What
  // `selectionRange` is answered with. Where the offset is within a mask, the mask is one of
  // them, as the placeholder which stands for it is in the tree (`Parsed.place`).
  def chain(parsed: Parsed, offset: Int)(using Contexts.Context): List[Extent] =
    val found: ArrayBuffer[Extent] = ArrayBuffer(Extent(0, parsed.revision.length))
    val masks: scala.List[Masks.Mask] = parsed.masks.stdlib.filter(!_.extent.nil)

    def add(extent: Extent): Unit = if found.last != extent then found += extent

    val enclosing = new untpd.UntypedTreeTraverser:
      def traverse(tree: untpd.Tree)(using Contexts.Context): Unit =
        val span = tree.span

        if !span.exists then traverseChildren(tree) else
          val extent = parsed.place(Extent(span.start, span.end))

          // Of two trees which meet at the offset, the one which ends there is taken, and
          // nothing of the other.
          if extent.start <= offset && offset <= extent.end then
            if extent.nil then traverseChildren(tree)
            else if found.last.encloses(extent) then
              add(extent)
              traverseChildren(tree)

    enclosing.traverse(parsed.tree)

    masks.foreach: mask =>
      if mask.extent.start <= offset && offset <= mask.extent.end && found.last != mask.extent
      then found += mask.extent

    // The token is among them if the innermost of them encloses it. One which is beside the
    // offset and beyond the tree the offset ends — the dot after a name — is not; nor is one
    // which a mask does not enclose, as an unclosed string within it is. The token is of the
    // text as it is.
    parsed.lexemes.at(offset).let: token =>
      if found.last.encloses(token) && found.last != token then found += token

    List.from(found.reverse)

  // Whether a piece of the text may be part of what an item's name, its detail or its
  // deprecation is read from: the source from a member's start to the end of its detail, which
  // is as `apply` reads them. It errs towards saying so. An edit to a piece of which this is
  // false leaves every item of the outline as it was, but for where it is.
  def titled(parsed: Parsed, piece: Extent)(using Contexts.Context): Boolean =
    def overlaps(start: Int, end: Int): Boolean =
      val extent = parsed.place(Extent(start, end))
      extent.start < piece.end && piece.start < extent.end

    def touches(tree: untpd.Tree): Boolean =
      tree.span.exists && overlaps(tree.span.start, tree.span.end)

    def among(trees: scala.List[untpd.Tree]): Boolean = trees.exists(member(_))

    // A definition whose detail ends where its body begins, if it has one after its name.
    def bodied(whole: Span, naming: Span, body: untpd.Tree): Boolean =
      val detailed = body.span.exists && naming.exists && body.span.start > naming.end
      overlaps(whole.start, if detailed then body.span.start else whole.end)

    // A definition with members: its detail ends with its constructor's parameters.
    def having(tree: untpd.MemberDef, template: untpd.Template): Boolean =
      val naming = tree.nameSpan

      if tree.name.isEmpty || !naming.exists then true else
        val constructor = template.constr.span
        val end = if constructor.exists then naming.end.max(constructor.end) else naming.end
        overlaps(tree.span.start, end) || among(template.body)

    def member(tree: untpd.Tree): Boolean =
      if !touches(tree) then false else tree match
        case tree: untpd.PackageDef => touches(tree.pid) || among(tree.stats)
        case tree: untpd.ModuleDef  => having(tree, tree.impl)

        case tree: untpd.TypeDef =>
          tree.rhs match
            case template: untpd.Template => having(tree, template)
            case other                    => bodied(tree.span, tree.nameSpan, other)

        case tree: untpd.ValOrDefDef =>
          tree.name.isEmpty || bodied(tree.span, tree.nameSpan, tree.rhs)

        // What a pattern binds is named before its `=`, where the definition's body begins.
        case tree: untpd.PatDef =>
          val body = tree.rhs.span
          overlaps(tree.span.start, if body.exists then body.start else tree.span.end)

        case tree: untpd.ExtMethods =>
          val head = tree.methods.headOption.map(_.span.start).getOrElse(tree.span.end)
          overlaps(tree.span.start, head) || among(tree.methods)

        case untpd.Thicket(trees) => among(trees)
        case _                    => false

    member(parsed.tree)

final class Outline(val items: List[Outline.Item], val folds: List[Outline.Fold]):
  // This outline once pieces of the text have changed their lengths, the earliest first.
  def through(shifts: List[Shift]): Outline =
    if shifts.nil then this else
      def moved(extent: Extent): Extent = shifts.fuse(extent)(state.through(next))

      def item(item: Outline.Item): Outline.Item =
        item.copy(extent = moved(item.extent), naming = moved(item.naming))

      def fold(fold: Outline.Fold): Outline.Fold = fold.copy(extent = moved(fold.extent))

      new Outline(items.map(item(_)), folds.map(fold(_)))
