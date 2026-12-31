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

import dotty.tools.dotc.*, ast.untpd, core.*

import soundness.*

// The syntax masks of a text which does not parse (doc/lsp.md §4). A mask is an extent of the
// text which, for the parser, is overwritten: with blanks, its line breaks kept, and, where an
// expression is wanted, with a placeholder of one character at its start. The text is as long
// as it was, so every offset the parser gives of the masked text is one of the document's; and
// if the masked text parses, its tree is what the document is known by — its outline, its
// folds, the extents about an offset — while what is within the mask is being written.
//
// Where the masks go is found from the **reference**, the last parse of the document which
// had no error, and from the **damage**, the pieces of the text which are not as the
// reference has them. For each piece, the tightest thing of the reference's tree which
// encloses it and can be replaced is tried, and then the next out (§4.1, §4.3):
//
//  - an insertion: text put between two statements or two members, or in place of whole ones,
//    on lines of its own. It is replaced by nothing. A comment the piece is within is masked
//    in the same way;
//  - an expression which encloses the piece; then the statement of a block it is within;
//  - a body: the right-hand side of a definition;
//  - a member: a whole `val`, `def`, `given`, type alias or import. It is replaced by nothing
//    here, or by the placeholder if it is the only thing in what it is within, which could
//    not then be empty; and its place in the outline is lost until it parses;
//  - and beyond a member, nothing: the text is parsed as it is, with the parser's own
//    recovery.
//
// Nothing here knows what an inline method or a macro is, and a mask may be within an
// argument of one: the typer's level, which does know, is to take such a mask out to the
// whole call. Nor is anything within a pattern, a type, a parameter or a string with parts
// interpolated ever a mask of its own.
object Masks:
  enum Form:
    case Insertion, Expression, Body, Member

  // A mask: its extent in the text it is a mask of, what it is, the extent in the
  // reference's text of what it stands in for, which for an insertion is where it was put,
  // and whether the placeholder stands at its start, for the parser, or it is all blank.
  case class Mask(extent: Extent, form: Form, was: Extent, named: Boolean):
    // An extent of the masked text's tree, as it is of the text. A tree which ends with the
    // placeholder ends, in the text, where the mask does: so the placeholder's own extent is
    // the mask's, and a definition whose body is masked reaches to the end of that body.
    def stretch(tree: Extent): Extent =
      if named && tree.start <= extent.start && tree.end == extent.start + 1
      then Extent(tree.start, extent.end)
      else tree

  // A piece of a text which is not as the reference has it: where it was in the reference's
  // text, where it is now, the mask which was last found to cover it, if one was, and whether
  // it has changed since that mask was found. A piece which has not changed keeps its mask;
  // one which has is tried first with the form its mask had, and then with each wider, since
  // what is typed next into something unfinished seldom leaves a tighter form to be had.
  case class Piece(was: Extent, now: Extent, chosen: Optional[Mask], fresh: Boolean):
    def delta: Int = now.length - was.length

  // What a text which does not parse is measured from: the last parse which had no error, the
  // pieces which differ from it, and the masks with which the text parses, if any were found.
  case class Basis(reference: Parsed, damage: List[Piece], masks: List[Mask])

  // A text with more pieces of damage than this has no masks, nor has one of which more than
  // half would be masked (§4.3); and no more forms than `rungs` are tried for one piece. No
  // more pieces than `kept` are kept apart: damage in more places is one piece, from the
  // first of it to the last, so that what is held of a text long unparsed does not grow.
  val most: Int = 4
  val rungs: Int = 6
  val kept: Int = 16

  // What stands for an expression: a name, which the parser reads as one wherever an
  // expression may be, and which is never read for what it is called.
  val placeholder: Char = 'x'

  private def spacing(char: Char): Boolean = char == ' ' || char == '\t'

  // Where two texts differ, as one piece: what is between the start they share and the end
  // they share. Text which was only put in is the same text at several places, if it ends as
  // what is before it ends; of those, it is taken to be where it ends with a line, since text
  // is more often put in as lines than across them.
  def differ(before: Text, after: Text): Optional[Piece] =
    val old: String = before.s
    val text: String = after.s
    val limit: Int = if old.length < text.length then old.length else text.length
    var prefix = 0
    var suffix = 0
    while prefix < limit && old.charAt(prefix) == text.charAt(prefix) do prefix += 1

    while
      suffix < limit - prefix &&
        old.charAt(old.length - 1 - suffix) == text.charAt(text.length - 1 - suffix)
    do suffix += 1

    val gone = old.length - suffix - prefix
    val size = text.length - suffix - prefix

    if gone == 0 && size == 0 then Unset else
      var start = prefix

      if gone == 0 then
        var slid = start
        var lined = text.charAt(slid + size - 1) == '\n'

        while !lined && slid > 0 && text.charAt(slid - 1) == text.charAt(slid + size - 1) do
          slid -= 1
          lined = text.charAt(slid + size - 1) == '\n'

        if lined then start = slid

      Piece(Extent(start, start + gone), Extent(start, start + size), Unset, true)

  // The damage once a further change has been made: `change` is where the text the damage is
  // of differs from a later one. A piece the change touches is one piece with it, and has
  // changed; if it is the only one touched, the mask it had is what is tried first. A piece
  // after the change has moved.
  def compose(damage: List[Piece], change: Piece): List[Piece] =
    val delta = change.delta
    val result: ArrayBuffer[Piece] = ArrayBuffer()
    val after: ArrayBuffer[Piece] = ArrayBuffer()
    var first: Optional[Piece] = Unset
    var last: Optional[Piece] = Unset
    var shift = 0
    var through = 0

    damage.each: piece =>
      if piece.now.end < change.was.start then
        result += piece
        shift += piece.delta
      else if piece.now.start > change.was.end then
        after += piece.copy(now = Extent(piece.now.start + delta, piece.now.end + delta))
      else
        if first.absent then first = piece
        last = piece
        through += piece.delta

    val start = first.lay(change.was.start - shift): piece =>
      if change.was.start < piece.now.start then change.was.start - shift else piece.was.start

    val end = last.lay(change.was.end - shift): piece =>
      if change.was.end > piece.now.end then change.was.end - shift - through else piece.was.end

    val from = first.lay(change.was.start): piece =>
      if piece.now.start < change.was.start then piece.now.start else change.was.start

    val to = last.lay(change.was.end): piece =>
      if piece.now.end > change.was.end then piece.now.end else change.was.end

    val single: Boolean = first.lay(false): piece => last.lay(false)(_ == piece)
    val hint: Optional[Mask] = if single then first.let(_.chosen) else Unset
    result += Piece(Extent(start, end), Extent(from, to + delta), hint, true)
    result ++= after
    List.from(result)

  // A piece without what begins and ends it alike in both texts; or nothing, if it is then
  // nothing, as a piece is when what was changed has been changed back.
  def trim(piece: Piece, reference: Text, text: Text): Optional[Piece] =
    val old: String = reference.s
    val now: String = text.s
    var wasStart = piece.was.start
    var wasEnd = piece.was.end
    var nowStart = piece.now.start
    var nowEnd = piece.now.end

    while wasStart < wasEnd && nowStart < nowEnd && old.charAt(wasStart) == now.charAt(nowStart)
    do
      wasStart += 1
      nowStart += 1

    while wasEnd > wasStart && nowEnd > nowStart && old.charAt(wasEnd - 1) == now.charAt(nowEnd - 1)
    do
      wasEnd -= 1
      nowEnd -= 1

    if wasStart == wasEnd && nowStart == nowEnd then Unset
    else Piece(Extent(wasStart, wasEnd), Extent(nowStart, nowEnd), piece.chosen, piece.fresh)

  // What a text which does not parse is measured from, given the last parse there is of its
  // document, which is of an earlier text: that parse, if it had no error; or what that parse
  // was measured from, with the damage done since. Nothing, if neither is known.
  def measure(previous: Parsed, revision: Revision): Optional[Basis] =
    val change = differ(previous.revision.text, revision.text)

    def within(piece: Piece, reference: Parsed): Boolean =
      piece.was.start >= 0 && piece.was.end <= reference.revision.length && piece.now.start >= 0 &&
        piece.now.end <= revision.length && piece.was.start <= piece.was.end &&
        piece.now.start <= piece.now.end

    if previous.sound then Basis(previous, change.lay(Nil)(List(_)), Nil) else
      previous.basis.let: basis =>
        val reference = basis.reference

        val composed: List[Piece] = change.lay(basis.damage): change =>
          compose(basis.damage, change).flatMap: piece =>
            if !piece.fresh || !within(piece, reference) then List(piece)
            else trim(piece, reference.revision.text, revision.text).lay(Nil)(List(_))

        val damage: List[Piece] =
          if composed.stdlib.length <= kept then composed
          else differ(reference.revision.text, revision.text).lay(Nil)(List(_))

        if damage.stdlib.forall(within(_, reference)) then Basis(reference, damage, Nil) else Unset

  // The masks which may cover a piece, the tightest first, each with its extent in `text`.
  // They are read from the reference's tree in its parser's context, on its thread.
  def candidates(reference: Parsed, piece: Piece, damage: List[Piece], text: Text)
    ( using Contexts.Context )
  :   List[Mask] =

    val old: String = reference.revision.text.s
    val now: String = text.s
    val gone: Extent = piece.was

    // What is found, with its extent in the reference's text; and whether it is a form of
    // its own, to be tried even where something tighter is.
    val found: ArrayBuffer[Mask] = ArrayBuffer()
    val formal: ArrayBuffer[Boolean] = ArrayBuffer()

    def extent(tree: untpd.Tree): Optional[Extent] =
      val span = tree.span
      if span.exists then reference.place(Extent(span.start, span.end)) else Unset

    def about(tree: untpd.Tree): Boolean = extent(tree).lay(false)(_.encloses(gone))

    def note(whole: Extent, form: Form, rung: Boolean, named: Boolean): Unit =
      if !whole.nil then
        found += Mask(whole, form, whole, named)
        formal += rung

    def expressions(trees: scala.List[untpd.Tree]): Unit =
      trees.foreach(expression(_, Form.Expression, false))

    // A generator's source or a guard, which are expressions; what a generator binds is not.
    def enumerator(tree: untpd.Tree): Unit = tree match
      case untpd.GenFrom(_, source, _) => expression(source, Form.Expression, false)
      case untpd.GenAlias(_, source)   => expression(source, Form.Expression, false)
      case guard                       => expression(guard, Form.Expression, false)

    // A tree where an expression is wanted, and those within it which are. A tree of a kind
    // which is not known here is taken whole, and nothing within it.
    def expression(tree: untpd.Tree, form: Form, rung: Boolean): Unit =
      if about(tree) then
        extent(tree).let(note(_, form, rung, true))

        tree match
          case untpd.Apply(function, arguments) =>
            expression(function, Form.Expression, false)
            expressions(arguments)

          case untpd.Block(statements, result) =>
            statements.foreach(statement(_, statements.length == 1 && result.isEmpty))
            expression(result, Form.Expression, true)

          case untpd.If(condition, affirmative, negative) =>
            expressions(scala.List(condition, affirmative, negative))

          case untpd.Match(selector, cases) =>
            expression(selector, Form.Expression, false)

            cases.foreach: clause =>
              expression(clause.guard, Form.Expression, false)
              expression(clause.body, Form.Expression, false)

          case untpd.ParsedTry(attempt, handler, finalizer) =>
            expressions(scala.List(attempt, handler, finalizer))

          case untpd.ForYield(enumerators, result) =>
            enumerators.foreach(enumerator(_))
            expression(result, Form.Expression, false)

          case untpd.ForDo(enumerators, body) =>
            enumerators.foreach(enumerator(_))
            expression(body, Form.Expression, false)

          case untpd.New(template: untpd.Template) =>
            members(template.body)

          case untpd.InfixOp(left, _, right)   => expressions(scala.List(left, right))
          case untpd.WhileDo(condition, body)  => expressions(scala.List(condition, body))
          case untpd.Assign(target, value)     => expressions(scala.List(target, value))
          case untpd.Tuple(elements)           => expressions(elements)
          case untpd.TypeApply(function, _)    => expression(function, Form.Expression, false)
          case untpd.Select(qualifier, _)      => expression(qualifier, Form.Expression, false)
          case untpd.PrefixOp(_, operand)      => expression(operand, Form.Expression, false)
          case untpd.PostfixOp(operand, _)     => expression(operand, Form.Expression, false)
          case untpd.Parens(inner)             => expression(inner, Form.Expression, false)
          case untpd.Function(_, body)         => expression(body, Form.Expression, false)
          case untpd.Return(result, _)         => expression(result, Form.Expression, false)
          case untpd.Throw(thrown)             => expression(thrown, Form.Expression, false)
          case untpd.Typed(inner, _)           => expression(inner, Form.Expression, false)
          case untpd.NamedArg(_, argument)     => expression(argument, Form.Expression, false)
          case untpd.Annotated(inner, _)       => expression(inner, Form.Expression, false)
          case _                               => ()

    // A definition whose whole may be masked, and whose right-hand side may.
    def member(tree: untpd.Tree, body: untpd.Tree, sole: Boolean): Unit =
      if about(tree) then
        extent(tree).let(note(_, Form.Member, true, sole))
        expression(body, Form.Body, true)

    // The members of a class, an object or a trait.
    def members(trees: scala.List[untpd.Tree]): Unit =
      trees.foreach(statement(_, trees.length == 1))

    // A tree where a statement or a member is wanted. `sole` is whether it is the only one
    // where it is, and something must be there: it cannot then be masked by blanks alone.
    def statement(tree: untpd.Tree, sole: Boolean): Unit = tree match
      case untpd.Thicket(trees)   => trees.foreach(statement(_, sole))
      case tree: untpd.PackageDef => if about(tree) then tree.stats.foreach(statement(_, false))
      case tree: untpd.ModuleDef  => if about(tree) then members(tree.impl.body)
      case tree: untpd.ExtMethods => if about(tree) then tree.methods.foreach(statement(_, false))

      case tree: untpd.TypeDef =>
        if about(tree) then tree.rhs match
          case template: untpd.Template => members(template.body)
          case _                        => extent(tree).let(note(_, Form.Member, true, sole))

      case tree: untpd.ValOrDefDef => member(tree, tree.rhs, sole)
      case tree: untpd.PatDef      => member(tree, tree.rhs, sole)

      case _: untpd.Import | _: untpd.Export =>
        if about(tree) then extent(tree).let(note(_, Form.Member, true, sole))

      case _ =>
        expression(tree, Form.Expression, true)

    statement(reference.tree, false)

    // A comment the piece is within: an edit which ends a comment early, or which takes its
    // end away, is mended by the whole of it being blank.
    reference.comments.each: comment =>
      val inside =
        if gone.nil then comment.start < gone.start && gone.end < comment.end
        else comment.encloses(gone)

      if inside then note(comment, Form.Insertion, true, false)

    // The innermost tree which holds statements and is about the piece: whether any part of
    // it crosses the piece, and those of its statements which the piece has the whole of. If
    // nothing crosses, the piece is between statements, or in place of whole ones.
    var holder: Optional[Extent] = Unset
    var crossed: Boolean = false
    var replaced: scala.List[Extent] = scala.Nil

    def holds(parts: scala.List[untpd.Tree], whole: Extent): Unit =
      if holder.lay(true)(_.length >= whole.length) then
        var crossing = false
        val inside: ArrayBuffer[Extent] = ArrayBuffer()

        def sort(tree: untpd.Tree): Unit = tree match
          case untpd.Thicket(trees) =>
            trees.foreach(sort(_))

          case _ =>
            extent(tree).let: part =>
              if part.nil then ()
              else if gone.start <= part.start && part.end <= gone.end then inside += part
              else if part.end > gone.start && part.start < gone.end then crossing = true
              else if gone.nil && part.start < gone.start && gone.start < part.end
              then crossing = true

        parts.foreach(sort(_))
        holder = whole
        crossed = crossing
        replaced = inside.toList

    val holders = new untpd.UntypedTreeTraverser:
      def traverse(tree: untpd.Tree)(using Contexts.Context): Unit =
        extent(tree).lay(traverseChildren(tree)): whole =>
          if whole.encloses(gone) then
            tree match
              case tree: untpd.PackageDef =>
                holds(tree.pid :: tree.stats, whole)

              case tree: untpd.Template =>
                holds(tree.constr :: tree.self :: tree.parentsOrDerived ::: tree.body, whole)

              case tree: untpd.Block =>
                holds(tree.expr :: tree.stats, whole)

              case _ =>
                ()

            traverseChildren(tree)

    holders.traverse(reference.tree)

    // Whether all of the piece, in the reference, was space, comments and whole statements.
    def open: Boolean =
      var index = gone.start
      var clear = true

      while clear && index < gone.end do
        if java.lang.Character.isWhitespace(old.charAt(index)) then index += 1 else
          val within: scala.Option[Extent] =
            replaced.find(_.holds(index)).orElse(reference.comments.stdlib.find(_.holds(index)))

          within match
            case scala.Some(whole) => index = whole.end
            case _                 => clear = false

      clear

    // Whether the piece, as it now is, is on lines of its own: nothing but space is before it
    // on its first line, or it begins with a line break; and likewise after it.
    def lined: Boolean =
      val start = piece.now.start
      val end = piece.now.end
      var left = start
      var first = start
      var right = end
      var last = end
      while left > 0 && spacing(now.charAt(left - 1)) do left -= 1
      while first < end && spacing(now.charAt(first)) do first += 1
      while right < now.length && spacing(now.charAt(right)) do right += 1
      while last > start && spacing(now.charAt(last - 1)) do last -= 1

      val begun =
        left == 0 || "\n;{".indexOf(now.charAt(left - 1).toInt) >= 0 ||
          (first < end && "\n\r;".indexOf(now.charAt(first).toInt) >= 0)

      val ended =
        right == now.length || "\n\r;}".indexOf(now.charAt(right).toInt) >= 0 ||
          (last > start && "\n;".indexOf(now.charAt(last - 1).toInt) >= 0)

      begun && ended

    // Where an extent of the reference's text is in `text`, if it has no end within a piece
    // of the damage: the pieces before it move it, and those within it lengthen it.
    def placed(was: Extent): Optional[Extent] =
      var start = was.start
      var end = was.end
      var lost = false

      damage.each: other =>
        if was.start <= other.was.start && other.was.end <= was.end then
          end += other.delta
        else if other.was.end <= was.start then
          start += other.delta
          end += other.delta
        else if other.was.start < was.end then
          lost = true

      if lost then Unset else Extent(start, end)

    // The tightest expression, and every form of its own, the tightest first; of two of one
    // extent, one, which is a body if either is.
    val chosen: ArrayBuffer[Mask] = ArrayBuffer()
    val order = found.indices.sortBy(found(_).extent.length)
    var tightest = true

    order.foreach: index =>
      val mask = found(index)
      val expressive = mask.form == Form.Expression || mask.form == Form.Body

      if formal(index) || (expressive && tightest) then
        if expressive then tightest = false
        val same = chosen.indexWhere(_.was == mask.was)

        if same < 0 then chosen += mask
        else if mask.form == Form.Body && chosen(same).form == Form.Expression
        then chosen(same) = mask

    val masks: ArrayBuffer[Mask] = ArrayBuffer()

    if holder.absent || !crossed then
      if !piece.now.nil && open && lined then masks += Mask(piece.now, Form.Insertion, gone, false)

    chosen.foreach: mask =>
      placed(mask.was).let: whole => if !whole.nil then masks += mask.copy(extent = whole)

    // No more than `rungs`, of which the last is the widest there is.
    if masks.length <= rungs then List.from(masks)
    else List.from(masks.take(rungs - 1) += masks.last)

  // Masks which do not meet: of two of which one encloses the other, the one which encloses;
  // or nothing, if two overlap and neither encloses the other.
  def join(masks: List[Mask]): Optional[List[Mask]] =
    val sorted = masks.stdlib.sortBy: mask => (mask.extent.start, -mask.extent.length)
    val joined: ArrayBuffer[Mask] = ArrayBuffer()
    var apart = true

    sorted.foreach: mask =>
      if joined.isEmpty || joined.last.extent.end <= mask.extent.start then joined += mask
      else if !joined.last.extent.encloses(mask.extent) then apart = false

    if apart then List.from(joined) else Unset

  // How much of a text its masks cover.
  def cover(masks: List[Mask]): Int = masks.fuse(0)(state + next.extent.length)

  // A text with its masks filled: as long as it was, and with every line break it had.
  def fill(text: Text, masks: List[Mask]): Text =
    val builder = java.lang.StringBuilder(text.s)

    masks.each: mask =>
      var index = mask.extent.start

      while index < mask.extent.end do
        val char = builder.charAt(index)
        if char != '\n' && char != '\r' then builder.setCharAt(index, ' ')
        index += 1

      if mask.named && !mask.extent.nil then builder.setCharAt(mask.extent.start, placeholder)

    builder.toString.tt
