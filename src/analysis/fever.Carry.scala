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

import dotty.tools.dotc.*, core.*, parsing.*, reporting.*, util.*

import soundness.*

// An edit which cannot change the tree is not parsed (doc/lsp.md §3.1, the third rule): the
// last parse is carried to the new text, with what is after the edit moved. This says which
// edits those are. It errs towards parsing: an edit it does not know to be harmless is not
// carried, and a parse of the largest file is eight milliseconds.
//
// An edit is carried if it changes the length of one **piece** of the text and nothing else:
//
//  - a comment, which is still one comment, and the whole of what it was;
//  - a name, which is still one plain name: of letters, digits and `_`, not one the parser
//    knows by its spelling, and beginning as it did, in a capital or not, since a pattern is
//    read by that;
//  - a string which is not interpolated, and is still one string;
//  - a run of spaces within a line, after something on that line and between two tokens, which
//    is still a run: the parser cannot tell how long it is, but it can tell that it is there.
//
// and if, besides: no line is made or ended, since lines are syntax; the text has no syntax
// error, since the parser, where it recovers from one, puts trees at places within a token,
// and nothing says where those would now be; no other remark has a boundary within the
// piece, for the same reason; the piece is not part of what the outline reads a name or a
// detail from (`Outline.titled`); and no markup is in the text, since the scanner does not
// read markup as tokens.
//
// Whether a piece is still one comment, name or string is asked of the compiler's own scanner,
// of the piece alone, and not decided here. So this is used on the parser's thread, in its
// context, as everything which reads a tree is.
object Carry:
  // No more pieces than this are carried since a tree was made: a text edited in more places
  // is parsed, so that what `Parsed.place` does is bounded.
  val most: Int = 32

  // Names the parser or the scanner knows by their spelling, though they are not keywords: a
  // name which is one of these, or becomes one, may be read as something other than a name.
  private val known: scala.collection.immutable.Set[String] =
    scala.collection.immutable.Set
      ( "as", "caps", "cap", "consume", "derives", "end", "eq", "erased", "except", "extension",
        "getClass", "hashCode", "infix", "initially", "inline", "into", "mut", "ne", "only",
        "opaque", "open", "postfixOps", "rd", "retains", "retainsCap", "synchronized", "throws",
        "toString", "tracked", "transparent", "update", "uses", "using", "zip" )

  private def blank(char: Char): Boolean = char == ' ' || char == '\t'
  private def breaks(text: String): Boolean = text.indexOf('\n') >= 0 || text.indexOf('\r') >= 0

  private def plain(name: String): Boolean =
    def part(char: Char): Boolean = java.lang.Character.isLetterOrDigit(char) || char == '_'
    !name.isEmpty && name.forall(part(_))

  // Whether a name may be bound by a pattern it is written in, which is told by how it begins.
  private def binding(name: String): Boolean =
    val first = name.charAt(0)
    (java.lang.Character.isLetter(first) && java.lang.Character.isLowerCase(first)) || first == '_'

  // What the scanner makes of a few characters, read alone.
  private case class Scan(tokens: scala.List[(Int, Extent)], comments: scala.List[Extent])

  // Nothing, if the scanner objects to them.
  private def scan(text: String)(using base: Contexts.Context): Optional[Scan] =
    val source: SourceFile = SourceFile.virtual("<piece>", text)
    val reporter: StoreReporter = StoreReporter(null)
    val unit: CompilationUnit = CompilationUnit(source, false)(using base)
    given context: Contexts.Context = base.fresh.setReporter(reporter).setCompilationUnit(unit)
    val scanner = Scanners.Scanner(source)
    val tokens: ArrayBuffer[(Int, Extent)] = ArrayBuffer()

    while scanner.token != Tokens.EOF do
      val start = scanner.offset
      val kind = scanner.token
      scanner.nextToken()
      tokens += ((kind, Extent(start, scanner.lastOffset.max(start))))

    val comments = scanner.comments.filter(_.span.exists).map: comment =>
      Extent(comment.span.start, comment.span.end)

    if reporter.hasErrors then Unset else Scan(tokens.toList, comments)

  // An edit without what it takes out only to put back: an editor, or an agent, may replace
  // a line to change a letter of it, and it is the letter which is asked about.
  private def least(before: String, edit: Edit): Edit =
    val inserted: String = edit.text.s
    val most = inserted.length.min(edit.end - edit.start)
    var head = 0
    var tail = 0
    while head < most && inserted.charAt(head) == before.charAt(edit.start + head) do head += 1

    while
      tail < most - head &&
        inserted.charAt(inserted.length - 1 - tail) == before.charAt(edit.end - 1 - tail)
    do tail += 1

    if head == 0 && tail == 0 then edit else
      val text = inserted.substring(head, inserted.length - tail).nn.tt
      Edit(edit.start + head, edit.end - tail, text)

  // The parse carried through one edit to `revision`, which is the parse's text with that
  // edit made; or nothing, and the text is to be parsed.
  def apply(parsed: Parsed, made: Edit, revision: Revision)(using Contexts.Context)
  :   Optional[Parsed] =

    val before: String = parsed.revision.text.s
    val after: String = revision.text.s

    if made.start < 0 || made.end < made.start || made.end > before.length then Unset else
      val edit: Edit = least(before, made)
      val inserted: String = edit.text.s
      val delta: Int = edit.delta
      val removed: String = before.substring(edit.start, edit.end).nn

      // A comment which the edit is within, if what it has become is one comment, read alone.
      def comment: Optional[Extent] =
        var found: Optional[Extent] = Unset

        parsed.comments.each: extent =>
          if found.absent && extent.start <= edit.start && edit.end <= extent.end then
            val text = after.substring(extent.start, extent.end + delta).nn
            val whole = scala.List(Extent(0, text.length))
            def one(scan: Scan): Boolean = scan.tokens.isEmpty && scan.comments == whole
            if scan(text).lay(false)(one(_)) then found = extent

        found

      def name(token: Extent): Optional[Extent] =
        val length = token.length + delta

        if length <= 0 then Unset else
          val old = before.substring(token.start, token.end).nn
          val now = after.substring(token.start, token.start + length).nn

          // The name is read with the character each side of it, since what a name adjoins
          // may make it part of something else.
          val from = (token.start - 1).max(0)
          val upto = (token.start + length + 1).min(after.length)
          val start = token.start - from
          val expected = (Tokens.IDENTIFIER, Extent(start, start + length))

          val same =
            plain(old) && plain(now) && !known(old) && !known(now) && binding(old) == binding(now)

          if same && scan(after.substring(from, upto).nn).lay(false)(_.tokens.contains(expected))
          then token
          else Unset

      // A string is still one string if it is read as one, alone; and one which has an
      // interpolator and nothing interpolated in it, if it is read so with an interpolator
      // before it. That one's tree has a part which is the text within its quotes, so the
      // piece is that text, which is not carried if it was empty: its two ends were one place.
      def string(token: Extent, interpolated: Boolean): Optional[Extent] =
        val old = before.substring(token.start, token.end).nn
        val quotes = if old.length >= 6 && old.startsWith("\"\"\"") then 3 else 1
        val piece = Extent(token.start + quotes, token.end - quotes)

        def alone(text: String): Boolean =
          val length = text.length

          val expected =
            if !interpolated then scala.List((Tokens.STRINGLIT, Extent(0, length))) else
              val string = (Tokens.STRINGLIT, Extent(1, 1 + length))
              scala.List((Tokens.INTERPOLATIONID, Extent(0, 1)), string)

          scan(if interpolated then "s" + text else text).lay(false)(_.tokens == expected)

        val within = piece.start <= edit.start && edit.end <= piece.end
        val long = token.length + delta >= 2*quotes && (!interpolated || !piece.nil)
        val now = after.substring(token.start, (token.end + delta).max(token.start)).nn

        if !within || !long || !alone(old) || !alone(now) then Unset
        else if interpolated then piece
        else token

      // The token which the edit is within, if it is one which may change and has not changed
      // what it is.
      def token: Optional[Extent] =
        val lexemes = parsed.lexemes
        var found: Optional[Extent] = Unset

        lexemes.about(edit.start, edit.end).each: index =>
          if found.absent then
            val kind = lexemes.kind(index)
            val interpolated = index > 0 && lexemes.kind(index - 1) == Tokens.INTERPOLATIONID

            found =
              if kind == Tokens.IDENTIFIER then name(lexemes.extent(index))
              else if kind == Tokens.STRINGLIT then string(lexemes.extent(index), interpolated)
              else Unset

        found

      // The run of spaces the edit is within, if it is one before and after.
      def space: Optional[Extent] =
        if !inserted.forall(blank(_)) || !removed.forall(blank(_)) then Unset else
          var start = edit.start
          var end = edit.end
          while start > 0 && blank(before.charAt(start - 1)) do start -= 1
          while end < before.length && blank(before.charAt(end)) do end += 1

          // Space which begins a line is its indentation, which is syntax.
          val leading = start == 0 || breaks(before.substring(start - 1, start).nn)
          def about(extent: Extent): Boolean = extent.start < end && start < extent.end
          val commented = parsed.comments.stdlib.exists(about(_))

          if end == start || end - start + delta <= 0 || leading || commented then Unset
          else if !parsed.lexemes.clear(start, end) then Unset
          else Extent(start, end)

      def bounded(piece: Extent): Boolean =
        def inside(offset: Int): Boolean = piece.start < offset && offset < piece.end
        def within(extent: Extent): Boolean = inside(extent.start) || inside(extent.end)
        parsed.remarks.stdlib.exists: remark => within(remark.extent)

      def mistaken: Boolean = parsed.remarks.stdlib.exists(_.severity == Remark.Severity.Error)

      if removed == inserted then parsed.carry(revision, Shift(edit.start, edit.start, 0))
      else if breaks(inserted) || breaks(removed) || mistaken || parsed.lexemes.markup then Unset
      else if parsed.shifts.stdlib.length >= most then Unset
      else
        comment.or(token).or(space).let: piece =>
          if bounded(piece) || Outline.titled(parsed, piece) then Unset
          else parsed.carry(revision, Shift(piece.start, piece.end, delta))
