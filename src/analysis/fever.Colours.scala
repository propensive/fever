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

import scala.collection.mutable.ArrayBuilder
import scala.util.control.NonFatal

import dotty.tools.dotc.ast.{tpd, untpd}
import dotty.tools.dotc.core.Contexts
import dotty.tools.dotc.util.SourceFile

import soundness.*

import harlequin.SourceCode

// The tokens of a text as an editor is to colour them (the master design, §4.8), which are
// Harlequin's: Fever has no highlighter of its own. Harlequin is given the trees Fever
// already has — the parser's for the syntactic tier, and the typer's as well for the typed
// one — and what it says of each token is put in the legend's numbers.
//
// Tokens are held as integers, four to a token: where it starts, in UTF-16 code units from
// the start of the text; how long it is; its kind; and its modifiers, a bit each. They are in
// the order of the text, and none is in two lines. What is sent has each start as the
// distance from the start of the token before it (`relative`).
//
// **Where a token is.** Harlequin gives the tokens of each line in order, and not their
// offsets: its columns are those of a listing, in which a tab is two spaces. So each token is
// found by reading the text beside it, a character at a time, and if anything Harlequin
// gives is not what the text has there, there are no tokens: a place is never guessed.
//
// **Comments.** Harlequin does not tell a comment from space, so the comments are the
// parser's (`Parsed.comments`), a token for each line of each.
object Colours:
  import SourceCode.{Accent, Token}

  val width: Int = 4

  private def kind(name: Text): Int = pyrocosm.Legend.kind(name).or(-1)
  private def bit(name: Text): Int = pyrocosm.Legend.bit(name).or(0)

  private val keyword: Int = kind(t"keyword")
  private val modifier: Int = kind(t"modifier")
  private val operator: Int = kind(t"operator")
  private val string: Int = kind(t"string")
  private val number: Int = kind(t"number")
  private val comment: Int = kind(t"comment")
  private val term: Int = kind(t"term")
  private val typal: Int = kind(t"typal")
  private val definition: Int = bit(t"definition")
  private val capture: Int = bit(t"capture")

  // The kind of each of Harlequin's sorts, and the bit of each of its qualities, by its
  // place among them: the legend has the same names, and one it lacks is left out.
  private val sorts: Array[Int]^{} =
    val values = Token.Sort.values

    Array.gather[Int]: array =>
      var index = 0

      while index < values.length do
        array.add(kind(pyrocosm.Counsels.word(values(index))))
        index += 1

  private val qualities: Array[Int]^{} =
    val values = Token.Quality.values

    Array.gather[Int]: array =>
      var index = 0

      while index < values.length do
        array.add(bit(pyrocosm.Counsels.word(values(index))))
        index += 1

  private def sorted(sort: Token.Sort, otherwise: Int): Int =
    val ordinal = sort.ordinal
    val found = if ordinal < sorts.length then sorts.readUnchecked(ordinal) else -1
    if found < 0 then otherwise else found

  // The kind of a token, or less than nothing for one which has no colour: space, a bracket,
  // and what the scanner could not read.
  private def kind(token: Token): Int = token.accent match
    case Accent.Keyword  => keyword
    case Accent.Modifier => modifier
    case Accent.Symbol   => operator
    case Accent.String   => string
    case Accent.Number   => number
    case Accent.Term     => token.sort.lay(term)(sorted(_, term))
    case Accent.Typal    => token.sort.lay(typal)(sorted(_, typal))
    case _               => -1

  private def bits(token: Token): Int =
    val placed: Int = token.role.lay(0):
      case Token.Role.Binding => definition
      case Token.Role.Capture => capture
      case _                  => 0

    if token.qualities.nil then placed else
      val values = Token.Quality.values
      var found = placed
      var index = 0

      while index < values.length do
        // `index` is less than the number of qualities, which is the length of `qualities`
        if token.qualities.has(values(index)) then found |= qualities.readUnchecked(index)
        index += 1

      found

  // Harlequin's tokens, each found in the text. Space, and so a comment, is given with
  // every tab as two spaces, and nothing else is given other than as it is written.
  private def placed(code: SourceCode, text: String): Optional[Array[Int]^{}] =
    val found: ArrayBuilder.ofInt^ = ArrayBuilder.ofInt()
    var sound: Boolean = true
    var line: Int = 0
    var cursor: Int = 0

    while sound && line < code.lines.length do
      // `line` is less than the number of lines
      var rest: scala.List[Token] = code.lines.readUnchecked(line).stdlib

      while sound && !rest.isEmpty do
        val token: Token = rest.head
        val word: String = token.text.s

        if token.accent == Accent.Unparsed then
          var index = 0

          while sound && index < word.length do
            if cursor >= text.length then sound = false else
              val char = text.charAt(cursor)

              if char == '\t' then index += 2
              else if char == word.charAt(index) then index += 1
              else sound = false

              cursor += 1
        else if text.startsWith(word, cursor) then
          val sort = kind(token)

          if sort >= 0 && word.length > 0 then
            found += cursor
            found += word.length
            found += sort
            found += bits(token)

          cursor += word.length
        else
          sound = false

        rest = rest.tail

      if sound && cursor < text.length then
        if text.charAt(cursor) == '\n' then cursor += 1
        else if line + 1 < code.lines.length then sound = false

      line += 1

    if sound then Array.unsafeFrozen(found.result()) else Unset

  // The syntactic tier: what the scanner and the parse tree say of each token. `tree` is the
  // parse tree of `source`, or of a text which differs from it only where it is masked; and
  // the context is the parser's.
  def syntactic(source: SourceFile, tree: untpd.Tree)(using Contexts.Context)
  :   Optional[Array[Int]^{}] =

    try placed(SourceCode.tokenized(source, tree), String(source.content()))
    catch case NonFatal(error) => Unset

  // The typed tier: the same tokens, and of each name what the typed tree says it is. The
  // trees are those of one run of `source`, and the context that run's.
  def typed(source: SourceFile, untyped: untpd.Tree, typed: tpd.Tree)(using Contexts.Context)
  :   Optional[Array[Int]^{}] =

    try placed(SourceCode.typechecked(source, untyped, typed), String(source.content()))
    catch case NonFatal(error) => Unset

  // Tokens once pieces of the text have changed their length, the earliest change first: a
  // token is of one piece or of none, so it is the same token, longer or shorter or moved.
  def through(tokens: Array[Int]^{}, shifts: List[Shift]): Array[Int]^{} =
    if shifts.nil then tokens else
      Array.gather[Int]: array =>
        var index = 0

        while index + width <= tokens.length do
          // `index` and the three after it are less than the length
          val start = tokens.readUnchecked(index)
          val extent = Extent(start, start + tokens.readUnchecked(index + 1))
          val moved = shifts.fuse(extent)(state.through(next))

          if !moved.nil then
            array.add(moved.start)
            array.add(moved.length)
            array.add(tokens.readUnchecked(index + 2))
            array.add(tokens.readUnchecked(index + 3))

          index += width

  // The tokens of a text with its comments, each of which is a token for every line it has
  // anything in. The comments are in the order of the text, and none is within a token.
  def commented(tokens: Array[Int]^{}, comments: List[Extent], text: Text): Array[Int]^{} =
    if comments.nil || comment < 0 then tokens else
      val content: String = text.s
      val lines: ArrayBuilder.ofInt^ = ArrayBuilder.ofInt()

      comments.stdlib.foreach: extent =>
        val end = extent.end.min(content.length)
        var start = extent.start.max(0)
        var index = start

        while index <= end do
          if index == end || content.charAt(index) == '\n' then
            val returned: Boolean = index > start && content.charAt(index - 1) == '\r'
            val stop: Int = if returned then index - 1 else index

            if stop > start then
              lines += start
              lines += stop - start

            start = index + 1

          index += 1

      val places: scala.Array[Int] = lines.result()

      Array.gather[Int]: array =>
        var index = 0
        var place = 0

        def said(): Unit =
          array.add(places(place))
          array.add(places(place + 1))
          array.add(comment)
          array.add(0)
          place += 2

        while index + width <= tokens.length do
          // `index` and the three after it are less than the length
          val start = tokens.readUnchecked(index)
          while place < places.length && places(place) <= start do said()
          array.add(start)
          array.add(tokens.readUnchecked(index + 1))
          array.add(tokens.readUnchecked(index + 2))
          array.add(tokens.readUnchecked(index + 3))
          index += width

        while place < places.length do said()

  // The tokens any of which is within a part of the text.
  def within(tokens: Array[Int]^{}, start: Int, end: Int): Array[Int]^{} =
    Array.gather[Int]: array =>
      var index = 0

      while index + width <= tokens.length do
        // `index` and the three after it are less than the length
        val from = tokens.readUnchecked(index)
        val length = tokens.readUnchecked(index + 1)

        if from < end && from + length > start then
          array.add(from)
          array.add(length)
          array.add(tokens.readUnchecked(index + 2))
          array.add(tokens.readUnchecked(index + 3))

        index += width

  // The tokens as they are sent: each start as the distance from the start of the one before
  // it, and the first from the start of the text.
  def relative(tokens: Array[Int]^{}): Array[Int]^{} =
    Array.gather[Int]: array =>
      var index = 0
      var last = 0

      while index + width <= tokens.length do
        // `index` and the three after it are less than the length
        val start = tokens.readUnchecked(index)
        array.add(start - last)
        array.add(tokens.readUnchecked(index + 1))
        array.add(tokens.readUnchecked(index + 2))
        array.add(tokens.readUnchecked(index + 3))
        last = start
        index += width

  def count(tokens: Array[Int]^{}): Int = tokens.length/width

  // What changes when the tokens do, and is the same for the same tokens: so that an editor
  // which has them need not be sent them again.
  def stamp(tokens: Array[Int]^{}): Text =
    val bytes = java.nio.ByteBuffer.allocate(tokens.length*4).nn
    var index = 0

    while index < tokens.length do
      // `index` is less than the length
      bytes.putInt(tokens.readUnchecked(index))
      index += 1

    val hash = java.security.MessageDigest.getInstance("SHA-256").nn.digest(bytes.array).nn
    val hex = java.lang.StringBuilder()
    var place = 0

    while place < 8 do
      val byte = hash(place) & 0xff
      hex.append("0123456789abcdef".charAt(byte >>> 4))
      hex.append("0123456789abcdef".charAt(byte & 0xf))
      place += 1

    hex.toString.tt
