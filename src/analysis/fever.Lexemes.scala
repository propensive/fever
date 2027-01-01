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

import dotty.tools.dotc.*, core.*, parsing.*, util.*

import soundness.*

// The tokens of a text, as the scanner gave them: for each its kind and its extent, in the
// order of the text. A comment is no token, and is not among them. They say which token an
// offset is in, and are what will tell, of an edit, whether it could have changed the tree
// (doc/lsp.md §3.1).
object Lexemes:
  // Scanned in the parser's context, on its thread. The scanner has read its first token when
  // it is made, and a token's end is known once the next has been read.
  def apply(source: SourceFile)(using Contexts.Context): Lexemes =
    val scanner = Scanners.Scanner(source)
    val kinds: ArrayBuilder.ofInt^ = ArrayBuilder.ofInt()
    val starts: ArrayBuilder.ofInt^ = ArrayBuilder.ofInt()
    val ends: ArrayBuilder.ofInt^ = ArrayBuilder.ofInt()

    while scanner.token != Tokens.EOF do
      val start = scanner.offset
      kinds += scanner.token
      starts += start
      scanner.nextToken()
      ends += scanner.lastOffset.max(start)

    // Each array is the builder's own, which nothing else has
    new Lexemes
      ( Array.unsafeFrozen(kinds.result()), Array.unsafeFrozen(starts.result()),
        Array.unsafeFrozen(ends.result()) )

final class Lexemes(val kinds: Array[Int]^{}, val starts: Array[Int]^{}, val ends: Array[Int]^{}):

  def size: Int = kinds.length

  // Whether any of the text is markup, which the scanner does not read as tokens.
  lazy val markup: Boolean =
    var index = 0
    var found = false

    while !found && index < size do
      // `index` is less than `size`
      found = kinds.readUnchecked(index) == Tokens.XMLSTART
      index += 1

    found

  // The first token which ends after an offset, or at it if `inclusive`: found by halving,
  // since the tokens are in the order of the text. `size` if there is none.
  private def first(offset: Int, inclusive: Boolean): Int =
    var low = 0
    var high = size

    while low < high do
      val middle = (low + high) >>> 1
      // `middle` is less than `high`, which is at most `size`
      val end = ends.readUnchecked(middle)
      if end > offset || (inclusive && end == offset) then high = middle else low = middle + 1

    low

  // The extent of the token an offset is in, or at an end of: the later, of two it is between.
  // None if it is in the space between tokens, or in a comment.
  def at(offset: Int): Optional[Extent] =
    var index = first(offset, true)
    var found: Optional[Extent] = Unset

    // `index` is less than `size` wherever it is read
    while index < size && starts.readUnchecked(index) <= offset do
      val start = starts.readUnchecked(index)
      val end = ends.readUnchecked(index)
      if start < end then found = Extent(start, end)
      index += 1

    found

  // The tokens which a part of the text lies within, their ends included: one, or the two it
  // is between if it is empty and they adjoin. Each is the number of a token.
  def about(start: Int, end: Int): List[Int] =
    var index = first(start, true)
    var found: List[Int] = Nil

    // `index` is less than `size` wherever it is read
    while index < size && starts.readUnchecked(index) <= start do
      if starts.readUnchecked(index) < ends.readUnchecked(index) && ends.readUnchecked(index) >= end
      then found = index :: found

      index += 1

    found.reverse

  // Whether a part of the text has nothing of any token in it: it is between two tokens, or
  // before the first or after the last.
  def clear(start: Int, end: Int): Boolean =
    val index = first(start, false)
    // `index` is less than `size` where it is read
    index == size || starts.readUnchecked(index) >= end

  // The kind and the extent of a token, which is one of these: its number is less than `size`.
  def kind(index: Int): Int = kinds.readUnchecked(index)
  def extent(index: Int): Extent = Extent(starts.readUnchecked(index), ends.readUnchecked(index))

  // These tokens once a piece of the text has changed its length: the same, of the same kinds,
  // with what is after the piece moved.
  def through(shift: Shift): Lexemes =
    def moved(offsets: Array[Int]^{}): Array[Int]^{} =
      Array.gather[Int]: array =>
        var index = 0

        while index < offsets.length do
          // `index` is less than the length
          array.add(shift.move(offsets.readUnchecked(index)))
          index += 1

    new Lexemes(kinds, moved(starts), moved(ends))
