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

import soundness.*

// A part of a text: offsets from its start in UTF-16 code units, the end exclusive. That is
// what the compiler's positions and the JVM's strings are, so nothing here is converted; the
// front converts to lines and characters for an editor (the master design, §4.2).
case class Extent(start: Int, end: Int):
  def length: Int = end - start
  def nil: Boolean = start == end
  def holds(offset: Int): Boolean = start <= offset && offset < end
  def encloses(that: Extent): Boolean = start <= that.start && that.end <= end

  // This extent as it is once `edit` has been made, if that can be said. What is before the
  // edit stays; what is after it moves by the edit's change in length; what encloses it grows
  // or shrinks by that. An extent which the edit cuts across is no longer an extent of the
  // new text, and nothing is guessed for it.
  def after(edit: Edit): Optional[Extent] =
    if end <= edit.start then this
    else if start >= edit.end then Extent(start + edit.delta, end + edit.delta)
    else if start <= edit.start && edit.end <= end then Extent(start, end + edit.delta)
    else Unset

  // This extent as it is once a piece of the text has changed its length, which is exact:
  // nothing which is carried through a shift has a boundary within its piece.
  def through(shift: Shift): Extent =
    if shift.delta == 0 || end <= shift.start then this
    else Extent(shift.move(start), shift.move(end))

// A replacement of the text between two offsets, which are those of the text before it.
case class Edit(start: Int, end: Int, text: Text):
  def delta: Int = text.length - (end - start)
  def extent: Extent = Extent(start, end)

// A piece of a text which has changed its length by `delta`, and nothing else which matters:
// one token, one comment or one run of space, of the text before the change, within which
// nothing that is kept has a boundary. It is what an edit which cannot change the tree comes
// to (doc/lsp.md §3.1): everything before the piece is where it was, and everything after it
// has moved by `delta`.
case class Shift(start: Int, end: Int, delta: Int):
  // Where a boundary is after the change: one at or before the piece's start stays, and one
  // at or after its end moves. One within the piece, which nothing kept has, would stay, as
  // far as the piece's new end.
  def move(offset: Int): Int =
    if offset <= start then offset
    else if offset >= end then offset + delta
    else offset.min(end + delta)

  // This and a later change to the same piece, as one, if `next` is that.
  def and(next: Shift): Optional[Shift] =
    if next.start == start && next.end == end + delta then Shift(start, end, delta + next.delta)
    else Unset
