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

// The text Fever has for a document, at one version of it (doc/lsp.md §2). A revision is a
// value: an edit makes a new one, which is a copy of the text and no more, and is a twenty-
// fifth of what parsing that text then allocates.
object Revision:
  def apply(text: Text, version: Int): Revision = new Revision(text, version)

final class Revision(val text: Text, val version: Int):
  def length: Int = text.length

  // Where each line starts. A line ends after its `\n`, so the last line may be empty, and a
  // `\r` before a `\n` is of the line it ends.
  lazy val starts: Array[Int]^{} =
    val string: String = text.s

    Array.gather[Int]: starts =>
      starts.add(0)
      var index = string.indexOf('\n')

      while index >= 0 do
        starts.add(index + 1)
        index = string.indexOf('\n', index + 1)

  // The line an offset is on, from zero: the last line which starts at or before it.
  def line(offset: Int): Int =
    var low = 0
    var high = starts.length - 1

    while low < high do
      val middle = (low + high + 1) >>> 1
      // `middle` is within `low` and `high`, which are within the array
      if starts.readUnchecked(middle) <= offset then low = middle else high = middle - 1

    low

  // The extent of a line, without the line break which ends it. The line is one of this
  // text's: `line` gives no other.
  def extent(line: Int): Extent =
    val string: String = text.s
    val start = starts.readUnchecked(line)

    var end =
      if line + 1 < starts.length then starts.readUnchecked(line + 1) - 1 else string.length

    if end > start && string.charAt(end - 1) == '\r' then end -= 1
    Extent(start, end)

  // This text with one edit made, if the edit is of this text: its offsets in order and within
  // it. An edit which is not means that Fever's text and the editor's have parted, and the
  // only remedy is the whole text again; nothing is guessed.
  def revise(edit: Edit, version: Int): Optional[Revision] =
    if edit.start < 0 || edit.end < edit.start || edit.end > length then Unset else
      val string: String = text.s
      val builder = java.lang.StringBuilder(string.length + edit.delta)
      builder.append(string, 0, edit.start)
      builder.append(edit.text.s)
      builder.append(string, edit.end, string.length)
      Revision(builder.toString.tt, version)

  // The edits of one change, each in the offsets of the text the one before it left.
  def revise(edits: List[Edit], version: Int): Optional[Revision] =
    edits.fuse(Optional(this))(state.let(_.revise(next, version)))
