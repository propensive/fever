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

import dotty.tools.dotc.ast.untpd
import dotty.tools.dotc.core.Contexts
import dotty.tools.dotc.util.SourceFile

import soundness.*

// What parsing one version of a document gave: its tree, what the parser said of it, its
// comments, and how long it took, which is how long the next parse of that document waits for
// the typing to pause (doc/lsp.md §3.1). The tree is the compiler's, and is read only in the
// analysis.
//
// Its tokens and its outline are made when they are first asked for, and not with the parse:
// each costs as much again as a third to a half of the parse, and most parses, being of a text
// which is about to change, are never asked for either. They are made in the context the parse
// was made in, which is the parser's thread's alone: so they are asked for on that thread.
//
// A parse may be **carried** to a later text, when the edit between them could not have
// changed the tree (`Carry`). It is then of the later text, and has the tree of the earlier:
// `shifts` are the pieces of text which have changed their length since the tree was made,
// the latest first, and `place` moves an extent of the tree's through them. Everything else
// here is already in the offsets of `revision`. The tree's shape is right, and so is every
// name in it which the outline shows; the text of the one name or string which was edited is
// the earlier text's, and is not to be read from the tree.
final class Parsed
  ( val revision: Revision,
    val tree:     untpd.Tree,
    val shifts:   List[Shift],
    val remarks:  List[Remark],
    val comments: List[Extent],
    val nanos:    Long,
    private val source:  SourceFile,
    private val context: Contexts.Context,
    private val tidy:    Runnable,
    origin:       Optional[Parsed],
    scanned:      Optional[Lexemes],
    val basis:    Optional[Masks.Basis] ):

  def version: Int = revision.version
  def carried: Boolean = origin.present

  // Whether the parser found no error in the text.
  def sound: Boolean = !remarks.stdlib.exists(_.severity == Remark.Severity.Error)

  // The masks with which the text parses, if it does not parse as it is (`Masks`). The tree,
  // the comments and the outline are then those of the text with its masks filled; the
  // remarks and the tokens are those of the text as it is.
  def masks: List[Masks.Mask] = basis.lay(Nil)(_.masks)

  // An extent of the tree's, as it is in the text of `revision`: moved through each piece
  // which has changed its length, and, where the tree ends in a mask, reaching to its end.
  def place(extent: Extent): Extent =
    val moved = shifts.reverse.fuse(extent)(state.through(next))
    if basis.absent then moved else masks.fuse(moved)(next.stretch(state))

  // `tidy` is the parser's, and is run after anything is made in its context: it empties what
  // the context's base would otherwise keep of this source (`Parsing`).
  lazy val lexemes: Lexemes =
    scanned.or:
      try Lexemes(source)(using context) finally tidy.run()

  // A carried parse's outline is that of the parse it was carried from, moved: nothing is
  // carried which could have changed a name or a detail in it (`Carry`).
  lazy val outline: Outline =
    origin.lay(try Outline(revision, tree, comments, masks)(using context) finally tidy.run()):
      origin => origin.outline.through(shifts.reverse)

  // What colours the text, but for its comments (`Colours`): the syntactic tier, which is
  // Harlequin's reading of the tree and the text together. A text with masks is read as it
  // is, against the tree of the filled one, which is of the same length: what is within a
  // mask is then coloured by the scanner alone. A carried parse's are those of the parse it
  // was carried from, moved. None, if a token could not be found where Harlequin had it.
  lazy val colours: Optional[Array[Int]^{}] =
    origin.lay(try Colours.syntactic(source, tree)(using context) finally tidy.run()): origin =>
      origin.colours.let(Colours.through(_, shifts.reverse))

  // This parse carried to a later text, which differs from this one's by one piece's length,
  // or not at all.
  def carry(revision: Revision, shift: Shift): Parsed =
    if shift.delta == 0 then
      new Parsed
        ( revision, tree, shifts, remarks, comments, nanos, source, context, tidy,
          origin.or(this), lexemes, basis )
    else
      val merged = shifts match
        case last :: more => last.and(shift).lay(shift :: shifts)(_ :: more)
        case _            => List(shift)

      new Parsed
        ( revision, tree, merged, remarks.map(_.through(shift)), comments.map(_.through(shift)),
          nanos, source, context, tidy, origin.or(this), lexemes.through(shift), basis )

  // This parse, which is of a text that does not parse, with what it is measured from: the
  // text is known by the parser's own recovery, and what follows it may yet be masked.
  def based(basis: Masks.Basis): Parsed =
    new Parsed
      ( revision, tree, shifts, remarks, comments, nanos, source, context, tidy, origin, scanned,
        basis )

  // This parse, which is of a text that does not parse, with the tree of `trial`, which is a
  // parse of the same text with the masks of `basis` filled, and has no error.
  def masked(trial: Parsed, basis: Masks.Basis): Parsed =
    new Parsed
      ( revision, trial.tree, Nil, remarks, trial.comments, nanos, source, trial.context, tidy,
        Unset, Unset, basis )

  // This parse, as if it had taken another time: for the suite, which cannot wait on a clock.
  def lasting(nanos: Long): Parsed =
    new Parsed
      ( revision, tree, shifts, remarks, comments, nanos, source, context, tidy, origin, scanned,
        basis )
