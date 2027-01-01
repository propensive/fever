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

// What the analysis answers in (doc/lsp.md §8): the documents of the master design's §4, made
// here from what the analysis knows of a text, and handed to the service as bytes, which sends
// them on without reading them. The vocabulary is Pyrocosm's (`pyrocosm-counsel`), and its
// names are written in full, since several are the analysis's own names too: an `Extent` here
// is `fever.Extent`.
object Payloads:
  def sort(sort: Outline.Sort): pyrocosm.Sort = sort match
    case Outline.Sort.Package   => pyrocosm.Sort.Package
    case Outline.Sort.Object    => pyrocosm.Sort.Object
    case Outline.Sort.Class     => pyrocosm.Sort.Class
    case Outline.Sort.Trait     => pyrocosm.Sort.Trait
    case Outline.Sort.Enum      => pyrocosm.Sort.Enum
    case Outline.Sort.Case      => pyrocosm.Sort.EnumCase
    case Outline.Sort.Method    => pyrocosm.Sort.Def
    case Outline.Sort.Value     => pyrocosm.Sort.Val
    case Outline.Sort.Variable  => pyrocosm.Sort.Var
    case Outline.Sort.Type      => pyrocosm.Sort.Type
    case Outline.Sort.Given     => pyrocosm.Sort.Given
    case Outline.Sort.Extension => pyrocosm.Sort.Extension

  def folding(sort: Outline.Folding): pyrocosm.Folding = sort match
    case Outline.Folding.Comment => pyrocosm.Folding.Comment
    case Outline.Folding.Imports => pyrocosm.Folding.Imports
    case Outline.Folding.Region  => pyrocosm.Folding.Region

  def gravity(severity: Remark.Severity): pyrocosm.Gravity = severity match
    case Remark.Severity.Error       => pyrocosm.Gravity.Error
    case Remark.Severity.Warning     => pyrocosm.Gravity.Warning
    case Remark.Severity.Information => pyrocosm.Gravity.Information

  def landmark(item: Outline.Item): pyrocosm.Landmark =
    pyrocosm.Landmark
      ( item.ordinal, item.name, sort(item.sort), item.extent.start, item.extent.end,
        item.naming.start, item.naming.end, item.parent, item.detail, item.key, item.deprecated )

  // The compiler's number for what it said, as the compiler writes it: `E040`. It has none
  // for a message it has not numbered.
  def code(number: Int): Optional[Text] =
    if number < 0 then Unset else
      val digits: Text = number.toString.tt
      t"E${t"0"*(3 - digits.length)}$digits"

  def finding(remark: Remark): pyrocosm.Finding =
    pyrocosm.Finding
      ( gravity = gravity(remark.severity),
        message = remark.message,
        start   = remark.extent.start,
        end     = remark.extent.end,
        code    = code(remark.code) )

  // The answer to `documentSymbol`, and to `foldingRange`.
  def symbols(outline: Outline): Data =
    pyrocosm.Counsels.payload(pyrocosm.Symbols(outline.items.map(landmark(_))))

  def folds(outline: Outline): Data =
    val folds: List[pyrocosm.Fold] =
      outline.folds.map: fold =>
        pyrocosm.Fold(fold.extent.start, fold.extent.end, folding(fold.sort))

    pyrocosm.Counsels.payload(pyrocosm.Folds(folds))

  // The query of `selectionRange`, if that is what the bytes are; and its answer.
  def offsets(payload: Data): Optional[List[Int]] =
    pyrocosm.Counsels.offsets(payload).let(_.offsets)

  def chains(chains: List[List[Extent]]): Data =
    val nests: List[pyrocosm.Nest] =
      chains.map: chain =>
        pyrocosm.Nest(chain.map { extent => pyrocosm.Extent(extent.start, extent.end) })

    pyrocosm.Counsels.payload(pyrocosm.Chains(nests))

  // The query of the tokens, if that is what the bytes are; the answer; and the tokens
  // themselves, which follow it as integers.
  def portion(payload: Data): Optional[pyrocosm.Portion] = pyrocosm.Counsels.portion(payload)

  def tokens(stamp: Text, count: Int): Data =
    pyrocosm.Counsels.payload(pyrocosm.Tokens(stamp, count))

  def bulk(numbers: Array[Int]): Data = pyrocosm.Counsels.bulk(numbers)

  // The query of what is asked about a name, if that is what the bytes are; and the answers.
  def spot(payload: Data): Optional[pyrocosm.Spot] = pyrocosm.Counsels.spot(payload)
  def hover(hover: pyrocosm.Hover): Data = pyrocosm.Counsels.payload(hover)
  def sites(sites: pyrocosm.Sites): Data = pyrocosm.Counsels.payload(sites)
  def marks(marks: pyrocosm.Marks): Data = pyrocosm.Counsels.payload(marks)

  // The query of what may be written at an offset, if that is what the bytes are; and the
  // answer.
  def prompt(payload: Data): Optional[pyrocosm.Prompt] = pyrocosm.Counsels.prompt(payload)
  def candidates(candidates: pyrocosm.Candidates): Data = pyrocosm.Counsels.payload(candidates)

  // The query of more of a candidate, if that is what the bytes are: it is answered as what
  // is asked about a name is.
  def pick(payload: Data): Optional[pyrocosm.Pick] = pyrocosm.Counsels.pick(payload)

  def alternatives(alternatives: pyrocosm.Alternatives): Data =
    pyrocosm.Counsels.payload(alternatives)

  // What is shown in a text which is not written there.
  def inlays(inlays: pyrocosm.Inlays): Data = pyrocosm.Counsels.payload(inlays)
  def inlaid(inlaid: pyrocosm.Inlaid): Data = pyrocosm.Counsels.payload(inlaid)

  // A level's slice of diagnostics: everything the compiler said of the text at that level.
  def findings(remarks: List[Remark]): Data =
    pyrocosm.Counsels.payload(pyrocosm.Findings(remarks.map(finding(_))))
