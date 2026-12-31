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

import dysasymptotics.linearSize
import errorDiagnostics.stackTracesDiagnostics
import parsing.trackPositions

object Script:
  // The schema, read once from this jar; in time a published `tels/2` module. Pyrocosm reads
  // it, as it reads every tool's, and panics at one which is absent or malformed, which only a
  // broken build could make it. Its `Tels` is written in full: the bare name is stratiform's
  // schema type.
  lazy val schema: Tels = pyrocosm.Tels.schema(t"fever/script.schema.tel")

  // The code of one problem with the header, a fault the schema finds in it: that of an invalid
  // header, `↯/f.15.2.3`, carrying the code of the TEL error which found it.
  def bolt(fault: pyrocosm.Tels.Fault): fulminate.Bolt =
    FeverBolts(2, Error.invalid).carrying(fault.error.bolt)

  object Error:
    // Numbered for their bolt codes, `↯/f.15.2.<number>`, which must survive any reordering. A
    // header which is not TEL carries the code of TEL's error in place of a variant,
    // `↯/f.15.2/s.118.1/t.1.7`; an invalid one is reported as a diagnostic for each rejection,
    // whose code is the variant carrying the code of the TEL error which rejected it.
    // An invalid header has every fault the schema finds in it, so that it is reported whole
    // and never one error at a time, and the document they were found in, where their lines are.
    enum Reason(val number: Int):
      case Unreadable(detail: Text, code: fulminate.Bolt)         extends Reason(1)
      case NoSeparator                                           extends Reason(2)
      case Invalid(header: Tel, faults: List[pyrocosm.Tels.Fault]) extends Reason(invalid)

    final val invalid = 3

    given communicable: Reason is Communicable =
      case Reason.Unreadable(detail, _) =>
        m"the header is not a TEL document: $detail"

      case Reason.NoSeparator =>
        m"the file has no `##` line separating the header from the source"

      case Reason.Invalid(_, faults) =>
        m"the header has ${faults.size} problems"

  case class Error(reason: Error.Reason)(using Diagnostics)
  extends fulminate.Error(m"the script header is invalid: $reason"):
    override def bolt: fulminate.Bolt = reason match
      case Error.Reason.Unreadable(_, code) => FeverBolts(2).carrying(code)
      case reason                           => FeverBolts(2, reason.number)

  // `resident` is a §20 flag — keyword presence alone — which a Scala `Boolean` is not: the
  // derivation's own decoder reads an explicit `true`/`false` atom. This Flag-natured one reads
  // presence instead, and outranks stratiform's only here, where the header is decoded: the
  // product decoder hands it the `resident` compound when the keyword is there, and takes the
  // field's default when it is not.
  given flag: Tactic[Tel.Error] => (Boolean is Tel.Decodable) =
    Tel.Decodable(() => Morphology.Bool, Tel.Nature.Flag): tel => !tel.keyword.nil

  // Where a script's header ends, if the text is a script's: it begins with `#!`, and has the
  // `##` line, whose end this is. What is before it is not Scala.
  def veil(text: Text): Optional[Int] =
    val string: String = text.s

    def seek(start: Int): Optional[Int] =
      if start >= string.length then Unset else
        val found: Int = string.indexOf('\n', start)
        val end: Int = if found < 0 then string.length else found

        if string.substring(start, end).nn.stripTrailing.nn == "##" then start + 2
        else if found < 0 then Unset
        else seek(found + 1)

    if string.startsWith("#!") then seek(0) else Unset

  // What a script says of itself to the language server (the master design, §3.6): how much
  // of it is its header, and what the header says it is compiled with, if it can be read. A
  // header which cannot be, as one is while it is being written, still veils what it is of,
  // and what is amiss with it is said.
  def own(path: Text, text: Text): Optional[Counsellor.Own] = veil(text).let: veil =>
    val directory: Text =
      val last: Int = path.s.lastIndexOf('/')
      if last <= 0 then t"/" else path.s.substring(0, last).nn.tt

    recover:
      case error: Script.Error =>
        Counsellor.Own(veil, Unset, Nil, amiss(error))

    . protect:
        val parsed: Parsed = parse(text)
        val entries: List[Text] = Compile.entries(directory, parsed.header)
        Counsellor.Own(veil, Compile.options(parsed.header), Compile.paths(entries))

  // What is amiss with a header, as the language server is to show it: each thing the schema
  // has against it at its line of the script, as the command says them, with its code; and
  // a header which cannot be read at all, at the script's first line.
  private def amiss(error: Script.Error): List[pyrocosm.Finding] = error.reason match
    case Error.Reason.Invalid(header, faults) =>
      faults.map: fault =>
        val column: Optional[Int] =
          if fault.span.exists then fault.span.startColumn.let(_.n1) else Unset

        pyrocosm.Finding
          ( pyrocosm.Gravity.Error,
            t"${fault.error.message.text} (at ${fault.pointer})",
            line   = pyrocosm.Tels.line(header, fault).or(1),
            column = column,
            code   = bolt(fault).text )

    case reason =>
      List
        ( pyrocosm.Finding
            ( pyrocosm.Gravity.Error, error.message.text, line = 1, code = error.bolt.text ) )

  // A parsed script: its header, and the source body. The body keeps the file's line numbering:
  // the header's lines are replaced by blank ones, so that every position the compiler reports
  // is already a position in the script, with no remapping.
  case class Parsed(header: Script, body: Text)

  def parse(text: Text): Parsed raises Script.Error =
    val document =
      mitigate:
        case error: Tel.Error =>
          Script.Error(Error.Reason.Unreadable(error.message.text, error.bolt))

      . protect(text.load[Tel])

    // The `##` line is TEL's own document separator, and the parser stops at it (TEL §6.1): the
    // continuation — the line after it — is where the Scala source begins.
    val line = document.metadata.continuation.lest(Script.Error(Error.Reason.NoSeparator))

    val body =
      text.cut(t"\n").indexed.map: (text, index) => if index.n0 < line - 1 then t"" else text
      . join(t"\n")

    // Validation first, finding every fault (`pyrocosm.Tels.faults`), with the built-in
    // validators so that a scalar is held to its pattern; decoding second, which cannot then
    // fail structurally.
    val root: Tel = document.root

    val faults: List[pyrocosm.Tels.Fault] =
      pyrocosm.Tels.faults(root, schema, Tel.Validator.Registry.builtins)

    if !faults.nil then abort(Script.Error(Error.Reason.Invalid(root, faults)))

    // Decoding after validation cannot fail structurally, so a failure here is a schema and
    // model that have drifted apart: a bug, reported as such.
    val header = safely(document.root.as[Script]).or:
      panic(m"the script header validated but did not decode")

    Parsed(header, body)

// The header of a script: the TEL document before the `##` line, in Fury's vocabulary (lira's
// fury.md §12a), conforming to `script.schema.tel`, and decoded from it by stratiform's
// derivation — `language scala` is positional, the atom being the form, with the compiler flags
// beneath it, and `classpath` entries resolve against the script's own directory. The schema is
// deliberately this small (fever.md §6a); what is absent arrives later as layers, so that each
// step is a TEL subtype and never a revision.
//
// `resident` is the schema's one flag (`Script.flag` reads its presence): the script stays
// loaded in the daemon between invocations (Residents).
case class Script(language: Language, classpath: List[Text] = Nil, resident: Boolean = false)
case class Language(form: Text, flag: List[Text] = Nil)
