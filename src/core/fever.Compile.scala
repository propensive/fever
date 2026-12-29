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

import logging.silentLogging
import probates.cancelProbate
import pyrocosm.standardRendering.given
import pyrocosm.{Block, Classpaths, Digests, Notices, ScalacOptions, TerminalRenderer}

// Compiling a script's body: a cold compile (fever.md §1) through anthology, against the
// classpath Fever itself runs with — the fork's standard library, Soundness, and a script's
// `Runtime` — plus the header's `classpath` entries, into a directory in the user's cache named
// by everything that determines its contents, so that a script Fever has seen is never compiled
// again (fury.md §12a's fast path).
object Compile:
  // The options every body compiles with, before the header's own `flag`s. These are Fever's own
  // build options (build.mill) less the warnings and the capture and separation checking a
  // one-file script should not have to satisfy: the fork's repairs, which reading Soundness's
  // TASTy needs; the language features Soundness idioms use; and the predef — proscenium's, with
  // Soundness and a script's `Runtime` already imported, which is what lets a body start at
  // `def main`. Soundness's inclusion is provisional (fever.md §6a).
  val baseline: List[Text] =
    ScalacOptions.houseOptions + ScalacOptions.imports(t"soundness", t"pyrocosm")

  // The header's `classpath` entries, absolute: relative to the script's directory, as the
  // header promises, never to the daemon's.
  def entries(script: Path on Linux, header: Script): List[Text] =
    val directory: Text = script.parent.let(_.encode).or(t"/")

    header.classpath.map: entry => if entry.starts(t"/") then entry else directory + t"/" + entry

  // The compile classpath: Fever's own, which under a host is the loader's and otherwise
  // `java.class.path`, with the header's entries after it.
  def classpath(entries: List[Text])(using System): LocalClasspath =
    val own = LocalClasspath.of(Classloader[Compile.type])

    LocalClasspath((own.entries + entries.map(Classpaths.entry(_)))*)

  // What determines a compilation's output, and so names its cache entry: Fever's version (one
  // Fever per Scala version, so the compiler's too), the whole file (header and body), and the
  // classpath entries by path.
  def key(text: Text, entries: List[Text]): Text =
    Digests.of(Fever.version, text, entries.join(t":"))

  // Under Fever's own cache directory, which Pyrocosm places (`$XDG_CACHE_HOME/fever`). An
  // environment which names no cache home, and no home to keep one in, is not one Fever can
  // compile in.
  def cache(key: Text)(using Environment): Path on Linux =
    Fever.cachePath(t"scripts", key).or:
      panic(m"the environment names no directory for Fever's cache")

  // A completed compilation marks its directory, so that an interrupted one is not mistaken for
  // a cached result.
  def marker(out: Path on Linux): Path on Linux = unsafely(out / t".complete")

  def compile
    ( file: Text, body: Text, flags: List[Text], classpath: LocalClasspath, out: Path on Linux )
    ( using Monitor, System )
  :   Compiler.Process raises Compiler.Error =

    // The compiler is the one in Fever's own classloader, as it was before anthology could give
    // it a classloader of its own (Soundness 0.84.0), which is its default: the daemon holds one
    // compiler, and a body's macros are found in Fever before they are found on the classpath.
    given loading: Scalac.Loading = Scalac.Loading.Shared

    val options = (baseline + flags).map(Scalac.Option[Scalac.Versions](_))
    Scalac[3.9](options)(classpath)(Map(file -> body), out)

  // The script's lines, highlighted once for the excerpts of every notice about it.
  def lines(body: Text): List[Block.Line] = Notices.lines(body)

  // A notice reported on the client's stderr as Pyrocosm's diagnostic: the place and the
  // severity, the message with its types and code highlighted, and the lines of the script
  // around it, numbered as the script numbers them (the body keeps the file's line numbering),
  // with the place marked. The compiler names the source as it was given, by the script's path,
  // but a notice with no position (one about an option, say) names none, so the path is supplied.
  def report(notice: Compiler.Notice, file: Text, lines: List[Block.Line], width: Int)
    ( using Stdio )
  :   Unit =

    val diagnostic: Block = Notices.diagnostic(notice.copy(file = file), lines)
    TerminalRenderer().print(List(diagnostic), width)

  // A diagnostic as scalac prints one, `file:line:column: severity: message`, the one-line form
  // an editor parses.
  def render(notice: Compiler.Notice, file: Text): Text =
    val position: Text = notice.span.lay(t""): span =>
      val line = span.startLine.let(_.n1).or(0)
      val column = span.startColumn.let(_.n1).or(0)
      t":$line:$column"

    val severity: Text = notice.importance match
      case Compiler.Importance.Error   => t"error"
      case Compiler.Importance.Warning => t"warning"
      case Compiler.Importance.Info    => t"info"

    t"$file$position: $severity: ${notice.message}"
