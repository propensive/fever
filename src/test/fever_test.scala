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
import strategies.throwUnsafely

object Tests extends Suite(m"Fever tests"):
  val hello: Text = t"""#!/usr/bin/env fever
tel 1.0

language scala
  flag -deprecation

classpath lib/extras.jar

##

def main(using Runtime): Unit =
  Out.println(t"Hello world")
"""

  def run(): Unit =
    suite(m"Script headers"):
      test(m"a script's header decodes to its form, flags and classpath"):
        Script.parse(hello).header

      . assert(_ == Script(Language(t"scala", List(t"-deprecation")), List(t"lib/extras.jar")))

      test(m"the body keeps the file's line numbering"):
        val blanks = t"\n\n\n\n\n\n\n\n\n\n"
        val source = t"def main(using Runtime): Unit =\n  Out.println(t\"Hello world\")\n"
        Script.parse(hello).body == blanks + source

      . assert(_ == true)

      test(m"a header without a pragma or an interpreter directive is still a header"):
        Script.parse(t"language scala\n##\ndef main(using Runtime): Unit = ()\n").header

      . assert(_ == Script(Language(t"scala")))

      test(m"a file with no `##` line is rejected"):
        capture[Script.Error](Script.parse(t"language scala\n")).reason

      . assert(_ == Script.Error.Reason.NoSeparator)

      test(m"a `##` that is not alone on its line is not the separator"):
        capture[Script.Error](Script.parse(t"language scala\n## not yet\n")).reason

      . assert(_ == Script.Error.Reason.NoSeparator)

      test(m"every problem with a header is reported at once"):
        capture[Script.Error](Script.parse(t"language rust\nflags -x\ncolour blue\n##\n")).reason
        match
          case Script.Error.Reason.Invalid(_, faults) => faults.size
          case _                                      => 0

      . assert(_ == 3)

      test(m"a header without `language` is rejected"):
        capture[Script.Error](Script.parse(t"classpath a.jar\n##\n")).reason match
          case Script.Error.Reason.Invalid(_, faults) => faults.map(_.pointer)
          case _                                      => Nil

      . assert(_ == List(t"/language"))

      test(m"a rejection names its line"):
        capture[Script.Error](Script.parse(t"language scala\n\ncolour blue\n##\n")).reason match
          case Script.Error.Reason.Invalid(_, faults) => faults.map(_.span.startLine.let(_.n1))
          case _                                      => Nil

      . assert(_ == List(3))

      test(m"a missing field is reported at the line of what lacks it"):
        capture[Script.Error](Script.parse(t"language\n  flag -x\n##\n")).reason match
          case Script.Error.Reason.Invalid(header, faults) =>
            faults.map(pyrocosm.Tels.line(header, _))

          case _ =>
            Nil

      . assert(_ == List(1))

      test(m"a script's header ends at the end of its `##` line"):
        Script.veil(t"#!/usr/bin/env fever\nlanguage scala\n##\ndef main(using Runtime) = ()\n")

      . assert(_ == 38)

      test(m"a text which does not begin with an interpreter directive has no header to veil"):
        Script.veil(t"language scala\n##\n")

      . assert(_ == Unset)

      test(m"nor has one which has no `##` line"):
        Script.veil(t"#!/usr/bin/env fever\nlanguage scala\n")

      . assert(_ == Unset)

      test(m"a script says the options and the classpath its header does"):
        Script.own(t"/work/tools/greet", hello).let: own =>
          ( own.veil == hello.s.indexOf("##") + 2, own.options.let(_.has(t"-deprecation")),
            own.classpath.has(t"/work/tools/lib/extras.jar") )

      . assert(_ == (true, true, true))

      test(m"a header which cannot be read still veils what it is of"):
        Script.own(t"/work/greet", t"#!/usr/bin/env fever\nlanguage rust\n##\n").let: own =>
          (own.veil, own.options.absent)

      . assert(_ == (37, true))

      test(m"and says what is amiss with it, each thing at its line and with its code"):
        val script: Text = t"#!/usr/bin/env fever\nlanguage scala\n\ncolour blue\n##\n"

        Script.own(t"/work/greet", script).let: own =>
          ( own.faults.map(_.line), own.faults.map(_.gravity),
            own.faults.map(_.code.lay(false)(_.starts(t"↯/f."))) )

      . assert(_ == (List(4), List(pyrocosm.Gravity.Error), List(true)))

      test(m"a header which can be read has nothing amiss"):
        Script.own(t"/work/tools/greet", hello).let(_.faults)

      . assert(_ == Nil)

      test(m"`resident` is a flag: its presence alone marks the script"):
        Script.parse(t"language scala\nresident\n##\n").header

      . assert(_ == Script(Language(t"scala"), Nil, resident = true))

      test(m"a script without `resident` is not resident"):
        Script.parse(hello).header.resident

      . assert(_ == false)

    suite(m"Residents"):
      // A program which only counts, standing in for loaded classes.
      class Counting() extends Launch.Program:
        @scala.caps.unsafe.untrackedCaptures var unloaded: Int = 0
        def invoke(runtime: pyrocosm.Runtime)(using Stdio): Unit = ()
        def unload(): Unit = unloaded += 1

      val stamps = t"/lib/extras.jar@1:10"

      def resident(program: Launch.Program, key: Text = t"k1", since: Long = 0L) =
        Residents.Resident(t"/tmp/hello", key, stamps, program, since)

      test(m"a path nobody has admitted is not resident"):
        Residents(1000L).lookup(t"/tmp/hello", t"k1", stamps)

      . assert(_ == Unset)

      test(m"an admitted resident is found by its path, key and classpath"):
        val registry = Residents(1000L)
        val admitted = registry.admit(resident(Counting()))
        registry.lookup(t"/tmp/hello", t"k1", stamps) == admitted

      . assert(_ == true)

      test(m"a changed script evicts its resident"):
        val registry = Residents(1000L)
        val program = Counting()
        registry.admit(resident(program))
        (registry.lookup(t"/tmp/hello", t"k2", stamps), program.unloaded, registry.all.size)

      . assert(_ == (Unset, 1, 0))

      test(m"a changed classpath entry evicts its resident"):
        val registry = Residents(1000L)
        val program = Counting()
        registry.admit(resident(program))
        (registry.lookup(t"/tmp/hello", t"k1", t"/lib/extras.jar@2:10"), program.unloaded)

      . assert(_ == (Unset, 1))

      test(m"admitting a path again unloads what it had"):
        val registry = Residents(1000L)
        val first = Counting()
        registry.admit(resident(first))
        registry.admit(resident(Counting(), key = t"k2"))
        (first.unloaded, registry.all.size)

      . assert(_ == (1, 1))

      test(m"stopping unloads, once"):
        val registry = Residents(1000L)
        val program = Counting()
        registry.admit(resident(program))
        (registry.stop(t"/tmp/hello"), registry.stop(t"/tmp/hello"), program.unloaded)

      . assert(_ == (true, false, 1))

      test(m"a sweep unloads only what has idled past the limit"):
        val registry = Residents(1000L)
        registry.admit(resident(Counting(), since = 0L))
        (registry.sweep(500L), registry.sweep(2000L), registry.all.size)

      . assert(_ == (0, 1, 0))

    suite(m"Diagnostics"):
      test(m"a notice is a diagnostic at its place in the script, which a terse report says"):
        val line = Ordinal.zerary(11)
        val span = Span.area(line, Ordinal.zerary(2), line, Ordinal.zerary(3))
        val notice = Compiler.Notice(Compiler.Importance.Error, t"hello", t"Not found: x", span)

        Compile.diagnostic(notice, t"/tmp/hello", Nil) match
          case diagnostic: pyrocosm.Block.Diagnostic => pyrocosm.Reports.line(diagnostic)
          case _                                     => t""

      . assert(_ == t"/tmp/hello:12:3: error: Not found: x")

    suite(m"Exit statuses"):
      test(m"every status of Fever's own is in 32–99, and no two are the same"):
        pyrocosm.Harness.statuses(List(InvalidHeader, NoEntryPoint, ScriptFailed, NotResident))

      . assert(_ == Nil)

    suite(m"Bolt codes"):
      test(m"a script with no entry point is ↯/f.15.1.1"):
        Launch.Error(Launch.Error.Reason.NoMain).bolt.text

      . assert(_ == t"↯/f.15.1.1")

      test(m"a script whose `main` has the wrong signature is ↯/f.15.1.2"):
        Launch.Error(Launch.Error.Reason.WrongSignature(t"(): Unit")).bolt.text

      . assert(_ == t"↯/f.15.1.2")

      test(m"a file with no `##` line is ↯/f.15.2.2"):
        capture[Script.Error](Script.parse(t"language scala\n")).bolt.text

      . assert(_ == t"↯/f.15.2.2")

      test(m"a header which is not TEL carries TEL's code"):
        capture[Script.Error](Script.parse(t"language scala\n   flag -x\n##\n")).bolt.text

      . assert(_ == t"↯/f.15.2/s.118.1/t.1.7")

      test(m"a rejection's diagnostic is ↯/f.15.2.3, carrying TEL's code"):
        capture[Script.Error](Script.parse(t"language scala\ncolour blue\n##\n")).reason match
          case Script.Error.Reason.Invalid(_, faults) => faults.map(Script.bolt(_).text)
          case _                                      => Nil

      . assert(_.all(_.starts(t"↯/f.15.2.3/s.")))

      test(m"a failure nothing anticipates is ↯/f.15.5, the last of Fever's codes in use"):
        FeverBolts(FeverBolts.unanticipated).label

      . assert(_ == t"↯/f.15.5")
