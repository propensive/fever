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

// The bolt codes of Fever, `↯/f.15` and `↯/f.16`: the subdivisions of the letter Fever shares
// with Pyrocosm and its other tools (`pyrocosm.Bolts`), one for each of Fever's modules. The
// record of what every code means is `bolt.tel` in propensive/pyrocosm.
object FeverBolts:
  final val core     = 15
  final val launcher = 16

  // The code of the `error`th error of Fever's core, or of its `variant`th variant.
  def apply(error: Int, variant: Int = 0): fulminate.Bolt =
    pyrocosm.Bolts(core, error, variant)

  // Errors 1 and 2 are `Launch.Error` and `Script.Error`. The rest are failures Fever reports
  // other than through an error type, each printed after its code's label: a script which is
  // not resident when `stop` names it; a compiler which crashed rather than finishing; and a
  // throwable no status anticipates, which is a bug in Fever. Errors 6 and 7, a subcommand not
  // yet implemented and a command line which was not understood, are retired, and their
  // numbers are not to be used again: both are said by Pyrocosm now, as `↯/f.14.2` and
  // `↯/f.14.1`.
  final val notResident   = 3
  final val compilerCrash = 4
  final val unanticipated = 5
