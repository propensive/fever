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

// The parser's thread of one workspace (doc/lsp.md §2): it does, one at a time, whatever the
// workspace's documents say is next, and tells a listener what came of it. Everything which
// reads a tree is done here, since the parser's context is this thread's alone: a parse, and
// the answer to a request, which the listener makes from the parse it is given.
//
// The thread is a daemon, with a deep stack, since the parser descends as deep as the source
// is nested. `close` ends it when what it is doing is done.
object ParseLoop:
  // Told on the parser's thread, and so not to wait on anything.
  trait Listener:
    // A document has been parsed. `current` if the parse is of the text it now has, which is
    // when the parse level is reached for that version.
    def reached(path: Text, parsed: Parsed, current: Boolean): Unit

    // A request is to be answered from this parse of its document.
    def answer(path: Text, parsed: Parsed, request: Text): Unit

    // A request cannot be answered, since the parser failed on the text it asked about.
    def failed(path: Text, request: Text, reason: Text): Unit

  private val stack: Long = 64L*1024*1024

final class ParseLoop
  ( name: Text, parsing: Parsing, documents: Documents, clock: () -> Long,
    listener: ParseLoop.Listener ):

  import Documents.Step

  private val thread: Thread =
    val runnable: Runnable = () => run()
    val thread: Thread = new Thread(null, runnable, name.s, ParseLoop.stack)
    thread.setDaemon(true)
    thread.start()
    thread

  private def reason(error: Throwable): Text =
    Optional(error.getMessage).let(_.tt).or(error.toString.tt)

  private def run(): Unit =
    var open = true

    while open do
      documents.await(clock) match
        case Step.Parse(path, revision, previous) =>
          // The parser is the compiler's, and a text it throws on is not to end the thread:
          // it is recorded as one which cannot be parsed, until it changes.
          try
            val parsed = parsing.parse(path, revision, previous)
            listener.reached(path, parsed, documents.store(path, parsed))
          catch case error: Throwable if TypeLoop.survivable(error) =>
            documents.fail(path, revision.version).each(listener.failed(path, _, reason(error)))

        // A parse which cannot be carried, or which the compiler's scanner throws on being
        // asked about, is no failure: the text is parsed instead.
        case Step.Carry(path, parsed, edits, revision) =>
          val carried: Optional[Parsed] =
            try parsing.carry(parsed, edits, revision)
            catch case error: Throwable if TypeLoop.survivable(error) => Unset

          carried.lay(documents.uncarried(path, revision.version)): carried =>
            listener.reached(path, carried, documents.store(path, carried))

        case Step.Answer(path, parsed, requests) =>
          requests.each: request =>
            try listener.answer(path, parsed, request)
            catch case error: Throwable if TypeLoop.survivable(error) =>
              listener.failed(path, request, reason(error))

        case _ =>
          open = false

  // Whether the calling thread is the parser's, and whether that thread has yet to end.
  def current: Boolean = Universal.eq(Thread.currentThread.nn, thread)
  def alive: Boolean = thread.isAlive

  // Ends the thread, and lets go of every document.
  def close(): Unit = documents.shut()
