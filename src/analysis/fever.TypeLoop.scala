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

import scala.util.control.NonFatal

import soundness.*

// The typer's thread of one workspace (doc/lsp.md §2, §7): it does, one at a time, whatever
// the workspace's agenda says is next, and tells a listener what came of it. What types is a
// `Typist`, which is the compiler's side and is this thread's alone but for `cancel`.
//
// The thread is a daemon, with a deep stack, as the typer wants (Flame gives its inspector as
// much). Another, small, watches for a run which is stuck. `close` ends both when what is
// being done is done; `retire` is for a loop whose run is stuck, which is to do nothing more
// when that run returns, if it ever does.
object TypeLoop:
  // How a run ended: with a tree which is the document's, and masks in it or none; stopped,
  // with nothing kept; not made, since the text is one which cannot be typed; not made, since
  // the driver is in no state to type in, and is to be made again and the text tried again;
  // or thrown out of, after which the driver is not to be trusted.
  enum Ending:
    case Finished(masked: Boolean)
    case Cancelled
    case Skipped(reason: Text)
    case Unfit
    case Failed(reason: Text)

  // The compiler's side, which anthology's interactive session is to be (doc/lsp.md §9.1).
  trait Typist:
    // Types this text of the document: whole, or with what masks it has.
    def run(path: Text, revision: Revision, whole: Boolean): Ending

    // The run in progress is to end soon. From any thread, and nothing if there is none.
    def cancel(): Unit

    // The driver is made again, with nothing typed in it.
    def renew(): Unit

    // A source of the module which is not open is typed once more, as it is on the disk.
    // `true` if the driver is to be made again instead.
    def reread(file: Text): Boolean = false

    // The driver is let go for good. It is the typer's thread which does it, as it ends:
    // what it was asking the driver would otherwise never be answered.
    def shut(): Unit = ()

    // Whether the driver has typed as much as one driver is to: every run leaves something
    // behind in it, and another is then made in its place. And whether it has typed so much
    // more than that as not to be kept for another run.
    def worn: Boolean = false
    def threadbare: Boolean = worn

  // Told on the typer's thread, but for `stuck`, and so not to wait on anything.
  trait Listener:
    // A document has been typed. `current` if the run is of the text it now has, which is
    // when the typer level is reached for that version.
    def reached(path: Text, version: Int, current: Boolean): Unit

    // A request is to be answered from the last run of its document, which was of `version`.
    def answer(path: Text, version: Int, request: Text): Unit

    // A request cannot be answered: the run it waited for threw.
    def failed(path: Text, request: Text, reason: Text): Unit

    // A request will not be answered: the text it is about is one which cannot be typed.
    def refused(path: Text, request: Text, reason: Text): Unit = failed(path, request, reason)

    // A version of a document was not typed, and will not be: its text is one which cannot
    // be typed, or the run of it threw (`crashed`), and the driver is to be made again.
    def unreached(path: Text, version: Int, reason: Text, crashed: Boolean): Unit = ()

    // A run was abandoned and has not returned: the driver and this loop are to be replaced.
    // Told on the thread which watches.
    def stuck(): Unit

  private val stack: Long = 64L*1024*1024

  // Whether a thread of the analysis goes on after something is thrown: it does unless that
  // is fatal, and it does when the stack was exhausted. The compiler recurses as deeply as
  // the text is nested, and without end where it has a fault; that is on the session's
  // thread, whose stack has unwound by the time it is heard of here, and it is the run's
  // failure and not the JVM's.
  private[fever] def survivable(error: Throwable): Boolean = error match
    case error: StackOverflowError => true
    case NonFatal(error)           => true
    case _                         => false

  // What is said of something thrown: its class, what it said, and where it was thrown from,
  // which is all there is to tell one of the compiler's assertions from another.
  private[fever] def reason(error: Throwable): Text =
    val frames: scala.List[String] =
      Optional(error.getStackTrace).lay(scala.Nil): trace =>
        scala.List.tabulate(trace.length.min(8))(trace(_).toString)

    val message: String = Optional(error.getMessage).lay("")(": " + _)
    val place: String = if frames.isEmpty then "" else frames.mkString(" [", " < ", "]")

    (error.getClass.getName.nn + message + place).tt

final class TypeLoop
  ( name:     Text,
    agenda:   Agenda,
    typist:   TypeLoop.Typist,
    texts:    Text -> Optional[Revision],
    clock:    () -> Long,
    listener: TypeLoop.Listener ):

  import Agenda.{Cause, Turn}
  import TypeLoop.Ending

  private val retired: Atomic.Int = Atomic(0)

  private def start(name: Text, stack: Long, body: Runnable): Thread =
    val thread: Thread = new Thread(null, body, name.s, stack)
    thread.setDaemon(true)
    thread.start()
    thread

  private val thread: Thread = start(name, TypeLoop.stack, () => run())
  private val watcher: Thread = start(t"$name (watch)", 0L, () => oversee())

  private def reason(error: Throwable): Text = TypeLoop.reason(error)
  private def lasting(error: Throwable): Boolean = TypeLoop.survivable(error)

  private def oversee(): Unit = if agenda.stuck(clock) then listener.stuck()

  // One run, from the text there now is of the document: which may be newer than the turn's,
  // and is not there at all if the document has been closed meanwhile.
  private def typecheck(path: Text, cause: Cause): Unit =
    texts(path).lay(agenda.close(path, clock()).each(listener.failed(path, _, t"closed"))):
      revision =>
        val id = agenda.begin(path, revision.version, cause, clock())

        if id != 0L then
          val start = clock()

          val ending: Ending =
            try typist.run(path, revision, cause == Cause.Whole)
            catch case error: Throwable if lasting(error) => Ending.Failed(reason(error))

          if retired() == 0 then ending match
            case Ending.Cancelled =>
              agenda.abandoned(id)

            case Ending.Unfit =>
              agenda.abandoned(id)
              agenda.renew(clock())

            case Ending.Skipped(reason) =>
              agenda.skip(id).each(listener.refused(path, _, reason))
              listener.unreached(path, revision.version, reason, false)

            case Ending.Failed(reason) =>
              agenda.fail(id).let: waiting =>
                waiting.each(listener.failed(path, _, reason))
                listener.unreached(path, revision.version, reason, true)

            case Ending.Finished(masked) =>
              val current = agenda.finish(id, masked, clock() - start)
              listener.reached(path, revision.version, current)

              // A driver which is worn is made again when a document has been typed whole,
              // which is at a pause in its writing: the next brief run would otherwise be
              // the first of a new driver, and as slow as that is, between two keys.
              if typist.threadbare || !masked && typist.worn then agenda.renew(clock())

  private def run(): Unit =
    var open = true

    while open && retired() == 0 do
      agenda.await(clock) match
        case Turn.Type(path, _, cause) =>
          typecheck(path, cause)

        case Turn.Answer(path, version, requests) =>
          requests.each: request =>
            try listener.answer(path, version, request)
            catch case error: Throwable if lasting(error) =>
              listener.failed(path, request, reason(error))

        // A driver which cannot be made again is no better for being asked twice: the
        // agenda is told it has been, and the next run says what is wrong with it.
        case Turn.Renew =>
          try typist.renew() catch case error: Throwable if lasting(error) => ()
          agenda.renewed()

        // What the other documents were typed against may have changed with the source.
        case Turn.Reread(file) =>
          val renew: Boolean =
            try typist.reread(file) catch case error: Throwable if lasting(error) => true

          if renew then agenda.renew(clock()) else agenda.disturb()

        case _ =>
          open = false

    // A thread whose run was stuck is not the driver's any longer, and leaves it be.
    if retired() == 0 then try typist.shut() catch case error: Throwable if lasting(error) => ()

  // Whether the calling thread is the typer's, and whether that thread has yet to end.
  def current: Boolean = Universal.eq(Thread.currentThread.nn, thread)
  def alive: Boolean = thread.isAlive

  // This loop's run is stuck: when it returns, nothing is made of it, and the thread ends.
  def retire(): Unit = retired() = 1

  // Ends the threads, and lets go of every document.
  def close(): Unit = agenda.shut(clock())
