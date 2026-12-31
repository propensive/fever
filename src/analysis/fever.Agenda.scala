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

import scala.collection.mutable.{HashMap, LinkedHashSet}

import soundness.*

// What the typer's thread of one workspace is to do next (doc/lsp.md §7, §3.2). Everything
// which uses a workspace's driver is done on that one thread, one thing at a time, and this
// decides which. It knows nothing of the compiler: a document is a path and the version of
// its text, a run is something which is begun and which ends, and stopping one is a function
// it is given. Like `Documents`, it decides nothing by the clock but what it is told the time
// is, so that its rules can be tried without waiting:
//
//  1. A request which needs the newest text typed (`fresh`) is first: its document is typed
//     at once, with no pause, and the request answered from that.
//  2. A request which any typing will answer (`settled`) is answered from the last run there
//     is of its document; if there is none, or the document is stale, it is typed at once.
//  3. A document whose text has changed is typed when it has not changed for a while: the
//     pause, or a quarter of its last run if that is longer.
//  4. In the background, the most recently used first: a document which has not been typed,
//     and one which is stale, since something it refers to has changed. None is begun until
//     no document has changed for the pause.
//  5. Last, on a longer pause: a document which was typed with masks is typed whole. One
//     which has been saved as it is, is typed whole with no pause.
//
// A run is abandoned when its text is replaced or its document closed, since it is then of a
// text nobody wants, and for nothing else. No run is abandoned for another document's sake,
// not even a background run (4 and 5): a run which is stopped has entered its source's
// definitions and not typed them, and that source has to be typed again, whole, before
// anything else can be typed against it (`Typing`). So stopping a background run to type
// what is asked would cost the whole of that run again, first; what is asked waits for it,
// and a background run is not begun while the text is being typed into.
//
// A run which is not back a while after it was abandoned, or has gone on beyond all reason,
// is `Stuck`: the driver and its thread are to be replaced, and `renewed` says they have
// been. So is the driver, alone, after a run which threw (`Turn.Renew`).
//
// Everything held is bounded by the documents which are open and by what has been asked and
// not withdrawn: one entry for a document, and no queue of runs, so that edits made faster
// than they can be typed cost one run and no more.
//
// It is used from the thread which reads the channel, from the typer's thread, and from
// whoever watches a run; every operation is made under its lock, as one.
object Agenda:
  // Why a document is typed, in the order of the rules above.
  enum Cause:
    case Asked, Edited, Background, Whole

    def background: Boolean = this == Background || this == Whole

  // What the typer's thread is to do next.
  enum Turn:
    // Type the newest text of this document; `version` is the newest when this was decided.
    case Type(path: Text, version: Int, cause: Cause)

    // Answer these requests from the last run of the document, which was of this version.
    case Answer(path: Text, version: Int, requests: List[Text])

    // Make the driver again: a run threw, and its state is not to be trusted; or something
    // was taken away which it would go on seeing.
    case Renew

    // Type this source of the module once more, from the disk: it is not open, and has
    // changed there, or was open and has been closed.
    case Reread(file: Text)

    // Nothing is due for this long, in nanoseconds, unless something changes.
    case Wait(nanos: Long)

    // Nothing is due until something changes.
    case Idle

  // What whoever watches the run in progress is to know.
  enum Watch:
    // The run was abandoned and has not returned: the driver and the thread are to be replaced.
    case Stuck

    // To be asked again after this long, in nanoseconds.
    case Wait(nanos: Long)

    // No run is in progress.
    case Idle

  object Pace:
    private val millisecond: Long = 1000000L

    // First figures (doc/lsp.md §3.2, §4.5): 150 ms; two seconds; a minute; three seconds.
    val usual: Pace =
      Pace(150*millisecond, 2000*millisecond, 60000*millisecond, 3000*millisecond)

  // The times the rules are made of, in nanoseconds: how long a text is left unchanged before
  // it is typed; how long before a masked document is typed whole; how long a run may go on
  // before it is abandoned; and how long an abandoned run is given to return.
  case class Pace(pause: Long, longer: Long, limit: Long, grace: Long)

  // The run in progress: which it is, of what, why, when it began, and when it was abandoned,
  // if it was.
  private case class Running
    ( id: Long, path: Text, version: Int, cause: Cause, began: Long, abandoned: Optional[Long] )

  // What is held for one document. A value, replaced whole at each change.
  //
  // `version` is that of its newest text, and `changed` when it became so. `typed` is the
  // version of the last run which finished, `took` how long that run took, and `masked`
  // whether it had masks. `whole` is the version last typed with none. `stale` is whether
  // something it refers to has changed since. `failed` is a version which could not be
  // typed, and is not tried again; `thrown` one whose run has thrown once, and is tried once
  // more, in another driver. `fresh` and `settled` are the requests not yet answered, and
  // `used` its place in the order of use. `saved` is the version last saved; and `entire`
  // the requests which a run with masks could not answer, and wait for one with none.
  private case class Entry
    ( version: Int,
      changed: Long,
      typed:   Optional[Int],
      took:    Long,
      masked:  Boolean,
      whole:   Optional[Int],
      stale:   Boolean,
      failed:  Optional[Int],
      thrown:  Optional[Int],
      fresh:   List[Text],
      settled: List[Text],
      used:    Long,
      saved:   Optional[Int] = Unset,
      entire:  List[Text]    = Nil ):

    def current: Boolean = typed.lay(false)(_ == version) && !stale
    def broken: Boolean = failed.lay(false)(_ == version)

    // What can be answered now, from the last run: every request if that run is of the newest
    // text, and the settled ones if it is of any, unless the document is stale.
    // Those which wait for a run with no masks are answered from one, of the newest text.
    def ready: List[Text] =
      val usual: List[Text] =
        if current then fresh + settled else if typed.present && !stale then settled else Nil

      if current && !masked then usual + entire else usual

    // Whether a request is waiting for a run.
    def asked: Boolean =
      !broken && !current && (!fresh.nil || !entire.nil || (!settled.nil && ready.nil))

    // Whether the text has changed since it was typed, and when its run is due.
    def edited: Boolean = !broken && typed.present && typed.lay(false)(_ != version)
    def due(pace: Pace): Long = changed + pace.pause.max(took/4)

    // Whether it has never been typed, or is stale: the background's.
    def behind: Boolean = !broken && !edited && (typed.absent || stale)

    // Whether it is to be typed whole, and when: on the longer pause, or with no pause if
    // this text of it has been saved, since it is what is about to be compiled.
    def partial: Boolean = !broken && current && masked && whole.lay(true)(_ != version)

    def wholly(pace: Pace): Long =
      if saved.lay(false)(_ == version) then changed else changed + pace.longer

    // Whether it is to be typed whole now, for a request which waits on that.
    def pressed: Boolean = partial && !entire.nil

final class Agenda(pace: Agenda.Pace, cancel: () -> Unit):
  import Agenda.{Cause, Entry, Running, Turn, Watch}

  private val lock: Mutex = Mutex()
  private val stirred: Mutex.Condition = lock.condition()
  private val entries: HashMap[Text, Entry] = HashMap()
  private val ticks: Atomic.Long = Atomic(0L)
  private val ended: Atomic.Int = Atomic(0)
  private val begun: Atomic.Long = Atomic(0L)
  private val dropped: Atomic.Long = Atomic(0L)
  private val renewing: Atomic.Int = Atomic(0)
  private val resting: Atomic.Int = Atomic(0)
  private val running: Atomic[Optional[Running]] = Atomic(Unset)
  private val rereads: LinkedHashSet[Text] = LinkedHashSet()

  // When a text last changed, of any document: nothing is begun in the background until the
  // pause after it.
  private val stirring: Atomic.Long = Atomic(Long.MinValue)

  private def tick(): Long =
    ticks() = ticks() + 1
    ticks()

  private def entry(path: Text): Optional[Entry] = entries.getOrElse(path, Unset)

  private def put(path: Text, entry: Entry): Unit =
    entries(path) = entry
    stirred.broadcast()

  // The run in progress is of no use: it is told to stop, once.
  private def abandon(now: Long): Unit =
    running().let: run =>
      if run.abandoned.absent then
        running() = run.copy(abandoned = now)
        dropped() = dropped() + 1
        cancel()

  // A document an editor has opened, at this version of its text. It is typed in its turn, in
  // the background, unless something is asked of it. If it was open already, its requests
  // are kept, and what was typed of it is forgotten, since the text may be another.
  def open(path: Text, version: Int, now: Long): Unit = lock:
    val before = entry(path)
    if running().lay(false)(_.path == path) then abandon(now)
    resting() = 0

    put
      ( path,
        Entry
          ( version, now, Unset, 0L, false, Unset, false, Unset, Unset,
            before.lay(Nil)(_.fresh), before.lay(Nil)(_.settled), tick() ) )

  // The document's text has changed, to this version. A run of an earlier text of it is
  // abandoned. `false` if the document is not open.
  def change(path: Text, version: Int, now: Long): Boolean = lock:
    entry(path).lay(false): entry =>
      if running().lay(false) { run => run.path == path && run.version < version } then abandon(now)
      stirring() = now
      resting() = 0
      put(path, entry.copy(version = version, changed = now, used = tick()))
      true

  // The document is saved, as this version: if it is typed with masks, it is typed whole
  // without waiting for the longer pause (§4.6).
  def save(path: Text, version: Int): Unit = lock:
    entry(path).let: entry =>
      put(path, entry.copy(saved = version))
      stirred.broadcast()

  // The document is closed: a run of it is abandoned, and the requests which were waiting on
  // it are returned, to be told that they will not be answered.
  def close(path: Text, now: Long): List[Text] = lock:
    val waiting = entry(path).lay(Nil): entry => entry.fresh + entry.settled + entry.entire
    if running().lay(false)(_.path == path) then abandon(now)
    entries.remove(path)
    stirred.broadcast()
    waiting

  // A request about a document, to be answered on the typer's thread: from a run of its
  // newest text if it is `fresh`, and otherwise from the last run there is. `false` if the
  // document is not open, or its newest text is wanted and is known not to be typed.
  def request(path: Text, id: Text, fresh: Boolean, now: Long): Boolean = lock:
    entry(path).lay(false): entry =>
      if fresh && entry.broken then false else
        resting() = 0

        if fresh then put(path, entry.copy(fresh = id :: entry.fresh, used = tick()))
        else put(path, entry.copy(settled = id :: entry.settled, used = tick()))

        true

  // A request which the last run of its document could not answer, since that run was made
  // with masks, and which a run with none can: it waits for one, which is made at once.
  // `false` if the document is not open, or its last run is not such a one, and there is
  // then nothing to wait for.
  def entirely(path: Text, id: Text): Boolean = lock:
    entry(path).lay(false): entry =>
      if !entry.partial then false else
        put(path, entry.copy(entire = id :: entry.entire, used = tick()))
        true

  // A request which is no longer wanted. `true` if it had not yet been answered. A run which
  // was begun for it goes on: it is of the newest text, which is wanted whoever asked.
  def withdraw(id: Text): Boolean = lock:
    var found = false

    entries.mapValuesInPlace: (path, entry) =>
      if entry.fresh.has(id) || entry.settled.has(id) || entry.entire.has(id) then
        found = true

        entry.copy
          ( fresh   = entry.fresh.filter(_ != id),
            settled = entry.settled.filter(_ != id),
            entire  = entry.entire.filter(_ != id) )
      else
        entry

    found

  // Something these documents refer to has changed: each is typed again, in the background,
  // and nothing is answered from what was typed of it before.
  def stale(paths: List[Text]): Unit = lock:
    paths.each: path =>
      entry(path).let: entry => if entry.typed.present then put(path, entry.copy(stale = true))

  // Something every document may refer to has changed, in a source which is not `but`.
  def disturb(but: Optional[Text] = Unset): Unit = lock:
    entries.mapValuesInPlace: (path, entry) =>
      if entry.typed.present && but.lay(true)(_ != path) then entry.copy(stale = true) else entry

    stirred.broadcast()

  // A source of the module which is not open is to be typed once more, from the disk. No
  // more are kept than the module has sources: one which is asked for twice is read once.
  def reread(file: Text): Unit = lock:
    rereads += file
    stirred.broadcast()

  // The driver is to be made again: a run of it is abandoned, since what it types against
  // is no longer so.
  def renew(now: Long): Unit = lock:
    renewing() = 1
    abandon(now)
    stirred.broadcast()

  // The driver is to be let go, and none made until something is asked of a document or one
  // is opened or changed (doc/lsp.md §14.2, parking): nothing is typed in the background
  // meanwhile, nor is a source read again, since that is what would make one. A run in
  // progress is abandoned. A request which is waiting is still answered, from a run of a
  // driver made for it: the agenda is then resting no longer (`step`).
  def rest(now: Long): Unit = lock:
    resting() = 1
    renewing() = 1
    abandon(now)
    stirred.broadcast()

  def rested: Boolean = resting() != 0

  // A text which could not be typed when it was tried may be now: the parser has since said
  // how. Nothing, if the text has changed since.
  def retry(path: Text, version: Int): Unit = lock:
    entry(path).let: entry =>
      if entry.failed.lay(false)(_ == version) && entry.version == version
      then put(path, entry.copy(failed = Unset))

  // How many documents are open, how many requests are not yet answered, how many runs have
  // been begun and how many of them abandoned: for the gauges.
  def size: Int = lock(entries.size)
  def runs: Long = begun()
  def abandoned: Long = dropped()
  def busy: Boolean = running().present

  def pending: Int = lock(rereads.size)

  // Whether there is nothing to do, and nothing which will fall due: no run, no source to be
  // read again, no driver to be made, and no document which is to be typed or answered for.
  def idle: Boolean = lock:
    running().absent && renewing() == 0 && rereads.isEmpty &&
      entries.valuesIterator.forall: entry =>
        entry.ready.nil && !entry.asked && !entry.edited && !entry.partial &&
          (resting() != 0 || !entry.behind)

  def awaited: Int = lock:
    def waiting(entry: Entry): Int = (entry.fresh + entry.settled + entry.entire).stdlib.length
    entries.valuesIterator.map(waiting(_)).sum

  // The version last typed of a document, if any has been.
  def typed(path: Text): Optional[Int] = lock(entry(path).let(_.typed))

  // What is to be done now, at the time `now`, by the rules above. Nothing is, while a run is
  // in progress.
  def step(now: Long): Turn = lock:
    if running().present then Turn.Idle
    else if renewing() != 0 then Turn.Renew
    else
      var answer: Optional[(Text, Entry)] = Unset
      var asked: Optional[(Text, Entry)] = Unset
      var edited: Optional[(Text, Entry)] = Unset
      var behind: Optional[(Text, Entry)] = Unset
      var partial: Optional[(Text, Entry)] = Unset
      var pressed: Optional[(Text, Entry)] = Unset

      entries.foreach: (path, entry) =>
        if entry.pressed && pressed.lay(true)(_(1).used > entry.used) then pressed = (path, entry)

        if !entry.ready.nil && answer.lay(true)(_(1).used > entry.used) then answer = (path, entry)
        if entry.asked && asked.lay(true)(_(1).used > entry.used) then asked = (path, entry)

        if entry.edited && edited.lay(true)(_(1).due(pace) > entry.due(pace))
        then edited = (path, entry)

        if resting() == 0 && entry.behind && behind.lay(true)(_(1).used < entry.used)
        then behind = (path, entry)

        if entry.partial && partial.lay(true)(_(1).wholly(pace) > entry.wholly(pace))
        then partial = (path, entry)

      def answered: Optional[Turn] = answer.let: (path, entry) =>
        val requests = entry.ready

        entries(path) =
          entry.copy
            ( fresh   = entry.fresh.filter(!requests.has(_)),
              settled = Nil,
              entire  = entry.entire.filter(!requests.has(_)) )

        Turn.Answer(path, entry.typed.or(entry.version), requests.reverse)

      def run(found: Optional[(Text, Entry)], cause: Cause): Optional[Turn] =
        found.let: (path, entry) => Turn.Type(path, entry.version, cause)

      // When the background may begin: once no text has changed for the pause.
      val calm: Long =
        if stirring() == Long.MinValue then Long.MinValue else stirring() + pace.pause

      def soonest: Turn =
        val first = edited.lay(Long.MaxValue)(_(1).due(pace))
        val second = partial.lay(Long.MaxValue)(_(1).wholly(pace).max(calm))
        val third = if behind.present then calm else Long.MaxValue
        val least = first.min(second).min(third)
        if least == Long.MaxValue then Turn.Idle else Turn.Wait((least - now).max(1L))

      val editing: Optional[(Text, Entry)] =
        edited.let: found => if found(1).due(pace) <= now then found else Unset

      val wholing: Optional[(Text, Entry)] =
        partial.let: found => if found(1).wholly(pace) <= now then found else Unset

      // A source to be read again is read before anything is typed in the background, which
      // may be typed against it. It is taken from those waiting only when it is what is done.
      // Nor is one read while the agenda rests: it would be read into a driver, and there is
      // to be none.
      def rereading: Optional[Turn] =
        if rereads.isEmpty || resting() != 0 then Unset else
          val file = rereads.head
          rereads -= file
          Turn.Reread(file)

      // A document is typed whole without waiting, when a request waits on that.
      def urgent: Optional[Turn] =
        run(asked, Cause.Asked).or(run(editing, Cause.Edited)).or(run(pressed, Cause.Whole))

      def idle: Optional[Turn] =
        if calm > now then Unset else run(behind, Cause.Background).or(run(wholing, Cause.Whole))

      val answering: Optional[Turn] = answered

      val turn: Turn =
        if answering.present then answering.or(soonest) else
          val pressing: Optional[Turn] = urgent

          if pressing.present then pressing.or(soonest) else
            val reading: Optional[Turn] = rereading
            if reading.present then reading.or(soonest) else idle.or(soonest)

      // A run which is made while the agenda rests is for a request which was waiting when it
      // came to rest: it makes a driver, and so the agenda rests no longer, and says so.
      turn match
        case Turn.Type(_, _, _) => resting() = 0
        case _                  => ()

      turn

  // A run has begun, of this version of the document's text, which may be newer than the
  // one the turn named. It is given a number, which is how its end is told from the end of a
  // run that was given up for stuck; nought if it is not to be made after all, since the
  // document was closed.
  def begin(path: Text, version: Int, cause: Cause, now: Long): Long = lock:
    entry(path).lay(0L): entry =>
      begun() = begun() + 1
      running() = Running(begun(), path, version, cause, now, Unset)
      stirred.broadcast()
      begun()

  // Whether this is the run in progress; and if it is, it is so no longer.
  private def end(id: Long): Boolean =
    val found = running().lay(false)(_.id == id)

    if found then
      running() = Unset
      stirred.broadcast()

    found

  // The run in progress has finished, and its tree is the document's: with masks or none,
  // and having taken this long. `true` if it is of the text the document now has, which is
  // when the typer level has been reached for that version.
  def finish(id: Long, masked: Boolean, nanos: Long): Boolean = lock:
    val run = running()

    if !end(id) then false else run.lay(false): run =>
      entry(run.path).lay(false): entry =>
        put
          ( run.path,
            entry.copy
              ( typed  = run.version,
                took   = nanos,
                masked = masked,
                whole  = if !masked || run.cause == Cause.Whole then run.version else entry.whole,
                stale  = false ) )

        run.version == entry.version

  // The run in progress was abandoned, and has returned: nothing of it is kept.
  def abandoned(id: Long): Unit = lock:
    end(id)
    ()

  // The run in progress threw, and the driver is to be made again. What threw may have been
  // the driver, which is no longer what it was when the text before this one was typed in
  // it, and not the text: so the text is tried once more, in the new one, and nothing is
  // returned. If it has thrown before, it is not tried again until it changes; and the
  // requests which were waiting for a run of it are returned, to be told so.
  def fail(id: Long): Optional[List[Text]] = lock:
    val run = running()

    if !end(id) then Nil else run.lay(Nil): run =>
      renewing() = 1

      entry(run.path).lay(Nil): entry =>
        if entry.version != run.version then Nil
        else if entry.thrown.lay(true)(_ != run.version) then
          put(run.path, entry.copy(thrown = run.version))
          Unset
        else
          val waiting =
            entry.fresh + entry.entire + (if entry.typed.absent then entry.settled else Nil)

          put
            ( run.path,
              entry.copy
                ( failed  = run.version,
                  fresh   = Nil,
                  entire  = Nil,
                  settled = if entry.typed.absent then Nil else entry.settled ) )

          waiting

  // The run in progress was of a text which cannot be typed: one which neither parses nor can
  // be masked. Nothing of it is kept, and the driver is; the text is not tried again until it
  // changes, or the parser says more of it (`retry`); and the requests which wanted its
  // newest text typed are returned, to be told so.
  def skip(id: Long): List[Text] = lock:
    val run = running()

    if !end(id) then Nil else run.lay(Nil): run =>
      entry(run.path).lay(Nil): entry =>
        if entry.version != run.version then Nil else
          val waiting =
            entry.fresh + entry.entire + (if entry.typed.absent then entry.settled else Nil)

          put
            ( run.path,
              entry.copy
                ( failed  = run.version,
                  fresh   = Nil,
                  entire  = Nil,
                  settled = if entry.typed.absent then Nil else entry.settled ) )

          waiting

  // There is a new driver, which has typed nothing: nor, then, has any document been typed.
  // A run which was in progress is forgotten, since its thread is gone with the old driver.
  def renewed(): Unit = lock:
    running() = Unset
    renewing() = 0

    entries.mapValuesInPlace: (path, entry) =>
      entry.copy(typed = Unset, masked = false, whole = Unset, stale = false)

    stirred.broadcast()

  // What whoever watches is to know, at the time `now`. A run which has gone on beyond the
  // limit is abandoned here, since nothing else will come to abandon it.
  def watch(now: Long): Watch = lock:
    running().lay(Watch.Idle): run =>
      run.abandoned.lay(overseen(run, now)): since =>
        if now - since >= pace.grace then Watch.Stuck else Watch.Wait(pace.grace - (now - since))

  private def overseen(run: Running, now: Long): Watch =
    val due: Long = run.began + pace.limit

    if due > now then Watch.Wait(due - now) else
      abandon(now)
      Watch.Wait(pace.grace)

  // Waits, as whoever watches, until a run is stuck: `true` then, and `false` once the agenda
  // is shut.
  def stuck(clock: () => Long): Boolean = lock:
    var found = false

    while !found && ended() == 0 do
      watch(clock()) match
        case Watch.Stuck       => found = true
        case Watch.Wait(nanos) => stirred.await((nanos + 999999L)/1000000L)
        case Watch.Idle        => stirred.await()

    found

  // Waits, as the typer's thread, for something to do, and returns it. Nothing, once the
  // agenda is shut.
  def await(clock: () => Long): Optional[Turn] = lock:
    var found: Optional[Turn] = Unset

    while found.absent && ended() == 0 do
      step(clock()) match
        case Turn.Idle        => stirred.await()
        case Turn.Wait(nanos) => stirred.await((nanos + 999999L)/1000000L)
        case turn             => found = turn

    found

  // No more is to be done: whoever waits is released, and a run in progress is abandoned.
  def shut(now: Long): Unit = lock:
    ended() = 1
    abandon(now)
    entries.clear()
    rereads.clear()
    stirred.broadcast()
