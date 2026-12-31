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

import scala.collection.mutable.HashMap

import soundness.*

// The open documents of one workspace, and what is known of each by parsing it: the text Fever
// has, the last parse of it, and what is waiting to be done (doc/lsp.md §2, §3.1). It decides
// what the parser's thread does next, and decides nothing by the clock but what it is told the
// time is, so that its rules can be tried without waiting:
//
//  1. The newest text only. A text which is replaced before its parse begins is never parsed.
//  2. A pause as long as the last parse. A document is parsed when its text has not changed
//     for as long as its last parse took; one never parsed is parsed at once.
//  3. A request which must be answered from the newest text does not wait for the pause.
//  4. An edit which cannot change the tree is not parsed. The last parse is carried to the
//     new text, if the parser's thread finds that it can be (`Carry`), and that is tried at
//     once, since it is no work to speak of; if it cannot be, the text waits for the pause.
//
// Everything held here is bounded (doc/lsp.md §14.2). The texts are those editors have open,
// and go at `close`. A parse — a tree, its tokens and an outline, some megabytes for a large
// file — is kept for the documents used most recently, to `capacity` of them; the least
// recently used gives its up, and is parsed again when it is next asked about. Requests go
// when they are answered, withdrawn, or their document is closed.
//
// It is used from the thread which reads the channel and from the parser's thread, and every
// operation is made under its lock, as one.
object Documents:
  // What the parser's thread is to do next.
  enum Step:
    // Parse this text of the document; `previous` is the last parse there is of it, which a
    // text that does not parse is measured from (`Masks`).
    case Parse(path: Text, revision: Revision, previous: Optional[Parsed])

    // Carry this parse of the document to this text, which these edits made of the parse's,
    // if none of them could have changed the tree; and if one could, say so (`uncarried`).
    case Carry(path: Text, parsed: Parsed, edits: List[Edit], revision: Revision)

    // Answer these requests about the document from this parse of it.
    case Answer(path: Text, parsed: Parsed, requests: List[Text])

    // Nothing is due for this long, in nanoseconds, unless something changes.
    case Wait(nanos: Long)

    // Nothing is due until something changes.
    case Idle

  // The edits of one change, and the version they made.
  private case class Change(version: Int, edits: List[Edit])

  // No more edits than this are kept to carry a parse through: a text which has had more
  // made to it since its last parse is parsed.
  private val most: Int = 16

  // What is held for one document. A value, replaced whole at each change.
  //
  // `changed` is when the text last changed, and `took` how long the last parse of it took, in
  // nanoseconds: together, when its next parse is due. `wanted` is whether a parse of the
  // newest text is wanted without being asked for: it is once the text is opened or changed,
  // and not when its parse was given up to make room. `fresh` are the requests which need the
  // newest text parsed, and `settled` those which any parse will answer. `used` is its place
  // in the order of use. `trail` is every change made since the version `since`, the latest
  // first: what a parse of that version or a later is carried through.
  private case class Entry
    ( revision: Revision,
      changed:  Long,
      took:     Long,
      parsed:   Optional[Parsed],
      wanted:   Boolean,
      fresh:    List[Text],
      settled:  List[Text],
      used:     Long,
      since:    Int,
      trail:    List[Change],
      hurried:  Boolean = false ):

    def current: Boolean = parsed.lay(false)(_.version == revision.version)
    // A request which has no parse to be answered from, or none new enough, is waiting.
    def waiting: Boolean = !fresh.nil || (!settled.nil && parsed.absent)
    def needed: Boolean = !current && (wanted || waiting)

    // Whether every edit between the parse there is and the text there is, is known.
    def carriable: Boolean =
      parsed.lay(false): parsed => parsed.version >= since && parsed.version < revision.version

    // The edits made since a version, the earliest first.
    def edits(version: Int): List[Edit] =
      trail.filter(_.version > version).reverse.flatMap(_.edits)

    // When its parse is due: after the pause; or at once, if a request is waiting for it, or
    // the typer is (`awaited`), or if the parse there is may be carried, which is to be
    // tried before any pause.
    def due: Long = if waiting || hurried || carriable then Long.MinValue else changed + took

final class Documents(capacity: Int):
  import Documents.{Change, Entry, Step, most}

  private val lock: Mutex = Mutex()
  private val stirred: Mutex.Condition = lock.condition()
  private val moved: Mutex.Condition = lock.condition()
  private val entries: HashMap[Text, Entry] = HashMap()
  private val ticks: Atomic.Long = Atomic(0L)
  private val ended: Atomic.Int = Atomic(0)
  private val made: Atomic.Long = Atomic(0L)
  private val spared: Atomic.Long = Atomic(0L)

  private def tick(): Long =
    ticks() = ticks() + 1
    ticks()

  private def entry(path: Text): Optional[Entry] = entries.getOrElse(path, Unset)

  private def put(path: Text, entry: Entry): Unit =
    entries(path) = entry
    stirred.broadcast()
    moved.broadcast()

  // A document an editor has opened, with its whole text. If it was open already this is its
  // text again, which is how Fever's copy is mended when it has parted from the editor's; its
  // requests are kept, and its parse, which is of another text, is not.
  def open(path: Text, text: Text, version: Int, now: Long): Unit = lock:
    val before = entry(path)

    put
      ( path,
        Entry
          ( Revision(text, version), now, 0L, Unset, true, before.lay(Nil)(_.fresh),
            before.lay(Nil)(_.settled), tick(), version, Nil ) )

  // The edits of one change, made to the text. `false` if the document is not open, or the
  // edits are not of the text Fever has: the whole text is then needed again, by `open`.
  def change(path: Text, edits: List[Edit], version: Int, now: Long): Boolean = lock:
    entry(path).lay(false): entry =>
      entry.revision.revise(edits, version).lay(false): revision =>
        val trail = Change(version, edits) :: entry.trail
        val kept = version > entry.revision.version && trail.flatMap(_.edits).stdlib.length <= most

        put
          ( path,
            entry.copy
              ( revision = revision,
                changed  = now,
                wanted   = true,
                used     = tick(),
                since    = if kept then entry.since else version,
                trail    = if kept then trail else Nil ) )

        true

  // The document is closed: what was held for it is let go, and the requests which were
  // waiting on it are returned, to be told that they will not be answered.
  def close(path: Text): List[Text] = lock:
    val waiting = entry(path).lay(Nil): entry => entry.fresh + entry.settled
    entries.remove(path)
    stirred.broadcast()
    moved.broadcast()
    waiting

  // A request about a document, to be answered on the parser's thread: from a parse of the
  // newest text if it is `fresh`, and otherwise from the last parse there is. `false` if the
  // document is not open.
  def request(path: Text, id: Text, fresh: Boolean): Boolean = lock:
    entry(path).lay(false): entry =>
      if fresh then put(path, entry.copy(fresh = id :: entry.fresh, used = tick()))
      else put(path, entry.copy(settled = id :: entry.settled, used = tick()))

      true

  // A request which is no longer wanted. `true` if it had not yet been answered.
  def withdraw(id: Text): Boolean = lock:
    var found = false

    entries.mapValuesInPlace: (path, entry) =>
      if entry.fresh.has(id) || entry.settled.has(id) then
        found = true
        entry.copy(fresh = entry.fresh.filter(_ != id), settled = entry.settled.filter(_ != id))
      else
        entry

    found

  def revision(path: Text): Optional[Revision] = lock(entry(path).let(_.revision))

  // The last parse of a document, if one is held, which may be of an older text than it has.
  def parsed(path: Text): Optional[Parsed] = lock(entry(path).let(_.parsed))

  // How many documents are open, and how many parses are held; and how many parses have been
  // made, and how many spared by carrying one: for the gauges.
  def size: Int = lock(entries.size)
  def held: Int = lock(count(_.parsed.present))
  def masked: Int = lock(count(_.parsed.lay(false)(!_.masks.nil)))
  def parses: Long = made()
  def carries: Long = spared()

  private def count(predicate: Entry => Boolean): Int = entries.valuesIterator.count(predicate)

  // What is to be done now, at the time `now`. A request which can be answered is answered
  // before anything is parsed; then the document whose parse fell due first is parsed, a fresh
  // request's before any other; and if nothing is due, how long it is until something is.
  def step(now: Long): Step = lock:
    var answer: Optional[Step] = Unset
    var parse: Optional[(Text, Entry)] = Unset

    entries.foreach: (path, entry) =>
      entry.parsed.let: parsed =>
        val ready = if entry.current then entry.fresh + entry.settled else entry.settled
        if !ready.nil && answer.absent then answer = Step.Answer(path, parsed, ready.reverse)

      if entry.needed && parse.lay(true)(_(1).due > entry.due) then parse = (path, entry)

    answer.let: step =>
      step match
        case Step.Answer(path, _, requests) =>
          entry(path).let: entry =>
            entries(path) =
              entry.copy
                ( fresh   = entry.fresh.filter(!requests.has(_)),
                  settled = entry.settled.filter(!requests.has(_)) )

        case _ =>
          ()

    answer.or:
      parse.lay(Step.Idle): (path, entry) =>
        if entry.due > now then Step.Wait(entry.due - now) else
          entry.parsed.lay(Step.Parse(path, entry.revision, Unset)): parsed =>
            if !entry.carriable then Step.Parse(path, entry.revision, parsed)
            else Step.Carry(path, parsed, entry.edits(parsed.version), entry.revision)

  // A parse which has been made. It is kept if the document is still open and has no parse of
  // a newer text; and then, if more parses are held than may be, the least recently used of
  // the others is let go. `true` if it is of the text the document now has, which is when the
  // parse level has been reached for that version.
  def store(path: Text, parsed: Parsed): Boolean = lock:
    entry(path).lay(false): entry =>
      val newer = entry.parsed.lay(true)(_.version != parsed.version)
      val current = parsed.version == entry.revision.version

      if newer then
        put
          ( path,
            entry.copy
              ( parsed  = parsed,
                took    = parsed.nanos,
                wanted  = entry.wanted && !current,
                used    = tick(),
                trail   = entry.trail.filter(_.version > parsed.version),
                hurried = entry.hurried && !current ) )

        if parsed.carried then spared() = spared() + 1 else made() = made() + 1
        relinquish(path)

      current

  // The parse of a document could not be carried to this version of its text, which is to be
  // parsed. Nothing is carried to it or to a later text from any parse made before it.
  def uncarried(path: Text, version: Int): Unit = lock:
    entry(path).let: entry =>
      val latest = entry.revision.version
      if latest >= version then put(path, entry.copy(since = latest, trail = Nil))

  // A text which could not be parsed at all, because the parser threw. It is not tried again
  // until the text changes, and the requests which were waiting for a parse of it are returned,
  // to be told so. Nothing, if the text has changed since.
  def fail(path: Text, version: Int): List[Text] = lock:
    entry(path).lay(Nil): entry =>
      if entry.revision.version != version then Nil else
        val waiting = entry.fresh + (if entry.parsed.absent then entry.settled else Nil)

        put
          ( path,
            entry.copy
              ( wanted  = false,
                fresh   = Nil,
                settled = if entry.parsed.absent then Nil else entry.settled ) )

        waiting

  // The parse of the least recently used document, but for `keep`, while too many are held.
  private def relinquish(keep: Text): Unit =
    while count(_.parsed.present) > capacity.max(1) do
      var oldest: Optional[(Text, Entry)] = Unset

      entries.foreach: (path, entry) =>
        if path != keep && entry.parsed.present && oldest.lay(true)(_(1).used > entry.used)
        then oldest = (path, entry)

      oldest.let: (path, entry) => entries(path) = entry.copy(parsed = Unset, wanted = false)

  // Waits, as the parser's thread, for something to do, and returns it: a parse or an answer.
  // Nothing, once the documents are shut.
  def await(clock: () => Long): Optional[Step] = lock:
    var found: Optional[Step] = Unset

    while found.absent && ended() == 0 do
      step(clock()) match
        case Step.Idle        => stirred.await()
        case Step.Wait(nanos) => stirred.await((nanos + 999999L)/1000000L)
        case step             => found = step

    found

  // Waits, as a thread which is not the parser's, for the parse of the text a document has,
  // if that is `version` of it, and for no longer than `millis`: the typer's thread does,
  // since a run which is asked for with a key begins before the key's text is parsed, and
  // what a text which does not parse is typed with is its parse's to say (`Masks`). The
  // parse is made at once, without its pause. Nothing, if the document has another text by
  // then, or is closed, or its text could not be parsed at all, or the time is up.
  def awaited(path: Text, version: Int, millis: Long): Optional[Parsed] = lock:
    val deadline: Long = java.lang.System.nanoTime + millis*1000000L

    def found: Optional[Parsed] =
      entry(path).let(_.parsed).let: parsed => if parsed.version == version then parsed else Unset

    def pending: Boolean = ended() == 0 && entry(path).lay(false): entry =>
      entry.revision.version == version && !entry.current && entry.wanted

    entry(path).let: entry =>
      if entry.revision.version == version && !entry.current && entry.wanted && !entry.hurried
      then put(path, entry.copy(hurried = true))

    var left: Long = deadline - java.lang.System.nanoTime

    while pending && left > 0L do
      moved.await((left + 999999L)/1000000L)
      left = deadline - java.lang.System.nanoTime

    found

  // No more is to be done: whoever waits is released.
  def shut(): Unit = lock:
    ended() = 1
    entries.clear()
    stirred.broadcast()
    moved.broadcast()
