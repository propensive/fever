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

import java.lang.management as jlm
import java.util.concurrent as juc
import java.util.concurrent.atomic as juca

import soundness.*

import pyrocosm.{Counsel, Grade, Interest, LspService}

// Fever's part in the language server (doc/lsp.md §2), as a service of its daemon: it hears
// the front, in the machine's hub, over the channel of the master design's §3.4, and has the
// analysis answer. It knows Pyrocosm and nothing of the compiler. Of a document's events it
// records, and of a request it asks the workspace, which answers on its parser's thread: no
// thread of the channel's waits on a parse.
//
// So far it answers what a parse answers (the master design, §4.7), and publishes the parser's
// diagnostics and the typer's. A document is first of the workspace whose options the service
// is given, which parses and types nothing; when its configuration is heard, which is Fury's
// to say (the master design, §3.6), it is of the workspace of that configuration, which types
// it once the configuration is ready. Documents of one configuration share a workspace, and a
// workspace with no document is shut.
//
// What it holds is bounded (doc/lsp.md §14.2): a document for as long as an editor has it
// open, and a request until it is answered, refused or withdrawn; and all of it goes with the
// link, since the front which regains a tool tells it of every document again.
object Counsellor:
  // The kind of document Fever is the primary for.
  val scala: Text = t"scala"

  // What a publisher of diagnostics registers for.
  val diagnostics: Text = t"textDocument/publishDiagnostics"

  // The longest a parse-level request is expected to take, in milliseconds; and how many
  // documents' parses a workspace holds at once. Both are first figures.
  val budget: Int = 50
  val capacity: Int = 32

  // How long a configuration's workspace is kept once no document is of it, in
  // milliseconds, and how many such are kept at once (doc/lsp.md §6): a file which is closed
  // and opened again, as files are, then finds its module's driver as it left it, which is
  // some seconds of typing spared. Both are first figures.
  val linger: Long = 300000L
  val spare: Int = 2

  // The options of the parser a document is of until its configuration is heard: every
  // syntax a source might be written in, since which of them its module allows is not yet
  // known, and an error for a keyword its module does allow would be a false one; and the
  // library, which the compiler will not start without.
  def standing: List[Text] =
    val library: List[Text] =
      try
        val domain = Universal.getClass(_root_.scala.Predef).getProtectionDomain.nn
        val file: java.io.File = java.io.File(domain.getCodeSource.nn.getLocation.nn.toURI)
        List(t"-classpath", file.getPath.nn.tt)
      catch case _: Exception => Nil

    val syntax: List[Text] =
      List
        ( t"-new-syntax", t"-experimental", t"-Ycc-new",
          t"-language:experimental.captureChecking",
          t"-language:experimental.separationChecking",
          t"-language:experimental.modularity",
          t"-language:experimental.erasedDefinitions",
          t"-language:experimental.into",
          t"-language:experimental.subCases",
          t"-language:experimental.multiSpreads",
          t"-language:experimental.inlineTraits" )

    library + syntax

  // A module's options as an editor's compiler takes them: without its compiler plugins.
  // The compiler an editor is answered from stops once a source is typed, and a plugin
  // which places itself before a later phase (`pickler`, as most do) cannot be scheduled
  // in it: the compiler throws, and nothing is typed. What a plugin says of a source is
  // heard when the module is built.
  def editing(options: List[Text]): List[Text] =
    options.filter: option => !option.starts(t"-Xplugin") && !option.starts(t"-P:")

  // How long a document may be open, in milliseconds, before it is said of it that nothing
  // has said what it is compiled with: whoever says so is asked as it is opened, and is heard
  // within a moment if there is anyone.
  val grace: Long = 1500L

  // What is said of a document whose types are not checked, so that a text with no error
  // shown is not taken for one which has none: that nothing has said what it is compiled
  // with; and that what it is compiled against is not there yet.
  val unconfigured: Text =
    t"No build configuration: only this file's syntax is checked. Nothing has said what it " +
      t"is compiled with, so its types are not checked, and no error of theirs is shown."

  val awaiting: Text =
    t"What this file is compiled against has not been built: only its syntax is checked " +
      t"until it has been."

  // Where that is said: the first `package` line of the text, or its first line if it has
  // none, from its start to its end.
  def heading(text: Text): (Int, Int) =
    val string: String = text.s

    def ending(start: Int): Int =
      val next: Int = string.indexOf('\n', start)
      if next < 0 then string.length else next

    @_root_.scala.annotation.tailrec
    def recur(start: Int): Int =
      if start >= string.length then 0
      else if string.startsWith("package ", start) then start
      else recur(ending(start) + 1)

    val start: Int = recur(0)
    (start, ending(start))

  // How much of the heap is in use, in bytes. `settled`, it is after a collection made now,
  // which costs a pause, and is what an allowance is held against. Otherwise it is what the
  // heap held after the collection the JVM last made of its own accord (doc/lsp.md §14.2),
  // which costs nothing to ask: it may count what an older generation has not been cleared
  // of yet, and so says only that a collection is worth its pause. What is in use at the
  // moment would say so far too often, since most of it is what the last run left to be
  // collected. Before any collection, or where the JVM does not say, it is that all the same.
  def heap(settled: Boolean): Long =
    val runtime: java.lang.Runtime = java.lang.Runtime.getRuntime.nn

    if settled then
      runtime.gc()
      runtime.totalMemory - runtime.freeMemory
    else
      collected.or(runtime.totalMemory - runtime.freeMemory)

  // The names of the heap's pools, which the JVM's collectors say their figures by.
  private lazy val pools: _root_.scala.collection.immutable.Set[String] =
    val found: _root_.scala.collection.mutable.HashSet[String] =
      _root_.scala.collection.mutable.HashSet()

    jlm.ManagementFactory.getMemoryPoolMXBeans.nn.forEach: pool =>
      if pool.nn.getType == jlm.MemoryType.HEAP then found += pool.nn.getName.nn

    found.toSet

  // What the heap held after the last collection of any collector's, if one has been made.
  private def collected: Optional[Long] =
    try
      var latest: Long = -1L
      var held: Optional[Long] = Unset

      jlm.ManagementFactory.getGarbageCollectorMXBeans.nn.forEach:
        case collector: com.sun.management.GarbageCollectorMXBean =>
          Optional(collector.getLastGcInfo).let: last =>
            if last.getEndTime > latest then
              latest = last.getEndTime
              var sum: Long = 0L

              last.getMemoryUsageAfterGc.nn.forEach: (pool, usage) =>
                if pools.contains(pool.nn) then sum += usage.nn.getUsed

              held = sum

        case _ =>
          ()

      held

    catch case error: Exception => Unset

  // What the service keeps within (doc/lsp.md §14.2): a driver is the unit memory is given
  // back by, and a workspace which is parked has given its up. `live` is how many workspaces
  // may have a driver at once; `idle` how long, in milliseconds, one keeps a driver of which
  // nothing is asked; `allowance` the heap in use, in bytes, beyond which memory is given
  // back; `settle` how often at most, in milliseconds, the heap is collected to learn that;
  // `wear` how many runs a driver has made before making it again gives anything back; and
  // `heap` what says how much is in use. All are first figures.
  case class Means
    ( live:      Int             = 4,
      idle:      Long            = 600000L,
      allowance: Long            = java.lang.Runtime.getRuntime.nn.maxMemory/2,
      settle:    Long            = 30000L,
      wear:      Long            = 64L,
      heap:      Boolean -> Long = heap(_) )

  // What a document says of itself which says what it is compiled with, as a script of Fever's
  // does in its header (the master design, §3.6): how much of its beginning is not Scala, and
  // the options and the classpath, if what says them can be read. Which documents these are,
  // and how they say it, is not the service's to know: it is told by what it is made with.
  // `faults` is what is amiss with what says them, to be shown with what the parser says.
  case class Own
    ( veil:      Int,
      options:   Optional[List[Text]],
      classpath: List[Text],
      faults:    List[pyrocosm.Finding] = Nil )

  // The beginning of a document which is not Scala, as the editor has it: the parser and the
  // typer have spaces for it. And what is amiss with it.
  private case class Self(header: Text, faults: List[pyrocosm.Finding] = Nil)

  // The name a document's source has for the compiler, which takes none that has not the
  // ending of a Scala source: and a script's file has often no ending at all.
  def source(path: Text): Text = if path.ends(t".scala") then path else t"$path.scala"

  // A text with its first `veil` characters made spaces, but for the ends of its lines: every
  // offset and every line of it is then what it was.
  def veiled(text: Text, veil: Int): Text =
    if veil <= 0 then text else
      val string: String = text.s
      val end: Int = veil.min(string.length)
      val builder = java.lang.StringBuilder(string.length)
      var index: Int = 0

      while index < end do
        val char: Char = string.charAt(index)
        builder.append(if char == '\n' || char == '\r' then char else ' ')
        index += 1

      builder.append(string, end, string.length)
      builder.toString.tt

  // The one edit which makes `after` of `before`: of what is between what they begin alike
  // with and what they end alike with.
  def difference(before: Text, after: Text): Edit =
    val old: String = before.s
    val now: String = after.s
    val limit: Int = old.length.min(now.length)
    var prefix: Int = 0
    var suffix: Int = 0

    while prefix < limit && old.charAt(prefix) == now.charAt(prefix) do prefix += 1

    while
      suffix < limit - prefix &&
        old.charAt(old.length - 1 - suffix) == now.charAt(now.length - 1 - suffix)
    do suffix += 1

    Edit(prefix, old.length - suffix, now.substring(prefix, now.length - suffix).nn.tt)

  // The service as Fever's daemon runs it: started again by `fever`, as any command of it is.
  // `own` is what a document says of itself, if it is one which does.
  def daemon(release: Text, own: (Text, Text) -> Optional[Own] = (path, text) => Unset)
  :   Counsellor =

    Counsellor(release, List(t"fever", t"about"), standing, own = own, grace = grace)

  // A document an editor has open: whose it is; whether the last slice of the parser's
  // diagnostics published for it had nothing in it, and the last of the typer's; and the
  // workspace it is of, if that is one of a configuration.
  private case class Held
    ( session: Text, path: Text, clean: Boolean, sound: Boolean, home: Optional[Text] )

class Counsellor
  ( release:  Text,
    command:  List[Text],
    options:  List[Text],
    capacity: Int  = Counsellor.capacity,
    linger:   Long = Counsellor.linger,
    own:      (Text, Text) -> Optional[Counsellor.Own] = (path, text) => Unset,
    means:    Counsellor.Means = Counsellor.Means(),
    grace:    Optional[Long] = Unset )
extends LspService(t"fever", release):

  import Counsellor.{Held, Own, Self}

  def launcher: List[Text] = command

  // Each method is answered first, for Scala; and with them Fever takes what a document is
  // compiled with, which the front has of whoever says it (the master design, §3.6).
  def interests: List[Interest] =
    val keys: List[Text] = List(pyrocosm.Counsels.configuration)

    val asked: List[Interest] =
      Workspace.methods.map: method =>
        Interest(method, t"primary", List(Counsellor.scala), keys, false, Counsellor.budget)

    val published: Interest =
      Interest(Counsellor.diagnostics, t"publisher", List(Counsellor.scala), Nil, false, 0)

    asked + List(published)

  private val held: juc.ConcurrentHashMap[Text, Held] = juc.ConcurrentHashMap()
  private val asked: juc.ConcurrentHashMap[Text, LspService.Request] = juc.ConcurrentHashMap()

  // The workspace, which is made when the first document is opened, so that a daemon no
  // editor has reached has no parser; and is absent again once the link is lost.
  private val current: juca.AtomicReference[Workspace] = juca.AtomicReference()
  private def workspace: Optional[Workspace] = Optional(current.get)

  // The workspaces of the configurations which have been heard, each by its stamp, and by
  // whether it was ready: one which was not has no typer.
  private val homes: juc.ConcurrentHashMap[Text, Workspace] = juc.ConcurrentHashMap()

  // The configuration each open document was last of, which outlasts its being let go for a
  // text which had parted from the editor's, and goes when it is closed.
  private val places: juc.ConcurrentHashMap[Text, Text] = juc.ConcurrentHashMap()

  // The configurations whose workspaces no document is of, and when each came to be so.
  private val vacated: juc.ConcurrentHashMap[Text, juca.AtomicLong] = juc.ConcurrentHashMap()
  private val sweeping: juca.AtomicBoolean = juca.AtomicBoolean()

  // How many times a workspace has given up its driver; how many times one has been told to
  // make its own again, for the heap; how many times the heap was over its allowance with
  // nothing left to give up, and when that was last said; and when the heap was last
  // collected to be read.
  private val parkings: juca.AtomicLong = juca.AtomicLong()
  private val recyclings: juca.AtomicLong = juca.AtomicLong()
  private val straits: juca.AtomicLong = juca.AtomicLong()
  private val warned: juca.AtomicLong = juca.AtomicLong(Long.MinValue)
  private val settled: juca.AtomicLong = juca.AtomicLong(Long.MinValue)

  // The documents which say what they are compiled with, each with the beginning of it which
  // is veiled.
  private val selves: juc.ConcurrentHashMap[Text, Self] = juc.ConcurrentHashMap()

  private val making: Mutex = Mutex()

  // The workspace a document is of.
  private def home(subject: Held): Optional[Workspace] =
    subject.home.lay(workspace): key => Optional(homes.get(key))

  // A document whose types are not checked is said to be so, in the typer's place, which
  // says nothing of it: as a warning if nothing has said what it is compiled with, and as
  // something to know if what it is compiled against is not there yet. What the typer says
  // once there is one takes its place. Nothing is said if the service was made to say
  // nothing of this (`grace`).
  private def caution(document: Text): Unit = if grace.present then
    Optional(held.get(document)).let: subject =>
      val unready: Boolean = subject.home.lay(false)(_.ends(t"(unready)"))

      if subject.home.absent || unready then
        home(subject).let(_.revision(document)).let: revision =>
          val (start, end) = Counsellor.heading(revision.text)

          val finding: pyrocosm.Finding =
            if unready
            then pyrocosm.Finding(pyrocosm.Gravity.Information, Counsellor.awaiting, start, end)
            else pyrocosm.Finding(pyrocosm.Gravity.Warning, Counsellor.unconfigured, start, end)

          publish
            ( subject.session, subject.path, Grade.Typer, revision.version, Unset,
              pyrocosm.Findings(List(finding)) )

          held.replace(document, subject, subject.copy(sound = false)).unit

  // The same, once a document has been open for long enough that whoever says what it is
  // compiled with would have been heard.
  private def await(document: Text): Unit = grace.let: grace =>
    if grace <= 0L then caution(document) else
      val thread: Thread = Thread(new Runnable:
        def run(): Unit =
          try
            Thread.sleep(grace)
            caution(document)
          catch case _: Exception => ())

      thread.setDaemon(true)
      thread.start()

  // A document is a path within a session: two editors may have one file open, as two texts.
  private def name(session: Text, path: Text): Text = t"$session $path"

  // What the workspace says, on its parser's thread. A slice is sent on as the bytes the
  // analysis wrote, unread; one with nothing in it is not published after another with
  // nothing in it, since the front has the first, and moves it. The level is said each time,
  // since it is what the front asks by.
  private object outlet extends Workspace.Outlet:
    def reached(document: Text, version: Int, count: Int, findings: Data): Unit =
      Optional(held.get(document)).let: subject =>
        // What is amiss with the beginning of a document which is not Scala is said with
        // what the parser says of the rest, which is spaces to it: before it, as it is in
        // the text.
        val own: List[pyrocosm.Finding] = Optional(selves.get(document)).lay(Nil)(_.faults)
        val total: Int = count + own.stdlib.length

        if total > 0 || !subject.clean then
          val said: Data =
            if own.nil then findings else
              pyrocosm.Counsels.findings(findings).lay(findings): slice =>
                pyrocosm.Counsels.payload(pyrocosm.Findings(own + slice.findings))

          publish(subject.session, subject.path, Grade.Parse, version, Unset, said)
          held.replace(document, subject, subject.copy(clean = total == 0))

        level(subject.session, subject.path, Grade.Parse, version).unit

    override def typed(document: Text, version: Int, count: Int, findings: Data): Unit =
      Optional(held.get(document)).let: subject =>
        if count > 0 || !subject.sound then
          publish(subject.session, subject.path, Grade.Typer, version, Unset, findings)
          held.replace(document, subject, subject.copy(sound = count == 0))

        level(subject.session, subject.path, Grade.Typer, version).unit

    // A text the compiler threw on is something to be told of; one which does not parse is
    // not, since the parser's slice says so already.
    override def untyped(document: Text, version: Int, reason: Text, crashed: Boolean): Unit =
      if crashed then Optional(held.get(document)).let: subject =>
        val said: Text =
          t"fever: the compiler threw on version ${version.toString.tt} of ${subject.path}: "

        notice(t"error", said + reason).unit

    def answered(request: Text, version: Int, payload: Data): Unit =
      Optional(asked.remove(request)).let(_.answer(payload, version, Unset).unit)

    override def answered(request: Text, version: Int, payload: Data, bulk: Optional[Data]): Unit =
      Optional(asked.remove(request)).let(_.answer(payload, version, Unset, bulk).unit)

    override def refresh(aspect: Text, document: Text): Unit =
      Optional(held.get(document)).let: subject =>
        Counsellor.this.refresh(aspect, subject.session, subject.path).unit

    def failed(request: Text, reason: Text, detail: Text): Unit =
      Optional(asked.remove(request)).let(_.fail(reason, detail).unit)

  private def ensure(): Optional[Workspace] = making:
    workspace.or:
      val made: Optional[Workspace] = Workspace(t"fever-parser", options, capacity, outlet)
      if made.absent then notice(t"error", t"fever: the compiler refused the parser's options")
      made.let(current.set(_))
      made

  private def shut(): Unit = making:
    workspace.let(_.shut())
    current.set(null)
    homes.values.nn.forEach(_.nn.shut())
    homes.clear()
    vacated.clear()
    places.clear()
    selves.clear()
    held.clear()
    asked.clear()

  // The workspace of a configuration: its options, with its classpath, which is without the
  // module's own output (doc/lsp.md §5); and, if the configuration is ready, the module's
  // sources, which is what gives it a typer.
  private def configure(configuration: Counsel.Configured, key: Text): Optional[Workspace] =
    val classpath: List[Text] =
      configuration.classpath.filter: entry => configuration.output.lay(true)(_ != entry)

    val stated: List[Text] =
      if classpath.nil then Counsellor.editing(configuration.options) else
        val separator: Text = java.io.File.pathSeparator.nn.tt
        Counsellor.editing(configuration.options) + List(t"-classpath", classpath.join(separator))

    val sources: Optional[List[Text]] = if configuration.ready then configuration.sources else Unset
    val name: Text = t"fever-parser ${configuration.module}"
    val made: Optional[Workspace] = Workspace(name, stated, capacity, outlet, sources)

    if made.absent then
      notice(t"error", t"fever: the compiler refused the options of ${configuration.module}").unit

    made.let(homes.put(key, _))
    if made.present && sweeping.compareAndSet(false, true) then watch()
    made

  // A workspace of a configuration which no document is of any longer is kept a while, and
  // then shut: at once, if nothing lingers. Within `making`.
  private def vacate(key: Optional[Text]): Unit =
    key.let: key =>
      Optional(homes.get(key)).let: workspace =>
        if workspace.size == 0 then
          vacated.put(key, juca.AtomicLong(java.lang.System.nanoTime))
          sweep()
          if !vacated.isEmpty && sweeping.compareAndSet(false, true) then watch()

  // The workspaces no document is of are shut, which have been so for as long as one
  // lingers, or are more than are spared, the longest empty first. One which a document
  // has come to be of again is no longer among them. Within `making`.
  private def sweep(): Unit =
    val now: Long = java.lang.System.nanoTime

    val empty: scala.collection.mutable.ArrayBuffer[(Text, Long)] =
      scala.collection.mutable.ArrayBuffer()

    vacated.forEach: (key, since) =>
      if !Optional(homes.get(key)).lay(false)(_.size == 0) then vacated.remove(key)
      else empty += ((key.nn, since.nn.get))

    val ordered: scala.List[(Text, Long)] = empty.toList.sortBy(_(1))
    val excess: Int = ordered.length - Counsellor.spare

    ordered.zipWithIndex.foreach: (entry, index) =>
      if index < excess || now - entry(1) >= linger*1000000L then
        vacated.remove(entry(0))
        Optional(homes.remove(entry(0))).let(_.shut())

  // The workspaces which have a driver, or are about to: those with a typer which have not
  // given theirs up. The one used most recently is last.
  private def awake(): scala.List[Workspace] =
    val found: scala.collection.mutable.ArrayBuffer[Workspace] =
      scala.collection.mutable.ArrayBuffer()

    homes.values.nn.forEach: workspace =>
      if workspace.nn.typed && !workspace.nn.parked then found += workspace.nn

    found.toList.sortBy(_.used)

  private def park(workspace: Workspace): Unit =
    workspace.park()
    parkings.incrementAndGet().unit

  // Drivers are given up, by the workspaces used least recently, until the service is
  // within its means: one of which nothing has been asked for a while; any beyond the
  // number which may have one; and, if the heap is over its allowance, what `relieve` has
  // given back. The heap is held against the allowance after a collection, which is asked
  // for no more often than `settle`, and only when what the JVM's last collection left says
  // it is worth asking. Within `making`.
  private def husband(): Unit =
    val now: Long = java.lang.System.nanoTime
    val before: scala.List[Workspace] = awake()

    val rested: scala.List[Workspace] = before.filter: workspace =>
      workspace.idle && now - workspace.used >= means.idle*1000000L

    rested.foreach(park(_))
    val kept: scala.List[Workspace] = before.filterNot(rested.contains(_))
    val excess: Int = kept.length - means.live.max(1)
    kept.take(excess.max(0)).foreach(park(_))
    val left: scala.List[Workspace] = kept.drop(excess.max(0))
    val due: Boolean = settled.get == Long.MinValue || now - settled.get >= means.settle*1000000L

    if !left.isEmpty && due && means.heap(false) > means.allowance then
      settled.set(now)
      val held: Long = means.heap(true)
      if held > means.allowance then relieve(left, now, held - means.allowance)

  // The heap is over its allowance by `excess`, and something is done about it, what is
  // left being for the next time it is found so (doc/lsp.md §14.2). The drivers whose runs
  // have made most are made again, if they have made enough runs for that to give anything
  // back: as many of them as it takes to give back the excess, as what a run leaves is
  // reckoned (`Typing.residue`), since the heap is looked at no more often than `settle`
  // and many drivers can gain more in that time than one gives back. What their runs have
  // left goes with them, and their documents are typed again in the background. Otherwise
  // the workspace used least recently gives its driver up. The one used most recently keeps
  // its own whatever the heap is: there is then nothing left to give, which is counted and
  // said, no more often than every ten minutes, since it is a fault to be found.
  private def relieve(left: scala.List[Workspace], now: Long, excess: Long): Unit =
    val worn: scala.List[Workspace] =
      left.filter(_.runs >= means.wear.max(1L)).sortBy(-_.weight)

    if !worn.isEmpty then
      var back: Long = 0L

      worn.foreach: workspace =>
        if back < excess then
          back += workspace.weight*Typing.residue
          workspace.recycle()
          recyclings.incrementAndGet().unit
    else if left.length > 1 then
      park(left.head)
    else
      straits.incrementAndGet()

      if warned.get == Long.MinValue || now - warned.get >= 600000L*1000000L then
        warned.set(now)
        val megabyte: Long = 1024L*1024L

        val allowed: Text = (means.allowance/megabyte).toString.tt

        val said: Text =
          t"fever: the heap is over its allowance of $allowed MB with one workspace's driver " +
            t"left, which is kept"

        notice(t"warning", said).unit

  // A workspace which had given its driver up, and is making one again for what was just
  // asked of it or changed in it, is one more with a driver: another gives its up at once,
  // if that is one too many, and not when the heap is next looked at.
  private def roused(workspace: Workspace, rested: Boolean): Unit =
    if rested && !workspace.parked then making(husband())

  // A thread which sweeps while anything lingers, and ends when nothing does.
  private def watch(): Unit =
    val pause: Long = (linger.min(means.idle)/4).max(20L).min(30000L)

    val body: Runnable = () =>
      while sweeping.get do
        try Thread.sleep(pause) catch case _: InterruptedException => ()

        making:
          sweep()
          husband()
          if vacated.isEmpty && homes.isEmpty then sweeping.set(false)

    val thread: Thread = new Thread(body)
    thread.setDaemon(true)
    thread.setName("fever-sweeper")
    thread.start()

  // ── what the service's gauges are read from ──────────────────────────────────────────────

  // How many documents are open, and how many requests are unanswered; and the workspace, if
  // there is one, for its own.
  def open: Int = held.size
  def unanswered: Int = asked.size
  def parsing: Optional[Workspace] = workspace
  def configurations: Int = homes.size
  def configuration(key: Text): Optional[Workspace] = Optional(homes.get(key))
  def veils: Int = selves.size

  // How many workspaces have a driver or are about to; how many times one has given its up;
  // how many times one has made its own again for the heap; and how many times the heap was
  // over its allowance with none left to give.
  def drivers: Int = making(awake().length)
  def parked: Long = parkings.get
  def recycled: Long = recyclings.get
  def strained: Long = straits.get

  // ── a document which says what it is compiled with ───────────────────────────────────────

  // How much of a document's text is veiled, as the text says of itself, which is noted:
  // the beginning is kept as the editor has it, since the workspace has spaces for it.
  private def veil(document: Text, text: Text, said: Optional[Own]): Int =
    val veil: Int = said.lay(0)(_.veil).min(text.length).max(0)

    if veil <= 0 then selves.remove(document) else
      selves.put(document, Self(text.s.substring(0, veil).nn.tt, said.lay(Nil)(_.faults)))

    veil

  // What a text says of itself, if anything: nothing, if what reads it fails.
  private def says(path: Text, text: Text): Optional[Own] =
    try own(path, text) catch case _: Exception => Unset

  // A document which says its options is of the configuration they are, which no other
  // document is of: two scripts may each define what the other does. It has no sources but
  // itself, which is typed as the editor has it.
  private def settle(session: Text, path: Text, said: Own): Unit = said.options.let: options =>
    val module: Text = path.s.substring(path.s.lastIndexOf('/') + 1).nn.tt
    val separator: Text = java.io.File.pathSeparator.nn.tt

    val stamp: Text =
      val all: Text = t"$path\n${options.join(t"\n")}\n${said.classpath.join(separator)}"
      t"own ${Inquiry.digest(all)}"

    configured
      ( Counsel.Configured
          ( session, path, t"", module, t"", t"scala", release, options, said.classpath, Nil,
            Unset, true, stamp ) )

  // The edits of a change, made to a document in its workspace; false if they are not of the
  // text held. Those of a document with a veil which are all beyond it are made as they are,
  // and so are those of one with none which cannot have given it one. Otherwise what the
  // editor has is made again, of the veiled beginning and what the workspace holds, the
  // edits are made to that, and the workspace is given the one edit which makes its text the
  // new one, veiled as that now says.
  private def revise
    ( workspace: Workspace, session: Text, path: Text, version: Int, edits: List[Edit] )
  :   Boolean =

    val document: Text = name(session, path)
    val self: Optional[Self] = Optional(selves.get(document))
    val before: Optional[Text] = workspace.revision(document).let(_.text)

    val apart: Boolean =
      self.lay(!before.lay(false)(_.starts(t"#!")) && edits.all(_.start >= 2)): self =>
        edits.all(_.start > self.header.length)

    if apart then workspace.change(document, version, edits) else
      before.lay(false): held =>
        val whole: Text =
          self.lay(held): self => (self.header.s + held.s.substring(self.header.length).nn).tt

        Revision(whole, version - 1).revise(edits, version).lay(false): revision =>
          val said: Optional[Own] = says(path, revision.text)
          val shown: Text = Counsellor.veiled(revision.text, veil(document, revision.text, said))
          val edit: Edit = Counsellor.difference(held, shown)
          val fits: Boolean = workspace.change(document, version, List(edit))
          if fits then said.let(settle(session, path, _))
          fits

  // ── what it is told ──────────────────────────────────────────────────────────────────────

  override def opened(session: Text, path: Text, kind: Text, version: Int, text: Text): Unit =
    if kind == Counsellor.scala then ensure().let: workspace =>
      val document: Text = name(session, path)
      val said: Optional[Own] = says(path, text)

      // A document which is opened again, as one is whose text had parted from the editor's,
      // is of the workspace it was of, if that is still there: which is not to be shut for
      // empty while it is opened in it.
      making:
        val place: Optional[Text] =
          Optional(places.get(document)).let: key => if homes.containsKey(key) then key else Unset

        val subject: Held = Held(session, path, false, false, place)
        val shown: Text = Counsellor.veiled(text, veil(document, text, said))
        held.put(document, subject)

        home(subject).or(workspace).open
          ( document, shown, version, Counsellor.source(path), session )

      said.let(settle(session, path, _))
      await(document)

  // A document's configuration: it is of that configuration's workspace from now on, with
  // the text it has. One which is not ready is parsed with its options, and typed when it is
  // heard again, ready. Nothing is done for a document which is not open.
  override def configured(configuration: Counsel.Configured): Unit = making:
    val document: Text = name(configuration.session, configuration.path)

    val key: Text =
      if configuration.ready then configuration.stamp else t"${configuration.stamp} (unready)"

    Optional(held.get(document)).let: subject =>
      if subject.home.lay(true)(_ != key) then
        val before: Optional[Workspace] = home(subject)

        Optional(homes.get(key)).or(configure(configuration, key)).let: after =>
          before.let(_.revision(document)).let: revision =>
            before.let(_.close(document))
            held.put(document, subject.copy(clean = false, sound = false, home = key))
            places.put(document, key)

            after.open
              ( document, revision.text, revision.version, Counsellor.source(subject.path),
                subject.session )

            vacate(subject.home)
            husband()
            if !configuration.ready then caution(document)

  // Edits which are not of the text held mean Fever's copy has parted from the editor's, and
  // nothing true can be said of it: the document is let go, and the front asked to open it
  // again, which it does with the whole text as it then is.
  override def changed(session: Text, path: Text, version: Int, edits: List[pyrocosm.Edit])
  :   Unit =

    val document: Text = name(session, path)

    Optional(held.get(document)).let: subject =>
      home(subject).let: workspace =>
        val made: List[Edit] = edits.map: edit => Edit(edit.start, edit.end, edit.text)
        val rested: Boolean = workspace.parked
        val fits: Boolean = revise(workspace, session, path, version, made)
        roused(workspace, rested)
        if fits then caution(document)

        if !fits then
          selves.remove(document)
          held.remove(document)
          workspace.close(document)

          notice
            ( t"error",
              t"fever: the edits of version ${version.toString.tt} are not of the text held " +
                t"for $path, which is asked for again" )

          reopen(session, path).unit

  override def saved(session: Text, path: Text, version: Int, digest: Text): Unit =
    val document: Text = name(session, path)
    Optional(held.get(document)).let: subject => home(subject).let(_.save(document, version))

  override def closed(session: Text, path: Text): Unit =
    val document: Text = name(session, path)
    places.remove(document)

    selves.remove(document)

    Optional(held.remove(document)).let: subject =>
      home(subject).let(_.close(document))
      making(vacate(subject.home))

  // The front which regains a tool tells it of every document again (the master design,
  // §3.9), so nothing is kept for a link which is lost.
  override def parted(): Unit = shut()

  // ── what it is asked ─────────────────────────────────────────────────────────────────────

  override def ask(request: LspService.Request): Unit =
    val document: Text = name(request.session, request.path)
    val place: Optional[Workspace] = Optional(held.get(document)).lay(workspace)(home(_))

    place.lay(request.fail(LspService.unavailable, t"no document is open").unit): workspace =>
      val rested: Boolean = workspace.parked
      asked.put(request.id, request)

      workspace.ask(request.id, document, request.method, request.payload, request.ask.version).let:
        reason =>
          asked.remove(request.id)
          request.fail(reason).unit

      roused(workspace, rested)

  override def cancel(request: LspService.Request): Unit =
    asked.remove(request.id)
    workspace.let(_.withdraw(request.id))
    homes.values.nn.forEach(_.nn.withdraw(request.id))

  override def stop(): Unit =
    super.stop()
    shut()
