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

import java.io as ji
import java.util.concurrent as juc

import soundness.*

import dysasymptotics.linearSize
import environments.javaBaseEnvironment
import errorDiagnostics.stackTracesDiagnostics
import probates.cancelProbate
import pyrocosm.{Counsel, Counsels, Counselway, Editors, Interest, Liaison}
import strategies.throwUnsafely
import threads.platformThreads
import workingDirectories.javaBaseWorkingDirectory

// What says what a document is compiled with, as Fury is to (the master design, §3.6): a
// tool which is asked for a document's configuration, and says the one it has for the file
// it knows, before it answers, and of any other file that it knows nothing.
private class Supplier(liaison: Liaison, known: Counsel.Configured):
  def register(): Unit =
    val saying: Interest =
      Interest(Counsels.configuration, t"primary", List(t"scala"), Nil, false, 100)

    liaison.post(Counsel.Register(t"fury", t"0.1.0", List(t"fury", t"daemon"), List(saying))).unit

  private val thread: Thread = Thread(new Runnable:
    def run(): Unit =
      var reading: Boolean = true

      while reading do liaison.receive() match
        case Liaison.Parcel(ask: Counsel.Ask, _, _) =>
          if ask.path != known.path then liaison.post(Counsel.Failed(ask.id, t"unknown", t"")).unit
          else
            liaison.post(known.copy(session = ask.session))
            liaison.post(Counsel.Answer(ask.id, ask.version, Unset, Unset)).unit

        case parcel: Liaison.Parcel =>
          ()

        case _ =>
          reading = false)

  thread.setDaemon(true)
  thread.start()

// What an editor is told unasked: each document's diagnostics, as they are published.
private class Shown() extends Lsp.Listener:
  private val reports: juc.LinkedBlockingQueue[(Optional[Int], List[Lsp.Diagnostic])] =
    juc.LinkedBlockingQueue()

  override def diagnostics(uri: Text, version: Optional[Int], found: List[Lsp.Diagnostic]): Unit =
    reports.put((version, found))

  // The next report which has something in it, or which has nothing, within a minute.
  def report(empty: Boolean): Optional[(Optional[Int], List[Lsp.Diagnostic])] =
    var found: Optional[(Optional[Int], List[Lsp.Diagnostic])] = Unset
    var waiting: Boolean = true
    val limit: Long = java.lang.System.currentTimeMillis + 60000L

    while waiting do
      val next: Optional[(Optional[Int], List[Lsp.Diagnostic])] =
        Optional(reports.poll(1L, juc.TimeUnit.SECONDS))

      next.let: report =>
        if report(1).nil == empty then
          found = report
          waiting = false

      if java.lang.System.currentTimeMillis > limit then waiting = false

    found

// The language server whole (doc/lsp.md §2; the master design, §3): an editor which is
// scripted, speaking LSP over a pair of pipes to the front of a hub in this JVM, which asks
// Fever's service over a link in memory. Nothing is scripted but the editor, and the
// configuration, which is Fury's to say and is said for it here.
object EditorTests extends Suite(m"Fever language server tests") uses soundness.threads:
  import AnalysisTests.options

  // Lines:                    0                 1 2               3                          4
  private val wrong: Text =
    t"package example\n\nobject Typed:\n  def number: Int = \"no\"\n  val twice = number + number\n"

  // A script, which says in its header what it is compiled with.
  // Lines:                     0                     1               2   3
  private val scripted: Text =
    t"#!/usr/bin/env fever\nlanguage scala\n##\ndef number: Int = \"no\"\n" +
      t"val twice = number + number\n"

  private def eventually(condition: => Boolean): Boolean =
    var waits: Int = 0

    while !condition && waits < 200 do
      Thread.sleep(25L)
      waits += 1

    condition

  private def names(symbols: List[Lsp.DocumentSymbol]): List[Text] =
    symbols.bind: symbol => symbol.name :: names(symbol.children.or(Nil))

  private def range(line: Int, start: Int, end: Int): Lsp.Range =
    Lsp.Range(Lsp.Position(line, start), Lsp.Position(line, end))

  // What an editor was seen to be told.
  private case class Seen
    ( able:     (Optional[Boolean], Boolean, Optional[Boolean], Boolean),
      outline:  List[Text],
      folds:    Int,
      tokens:   (Boolean, Int),
      faults:   Optional[(Optional[Int], List[(Lsp.Range, Optional[Text], Boolean)])],
      hover:    Optional[(Boolean, Optional[Lsp.Range])],
      defined:  List[Lsp.Location],
      hints:    List[(Int, Int, Text)],
      offered:  Boolean,
      mended:   Optional[(Optional[Int], Int)],
      later:    Optional[Optional[Lsp.Range]],
      script:   Owned,
      left:     (Int, Int) )

  // What an editor was seen to be told of a script: its outline; the line of its first token;
  // the typer's faults, and the hover of a name, before a flag was written in its header and
  // after.
  private case class Owned
    ( outline: List[Text],
      first:   Int,
      veils:   Int,
      faults:  Optional[List[Lsp.Range]],
      hover:   Optional[Optional[Lsp.Range]],
      defined: List[(Boolean, Lsp.Range)],
      lowered: Optional[List[Lsp.Range]],
      lower:   Optional[Optional[Lsp.Range]],
      headed:  Optional[Lsp.Range] )

  def run(): Unit =
    suite(m"An editor, the front and Fever"):
      val seen: Seen = supervise:
        val scratch: java.nio.file.Path = java.nio.file.Files.createTempDirectory("fever-editor").nn
        val beneath: java.nio.file.Path = scratch.resolve("run").nn
        val runtime: Text = java.nio.file.Files.createDirectories(beneath).nn.toString.tt
        val file: java.nio.file.Path = scratch.resolve("example.Typed.scala").nn
        java.nio.file.Files.writeString(file, wrong.s)
        val uri: Text = file.toUri.nn.toString.tt
        val path: Text = pyrocosm.Front.path(uri)

        given Environment = name =>
          if name == t"XDG_RUNTIME_DIR" then runtime
          else Optional(java.lang.System.getenv(name.s)).let(_.tt)

        val port: Int = Port[Tcp]().number

        val hub: pyrocosm.Hub =
          pyrocosm.Swarm.hub(t"0.1.0", Nil, port).or(panic(m"another process is the hub"))

        val naming: () => Text = () => t"otter"
        val front: pyrocosm.Front = pyrocosm.Front(naming)
        val counsels: Counselway = Counselway(hub, front.hearing)
        front.attach(counsels)

        val service: Counsellor =
          Counsellor(t"1.2.3", List(t"fever", t"daemon"), options, own = Script.own)

        val scriptFile: java.nio.file.Path = scratch.resolve("number").nn
        java.nio.file.Files.writeString(scriptFile, scripted.s)
        val script: Text = scriptFile.toUri.nn.toString.tt
        val (near, far) = Liaison.pair()
        val conversing = async(service.converse(near))
        async(counsels.attend(far))
        eventually(counsels.registration(t"fever").present)

        val toServer: ji.PipedOutputStream = ji.PipedOutputStream()
        val serverIn: ji.PipedInputStream = ji.PipedInputStream(toServer, 65536)
        val toClient: ji.PipedOutputStream = ji.PipedOutputStream()
        val clientIn: ji.PipedInputStream = ji.PipedInputStream(toClient, 65536)
        val attending = async(Editors.attend(front, serverIn, toClient, t"0.1.0"))
        val shown: Shown = Shown()
        given Lsp.Listener = shown

        // What Fury is to say of the document, once it is asked: its module's options and
        // classpath, and that they are ready.
        val configured: Counsel.Configured =
          Counsel.Configured
            ( t"otter", path, scratch.toString.tt, t"example/core", t"jvm", t"scala", t"3.11.0",
              List.from(options.stdlib.drop(2)), List(AnalysisTests.library), Nil, Unset, true,
              t"stamp-1" )

        val seen: Seen = Lsp.Server.streams(clientIn, toServer).session: connection ?=>
          val initial: Lsp.ServerCapabilities = connection.initialize().capabilities

          val able: (Optional[Boolean], Boolean, Optional[Boolean], Boolean) =
            ( initial.hoverProvider, initial.completionProvider.present,
              initial.inlayHintProvider, initial.semanticTokensProvider.present )

          connection.initialized()
          connection.open(uri, t"scala", wrong)

          // From the parser, which needs no configuration.
          val outline: List[Text] = names(connection.symbols(uri))
          val folds: Int = connection.foldingRanges(uri).stdlib.length
          val tokens: Lsp.SemanticTokens = connection.semanticTokens(uri)
          val toned: (Boolean, Int) = (!tokens.data.nil, tokens.data.stdlib.length%5)

          // From the typer, once the document's configuration is heard: whatever says
          // configurations registers, is asked by the front for the open document's, and
          // what it says is given to Fever.
          val (theirs, ours) = Liaison.pair()
          val supplier: Supplier = Supplier(theirs, configured)
          async(counsels.attend(ours))
          supplier.register()

          val faults: Optional[(Optional[Int], List[(Lsp.Range, Optional[Text], Boolean)])] =
            shown.report(false).let: (version, reports) =>
              val found: List[(Lsp.Range, Optional[Text], Boolean)] = reports.map: report =>
                (report.range, report.source, report.severity == Lsp.DiagnosticSeverity.Error)

              (version, found)

          val hover: Optional[(Boolean, Optional[Lsp.Range])] =
            connection.hover(uri, Lsp.Position(4, 15)).let: hover =>
              (hover.contents.value.contains(t"def number: Int"), hover.range)

          val defined: List[Lsp.Location] = connection.definition(uri, Lsp.Position(4, 15))

          val hints: List[(Int, Int, Text)] =
            connection.inlayHints(uri, Lsp.Range(Lsp.Position(0, 0), Lsp.Position(5, 0))).map:
              hint => (hint.position.line, hint.position.character, hint.label)

          val offered: Boolean =
            connection.complete(uri, Lsp.Position(4, 17)).items.exists(_.label == t"number")

          // The fault is mended, and the typer has nothing more to say of the document. What
          // was asked before the change is asked again of the text after it.
          val mend: Lsp.TextDocumentContentChangeEvent =
            Lsp.TextDocumentContentChangeEvent(range(3, 20, 24), t"1")

          connection.edit(uri, 2, List(mend))

          val mended: Optional[(Optional[Int], Int)] =
            shown.report(true).let: (version, reports) => (version, reports.stdlib.length)

          val later: Optional[Optional[Lsp.Range]] =
            connection.hover(uri, Lsp.Position(4, 15)).let(_.range)

          connection.close(uri)

          // A script says what it is compiled with, so nobody says it for it. The typer's
          // faults of a version are awaited, since what is shown of the one before may come
          // again as each level's slice does.
          def amiss(version: Int): Optional[List[Lsp.Range]] =
            var found: Optional[List[Lsp.Range]] = Unset
            var tries: Int = 0

            while found.absent && tries < 3 do
              shown.report(false).let: (reported, reports) =>
                if reported == version then found = reports.map(_.range)

              tries += 1

            found

          connection.open(script, t"scala", scripted)
          val titles: List[Text] = names(connection.symbols(script))
          val first: Int = connection.semanticTokens(script).data.stdlib.headOption.getOrElse(-1)
          val veils: Int = service.veils
          val faulty: Optional[List[Lsp.Range]] = amiss(1)

          val named: Optional[Optional[Lsp.Range]] =
            connection.hover(script, Lsp.Position(4, 13)).let(_.range)

          val found: List[(Boolean, Lsp.Range)] =
            connection.definition(script, Lsp.Position(4, 13)).map: site =>
              (site.uri == script, site.range)

          // A flag is written in its header: it is of another configuration, and every line
          // of its source is one lower.
          val flag: Lsp.TextDocumentContentChangeEvent =
            Lsp.TextDocumentContentChangeEvent(range(1, 14, 14), t"\n  flag -deprecation")

          connection.edit(script, 2, List(flag))
          val lowered: Optional[List[Lsp.Range]] = amiss(2)

          val lower: Optional[Optional[Lsp.Range]] =
            connection.hover(script, Lsp.Position(5, 13)).let(_.range)

          // A key its header may not have is written there: what is amiss with the header
          // is shown at its line, among the faults of the source.
          val key: Lsp.TextDocumentContentChangeEvent =
            Lsp.TextDocumentContentChangeEvent(range(2, 19, 19), t"\ncolour blue")

          connection.edit(script, 3, List(key))

          val headed: Optional[Lsp.Range] =
            var found: Optional[Lsp.Range] = Unset
            var tries: Int = 0

            while found.absent && tries < 4 do
              shown.report(false).let: (reported, reports) =>
                if reported == 3 then
                  found = reports.map(_.range).stdlib.find(_.start.line == 3).getOrElse(Unset)

              tries += 1

            found

          connection.close(script)

          val owned: Owned =
            Owned(titles, first, veils, faulty, named, found, lowered, lower, headed)

          connection.shutdown()
          connection.exit()
          safely(attending.await(5.0*Second))

          Seen
            ( able, outline, folds, toned, faults, hover, defined, hints, offered, mended, later,
              owned, (front.attended, service.open) )

        service.stop()
        near.close()
        safely(conversing.await(5.0*Second))

        // The hub is this block's, and ends with it: only Pyrocosm may stop one.
        counsels.stop()
        seen

      test(m"an editor is told that Fever answers what it has registered for"):
        seen.able

      . assert(_ == (true, true, true, true))

      test(m"the parser's answers need no configuration"):
        (seen.outline, seen.folds > 0, seen.tokens)

      . assert(_ == (List(t"example", t"Typed", t"number", t"twice"), true, (true, 0)))

      test(m"the typer's diagnostics are shown once the configuration is heard"):
        seen.faults

      . assert(_ == (1, List((range(3, 20, 24), t"fever", true))))

      test(m"a hover is the typer's, of the name at the position"):
        seen.hover

      . assert(_ == (true, range(4, 14, 20)))

      test(m"a definition is found in the document"):
        seen.defined.map(_.range)

      . assert(_ == List(range(3, 6, 12)))

      test(m"a type which is not written is shown after its name"):
        seen.hints

      . assert(_.has((4, 11, t": Int")))

      test(m"what may be written is offered"):
        seen.offered

      . assert(_ == true)

      test(m"a change reaches Fever, whose diagnostics for the new text are shown"):
        (seen.mended, seen.later)

      . assert(_ == ((2, 0), range(4, 14, 20)))

      test(m"a script's header is veiled: its outline and its tokens are of its source alone"):
        (seen.script.outline, seen.script.first, seen.script.veils)

      . assert(_ == (List(t"number", t"twice"), 3, 1))

      test(m"a script is typed with what its header says, which nobody else need say"):
        (seen.script.faults, seen.script.hover, seen.script.defined)

      . assert(_ == (List(range(3, 18, 22)), range(4, 12, 18), List((true, range(3, 4, 10)))))

      test(m"a script whose header is changed is typed again, with what it then says"):
        (seen.script.lowered, seen.script.lower)

      . assert(_ == (List(range(4, 18, 22)), range(5, 12, 18)))

      test(m"what is amiss with a script's header is shown where it is written"):
        seen.script.headed

      . assert(_ == range(3, 0, 6))

      test(m"an editor which leaves closes its documents to Fever"):
        seen.left

      . assert(_ == (0, 0))
