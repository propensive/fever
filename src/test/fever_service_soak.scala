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

import java.util.concurrent as juc

import soundness.*

import probates.cancelProbate
import pyrocosm.{Counsel, Counsels, Grade, Liaison}
import strategies.throwUnsafely
import threads.platformThreads

// A long trial of the service whole (doc/lsp.md §14.5): several editors, each with documents
// of a module of its own, over a link in memory to the service as the daemon runs it, where
// fewer workspaces may have a driver than there are. It is not of the suite, since it wants a
// module's sources and takes minutes:
//
//     java -Xmx4g -cp out/fever/test/assembly.dest/out.jar fever.serviceSoak \
//       <options> <classpath> <rounds> <source>...
//
// as `typerSoak` is given them. Sources of several directories are as many modules, and each
// editor has the one which is its turn's, with the first of its sources open; all are
// compiled against the one classpath. In each round one editor breaks a definition's name in one
// of its documents and mends it, waits for the typer to reach the mended text, and asks
// what the name is; so each editor's workspace is used in its turn, and gives its driver up
// when the others are. Now and then an editor closes its documents and opens them again. At
// the end every document is closed. `FEVER_SOAK_EDITORS` is how many editors there are, three
// if it is not given; `FEVER_SOAK_OPEN` how many of the sources each has open, two; and
// `FEVER_SOAK_LIVE` how many workspaces may have a driver, two. `FEVER_SOAK_ALLOWANCE` is an
// allowance for the heap, in megabytes, which is otherwise half of what the JVM may have.
// `FEVER_SOAK_BODIES`, if it is not nought, has each round edit within a body, where it
// otherwise edits a definition's name.
// `FEVER_SOAK_DETAIL`, if it is not nought, has it say what is said of each text.
//
// It says what the heap holds after a collection as it goes, how many drivers have been made
// and how many the collector has taken back, and how many threads there are. Its status is
// whether anything was not answered; whether the heap, while documents were open, came to
// hold much more than it did when each editor had had its turn; and whether, with every
// document closed, a driver is still held or a document or a request is still kept; and
// whether, with the link gone, a thread of Fever's is left.
//
// An `@main` method cannot declare what it uses, and this uses the threading givens: so the
// entry point is an object which does, as `runTests` is.
object serviceSoak uses soundness.threads:
  def main(arguments: scala.Array[String]): Unit =
    val out = java.lang.System.out.nn
    val stated: scala.List[String] = scala.Predef.wrapRefArray(arguments).toList

    def setting(name: String, otherwise: Int): Int =
      Optional(java.lang.System.getenv(name)).lay(otherwise)(Integer.parseInt(_))

    if stated.length < 4 then
      out.println("usage: fever.serviceSoak <options> <classpath> <rounds> <source>...")
      java.lang.System.exit(2)
    else
      val megabyte: Long = 1024L*1024L
      val rounds: Int = stated(2).toInt
      val editors: Int = setting("FEVER_SOAK_EDITORS", 3)
      val open: Int = setting("FEVER_SOAK_OPEN", 2)
      val live: Int = setting("FEVER_SOAK_LIVE", 2)
      val allowance: Int = setting("FEVER_SOAK_ALLOWANCE", 0)
      val bodies: Boolean = setting("FEVER_SOAK_BODIES", 0) != 0
      val detail: Boolean = setting("FEVER_SOAK_DETAIL", 0) != 0

      // The sources of each directory are a module of their own, in the order they are
      // given; an editor has the module which is its turn's, and the first of its sources
      // open.
      val modules: scala.List[List[Text]] =
        val named: scala.List[String] = stated.drop(3)
        def home(file: String): String = file.substring(0, file.lastIndexOf('/') + 1).nn

        named.map(home(_)).distinct.map: directory =>
          List.from(named.filter(home(_) == directory).map(_.tt))

      def sources(editor: Int): List[Text] = modules(editor%modules.length)
      def shown(editor: Int): List[Text] = List.from(sources(editor).stdlib.take(open))
      val classpath: Text = Soaking.read(stated(1)).trim.nn.tt
      val options: List[Text] = List.from(Soaking.words(Soaking.read(stated.head)).map(_.tt))
      val standing: List[Text] = options + List(t"-classpath", classpath)

      val read: scala.collection.immutable.Map[Text, Text] =
        modules.flatMap(_.stdlib.take(open)).map { file => file -> Soaking.read(file.s).tt }.toMap

      def texts(file: Text): Text = read.getOrElse(file, t"")
      val runtime: java.lang.Runtime = java.lang.Runtime.getRuntime.nn
      val threads = java.lang.management.ManagementFactory.getThreadMXBean.nn

      def heap(): Long =
        runtime.gc()
        (runtime.totalMemory - runtime.freeMemory)/megabyte

      // Where a definition's name begins in a text: the first there is, a little way in.
      def spot(text: Text): Int =
        val found: Int = text.s.indexOf("\n  def ", text.length/3)
        (if found < 0 then text.s.indexOf("def ") + 4 else found + 7).max(0)

      // A place within a body where a space may be written: after the first bracket of the
      // first line of a body which is on the lines after its definition's, for the first there
      // is from `place` which has one before anything is quoted; or `place`, if there is none.
      def body(text: Text, place: Int): Int =
        val found: Int = text.s.indexOf(" =\n    ", place)

        if found < 0 then place else
          val end: Int = text.s.indexOf('\n', found + 3)
          val line: String = text.s.substring(found + 3, if end < 0 then text.length else end).nn
          val bracket: Int = line.indexOf('(')
          val quote: Int = line.indexOf('"')

          if bracket < 0 || (quote >= 0 && quote < bracket) || line.contains("//")
          then body(text, found + 3)
          else found + 3 + bracket + 1

      // The documents in a body of which spaces are now written.
      val noted: scala.collection.mutable.HashSet[(Int, Text)] = scala.collection.mutable.HashSet()

      val before: Int = threads.getThreadCount
      val born: Long = Typing.made
      val taken: Long = Typing.reclaimed

      // With an allowance, the heap is held against it every two seconds, and a driver is
      // worth making again after eight runs.
      val means: Counsellor.Means =
        if allowance <= 0 then Counsellor.Means(live = live) else
          Counsellor.Means(live = live, allowance = allowance*megabyte, settle = 2000L, wear = 8L)

      val service: Counsellor =
        Counsellor(t"soak", List(t"fever", t"daemon"), standing, linger = 2000L, means = means)

      // How many runs have typed a body and spared the rest, in the workspaces there are.
      def brief(): Long =
        def runs(editor: Int): Long =
          service.configuration(t"soak-${editor.toString.tt}").lay(0L)(_.brief)

        (0 until editors).map(runs(_)).sum

      // How many trees the runs of the drivers there are have made.
      def weight(): Long =
        def trees(editor: Int): Long =
          service.configuration(t"soak-${editor.toString.tt}").lay(0L)(_.weight)

        (0 until editors).map(trees(_)).sum

      val heard: juc.LinkedBlockingQueue[Liaison.Parcel] = juc.LinkedBlockingQueue()
      var unanswered: Int = 0
      var refused: Int = 0
      var asked: Int = 0
      var baseline: Long = 0L
      var highest: Long = 0L

      supervise:
        val (near, far) = Liaison.pair()
        val conversing = async(service.converse(near))

        val reader: Thread = Thread(new Runnable:
          def run(): Unit =
            var reading: Boolean = true

            while reading do far.receive() match
              case parcel: Liaison.Parcel => heard.put(parcel)
              case _                      => reading = false)

        reader.setDaemon(true)
        reader.start()

        def say(message: Counsel, payload: Optional[Data] = Unset): Unit =
          far.post(message, payload).unit

        // What is heard until `wanted` says it has what it waits for, or two minutes pass.
        def await(wanted: Counsel => Boolean): Boolean =
          val limit: Long = java.lang.System.nanoTime + 120000L*1000000L
          var found: Boolean = false

          while !found && java.lang.System.nanoTime < limit do
            Optional(heard.poll(1L, juc.TimeUnit.SECONDS)).let: parcel =>
              // What the service has to say of a fault is not lost for being unasked for;
              // nor, if it is wanted, is what the parser and the typer say of a text.
              parcel.message match
                case Counsel.Notice(grade, said, _) =>
                  out.println(s"${grade.s}: ${said.s}")

                case Counsel.Publish(_, path, grade, version, _, _) if detail =>
                  parcel.payload.let(Counsels.findings(_)).let: slice =>
                    slice.findings.each: finding =>
                      val line: String = finding.message.s.linesIterator.next().trim.nn

                      out.println:
                        s"  ${grade.toString}, ${path.s.drop(path.s.lastIndexOf('/') + 1)} " +
                          s"${version.lay("-")(_.toString)} at ${finding.start.or(-1)}: $line"

                case _ =>
                  ()

              if wanted(parcel.message) then found = true

          found

        def typed(session: Text, file: Text, version: Int): Boolean = await:
          case Counsel.Level(`session`, `file`, Grade.Typer, reached) => reached >= version
          case _                                                      => false

        def session(editor: Int): Text = t"editor-${editor.toString.tt}"

        val versions: scala.collection.mutable.HashMap[(Int, Text), Int] =
          scala.collection.mutable.HashMap()

        def configured(editor: Int, file: Text): Counsel =
          Counsel.Configured
            ( session(editor), file, t"/soak", t"soak/${editor.toString.tt}", t"jvm", t"scala",
              t"soak", options, List(classpath), sources(editor), Unset, true,
              t"soak-${editor.toString.tt}" )

        // An editor opens its documents, and waits until each is typed: in whichever order
        // they are, since what is heard while waiting for one is not heard again.
        def begin(editor: Int): Unit =
          shown(editor).each: file =>
            versions((editor, file)) = 1
            noted -= ((editor, file))
            val opened: Counsel = Counsel.Opened(session(editor), file, t"scala", 1, Unset)
            say(opened, Counsels.payload(texts(file)))
            say(configured(editor, file))

          val wanted: scala.collection.mutable.HashSet[Text] =
            scala.collection.mutable.HashSet.from(shown(editor).stdlib)

          val name: Text = session(editor)

          val reached: Boolean = await:
            case Counsel.Level(`name`, file, Grade.Typer, _) =>
              wanted -= file
              wanted.isEmpty

            case _ =>
              false

          if !reached then
            unanswered += 1
            out.println(s"editor ${editor}: ${wanted.size} of its documents NOT TYPED when opened")

        // How long each round of each module took.
        val lasted: scala.Array[scala.collection.mutable.ArrayBuffer[Long]] =
          scala.Array.fill(modules.length)(scala.collection.mutable.ArrayBuffer[Long]())

        def end(editor: Int): Unit =
          shown(editor).each: file => say(Counsel.Closed(session(editor), file))

        def round(number: Int): Unit =
          val editor: Int = number%editors
          val mine: scala.List[Text] = shown(editor).stdlib
          val file: Text = mine((number/editors)%mine.length)
          val text: Text = texts(file)
          val place: Int = spot(text)
          val version: Int = versions((editor, file))
          val start: Long = java.lang.System.nanoTime

          // The name is broken, and mended: the text is then what it was. Or, if it is bodies
          // which are edited, two spaces are written within one, and in the document's next
          // round taken out, each by two edits: so that every round is one text typed, which
          // differs from the last within a body alone.
          if !bodies then
            val broken: pyrocosm.Edit = pyrocosm.Edit(place, place, t"q")
            val mended: pyrocosm.Edit = pyrocosm.Edit(place, place + 1, t"")
            say(Counsel.Changed(session(editor), file, version + 1, List(broken)))
            say(Counsel.Changed(session(editor), file, version + 2, List(mended)))
          else
            val within: Int = body(text, place)

            def edit(start: Int, end: Int, text: Text): pyrocosm.Edit =
              pyrocosm.Edit(start, end, text)

            val (first, second) =
              if noted.remove((editor, file))
              then (edit(within, within + 1, t""), edit(within, within + 1, t""))
              else
                noted += ((editor, file))
                (edit(within, within, t" "), edit(within, within, t" "))

            say(Counsel.Changed(session(editor), file, version + 1, List(first)))
            say(Counsel.Changed(session(editor), file, version + 2, List(second)))

          versions((editor, file)) = version + 2
          val reached: Boolean = typed(session(editor), file, version + 2)
          if !reached then unanswered += 1

          val id: Text = t"n ${number.toString.tt}"
          asked += 1

          say
            ( Counsel.Ask
                ( id, Workspace.hover, session(editor), file, version + 2, Unset, 50, Unset ),
              Counsels.payload(pyrocosm.Spot(place + 1)) )

          var reason: Text = t""

          val answered: Boolean = await:
            case Counsel.Answer(`id`, _, _, _, _) => true

            case Counsel.Failed(`id`, why, detail) =>
              reason = t"$why: $detail"
              true

            case _ =>
              false

          if !answered then unanswered += 1
          if !reason.s.isEmpty then refused += 1
          val took: Long = (java.lang.System.nanoTime - start)/1000000L
          lasted(editor%modules.length) += took

          if number%editors == editors - 1 || !reached || !answered || !reason.s.isEmpty then
            val held: Long = heap()
            if number == editors*2 - 1 then baseline = held
            if number >= editors*2 - 1 then highest = highest.max(held)

            out.println:
              s"round ${number + 1}: ${took} ms; heap ${held} MB; " +
                s"${Typing.made - born} drivers made, ${Typing.reclaimed - taken} taken back, " +
                s"${service.drivers} awake, ${service.parked} parkings, " +
                s"${service.recycled} made again, ${service.strained} strained; " +
                s"${brief()} brief runs; " +
                s"${weight()} trees; " +
                s"${threads.getThreadCount} threads" +
                (if !reached then "; NOT TYPED" else "") +
                (if !answered then "; NOT ANSWERED" else "") +
                (if reason.s.isEmpty then "" else s"; refused (${reason.s})")

          // Now and then an editor closes what it has open, and opens it again.
          if number%(editors*5) == editors*5 - 1 then
            end(editor)
            begin(editor)

        (0 until editors).foreach(begin(_))

        (0 until rounds).foreach(round(_))
        (0 until editors).foreach(end(_))

        // Every document is closed: each workspace lingers two seconds, and is shut.
        def settled: Boolean =
          runtime.gc()
          val held: Long = (Typing.made - born) - (Typing.reclaimed - taken)
          service.open == 0 && service.configurations == 0 && held == 0L

        var waits: Int = 0

        while !settled && waits < 60 do
          Thread.sleep(500L)
          waits += 1

        // What a round took, for each module there is more than one of.
        if modules.length > 1 then modules.indices.foreach: index =>
          val times: scala.List[Long] = lasted(index).toList.sorted
          val file: String = modules(index).stdlib.head.s
          val name: String = file.substring(file.lastIndexOf('/') + 1).nn

          if !times.isEmpty then out.println:
            s"${name}: ${times.length} rounds, ${times(times.length/2)} ms the median and " +
              s"${times.last} ms the longest"

        val after: Long = heap()
        val held: Long = (Typing.made - born) - (Typing.reclaimed - taken)
        val kept: Boolean = held > 0L || service.open > 0 || service.unanswered > 0

        out.println:
          s"closed: heap ${after} MB; ${held} drivers held; ${service.open} documents, " +
            s"${service.unanswered} requests and ${service.configurations} workspaces kept"

        out.println:
          s"${asked} asked, ${unanswered} not answered, ${refused} refused; the heap was " +
            s"${baseline} MB when each editor had had two turns, and ${highest} MB at the most"

        far.close()
        safely(conversing.await(10.0*Second))

        // With the link gone the service has nothing: no thread of Fever's is left.
        def own: scala.List[String] =
          val found: scala.collection.mutable.ArrayBuffer[String] =
            scala.collection.mutable.ArrayBuffer()

          Thread.getAllStackTraces.nn.keySet.nn.forEach: thread =>
            if thread.nn.isAlive && thread.nn.getName.nn.startsWith("fever") then
              found += thread.nn.getName.nn

          found.toList

        waits = 0

        while !own.isEmpty && waits < 20 do
          Thread.sleep(500L)
          waits += 1

        val left: scala.List[String] = own

        out.println:
          s"parted: ${threads.getThreadCount} threads, of ${before} before; of Fever's, " +
            (if left.isEmpty then "none" else left.mkString(", "))

        // The heap may hold half as much again as it did once every workspace had been used,
        // and what one driver may gain (`Typing.budget`, as `typerSoak` reckons it).
        val allowance: Long = baseline/2 + Typing.budget*Typing.residue*2L/megabyte
        val grown: Boolean = highest > baseline + allowance
        val threaded: Boolean = !left.isEmpty
        if grown then out.println(s"the heap grew by more than ${allowance} MB")
        if kept then out.println("something is kept which should have been let go")
        if threaded then out.println("threads are left which were not there before")
        if unanswered > 0 || grown || kept || threaded then java.lang.System.exit(1)
