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

import dysasymptotics.linearSize
import probates.cancelProbate
import pyrocosm.{Counsel, Counsels, Grade, Gravity, Liaison}
import strategies.throwUnsafely
import threads.platformThreads

// The front, scripted: the far end of a link in memory, with what it hears kept in the order
// it was said. An end which is not read hears nothing, and is given up for silent.
private class Front(liaison: Liaison):
  private val queue: juc.LinkedBlockingQueue[Liaison.Parcel] = juc.LinkedBlockingQueue()

  private val thread: Thread = Thread(new Runnable:
    def run(): Unit =
      var reading: Boolean = true

      while reading do liaison.receive() match
        case parcel: Liaison.Parcel => queue.put(parcel)
        case _                      => reading = false)

  thread.setDaemon(true)
  thread.start()

  // The next thing heard, within twenty seconds.
  def next(): Optional[Liaison.Parcel] = Optional(queue.poll(20L, juc.TimeUnit.SECONDS))
  def message(): Optional[Counsel] = next().let(_.message)

  // Whether nothing more is heard for a fifth of a second.
  def quiet(): Boolean = queue.poll(200L, juc.TimeUnit.MILLISECONDS) == null

  def say(message: Counsel, payload: Optional[Data] = Unset): Unit =
    liaison.post(message, payload).unit

  def close(): Unit = liaison.close()

// Fever's part in the language server (doc/lsp.md §2, §8): what the analysis answers in, a
// workspace of it, and the service against a front which is scripted, over a link in memory.
object ServiceTests extends Suite(m"Fever service tests") uses soundness.threads:
  import AnalysisTests.{options, rich, sound}

  private val path: Text = t"/work/example/src/core/example.Greeter.scala"
  private val symbols: Text = t"textDocument/documentSymbol"
  private val folds: Text = t"textDocument/foldingRange"
  private val selections: Text = t"textDocument/selectionRange"

  // A text the parser has two things to say of, and where it says them.
  private val broken: Text = t"object Broken:\n  val = 3\n"
  private val fault: Int = broken.s.indexOf("= 3")

  private val faults: List[(Gravity, Optional[Int], Boolean)] =
    List((Gravity.Error, fault, true), (Gravity.Error, fault, true))

  // The names an outline of each sample has, in its order.
  private val names: List[Text] =
    List
      ( t"example.inner", t"Greeter", t"greeting", t"count", t"left", t"right", t"hail", t"greet",
        t"Shape", t"Area", t"area", t"Colour", t"Red", t"Green", t"Custom", t"Holder",
        t"ordering", t"extension (value: Int)", t"twice", t"choose" )

  private val plain: List[Text] =
    List(t"example", t"Greeter", t"greeting", t"greet", t"Holder", t"both")

  private val kinds: List[pyrocosm.Folding] =
    List(pyrocosm.Folding.Imports, pyrocosm.Folding.Comment, pyrocosm.Folding.Region)

  // The two faults again, as they are when the faulty text is put after another.
  private val twice: List[(Gravity, Boolean)] = List((Gravity.Error, true), (Gravity.Error, true))

  // What is seen of a document whose text has parted from the editor's: a notice, the
  // asking for it again, a request refused, and one document still held.
  private val estranged: (Boolean, Optional[Counsel], Optional[Counsel], Int) =
    (true, Counsel.Reopen(t"stoat", path), Counsel.Failed(t"8", t"unavailable", t""), 1)

  private val within: Int = rich.s.indexOf("greeting")
  private val whole: pyrocosm.Extent = pyrocosm.Extent(0, rich.length)

  private def parse(text: Text): Parsed =
    Parsing(options).or(panic(m"the compiler refused the options")).parse(path, Revision(text, 1))

  private def named(payload: Optional[Data]): List[Text] =
    payload.let(Counsels.symbols(_)).lay(Nil)(_.symbols.map(_.name))

  // Each finding of a slice: how grave, where it starts, and whether it has a code.
  private def found(payload: Optional[Data]): List[(Gravity, Optional[Int], Boolean)] =
    payload.let(Counsels.findings(_)).lay(Nil): slice =>
      slice.findings.map: finding => (finding.gravity, finding.start, finding.code.present)

  private def eventually(condition: => Boolean): Boolean =
    var waits: Int = 0

    while !condition && waits < 200 do
      Thread.sleep(25L)
      waits += 1

    condition

  // What a workspace says, written down in order; and the next of it, waited for.
  private class Recording() extends Workspace.Outlet:
    val events: juc.LinkedBlockingQueue[(Text, Optional[Data])] = juc.LinkedBlockingQueue()

    def reached(document: Text, version: Int, count: Int, findings: Data): Unit =
      events.put((t"reached $document ${version.toString.tt} ${count.toString.tt}", findings))

    def answered(request: Text, version: Int, payload: Data): Unit =
      events.put((t"answered $request ${version.toString.tt}", payload))

    def failed(request: Text, reason: Text, detail: Text): Unit =
      events.put((t"failed $request $reason", Unset))

    def next(): (Text, Optional[Data]) =
      Optional(events.poll(20L, juc.TimeUnit.SECONDS)).or((t"nothing in twenty seconds", Unset))

  // What a workspace was seen to do.
  private case class Worked
    ( opened:    Text,
      symbols:   (Text, List[Text]),
      folds:     (Text, Int),
      chain:     (Text, Optional[pyrocosm.Extent], Boolean),
      stale:     Text,
      refused:   (Optional[Text], Optional[Text]),
      faulty:    (Text, List[(Gravity, Optional[Int], Boolean)]),
      closed:    (Int, Int),
      shut:      (Boolean, Int) )

  // What the service was seen to do.
  private case class Served
    ( registered: (Optional[Text], List[(Text, Text)]),
      early:      Optional[Counsel],
      first:      List[Optional[Counsel]],
      symbols:    (Optional[Counsel], List[Text]),
      folds:      (Optional[Counsel], Boolean),
      chain:      (Optional[Counsel], Optional[pyrocosm.Extent]),
      stale:      Optional[Counsel],
      unknown:    Optional[Counsel],
      spaced:     (Optional[Counsel], Boolean),
      faulty:     (List[Optional[Counsel]], List[(Gravity, Boolean)]),
      masked:     (List[Text], Int),
      mended:     (List[Optional[Counsel]], Int),
      other:      (Optional[Counsel], List[Text], List[Text]),
      foreign:    (Boolean, Int),
      parted:     (Boolean, Optional[Counsel], Optional[Counsel], Int),
      regained:   (Optional[Counsel], List[Text]),
      closed:     (Int, Int),
      ended:      (Boolean, Boolean, Int, Int) )

  // What the service was seen to do with edits made faster than they can be parsed.
  private case class Hurried
    ( answered: Int,
      ordered:  (Boolean, Boolean),
      last:     Optional[Int],
      spared:   Boolean,
      left:     (Int, Int, Int, Int) )

  private def ask(id: Text, method: Text, session: Text = t"otter", version: Int = 1): Counsel =
    Counsel.Ask(id, method, session, path, version, Unset, 50, Unset)

  private def level(version: Int, session: Text = t"otter"): Counsel =
    Counsel.Level(session, path, Grade.Parse, version)

  // A message without the length of its payload, which is the link's to say.
  private def bare(message: Optional[Counsel]): Optional[Counsel] =
    message.let(Counsels.sized(_, Unset))

  private def published(version: Int, session: Text = t"otter"): Counsel =
    Counsel.Publish(session, path, Grade.Parse, version, Unset, Unset)

  def run(): Unit =
    suite(m"Payloads"):
      val parsed: Parsed = parse(rich)

      test(m"an outline's symbols are read as the vocabulary's, in their order"):
        named(Payloads.symbols(parsed.outline))

      . assert(_ == names)

      test(m"a symbol has its sort, its parent, its address and its extents"):
        Counsels.symbols(Payloads.symbols(parsed.outline)).let(_.symbols.stdlib(6)).let: hail =>
          ( hail.sort, hail.parent, hail.key, hail.deprecated,
            rich.s.substring(hail.nameStart, hail.nameEnd).nn.tt )

      . assert(_ == (pyrocosm.Sort.Def, 1, t"example.inner.Greeter.hail", true, t"hail"))

      test(m"an outline's folds are read as the vocabulary's"):
        Counsels.folds(Payloads.folds(parsed.outline)).lay(Nil): folds =>
          folds.folds.map(_.sort).stdlib.distinct.to(List)

      . assert(_ == kinds)

      test(m"a query of offsets is read, and a chain of extents written"):
        val query: Data = Counsels.payload(pyrocosm.Offsets(List(3, 5)))
        val chains: Data = Payloads.chains(List(List(Extent(3, 4), Extent(0, 9)), Nil))
        (Payloads.offsets(query), Counsels.chains(chains).let(_.chains.map(_.extents)))

      . assert(_ == (List(3, 5), List(List(pyrocosm.Extent(3, 4), pyrocosm.Extent(0, 9)), Nil)))

      test(m"what is no query of offsets is not read as one"):
        Payloads.offsets(Payloads.symbols(parsed.outline))

      . assert(_ == Unset)

      test(m"what the parser said is a finding, where it said it, with the compiler's number"):
        found(Payloads.findings(parse(broken).remarks))

      . assert(_ == faults)

      test(m"the compiler's number is written as the compiler writes it"):
        (Payloads.code(40), Payloads.code(7), Payloads.code(1234), Payloads.code(-1))

      . assert(_ == (t"E040", t"E007", t"E1234", Unset))

    suite(m"A workspace"):
      val worked: Worked =
        val outlet: Recording = Recording()

        val workspace: Workspace =
          Workspace(t"parser", options, 8, outlet).or(panic(m"the compiler refused the options"))

        workspace.open(t"one", rich, 1)
        val opened: Text = outlet.next()(0)
        workspace.ask(t"1", t"one", symbols, Unset, Unset)
        val outline = outlet.next()
        workspace.ask(t"2", t"one", folds, Unset, 1)
        val folded = outlet.next()
        val query: Data = Counsels.payload(pyrocosm.Offsets(List(within)))
        workspace.ask(t"3", t"one", selections, query, 1)
        val chained = outlet.next()
        val chain = chained(1).let(Counsels.chains(_)).lay(Nil)(_.chains.stdlib.head.extents)
        workspace.ask(t"4", t"one", selections, query, 7)
        val stale: Text = outlet.next()(0)

        val refused: (Optional[Text], Optional[Text]) =
          ( workspace.ask(t"5", t"one", t"textDocument/references", Unset, Unset),
            workspace.ask(t"6", t"two", symbols, Unset, Unset) )

        workspace.open(t"two", broken, 4)
        val faulty = outlet.next()

        workspace.close(t"two")
        val closed: (Int, Int) = (workspace.size, workspace.awaited)
        workspace.shut()

        Worked
          ( opened, (outline(0), named(outline(1))),
            (folded(0), folded(1).let(Counsels.folds(_)).lay(0)(_.folds.stdlib.length)),
            ( chained(0), chain.stdlib.lastOption.getOrElse(Unset),
              chain.stdlib.head.start <= within ),
            stale, refused, (faulty(0), found(faulty(1))), closed,
            (eventually(!workspace.alive), workspace.size) )

      test(m"a document which is opened reaches the parse level, with nothing said of it"):
        worked.opened

      . assert(_ == t"reached one 1 0")

      test(m"its symbols are answered, of the version parsed"):
        worked.symbols

      . assert(_ == (t"answered 1 1", names))

      test(m"its folds are answered"):
        worked.folds(0)

      . assert(_ == t"answered 2 1")

      test(m"the extents about an offset are answered, the innermost first, the whole text last"):
        worked.chain

      . assert(_ == (t"answered 3 1", whole, true))

      test(m"offsets of a version which is not the one parsed are not guessed at"):
        worked.stale

      . assert(_ == t"failed 4 stale")

      test(m"a method no parse answers, and a document which is not open, are refused"):
        worked.refused

      . assert(_ == (t"unknown", t"unavailable"))

      test(m"what the parser says of a text is its slice, when its level is reached"):
        worked.faulty

      . assert(_ == (t"reached two 4 2", faults))

      test(m"a document which is closed is not held, and nothing waits on it"):
        worked.closed

      . assert(_ == (1, 0))

      test(m"a workspace which is shut has no thread and no document"):
        worked.shut

      . assert(_ == (true, 0))

    suite(m"A document whose types are not checked"):
      // What is said in the typer's place of a document: how grave it is, and where.
      def cautioned(front: Front): Optional[(pyrocosm.Gravity, Optional[Int], Optional[Int])] =
        front.next().let: parcel =>
          parcel.message match
            case Counsel.Publish(_, _, Grade.Typer, _, _, _) =>
              parcel.payload.let(Counsels.findings(_)).let(_.findings).let:
                case finding :: Nil => (finding.gravity, finding.start, finding.end)
                case _              => Unset

            case _ =>
              cautioned(front)

      val lone: Text = t"// Nothing builds this\npackage example\n\nobject Lone\n"

      val said = supervise:
        val service: Counsellor =
          Counsellor(t"1.2.3", List(t"fever", t"daemon"), options, grace = 0L)

        val (near, far) = Liaison.pair()
        val front: Front = Front(far)
        val conversing = async(service.converse(near))
        front.message()
        front.say(Counsel.Opened(t"otter", path, t"scala", 1, Unset), Counsels.payload(lone))
        val alone = cautioned(front)

        front.say
          ( Counsel.Configured
              ( t"otter", path, t"/example/build.tel", t"example/core", t"jvm", t"scala",
                t"1.2.3", options, Nil, Nil, Unset, false, t"stamp-1" ) )

        val waiting = cautioned(front)
        front.close()
        conversing.await()
        (alone, waiting)

      test(m"one which nothing configures is warned of, on the line of its package"):
        said(0)

      . assert(_ == (pyrocosm.Gravity.Warning, 23, 38))

      test(m"one whose module is not yet built against is said to be, as something to know"):
        said(1)

      . assert(_ == (pyrocosm.Gravity.Information, 23, 38))

      test(m"a text with no package is spoken of on its first line"):
        Counsellor.heading(t"object Lone\n\nobject Other\n")

      . assert(_ == (0, 11))

    suite(m"The service"):
      val served: Served = supervise:
        val service: Counsellor = Counsellor(t"1.2.3", List(t"fever", t"daemon"), options)
        val (near, far) = Liaison.pair()
        val front: Front = Front(far)
        val conversing = async(service.converse(near))

        val greeting: Optional[Counsel] = front.message()

        val tool: Optional[Text] = greeting.let:
          case Counsel.Register(tool, _, _, _) => tool
          case _                               => Unset

        val interests: List[pyrocosm.Interest] = greeting.lay(Nil):
          case Counsel.Register(_, _, _, interests) => interests
          case _                                    => Nil

        val roles: List[(Text, Text)] =
          interests.map: interest => (interest.method, interest.role)

        val registered: (Optional[Text], List[(Text, Text)]) = (tool, roles)

        front.say(ask(t"0", symbols))
        val early: Optional[Counsel] = front.message()

        // A document is opened: its slice, which has nothing in it, and then its level.
        front.say(Counsel.Opened(t"otter", path, t"scala", 1, Unset), Counsels.payload(rich))
        val first: List[Optional[Counsel]] = List(bare(front.message()), front.message())

        front.say(ask(t"1", symbols, version = 4))
        val outline: Optional[Liaison.Parcel] = front.next()
        front.say(ask(t"2", folds))
        val folded: Optional[Liaison.Parcel] = front.next()
        val query: Data = Counsels.payload(pyrocosm.Offsets(List(within)))
        front.say(ask(t"3", selections), query)
        val chained: Optional[Liaison.Parcel] = front.next()
        front.say(ask(t"4", selections, version = 7), query)
        val stale: Optional[Counsel] = front.message()
        front.say(ask(t"5", t"textDocument/references"))
        val unknown: Optional[Counsel] = front.message()

        // A space within a comment cannot change the tree: the level alone is said again.
        val comment: Int = rich.s.indexOf("// one") + 3
        front.say(Counsel.Changed(t"otter", path, 2, List(pyrocosm.Edit(comment, comment, t" "))))
        val spaced: Optional[Counsel] = front.message()
        val carried: Boolean = service.parsing.lay(false)(_.carries == 1L)

        // A text the parser faults, and then the text mended: a slice each time.
        val end: Int = rich.length + 1
        front.say(Counsel.Changed(t"otter", path, 3, List(pyrocosm.Edit(end, end, t"val = 3\n"))))
        val faultyPublish: Optional[Liaison.Parcel] = front.next()
        val faultyLevel: Optional[Counsel] = front.message()

        val said: List[(Gravity, Boolean)] =
          found(faultyPublish.let(_.payload)).map: (gravity, start, _) =>
            (gravity, start.or(0) >= end)

        // What does not parse is masked, and the symbols are those of everything else.
        front.say(ask(t"m", symbols))
        val veiled: List[Text] = named(front.next().let(_.payload))
        val masks: Int = service.parsing.lay(-1)(_.masked)

        front.say(Counsel.Changed(t"otter", path, 4, List(pyrocosm.Edit(end, end + 8, t""))))
        val mendedPublish: Optional[Liaison.Parcel] = front.next()
        val mendedLevel: Optional[Counsel] = front.message()

        val remaining: Int =
          mendedPublish.let(_.payload).let(Counsels.findings(_)).lay(-1)(_.findings.stdlib.length)

        // Another editor has the same file open, with another text.
        front.say(Counsel.Opened(t"stoat", path, t"scala", 1, Unset), Counsels.payload(sound))
        front.next()
        val stoat: Optional[Counsel] = front.message()
        front.say(ask(t"6", symbols, t"stoat"))
        val stoats: List[Text] = named(front.next().let(_.payload))
        front.say(ask(t"7", symbols))
        val otters: List[Text] = named(front.next().let(_.payload))

        // A document of a kind Fever is not for is not held.
        val build: Counsel = Counsel.Opened(t"otter", t"/work/build.tel", t"tel", 1, Unset)
        front.say(build, Counsels.payload(t"a"))
        val foreign: (Boolean, Int) = (front.quiet(), service.open)

        // Edits which are not of the text held: the front is told, and the document is unknown.
        front.say(Counsel.Changed(t"stoat", path, 2, List(pyrocosm.Edit(90000, 90001, t""))))

        val noticed: Boolean = front.message() match
          case Counsel.Notice(importance, _, _) => importance == t"error"
          case _                                => false

        val reopen: Optional[Counsel] = front.message()
        front.say(ask(t"8", symbols, t"stoat"))
        val lost: Optional[Counsel] = front.message()

        val parted: (Boolean, Optional[Counsel], Optional[Counsel], Int) =
          (noticed, reopen, lost, service.open)

        // The front opens it again, with the whole text, and it is known as before.
        front.say(Counsel.Opened(t"stoat", path, t"scala", 3, Unset), Counsels.payload(sound))
        front.next()
        val again: Optional[Counsel] = front.message()
        front.say(ask(t"9", symbols, t"stoat"))
        val regained: (Optional[Counsel], List[Text]) = (again, named(front.next().let(_.payload)))
        front.say(Counsel.Closed(t"stoat", path))

        front.say(Counsel.Closed(t"otter", path))
        eventually(service.open == 0)
        val closed: (Int, Int) = (service.open, service.unanswered)

        // The link is lost: the workspace goes with it, and its thread.
        val workspace: Optional[Workspace] = service.parsing
        front.close()
        conversing.await()
        val idle: Boolean = workspace.lay(false): workspace => eventually(!workspace.alive)

        val outermost: Optional[pyrocosm.Extent] =
          chained.let(_.payload).let(Counsels.chains(_)).let(_.chains.stdlib.head.extents.last)

        Served
          ( registered, early, first, (bare(outline.let(_.message)), named(outline.let(_.payload))),
            ( bare(folded.let(_.message)),
              folded.let(_.payload).let(Counsels.folds(_)).lay(false)(!_.folds.nil) ),
            (bare(chained.let(_.message)), outermost),
            stale, unknown, (spaced, carried),
            (List(bare(faultyPublish.let(_.message)), faultyLevel), said), (veiled, masks),
            (List(bare(mendedPublish.let(_.message)), mendedLevel), remaining),
            (stoat, stoats, otters), foreign, parted, regained, closed,
            (service.parsing.absent, idle, service.open, service.unanswered) )

      // Three hundred edits, each of which changes the tree, said one after another without
      // waiting, as an agent's are, and a request after every tenth; then whatever is said
      // until the last version's level and every answer have been heard.
      val edits: Int = 300

      val hurried: Hurried = supervise:
        val service: Counsellor = Counsellor(t"1.2.3", List(t"fever", t"daemon"), options)
        val (near, far) = Liaison.pair()
        val front: Front = Front(far)
        val conversing = async(service.converse(near))
        front.message()
        front.say(Counsel.Opened(t"otter", path, t"scala", 1, Unset), Counsels.payload(sound))
        front.message()
        front.message()
        var length: Int = sound.length
        var asks: Int = 0

        (2 to edits + 1).foreach: version =>
          val line: Text = t"val v${version.toString.tt} = 1\n"
          val edit: pyrocosm.Edit = pyrocosm.Edit(length, length, line)
          front.say(Counsel.Changed(t"otter", path, version, List(edit)))
          length += line.length

          if version%10 == 0 then
            asks += 1
            front.say(ask(t"r${version.toString.tt}", symbols, version = version))

        var levels: List[Int] = Nil
        var answers: List[Int] = Nil
        var hearing: Boolean = true

        while hearing do
          front.message() match
            case Counsel.Level(_, _, _, version)       => levels ::= version
            case Counsel.Answer(_, version, _, _, _)   => answers ::= version.or(0)
            case Counsel.Publish(_, _, _, _, _, _)     => ()
            case _                                     => hearing = false

          if levels.stdlib.headOption.contains(edits + 1) && answers.stdlib.length == asks
          then hearing = false

        val workspace: Optional[Workspace] = service.parsing
        val made: Long = workspace.lay(0L): workspace => workspace.parses + workspace.carries
        val waiting: Int = workspace.lay(-1)(_.awaited)
        val remembered: Int = workspace.lay(-1)(_.remembered)
        val unanswered: Int = service.unanswered
        front.close()
        conversing.await()

        val rising: Boolean = levels.reverse.stdlib == levels.stdlib.sorted
        val inOrder: Boolean = answers.reverse.stdlib == answers.stdlib.sorted

        Hurried
          ( answers.stdlib.length, (rising, inOrder),
            levels.stdlib.headOption.getOrElse(Unset), made <= edits + 1L,
            (unanswered, waiting, remembered, service.open) )

      test(m"it registers as Fever, the primary for what a parse answers, and a publisher"):
        served.registered

      . assert:
          _ == ( t"fever",
                 List
                   ( (symbols, t"primary"), (folds, t"primary"), (selections, t"primary"),
                     (t"textDocument/semanticTokens/full", t"primary"),
                     (t"textDocument/semanticTokens/range", t"primary"),
                     (t"textDocument/hover", t"primary"),
                     (t"textDocument/definition", t"primary"),
                     (t"textDocument/declaration", t"primary"),
                     (t"textDocument/typeDefinition", t"primary"),
                     (t"textDocument/documentHighlight", t"primary"),
                     (t"textDocument/completion", t"primary"),
                     (t"textDocument/signatureHelp", t"primary"),
                     (t"textDocument/inlayHint", t"primary"),
                     (t"completionItem/resolve", t"primary"),
                     (t"inlayHint/resolve", t"primary"),
                     (t"textDocument/publishDiagnostics", t"publisher") ) )

      test(m"a request before any document is open is refused"):
        served.early

      . assert(_ == Counsel.Failed(t"0", t"unavailable", t"no document is open"))

      test(m"a document which is opened has its slice published, and then its level said"):
        served.first

      . assert(_ == List(published(1), level(1)))

      test(m"its symbols are answered, of the version parsed and not the one asked of"):
        served.symbols

      . assert(_ == (Counsel.Answer(t"1", 1, Unset, Unset), names))

      test(m"its folds are answered"):
        served.folds

      . assert(_ == (Counsel.Answer(t"2", 1, Unset, Unset), true))

      test(m"the extents about an offset are answered"):
        served.chain

      . assert(_ == (Counsel.Answer(t"3", 1, Unset, Unset), whole))

      test(m"offsets of another version than the one parsed are stale"):
        served.stale.let:
          case Counsel.Failed(id, reason, _) => (id, reason)
          case _                             => (t"", t"")

      . assert(_ == (t"4", t"stale"))

      test(m"a method Fever does not answer is unknown"):
        served.unknown

      . assert(_ == Counsel.Failed(t"5", t"unknown", t""))

      test(m"an edit which cannot change the tree is carried: its level is said, and no slice"):
        served.spaced

      . assert(_ == (level(2), true))

      test(m"a text the parser faults has its slice published before its level"):
        served.faulty

      . assert(_ == (List(published(3), level(3)), twice))

      test(m"a text the parser faults is masked, and its symbols are those of the rest"):
        served.masked

      . assert(_ == (names, 1))

      test(m"a text which is mended has a slice with nothing in it"):
        served.mended

      . assert(_ == (List(published(4), level(4)), 0))

      test(m"two editors' texts of one file are two documents"):
        served.other

      . assert(_ == (level(1, t"stoat"), plain, names))

      test(m"a document of a kind Fever is not for is not held"):
        served.foreign

      . assert(_ == (true, 2))

      test(m"edits which are not of the text held leave the document unknown, and ask for it"):
        served.parted

      . assert(_ == estranged)

      test(m"a document which is opened again is known again"):
        served.regained

      . assert(_ == (level(3, t"stoat"), plain))

      test(m"a document which is closed is not held"):
        served.closed

      . assert(_ == (0, 0))

      test(m"a link which is lost takes the workspace, its thread and everything held with it"):
        served.ended

      . assert(_ == (true, true, 0, 0))

      test(m"of edits made faster than they are parsed, every request is answered"):
        hurried.answered

      . assert(_ == edits/10)

      test(m"levels are said, and requests answered, in the order of their versions"):
        hurried.ordered

      . assert(_ == (true, true))

      test(m"the last version's level is reached"):
        hurried.last

      . assert(_ == edits + 1)

      test(m"no more parses are made than there were texts"):
        hurried.spared

      . assert(_ == true)

      test(m"nothing is left waiting, remembered or held once they are done"):
        hurried.left

      . assert(_ == (0, 0, 0, 0))

    suite(m"A document which says what it is compiled with"):
      // What is amiss with a document's beginning is said by what reads it, and is shown
      // with what the parser says: when the document is opened, when its beginning is mended
      // by an edit which leaves the rest as it was, and when it is broken again.
      val amiss: List[List[(Text, Optional[Int])]] = supervise:
        val reads: (Text, Text) -> Optional[Counsellor.Own] = (path, text) =>
          if !text.starts(t"#!") then Unset else
            val faults: List[pyrocosm.Finding] =
              if !text.contains(t"colour") then Nil
              else List(pyrocosm.Finding(Gravity.Error, t"no such key", line = 2, code = t"x"))

            Counsellor.Own(text.s.indexOf("##") + 2, Unset, Nil, faults)

        val service: Counsellor =
          Counsellor(t"1.2.3", List(t"fever", t"daemon"), options, own = reads)

        val (near, far) = Liaison.pair()
        val front: Front = Front(far)
        val conversing = async(service.converse(near))
        front.message()

        // What is published of a version, which is heard before its level is.
        def shown(version: Int): List[(Text, Optional[Int])] =
          var slice: Optional[List[(Text, Optional[Int])]] = Unset
          var hearing: Boolean = true

          while hearing do
            val parcel: Optional[Liaison.Parcel] = front.next()

            parcel.let(_.message) match
              case Counsel.Publish(_, _, Grade.Parse, `version`, _, _) =>
                slice = parcel.let(_.payload).let(Counsels.findings(_)).lay(Nil): found =>
                  found.findings.map: finding => (finding.message, finding.line)

              case Counsel.Level(_, _, Grade.Parse, `version`) =>
                hearing = false

              case Unset =>
                hearing = false

              case _ =>
                ()

          slice.or(List((t"nothing published", Unset)))

        val script: Text = t"#!x\ncolour\n##\nval a = 1\n"
        front.say(Counsel.Opened(t"otter", path, t"scala", 1, Unset), Counsels.payload(script))
        val opened = shown(1)
        front.say(Counsel.Changed(t"otter", path, 2, List(pyrocosm.Edit(4, 10, t"flavor"))))
        val mended = shown(2)
        front.say(Counsel.Changed(t"otter", path, 3, List(pyrocosm.Edit(4, 10, t"colour"))))
        val broken = shown(3)
        front.close()
        conversing.await()
        List(opened, mended, broken)

      test(m"what is amiss with a document's beginning is shown with what the parser says"):
        amiss.stdlib.head

      . assert(_ == List((t"no such key", 2)))

      test(m"and is shown no longer when it is mended, though the rest is as it was"):
        amiss.stdlib(1)

      . assert(_ == Nil)

      test(m"and is shown again when it is amiss again"):
        amiss.stdlib(2)

      . assert(_ == List((t"no such key", 2)))

      test(m"a veil makes spaces of a beginning, and leaves the ends of its lines"):
        Counsellor.veiled(t"#!x\nab\n##\nval a = 1\n", 9)

      . assert(_ == t"   \n  \n  \nval a = 1\n")

      test(m"a text with no veil is itself"):
        Counsellor.veiled(t"val a = 1\n", 0)

      . assert(_ == t"val a = 1\n")

      test(m"the difference of two texts is the one edit between what they share"):
        Counsellor.difference(t"val one = 1\n", t"val three = 1\n")

      . assert(_ == Edit(4, 6, t"thre"))

      test(m"texts which are the same differ by nothing"):
        Counsellor.difference(t"val one = 1\n", t"val one = 1\n")

      . assert(_ == Edit(12, 12, t""))

    suite(m"A document's configuration"):
      val wrong: Text = t"package example\nobject Typed:\n  def number: Int = \"no\"\n"
      val quote: Int = wrong.s.indexOf("\"no\"")
      val file: Text = t"/work/example/src/core/example.Typed.scala"

      def configured(ready: Boolean): Counsel =
        Counsel.Configured
          ( t"otter", file, t"/work/example", t"example/core", t"jvm", t"scala", t"3.11.0",
            List.from(options.stdlib.drop(2)), List(AnalysisTests.library), Nil, Unset, ready,
            t"stamp-1" )

      // What is heard until the typer's level is said to have reached a version: each grade
      // which was published, with how many findings, and each level.
      def heard(front: Front, version: Int): List[Text] =
        val found: scala.collection.mutable.ArrayBuffer[Text] =
          scala.collection.mutable.ArrayBuffer()

        var waiting: Boolean = true

        while waiting do
          val parcel: Optional[Liaison.Parcel] = front.next()

          parcel.let(_.message) match
            case Counsel.Publish(_, _, grade, _, _, _) =>
              val count: Int =
                parcel.let(_.payload).let(Counsels.findings(_)).lay(-1)(_.findings.stdlib.length)

              found += t"publish ${grade.toString.tt} ${count.toString.tt}"

            case Counsel.Level(_, _, grade, reached) =>
              found += t"level ${grade.toString.tt} ${reached.toString.tt}"
              if grade == Grade.Typer && reached == version then waiting = false

            case Unset =>
              found += t"nothing in twenty seconds"
              waiting = false

            case _ =>
              ()

        List.from(found)

      // What is heard of the tokens: an answer, with how many integers follow it, or that
      // they are to be asked for again.
      def toned(front: Front): Text =
        var found: Optional[Text] = Unset

        while found.absent do
          val parcel: Optional[Liaison.Parcel] = front.next()

          parcel.let(_.message) match
            case Counsel.Answer(id, version, _, _, _) =>
              val count: Int = parcel.let(_.payload).let(Counsels.tokens(_)).lay(-1)(_.count)
              val sent: Int = parcel.let(_.bulk).let(Counsels.numbers(_)).lay(-1)(_.length)
              found = t"answer $id ${version.or(-1).toString.tt} $count $sent"

            case Counsel.Refresh(aspect, session, _) =>
              found = t"refresh $aspect ${session.or(t"")}"

            case Unset =>
              found = t"nothing in twenty seconds"

            case _ =>
              ()

        found.or(t"")

      val seen
      :   ( List[Optional[Counsel]], List[Text], Boolean, List[Text], List[Text], Int, Int,
            List[Text], Text ) =

        supervise:
          val service: Counsellor =
            Counsellor(t"1.2.3", List(t"fever", t"daemon"), options, linger = 0L)

          val (near, far) = Liaison.pair()
          val front: Front = Front(far)
          val conversing = async(service.converse(near))
          front.message()

          // With no configuration it is parsed, and no more.
          front.say(Counsel.Opened(t"otter", file, t"scala", 1, Unset), Counsels.payload(wrong))
          val parsed: List[Optional[Counsel]] = List(bare(front.message()), front.message())
          val untyped: Boolean = front.quiet()

          // A configuration which is not ready has it parsed again, with its options.
          front.say(configured(false))
          val unready: List[Optional[Counsel]] = List(bare(front.message()), front.message())
          val still: Boolean = front.quiet() && service.configurations == 1

          // Once it is ready the document is typed.
          front.say(configured(true))
          val ready: List[Text] = heard(front, 1)
          val homes: Int = service.configurations

          // The fault is mended: the typer's slice has nothing in it, and is said.
          val mend: pyrocosm.Edit = pyrocosm.Edit(quote, quote + 4, t"1")
          front.say(Counsel.Changed(t"otter", file, 2, List(mend)))
          val mended: List[Text] = heard(front, 2)

          // Its tokens are the parse's at first, since the typer has made none; it makes
          // them, and they are to be asked for again.
          def tokens(id: Text): Counsel =
            Counsel.Ask(id, Workspace.tokens, t"otter", file, 2, Unset, 50, Unset)

          front.say(tokens(t"t1"))
          val first: Text = toned(front)
          val again: Text = toned(front)
          front.say(tokens(t"t2"))
          val tones: List[Text] = List(first, again, toned(front))

          // What is asked about a name is the typer's: it is answered of the version typed.
          val spot: pyrocosm.Spot = pyrocosm.Spot(wrong.s.indexOf("number") + 2)

          front.say
            ( Counsel.Ask(t"h1", Workspace.hover, t"otter", file, 2, Unset, 50, Unset),
              Counsels.payload(spot) )

          var named: Optional[Text] = Unset

          while named.absent do
            val parcel: Optional[Liaison.Parcel] = front.next()

            parcel.let(_.message) match
              case Counsel.Answer(id, version, _, _, _) =>
                val hover: Optional[pyrocosm.Hover] = parcel.let(_.payload).let(Counsels.hover(_))
                val keys: List[Text] = hover.lay(Nil)(_.subjects.map(_.key.or(t"nothing")))
                val key: Text = keys.stdlib.mkString(" ").tt
                named = t"$id ${version.or(-1).toString.tt} $key ${hover.lay(t"")(_.signature)}"

              case Counsel.Failed(id, reason, detail) =>
                named = t"$id $reason $detail"

              case Unset =>
                named = t"nothing in twenty seconds"

              case _ =>
                ()

          front.say(Counsel.Closed(t"otter", file))
          eventually(service.configurations == 0)
          val left: Int = service.configurations
          front.close()
          conversing.await()

          ( parsed, ready, untyped && still, mended, unready.map(_.toString.tt), homes, left,
            tones, named.or(t"") )

      test(m"a document with no configuration is parsed, and not typed"):
        (seen(0).stdlib.length, seen(2))

      . assert(_ == (2, true))

      test(m"once its configuration is ready it is typed, and the typer's slice published"):
        seen(1)

      . assert: said =>
          said == List(t"publish Parse 0", t"level Parse 1", t"publish Typer 1", t"level Typer 1")

      test(m"a slice with nothing in it is published after one with something"):
        seen(3)

      . assert(_ == List(t"level Parse 2", t"publish Typer 0", t"level Typer 2"))

      test(m"its tokens are answered, with the integers after them, and asked for again"):
        seen(7)

      . assert: said =>
          said == List(t"answer t1 2 10 40", t"refresh tokens otter", t"answer t2 2 10 40")

      test(m"what a name is, is answered by the typer, of the version it typed"):
        seen(8)

      . assert(_ == t"h1 2 example.Typed.number def number: Int")

      test(m"a configuration has a workspace while a document is of it, and none after"):
        (seen(5), seen(6))

      . assert(_ == (1, 0))

      // A file which is closed and opened again finds its module's workspace as it left it.
      val kept: (Int, Boolean, List[Text], Boolean) =
        supervise:
          val service: Counsellor =
            Counsellor(t"1.2.3", List(t"fever", t"daemon"), options, linger = 400L)

          val (near, far) = Liaison.pair()
          val front: Front = Front(far)
          val conversing = async(service.converse(near))
          val sound: Text = t"package example\nobject Kept:\n  def number: Int = 1\n"
          front.message()

          def open(): List[Text] =
            front.say(Counsel.Opened(t"otter", file, t"scala", 1, Unset), Counsels.payload(sound))
            front.say(configured(true))
            heard(front, 1)

          open()
          val first: Optional[Workspace] = service.configuration(t"stamp-1")
          front.say(Counsel.Closed(t"otter", file))
          eventually(service.open == 0)
          val lingering: Int = service.configurations
          val again: List[Text] = open()
          val same: Boolean = first.lay(false)(service.configuration(t"stamp-1") == _)
          front.say(Counsel.Closed(t"otter", file))
          val gone: Boolean = eventually(service.configurations == 0)
          front.close()
          conversing.await()
          (lingering, same, again.filter(_.s.startsWith("level Typer")), gone)

      test(m"a workspace no document is of is kept a while, found again, and then shut"):
        kept

      . assert(_ == (1, true, List(t"level Typer 1"), true))

      val sound: Text = t"package example\nobject Kept:\n  def number: Int = 1\n"
      val other: Text = t"/work/other/src/core/other.Thing.scala"
      val second: Text = t"package other\nobject Thing:\n  def size: Int = 2\n"

      def module(path: Text, name: Text, stamp: Text): Counsel =
        Counsel.Configured
          ( t"otter", path, t"/work", name, t"jvm", t"scala", t"3.11.0",
            List.from(options.stdlib.drop(2)), List(AnalysisTests.library), Nil, Unset, true,
            stamp )

      def hover(front: Front, id: Text, path: Text, text: Text, name: Text): Text =
        val spot: pyrocosm.Spot = pyrocosm.Spot(text.s.indexOf(name.s) + 2)

        front.say
          ( Counsel.Ask(id, Workspace.hover, t"otter", path, 1, Unset, 50, Unset),
            Counsels.payload(spot) )

        var named: Optional[Text] = Unset

        while named.absent do
          val parcel: Optional[Liaison.Parcel] = front.next()

          parcel.let(_.message) match
            case Counsel.Answer(found, _, _, _, _) =>
              val hover: Optional[pyrocosm.Hover] =
                parcel.let(_.payload).let(Counsels.hover(_))

              if found == id then named = t"$id ${hover.lay(t"")(_.signature)}"

            case Counsel.Failed(found, reason, detail) =>
              if found == id then named = t"$id $reason $detail"

            case Unset =>
              named = t"nothing in twenty seconds"

            case _ =>
              ()

        named.or(t"")

      // Two modules with a document open in each, where one workspace may have a driver:
      // each gives its up when the other is used, and makes it again when it is asked.
      val husbanded: (Boolean, Boolean, (Int, Long), Text, Boolean, Boolean, Text, Boolean) =
        supervise:
          val service: Counsellor =
            Counsellor
              ( t"1.2.3", List(t"fever", t"daemon"), options, means = Counsellor.Means(live = 1) )

          val (near, far) = Liaison.pair()
          val front: Front = Front(far)
          val conversing = async(service.converse(near))
          val before: Long = Typing.reclaimed
          front.message()

          front.say(Counsel.Opened(t"otter", file, t"scala", 1, Unset), Counsels.payload(sound))
          front.say(module(file, t"example/core", t"stamp-1"))
          heard(front, 1)
          val one: Optional[Workspace] = service.configuration(t"stamp-1")
          def asleep(workspace: Workspace): Boolean = workspace.parked && !workspace.live
          def awake(workspace: Workspace): Boolean = workspace.live && !workspace.parked
          val lively: Boolean = one.lay(false)(awake(_))

          // The second module's document is opened: the first's workspace gives its driver up.
          front.say(Counsel.Opened(t"otter", other, t"scala", 1, Unset), Counsels.payload(second))
          front.say(module(other, t"other/core", t"stamp-2"))
          eventually(service.configuration(t"stamp-2").lay(false)(_.live))
          val two: Optional[Workspace] = service.configuration(t"stamp-2")
          val rested: Boolean = eventually(one.lay(false)(asleep(_)))
          val counts: (Int, Long) = (service.drivers, service.parked)

          // What is asked of the first's document is answered, by a driver made again; and it
          // is the second's turn to give its up.
          val named: Text = hover(front, t"h1", file, sound, t"number")
          val woken: Boolean = one.lay(false)(awake(_))
          val turned: Boolean = eventually(two.lay(false)(asleep(_)))
          val sized: Text = hover(front, t"h2", other, second, t"size")

          // Three drivers have been let go, and nothing holds one: the collector has them.
          val reclaimed: Boolean = eventually:
            java.lang.System.gc()
            Typing.reclaimed - before >= 3

          front.close()
          conversing.await()
          (lively, rested, counts, named, woken, turned, sized, reclaimed)

      test(m"a workspace beyond those which may have a driver gives its up"):
        (husbanded(0), husbanded(1), husbanded(2))

      . assert(_ == (true, true, (1, 1L)))

      test(m"what is asked of a workspace which gave its driver up is answered, by another"):
        (husbanded(3), husbanded(4))

      . assert(_ == (t"h1 def number: Int", true))

      test(m"and the workspace used less recently gives its up in its turn"):
        (husbanded(5), husbanded(6))

      . assert(_ == (true, t"h2 def size: Int"))

      test(m"a driver which is given up is held by nothing: the collector takes it back"):
        husbanded(7)

      . assert(_ == true)

      // One module, whose workspace keeps a driver a tenth of a second when nothing is asked.
      val idled: (Boolean, Long, Text, Boolean) =
        supervise:
          val service: Counsellor =
            Counsellor
              ( t"1.2.3", List(t"fever", t"daemon"), options, linger = 200L,
                means = Counsellor.Means(idle = 100L) )

          val (near, far) = Liaison.pair()
          val front: Front = Front(far)
          val conversing = async(service.converse(near))
          front.message()
          front.say(Counsel.Opened(t"otter", file, t"scala", 1, Unset), Counsels.payload(sound))
          front.say(module(file, t"example/core", t"stamp-1"))
          heard(front, 1)
          val one: Optional[Workspace] = service.configuration(t"stamp-1")
          val rested: Boolean = eventually(one.lay(false) { home => home.parked && !home.live })
          val parkings: Long = service.parked
          val named: Text = hover(front, t"h1", file, sound, t"number")
          val again: Boolean = eventually(service.parked > parkings)
          front.close()
          conversing.await()
          (rested, parkings, named, again)

      test(m"a workspace of which nothing is asked for a while gives its driver up"):
        (idled(0), idled(1))

      . assert(_ == (true, 1L))

      test(m"it makes one again when it is asked, and gives that up in its turn"):
        (idled(2), idled(3))

      . assert(_ == (t"h1 def number: Int", true))

      // Two modules, and a heap which is always said to be over its allowance: the one used
      // less recently gives its driver up, and the other keeps its own, which is counted.
      val strained: (Boolean, Boolean, Boolean, Text) =
        supervise:
          val means: Counsellor.Means =
            Counsellor.Means(allowance = 100L, settle = 0L, heap = settled => 1000L)

          val service: Counsellor =
            Counsellor(t"1.2.3", List(t"fever", t"daemon"), options, linger = 200L, means = means)

          val (near, far) = Liaison.pair()
          val front: Front = Front(far)
          val conversing = async(service.converse(near))
          front.message()
          front.say(Counsel.Opened(t"otter", file, t"scala", 1, Unset), Counsels.payload(sound))
          front.say(module(file, t"example/core", t"stamp-1"))
          heard(front, 1)
          front.say(Counsel.Opened(t"otter", other, t"scala", 1, Unset), Counsels.payload(second))
          front.say(module(other, t"other/core", t"stamp-2"))
          eventually(service.configuration(t"stamp-2").lay(false)(_.live))
          val one: Optional[Workspace] = service.configuration(t"stamp-1")
          val two: Optional[Workspace] = service.configuration(t"stamp-2")
          val rested: Boolean = eventually(one.lay(false) { home => home.parked && !home.live })
          val counted: Boolean = eventually(service.strained > 0L)
          val kept: Boolean = two.lay(false)(_.live) && !two.lay(true)(_.parked)
          val sized: Text = hover(front, t"h2", other, second, t"size")
          front.close()
          conversing.await()
          (rested, counted, kept, sized)

      test(m"over its allowance, the workspace used less recently gives its driver up"):
        strained(0)

      . assert(_ == true)

      test(m"the one used most recently keeps its own, which is counted, and answers"):
        (strained(1), strained(2), strained(3))

      . assert(_ == (true, true, t"h2 def size: Int"))

      // One module, and a heap which is said once to be over its allowance, when its driver
      // has made a run, which is here enough for making it again to be worth it: it is made
      // again, and is not given up.
      val recycled: (Long, Boolean, Boolean, Boolean, Long, Long, Text) =
        supervise:
          val over: juc.atomic.AtomicBoolean = juc.atomic.AtomicBoolean(false)

          def held(settled: Boolean): Long =
            if !over.get then 0L else
              if settled then over.set(false)
              1000L

          val means: Counsellor.Means =
            Counsellor.Means(allowance = 100L, settle = 0L, wear = 1L, heap = held(_))

          val service: Counsellor =
            Counsellor(t"1.2.3", List(t"fever", t"daemon"), options, linger = 200L, means = means)

          val (near, far) = Liaison.pair()
          val front: Front = Front(far)
          val conversing = async(service.converse(near))
          front.message()
          front.say(Counsel.Opened(t"otter", file, t"scala", 1, Unset), Counsels.payload(sound))
          front.say(module(file, t"example/core", t"stamp-1"))
          heard(front, 1)
          hover(front, t"h1", file, sound, t"number")
          val one: Optional[Workspace] = service.configuration(t"stamp-1")
          val before: Long = one.lay(0L)(_.drivers)
          over.set(true)
          val counted: Boolean = eventually(service.recycled == 1L)
          val again: Boolean = eventually(one.lay(false) { home => home.drivers == before + 1 })
          val kept: Boolean = !one.lay(true)(_.parked)
          val named: Text = hover(front, t"h2", file, sound, t"number")
          front.close()
          conversing.await()
          (before, counted, again, kept, service.parked, service.strained, named)

      test(m"over its allowance, a driver which has made its runs is made again, and not given up"):
        recycled

      . assert(_ == (1L, true, true, true, 0L, 0L, t"h2 def number: Int"))

      // Two modules, each with a driver which has made a run, and a heap which is said once
      // to be over its allowance by far more than either's runs have left: both are made
      // again at that one finding, and neither is given up.
      val relieved: (Boolean, Boolean, Long, Text) =
        supervise:
          val over: juc.atomic.AtomicBoolean = juc.atomic.AtomicBoolean(false)

          def held(settled: Boolean): Long =
            if !over.get then 0L else
              if settled then over.set(false)
              1000000000L

          val means: Counsellor.Means =
            Counsellor.Means(allowance = 100L, settle = 0L, wear = 1L, heap = held(_))

          val service: Counsellor =
            Counsellor(t"1.2.3", List(t"fever", t"daemon"), options, linger = 200L, means = means)

          val (near, far) = Liaison.pair()
          val front: Front = Front(far)
          val conversing = async(service.converse(near))
          front.message()
          front.say(Counsel.Opened(t"otter", file, t"scala", 1, Unset), Counsels.payload(sound))
          front.say(module(file, t"example/core", t"stamp-1"))
          heard(front, 1)
          front.say(Counsel.Opened(t"otter", other, t"scala", 1, Unset), Counsels.payload(second))
          front.say(module(other, t"other/core", t"stamp-2"))
          hover(front, t"h1", file, sound, t"number")
          hover(front, t"h2", other, second, t"size")
          val one: Optional[Workspace] = service.configuration(t"stamp-1")
          val two: Optional[Workspace] = service.configuration(t"stamp-2")
          val typed: Boolean = eventually(one.lay(0L)(_.runs) >= 1L && two.lay(0L)(_.runs) >= 1L)
          over.set(true)
          val counted: Boolean = eventually(service.recycled == 2L)
          val sized: Text = hover(front, t"h3", other, second, t"size")
          front.close()
          conversing.await()
          (typed, counted, service.parked, sized)

      test(m"far over its allowance, as many drivers are made again as give the excess back"):
        relieved

      . assert(_ == (true, true, 0L, t"h3 def size: Int"))
