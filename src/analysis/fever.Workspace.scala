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
import java.util.concurrent.atomic as juca

import soundness.*

// One workspace of the analysis (doc/lsp.md §2), as far as the parse level: its parser, the
// documents open in it, and its parser's thread. It is what the service speaks to: it is told
// of each document's events and asked each request, by whichever thread reads the channel, and
// none of those waits; and it says, through its `Outlet`, each level a document reaches and
// each answer, as the bytes of the master design's documents (`Payloads`), which the service
// sends on without reading.
//
// A document is named by whatever text the service names it by, which is a session and a
// path: two editors may have one file open with two texts. A request is named by its id.
object Workspace:
  // The methods a parse answers (the master design, §4.7).
  val symbols: Text = t"textDocument/documentSymbol"
  val folds: Text = t"textDocument/foldingRange"
  val selections: Text = t"textDocument/selectionRange"
  val tokens: Text = t"textDocument/semanticTokens/full"
  val ranged: Text = t"textDocument/semanticTokens/range"

  // The methods a typed text answers, which are asked about an offset of it: about the name
  // there, or what may be written there.
  val hover: Text = t"textDocument/hover"
  val definition: Text = t"textDocument/definition"
  val declaration: Text = t"textDocument/declaration"
  val typeDefinition: Text = t"textDocument/typeDefinition"
  val highlight: Text = t"textDocument/documentHighlight"
  val completion: Text = t"textDocument/completion"
  val signature: Text = t"textDocument/signatureHelp"
  val prompts: List[Text] = List(completion, signature)

  // And the one which is asked about an extent of it: what is shown there which is not
  // written.
  val inlay: Text = t"textDocument/inlayHint"

  val inquiries: List[Text] =
    List(hover, definition, declaration, typeDefinition, highlight) + prompts + List(inlay)

  // And the one which is asked about no place, but about something a document was answered
  // with: a candidate, by its reference. It is answered from the last run there is.
  val resolve: Text = t"completionItem/resolve"

  // And about something which was shown there and is not written, by its reference: whose
  // places are of the text it was shown of.
  val detail: Text = t"inlayHint/resolve"

  val settled: List[Text] = List(resolve, detail)

  val methods: List[Text] =
    List(symbols, folds, selections, tokens, ranged) + inquiries + settled

  // How long the typer waits for the parse of the text it is to type, in milliseconds: a
  // parse is some tens of them for the largest source, and a few times that with masks.
  val patience: Long = 2000L

  // What an editor is told to ask for again (the master design, §4.4).
  val colouring: Text = t"tokens"

  // Why a request is not answered, as the channel says it (the master design, §4.5).
  val unknown: Text = t"unknown"
  val stale: Text = t"stale"
  val unavailable: Text = t"unavailable"
  val crashed: Text = t"crashed"

  // What a workspace says. `reached` and `answered` are said on the parser's thread, and
  // `failed` on that or on the thread which closed a document or shut the workspace: none is
  // to wait on anything. What crosses is plain: texts, numbers, and bytes.
  trait Outlet:
    // The parse level of a document has reached a version: `findings` is its slice of
    // diagnostics, everything the parser said of that text, and `count` how many there are.
    def reached(document: Text, version: Int, count: Int, findings: Data): Unit

    // A request's answer, and the version of its document's text which it is true of.
    def answered(request: Text, version: Int, payload: Data): Unit

    // An answer which has more than a document can carry: its tokens, as integers
    // (`Colours`), which follow it. None, if the asker has those tokens already.
    def answered(request: Text, version: Int, payload: Data, bulk: Optional[Data]): Unit =
      answered(request, version, payload)

    // What was answered of a document may be answered otherwise now, and is to be asked for
    // again: its tokens, when the typer has more to say of them. Said on either thread.
    def refresh(aspect: Text, document: Text): Unit = ()

    // A request which will not be answered, and why.
    def failed(request: Text, reason: Text, detail: Text): Unit

    // The typer level of a document has reached a version: `findings` is its slice of
    // diagnostics, what the typer said of that text which the parser had not, and `count`
    // how many there are. Said on the typer's thread.
    def typed(document: Text, version: Int, count: Int, findings: Data): Unit = ()

    // The typer has not typed a version of a document, and will not: the text neither parses
    // nor can be masked, or the compiler threw on it (`crashed`). Said on the typer's thread.
    def untyped(document: Text, version: Int, reason: Text, crashed: Boolean): Unit = ()

  // A request which is yet to be answered: its method, its query if it has one, and the
  // version of the text the query's offsets are of.
  private case class Pending(method: Text, query: Optional[Data], version: Optional[Int])

  // What is made of a request, on the parser's thread: its answer, or why it has none.
  private enum Made:
    case Answer(payload: Data)
    case Bulky(payload: Data, bulk: Optional[Data])
    case Refusal(reason: Text, detail: Text)

  // The tokens last answered of a document: the version they were of, and the `tint` of the
  // typed tier they were made from, which is nothing if they were of the syntactic tier.
  private case class Shown(version: Int, tint: Text)

  // The name of what is asked of the typer's thread for a document's tokens: no request's.
  private def toning(document: Text): Text = t"(tokens) $document"

  // A workspace whose parser has these options, if the compiler accepts them; no more than
  // `capacity` of its documents' parses are held at once (doc/lsp.md §14.2). Its parser's
  // thread is called `name`. If it is given the `sources` of its module, the files which are
  // its other sources, it has a typer too, with the same options, which must then name the
  // classpath; without them it parses, and types nothing.
  def apply
    ( name:     Text,
      options:  List[Text],
      capacity: Int,
      outlet:   Outlet,
      sources:  Optional[List[Text]] = Unset,
      pace:     Agenda.Pace          = Agenda.Pace.usual,
      budget:   Long                 = Typing.budget )
  :   Optional[Workspace] =

    Parsing(options).let: parsing =>
      new Workspace(name, parsing, options, capacity, outlet, sources, pace, budget)

final class Workspace private
  ( name:     Text,
    parsing:  Parsing,
    options:  List[Text],
    capacity: Int,
    outlet:   Workspace.Outlet,
    sources:  Optional[List[Text]],
    pace:     Agenda.Pace,
    budget:   Long ):

  import Workspace.{Made, Pending, Shown}

  private val documents: Documents = Documents(capacity)
  private val pending: juc.ConcurrentHashMap[Text, Pending] = juc.ConcurrentHashMap()
  private val shown: juc.ConcurrentHashMap[Text, Shown] = juc.ConcurrentHashMap()

  // The file each open document is: its own name, unless it is said to be another.
  private val files: juc.ConcurrentHashMap[Text, Text] = juc.ConcurrentHashMap()

  // The editor each open document is in, if it is said: one editor's versions of a file are
  // not another's.
  private val groups: juc.ConcurrentHashMap[Text, Text] = juc.ConcurrentHashMap()

  private def now: Long = java.lang.System.nanoTime

  // ── the typer level ──────────────────────────────────────────────────────────────────────

  private object host extends Typing.Host:
    def file(document: Text): Text = Optional(files.get(document)).or(document)
    def parsed(document: Text): Optional[Parsed] = documents.parsed(document)

    override def awaited(document: Text, version: Int): Optional[Parsed] =
      documents.awaited(document, version, Workspace.patience)

    override def unsound(): List[Text] =
      val found: scala.collection.mutable.ArrayBuffer[Text] =
        scala.collection.mutable.ArrayBuffer()

      files.forEach: (document, file) =>
        val sound: Boolean = documents.parsed(document.nn).lay(false): parsed =>
          parsed.sound && documents.revision(document.nn).lay(false)(_.version == parsed.version)

        if !sound then found += file.nn

      List.from(found)

    // The version of a file's text in the editor which has `document`: that of a document
    // of the same editor, which is that file and has that text.
    override def version(document: Text, file: Text, text: Text): Optional[Int] =
      val group: Optional[Text] = Optional(groups.get(document))
      val found: juca.AtomicInteger = juca.AtomicInteger(-1)

      files.forEach: (other, name) =>
        if name == file && Optional(groups.get(other.nn)) == group then
          documents.revision(other.nn).let: revision =>
            if revision.text == text then found.set(revision.version)

      if found.get < 0 then Unset else found.get

    // A driver learns what each source defines once, when it is made, from the text it is
    // given then: so it is given, of a document whose text does not parse, the last text
    // which did — or failing that the text with its masks filled, which may lack a member a
    // mask covers — and never what the parser's recovery made of something half-written.
    // What is then typed in it is the text as it is, and what that shows to be different
    // is seen as any change is.
    def buffers(): List[(Text, Text)] =
      val found: scala.collection.mutable.ArrayBuffer[(Text, Text)] =
        scala.collection.mutable.ArrayBuffer()

      files.forEach: (document, file) =>
        documents.revision(document.nn).let: revision =>
          val known: Optional[Text] = documents.parsed(document.nn).let: parsed =>
            if parsed.sound then parsed.revision.text else
              parsed.basis.let(_.reference.revision.text).or:
                if parsed.masks.nil then Unset else Masks.fill(parsed.revision.text, parsed.masks)

          found += ((file.nn, known.or(revision.text)))

      List.from(found)

  // When a document of this workspace was last opened, changed or asked about.
  private val touched: juca.AtomicLong = juca.AtomicLong(java.lang.System.nanoTime)

  private val typing: Optional[Typing] = sources.let(Typing(options, _, host, budget))
  private val agenda: Optional[Agenda] = typing.let: typing => Agenda(pace, () => typing.cancel())
  private val typer: juca.AtomicReference[TypeLoop] = juca.AtomicReference()

  // What the typer's thread says. A run whose source shows the others something new makes
  // them stale; one which has taken something away asks for a new driver; and the slice is
  // said only of the text the document now has.
  private object typist extends TypeLoop.Listener:
    def reached(document: Text, version: Int, current: Boolean): Unit =
      typing.let(_.result(document)).let: result =>
        agenda.let: agenda =>
          if result.taken then agenda.renew(now) else if result.moved then agenda.disturb(document)

        if current && result.version == version then
          val remarks: List[Remark] = result.remarks
          outlet.typed(document, version, remarks.stdlib.length, Payloads.findings(remarks))

          // The typed tier of its tokens is made once its slice has been said, which is not
          // to wait for it: and only of a document whose tokens have been asked for.
          if shown.containsKey(document) then tone(document, version)

    override def unreached(document: Text, version: Int, reason: Text, crashed: Boolean): Unit =
      outlet.untyped(document, version, reason, crashed)

    // What is asked of the typer's thread: the typed tier of a document's tokens, from a
    // run which was made before they were first asked for; and what is asked about a name.
    def answer(document: Text, version: Int, request: Text): Unit =
      if request == Workspace.toning(document) then tone(document, version) else
        Optional(pending.get(request)).let: asked =>
          // What a run which spared the place cannot say, a run of the whole document can:
          // the request waits for one, which the agenda makes at once.
          if Workspace.settled.has(asked.method) then
            val made: Made = pick(document, version, asked)
            if pending.remove(request) != null then say(request, version, made)
          else if !(spared(document, version, asked) && deferred(document, request)) then
            val made: Made = inquire(document, version, asked)
            if pending.remove(request) != null then say(request, version, made)

    def failed(document: Text, request: Text, reason: Text): Unit =
      if pending.remove(request) != null then outlet.failed(request, Workspace.crashed, reason)

    // A text which cannot be typed is no fault of the typer's: what is asked of it is not
    // to be had until the text is mended.
    override def refused(document: Text, request: Text, reason: Text): Unit =
      if pending.remove(request) != null then outlet.failed(request, Workspace.unavailable, reason)

    // A run which does not return has the driver and its thread with it: both are let go,
    // and others made, which begin with nothing typed.
    def stuck(): Unit =
      typing.let(_.forsake())
      Optional(typer.get).let(_.retire())
      agenda.let(_.renewed())
      start()

  // Whether what is asked is of a place the last run of the document spared, or of the whole
  // of a document some of which it spared; and whether the request now waits for a run of
  // the whole. On the typer's thread.
  private def spared(document: Text, version: Int, asked: Pending): Boolean =
    asked.version.lay(true)(_ == version) && typing.lay(false): typing =>
      documents.revision(document).lay(false): revision =>
        val offset: Optional[Int] =
          if asked.method == Workspace.inlay then 0
          else if Workspace.prompts.has(asked.method)
          then asked.query.let(Payloads.prompt(_)).let(_.offset)
          else asked.query.let(Payloads.spot(_)).let(_.offset)

        revision.version == version && offset.lay(false): offset =>
          typing.wanting(document, revision, asked.method, offset)

  private def deferred(document: Text, request: Text): Boolean =
    agenda.lay(false)(_.entirely(document, request))

  // What a request about a name is answered with, from the run of its document's newest
  // text: on the typer's thread. The offset is of one version of the text, which is to be
  // the one that was typed: nothing is guessed of where it has gone.
  private def inquire(document: Text, version: Int, asked: Pending): Made =
    val untyped: Made = Made.Refusal(Workspace.unavailable, t"the text is not typed")

    if asked.version.lay(false)(_ != version)
    then Made.Refusal(Workspace.stale, t"the typer is at version ${version.toString.tt}")
    else
      val unread: Made = Made.Refusal(Workspace.unknown, t"the query is no offset")

      typing.lay(untyped): typing =>
        documents.revision(document).lay(untyped): revision =>
          // The extent asked about: which is a place, of no length, but for what is shown
          // within an extent, which is all of the text if no more is said.
          val extent: Optional[(Int, Int)] =
            if asked.method == Workspace.inlay then
              asked.query.let(Payloads.portion(_)).let: portion =>
                (portion.start.or(0), portion.end.or(revision.text.length))
            else if Workspace.prompts.has(asked.method) then
              asked.query.let(Payloads.prompt(_)).let: prompt => (prompt.offset, prompt.offset)
            else
              asked.query.let(Payloads.spot(_)).let: spot => (spot.offset, spot.offset)

          extent.lay(unread): (start, end) =>
            if revision.version != version
            then Made.Refusal(Workspace.stale, t"the text is no longer what was typed")
            else
              typing.inquire(document, revision, asked.method, start, end).lay(untyped): payload =>
                Made.Answer(payload)

  // What a request for more of a candidate is answered with: on the typer's thread. The
  // candidate is to be of the last answer the document was given, by the driver there is:
  // nothing is guessed of what another was of.
  // And so of something which was shown: which is to be of the text which is typed, since
  // its places are of that text.
  private def pick(document: Text, version: Int, asked: Pending): Made =
    val unread: Made = Made.Refusal(Workspace.unknown, t"the query is no reference")
    val gone: Made = Made.Refusal(Workspace.stale, t"the candidate is not of the last answer")
    val past: Made = Made.Refusal(Workspace.stale, t"what was shown is not of the last answer")

    asked.query.let(Payloads.pick(_)).lay(unread): pick =>
      if asked.method == Workspace.resolve
      then typing.let(_.picked(document, pick.reference)).lay(gone)(Made.Answer(_))
      else typing.let(_.detailed(document, version, pick.reference)).lay(past)(Made.Answer(_))

  private def say(request: Text, version: Int, made: Made): Unit = made match
    case Made.Refusal(reason, detail) => outlet.failed(request, reason, detail)
    case Made.Answer(payload)         => outlet.answered(request, version, payload)
    case Made.Bulky(payload, bulk)    => outlet.answered(request, version, payload, bulk)

  // The typed tier of a document's tokens is made, of the run there is of this version, if
  // the document still has that text; and the editor told, if it is to ask again. On the
  // typer's thread.
  private def tone(document: Text, version: Int): Unit =
    typing.let: typing =>
      documents.revision(document).let: revision =>
        if revision.version == version then typing.colour(document, revision)

    recolour(document)

  // The typer has tokens of a document which are not those an editor was last given of the
  // same text: it is to ask again.
  private def recolour(document: Text): Unit =
    Optional(shown.get(document)).let: shown =>
      typing.let(_.result(document)).let: result =>
        if result.version == shown.version && result.colours.present && result.tint != shown.tint
        then outlet.refresh(Workspace.colouring, document)

  private def start(): Unit =
    typing.let: typing =>
      agenda.let: agenda =>
        typer.set
          ( TypeLoop
              ( t"$name (typer)", agenda, typing, documents.revision(_),
                () => java.lang.System.nanoTime, typist ) )

  start()

  // What a request is answered with, from a parse of its document: made on the parser's
  // thread, since the outline and the chains are made in the parser's context. A query of
  // offsets is of one version of the text, and is answered from a parse of that version
  // alone: nothing is guessed of where an offset has gone.
  private def answer(document: Text, asked: Pending, parsed: Parsed): Made = asked.method match
    case Workspace.tokens | Workspace.ranged =>
      coloured(document, asked, parsed)

    case Workspace.symbols =>
      Made.Answer(Payloads.symbols(parsed.outline))

    case Workspace.folds =>
      Made.Answer(Payloads.folds(parsed.outline))

    case Workspace.selections =>
      val unread: Made = Made.Refusal(Workspace.unknown, t"the query is not offsets")

      if asked.version.lay(false)(_ != parsed.version)
      then Made.Refusal(Workspace.stale, t"the parse is of version ${parsed.version.toString.tt}")
      else
        asked.query.let(Payloads.offsets(_)).lay(unread): offsets =>
          Made.Answer(Payloads.chains(parsing.chains(parsed, offsets)))

    case _ =>
      Made.Refusal(Workspace.unknown, t"")

  // The tokens of a document (`Colours`), of the text the parse is of: the typed tier, if the
  // typer's last run was of that text and its tokens have been made, and otherwise the
  // syntactic tier, which the parse gives at once. When the typer has more to say of the same
  // text, the editor is told to ask again (`recolour`); and a run made before any tokens
  // were asked for is asked for its own. A part of the text may be asked for, which is in
  // the offsets of one version, as a query of offsets is; and an asker which has the tokens
  // there are, by their stamp, is sent the stamp and no tokens.
  private def coloured(document: Text, asked: Pending, parsed: Parsed): Made =
    val portion: pyrocosm.Portion = asked.query.let(Payloads.portion(_)).or(pyrocosm.Portion())
    val partial: Boolean = portion.start.present || portion.end.present

    if partial && asked.version.lay(false)(_ != parsed.version)
    then Made.Refusal(Workspace.stale, t"the parse is of version ${parsed.version.toString.tt}")
    else
      val result: Optional[Typing.Typed] =
        typing.let(_.result(document)).let: result =>
          if result.version == parsed.version && !result.masked then result else Unset

      val typed: Optional[Array[Int]^{}] = result.let(_.colours)
      val unplaced: Made = Made.Refusal(Workspace.unavailable, t"the tokens could not be placed")

      typed.or(parsed.colours).lay(unplaced): base =>
        val all: Array[Int]^{} = Colours.commented(base, parsed.comments, parsed.revision.text)
        val stamp: Text = Colours.stamp(all)
        val tint: Text = if typed.absent then t"" else result.lay(t"")(_.tint)
        shown.put(document, Workspace.Shown(parsed.version, tint))

        // The typer's last run is of this text, and was made before its tokens were wanted;
        // or it has made them since this answer was begun.
        if typed.absent && result.present then
          agenda.let(_.request(document, Workspace.toning(document), false, now).unit)

        recolour(document)

        if portion.previous.lay(false)(_ == stamp)
        then Made.Bulky(Payloads.tokens(stamp, Colours.count(all)), Unset)
        else
          val part: Array[Int]^{} =
            if !partial then all
            else Colours.within(all, portion.start.or(0), portion.end.or(Int.MaxValue))

          Made.Bulky
            ( Payloads.tokens(stamp, Colours.count(part)), Payloads.bulk(Colours.relative(part)) )

  // A request which has been withdrawn since it was taken up is not in `pending`, and nothing
  // is said of it. An answer which cannot be made throws, and the thread says so (`failed`).
  private object listener extends ParseLoop.Listener:
    def reached(document: Text, parsed: Parsed, current: Boolean): Unit =
      if current then
        val remarks: List[Remark] = parsed.remarks
        outlet.reached(document, parsed.version, remarks.stdlib.length, Payloads.findings(remarks))

        // A text the typer gave up, having no parse of it to go by, may be typed now.
        if parsed.sound || !parsed.masks.nil then agenda.let(_.retry(document, parsed.version))

    def answer(document: Text, parsed: Parsed, request: Text): Unit =
      Optional(pending.get(request)).let: asked =>
        val made: Made = Workspace.this.answer(document, asked, parsed)

        if pending.remove(request) != null then say(request, parsed.version, made)

    def failed(document: Text, request: Text, reason: Text): Unit =
      if pending.remove(request) != null then outlet.failed(request, Workspace.crashed, reason)

  private val loop: ParseLoop =
    ParseLoop(name, parsing, documents, () => java.lang.System.nanoTime, listener)

  // ── what it is told ──────────────────────────────────────────────────────────────────────

  // A document is opened, with its whole text: or, if it was open, given its text again.
  // `file` is the source it is, for the typer, if that is not what it is called; and `group`
  // the editor it is in, whose versions of its other documents its answers may name.
  def open
    ( document: Text,
      text:     Text,
      version:  Int,
      file:     Optional[Text] = Unset,
      group:    Optional[Text] = Unset )
  :   Unit =

    touched.set(now)
    files.put(document, file.or(document))
    group.let(groups.put(document, _))
    documents.open(document, text, version, now)
    agenda.let(_.open(document, version, now))

  // A document's text is changed. `false` if it is not open here, or the edits are not of the
  // text held for it: the whole text is then needed again.
  def change(document: Text, version: Int, edits: List[Edit]): Boolean =
    touched.set(now)
    val changed: Boolean = documents.change(document, edits, version, now)
    if changed then agenda.let(_.change(document, version, now).unit)
    changed

  // A document is saved, as this version of its text: what was typed of it with masks is
  // typed whole, since the saved text is what is about to be compiled (§4.6).
  def save(document: Text, version: Int): Unit = agenda.let(_.save(document, version))

  // A document is closed: what was waiting on it is told that it will not be answered; and
  // its source, which the typer had as a buffer, is to be read again as the file it is.
  def close(document: Text): Unit =
    val waiting: List[Text] = agenda.lay(Nil)(_.close(document, now))
    val file: Optional[Text] = Optional(files.remove(document))

    (documents.close(document) + waiting).each: request =>
      if pending.remove(request) != null
      then outlet.failed(request, Workspace.unavailable, t"the document was closed")

    typing.let(_.close(document))
    shown.remove(document)
    groups.remove(document)
    file.let(disk(_))

  // A source of the module has changed on the disk, is new there, or is gone from it. One
  // which is open in an editor is its buffer, whatever the disk has.
  def disk(file: Text): Unit =
    if !files.containsValue(file) then agenda.let(_.reread(file))

  // The text a document has, and its version.
  def revision(document: Text): Optional[Revision] = documents.revision(document)

  // ── what it is asked ─────────────────────────────────────────────────────────────────────

  // A request about a document, which is answered through the outlet, from the last parse of
  // the document there is, and at once if there is one. `version` is the version a query's
  // offsets are of. If it is not taken up, the reason is returned, and nothing more is said
  // of it: its method is not one a parse answers, or its document is not open here.
  def ask
    ( request: Text, document: Text, method: Text, query: Optional[Data],
      version: Optional[Int] )
  :   Optional[Text] =

    if !Workspace.methods.has(method) then Workspace.unknown else
      touched.set(now)
      pending.put(request, Pending(method, query, version))

      // What is asked about a name is the typer's, and is answered from a run of the newest
      // text, which is made at once if there is none.
      val taken: Boolean =
        if Workspace.settled.has(method)
        then agenda.lay(false)(_.request(document, request, false, now))
        else if !Workspace.inquiries.has(method) then documents.request(document, request, false)
        else agenda.lay(false)(_.request(document, request, true, now))

      if taken then Unset else
        pending.remove(request)
        Workspace.unavailable

  // A request is no longer wanted: nothing more is said of it.
  def withdraw(request: Text): Unit =
    pending.remove(request)
    agenda.let(_.withdraw(request).unit)
    documents.withdraw(request).unit

  // ── its gauges, and its end ──────────────────────────────────────────────────────────────

  // How many documents are open, how many parses are held, how many requests are unanswered;
  // and how many parses have been made, and how many spared by carrying one.
  def size: Int = documents.size
  def held: Int = documents.held
  def masked: Int = documents.masked
  def awaited: Int = pending.size
  def parses: Long = documents.parses
  def carries: Long = documents.carries
  def remembered: Int = parsing.remembered

  // Of the typer, if there is one: how many drivers have been made, how many runs the one
  // there is has made, and how many runs have been begun and abandoned in all.
  def typed: Boolean = typing.present
  def idle: Boolean = agenda.lay(true)(_.idle)
  def drivers: Long = typing.lay(0L)(_.drivers)
  def runs: Long = typing.lay(0L)(_.runs)
  def brief: Long = typing.lay(0L)(_.brief)
  def weight: Long = typing.lay(0L)(_.weight)
  def begun: Long = agenda.lay(0L)(_.runs)
  def abandoned: Long = agenda.lay(0L)(_.abandoned)

  // Whether there is a driver now; whether it has been let go until something is asked; and
  // when a document was last opened, changed or asked about, as `System.nanoTime` has it.
  def live: Boolean = typing.lay(false)(_.live)
  def parked: Boolean = agenda.lay(false)(_.rested)
  def used: Long = touched.get

  // The driver is let go, and its threads wait: its documents keep their texts and their
  // parses, and what was published of them stays shown. It is made again when something is
  // asked of one of them, or one is opened or changed (doc/lsp.md §14.2).
  def park(): Unit = agenda.let(_.rest(now))

  // The driver is let go, and made again at once: what its runs have left in it goes with
  // it, and its documents are typed again in the background.
  def recycle(): Unit = agenda.let(_.renew(now))

  // Whether the parser's thread has yet to end.
  def alive: Boolean = loop.alive

  // Ends the thread, when what it is doing is done, and lets go of every document: what was
  // waiting is told that it will not be answered.
  def shut(): Unit =
    loop.close()

    // The typer's thread lets its driver go as it ends, since it may be asking it something
    // now: there is always one, where there is a typer.
    Optional(typer.get).lay(typing.let(_.shut()).unit)(_.close())
    files.clear()
    groups.clear()
    val waiting: java.util.ArrayList[Text] = java.util.ArrayList(pending.keySet)

    waiting.forEach: request =>
      if pending.remove(request) != null
      then outlet.failed(request.nn, Workspace.unavailable, t"the workspace was shut")
