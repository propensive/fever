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

import scala.collection.mutable.ArrayBuffer

import soundness.*

// A long trial of the rule that an edit which cannot change the tree is not parsed
// (doc/lsp.md §3.1; `Carry`), on sources which are not the suite's: every parse which is
// carried is held to what a parse of the same text gives. It is not of the suite, since it
// wants sources to be given it, and takes minutes; it is to be run when the compiler changes,
// since what `Carry` knows of the scanner and the parser is the compiler's to change:
//
//     java -Xss64m -cp out/fever/test/assembly.dest/out.jar fever.carrySoak <options> <source>...
//
// where `<options>` is a file of the compiler's options for those sources, with space or a
// line between them. It makes edits of one character, where a rule of chance puts them: some
// each to the text as it is in the file, and some one after another, each to the text the last
// carried one left. It ends with how many were carried and how many of those were wrong, and
// its status is whether any was.
object Soak:
  // Everything which is asked of a parse, as plain values, with the chains of extents about
  // every `stride`th offset.
  def told(parsing: Parsing, parsed: Parsed, stride: Int): List[Text] =
    val lexemes = parsed.lexemes
    val outline = parsed.outline
    val offsets = List.from(0.to(parsed.revision.length, stride.max(1)))
    def all[value](values: List[value]): Text = values.map(_.toString.tt).join(t"; ")

    val tokens = List.from(0 until lexemes.size).map: index =>
      (lexemes.kind(index), lexemes.extent(index))

    List
      ( all(parsing.shape(parsed)), all(tokens), all(parsed.comments), all(parsed.remarks),
        all(outline.items), all(outline.folds), all(parsing.chains(parsed, offsets)) )

  // Whether a chain of extents is not one: each is to be within the next, and to differ.
  def loose(chain: List[Extent]): Boolean =
    val extents = chain.stdlib

    extents.zip(extents.drop(1)).exists: (inner, outer) => !outer.encloses(inner) || outer == inner

  // The text which the reference's is once the damage is done to it, each piece being as it
  // is in `text`: which is `text` itself, if the damage is what differs between the two.
  def damaged(basis: Masks.Basis, text: Text): Text =
    val old: String = basis.reference.revision.text.s
    val builder = java.lang.StringBuilder()
    var from = 0

    basis.damage.each: piece =>
      builder.append(old, from, piece.was.start)
      builder.append(text.s, piece.now.start, piece.now.end)
      from = piece.was.end

    builder.append(old, from, old.length)
    builder.toString.tt

  // What is wrong with a parse, as to its masks (`Masks`); nothing, if it is as it should be:
  //  - a text which parses has no masks, and is measured from nothing;
  //  - what the parser said is what it says of the text as it is;
  //  - the damage is what differs from the reference, which parses;
  //  - the masks are within the text, in order and apart;
  //  - the text with its masks filled is as long, breaks its lines where the text does, and
  //    parses, to the tree the parse has;
  //  - and the extents about every `stride`th offset are each within the next.
  def faults(parsing: Parsing, path: Text, parsed: Parsed, stride: Int): List[Text] =
    val text: Text = parsed.revision.text
    val plain: Parsed = parsing.parse(path, parsed.revision)
    val masks: List[Masks.Mask] = parsed.masks
    var found: List[Text] = Nil
    def fault(message: Text): Unit = found = message :: found

    if parsed.sound && parsed.basis.present then fault(t"a text which parses is measured")
    if parsed.sound != plain.sound then fault(t"it parses, and the text as it is does not")
    if parsed.remarks != plain.remarks then fault(t"its remarks are not the text's")

    parsed.basis.let: basis =>
      if !basis.reference.sound then fault(t"its reference does not parse")

      val restored: Optional[Text] =
        try damaged(basis, text) catch case error: IndexOutOfBoundsException => Unset

      if restored != Optional(text) then fault(t"its damage is not what differs")

    if !masks.nil then
      val within = masks.stdlib.forall: mask =>
        mask.extent.start >= 0 && mask.extent.start < mask.extent.end &&
          mask.extent.end <= text.length

      if !within then fault(t"a mask is not within the text") else
        if Masks.join(masks) != Optional(masks) then fault(t"its masks are not apart")
        val filled: Text = Masks.fill(text, masks)

        val broken = filled.length == text.length && (0 until text.length).forall: index =>
          val char = text.s.charAt(index)
          (char != '\n' && char != '\r') || filled.s.charAt(index) == char

        if !broken then fault(t"its lines are not the text's")
        val trial: Parsed = parsing.parse(path, Revision(filled, parsed.version))
        if !trial.sound then fault(t"the text with its masks filled does not parse")

        // The filled text's tree, with the same masks, is to be the tree the parse has.
        parsed.basis.let: basis =>
          if parsing.shape(plain.masked(trial, basis)) != parsing.shape(parsed)
          then fault(t"its tree is not the filled text's")

    val offsets = List.from(0.to(text.length, stride.max(1)))
    if parsing.chains(parsed, offsets).stdlib.exists(loose(_)) then fault(t"a chain is not nested")
    found.reverse

  private val insertions: List[Text] =
    List(t"x", t" ", t"y", t"e", t"  ", t"X", t"_", t"1", "\"".tt, t"*", t"/", t".")

  // A rule of chance which gives the same edits each time it is run.
  private final class Chance(start: Long):
    private val seed: Atomic.Long = Atomic(start)

    def apply(bound: Int): Int =
      seed() = seed()*6364136223846793005L + 1442695040888963407L
      ((seed() >>> 33)%bound).toInt

    def edit(length: Int): Edit =
      val offset = apply(length + 1)

      if apply(4) == 0 && offset < length then Edit(offset, offset + 1, t"")
      else Edit(offset, offset, insertions.stdlib(apply(12)))

  // What came of one source: how many edits were tried and carried, each to the text of the
  // file and one after another, how many carried parses were wrong, and the time each took.
  case class Soaked
    ( tried: Int, carried: Int, chained: Int, wrong: Int, carrying: Long, parsing: Long )

  def source(parsing: Parsing, path: Text, text: Text): Optional[Soaked] =
    val root = parsing.parse(path, Revision(text, 1))
    val chance = Chance(text.length.toLong)
    val stride = (text.length/150).max(1)
    val edits = 400.min(4000000/text.length.max(1)).max(20)
    var carried = 0
    var chained = 0
    var wrong = 0
    var carrying = 0L
    var whole = 0L

    def same(parsed: Parsed, fresh: Parsed): Boolean =
      told(parsing, parsed, stride) == told(parsing, fresh, stride)

    if !root.remarks.nil then Unset else
      for step <- 1 to edits do
        val edit = chance.edit(text.length)

        root.revision.revise(edit, 2).let: after =>
          val start = java.lang.System.nanoTime
          val moved = parsing.carry(root, List(edit), after)
          val middle = java.lang.System.nanoTime
          val fresh = parsing.parse(path, after)
          carrying += middle - start
          whole += java.lang.System.nanoTime - middle

          moved.let: moved =>
            carried += 1
            if !same(moved, fresh) then wrong += 1

      var current = root

      for step <- 1 to edits do
        val edit = chance.edit(current.revision.length)

        current.revision.revise(edit, step + 1).let: after =>
          parsing.carry(current, List(edit), after).let: moved =>
            val fresh = parsing.parse(path, after)
            chained += 1
            if !same(moved, fresh) then wrong += 1
            current = if same(moved, fresh) then moved else fresh

        if current.shifts.stdlib.length >= Carry.most
        then current = parsing.parse(path, current.revision)

      Soaked(edits, carried, chained, wrong, carrying/edits, whole/edits)

  // What is typed, a key at a time, on a line of its own: none parses until it is whole, and
  // the last never does.
  private val typed: List[Text] =
    List
      ( t"val x = compute(1, \"two\")", t"if a then b(c) else d", t"def f(x: Int): Int = x + 1",
        t"foo.bar(baz).each { item => use(item) }", t"val y = List(1, 2).map(_ + " )

  // What came of masking one source: of the edits of one character made each to the text of
  // the file, and of the keys typed one after another, how many left a text which does not
  // parse, and how many of those were masked; what was found wrong; and the time a parse of
  // a text which does not parse took, with its masks and without.
  case class Masked
    ( broken: Int, covered: Int, keyed: Int, veiled: Int, wrong: Int, masking: Long, plain: Long,
      once: Long, typing: Long )

  def masking(parsing: Parsing, path: Text, text: Text): Optional[Masked] =
    val root = parsing.parse(path, Revision(text, 1))
    val chance = Chance(text.length.toLong + 1)
    val stride = (text.length/40).max(1)
    val edits = 200.min(2000000/text.length.max(1)).max(10)
    var broken = 0
    var covered = 0
    var keyed = 0
    var veiled = 0
    var wrong = 0
    var masking = 0L
    var plain = 0L
    var once = 0L
    var typing = 0L

    def check(parsed: Parsed): Unit =
      if !faults(parsing, path, parsed, stride).nil then wrong += 1

    if !root.remarks.nil then Unset else
      for step <- 1 to edits do
        val edit = chance.edit(text.length)

        root.revision.revise(edit, 2).let: after =>
          val start = java.lang.System.nanoTime
          val before = parsing.trials
          val parsed = parsing.parse(path, after, root)
          val middle = java.lang.System.nanoTime
          once += parsing.trials - before

          if !parsed.sound then
            parsing.parse(path, after)
            broken += 1
            masking += middle - start
            plain += java.lang.System.nanoTime - middle
            if !parsed.masks.nil then covered += 1

          check(parsed)

      // Each of a few lines, wherever chance puts them, has something typed before it, on a
      // line of its own and indented as it is; each key's text is parsed with the parse of
      // the text before it, as an editor's would be.
      val places = 6.min(edits/10).max(2)

      for place <- 1 to places do
        val line = chance(root.revision.starts.length)
        val start = root.revision.extent(line).start
        var indent = start
        while indent < text.length && text.s.charAt(indent) == ' ' do indent += 1
        val words = typed.stdlib(chance(5)).s
        var current = root

        for count <- 1 to words.length do
          val put = text.s.substring(start, indent).nn + words.substring(0, count).nn + "\n"

          root.revision.revise(Edit(start, start, put.tt), count + 1).let: after =>
            val before = parsing.trials
            val parsed = parsing.parse(path, after, current)
            typing += parsing.trials - before

            if !parsed.sound then
              keyed += 1
              if !parsed.masks.nil then veiled += 1

            if count%4 == 0 || count == words.length then check(parsed)
            current = parsed

      Masked
        ( broken, covered, keyed, veiled, wrong, masking/broken.max(1), plain/broken.max(1), once,
          typing )

// The compiler's options and the sources a soak is given, read from its arguments.
private object Soaking:
  def words(text: String): scala.List[String] =
    scala.Predef.wrapRefArray(text.split("\\s+").nn).toList.map(_.nn).filter(!_.isEmpty)

  def read(file: String): String = java.nio.file.Files.readString(java.io.File(file).toPath).nn

  def parsing(file: String): Parsing =
    val classpath = List(t"-classpath", AnalysisTests.library)
    val options = List.from(words(read(file)).map(_.tt))
    Parsing(options + classpath).or(panic(m"the compiler refused the options"))

// A long trial of the syntax masks (doc/lsp.md §4; `Masks`), on sources which are not the
// suite's, given as `carrySoak`'s are:
//
//     java -Xss64m -cp out/fever/test/assembly.dest/out.jar fever.maskSoak <options> <source>...
//
// It ends with how many texts which did not parse were masked, and how many parses were not
// as `Soak.faults` holds them to be; and its status is whether any was not.
@main
def maskSoak(arguments: String*): Unit =
  val out = java.lang.System.out.nn
  val stated: scala.List[String] = arguments.stdlib

  if stated.length < 2 then
    out.println("usage: fever.maskSoak <options> <source>...")
    java.lang.System.exit(2)
  else
    val parsing = Soaking.parsing(stated.head)
    var broken = 0
    var covered = 0
    var keyed = 0
    var veiled = 0
    var wrong = 0
    var once = 0L
    var typing = 0L

    stated.tail.foreach: file =>
      val text = Soaking.read(file).tt
      val name = file.substring(file.lastIndexOf('/') + 1).nn

      Soak.masking(parsing, file.tt, text) match
        case tally: Soak.Masked =>
          once += tally.once
          typing += tally.typing
          broken += tally.broken
          covered += tally.covered
          keyed += tally.keyed
          veiled += tally.veiled
          wrong += tally.wrong

          out.println:
            s"$name: ${text.length} characters; ${tally.covered} of ${tally.broken} edits " +
              s"masked, and ${tally.veiled} of ${tally.keyed} keys; ${tally.wrong} wrong; " +
              s"${tally.masking/1000} µs to parse with masks, ${tally.plain/1000} µs without"

        case _ =>
          out.println(s"$name: not tried, since it does not parse with these options")

    out.println(s"$covered of $broken edits masked, and $veiled of $keyed keys; $wrong wrong")
    out.println(s"$once parses more for the edits, and $typing for the keys")
    if wrong > 0 then java.lang.System.exit(1)

@main
def carrySoak(arguments: String*): Unit =
  val out = java.lang.System.out.nn
  val stated: scala.List[String] = arguments.stdlib

  if stated.length < 2 then
    out.println("usage: fever.carrySoak <options> <source>...")
    java.lang.System.exit(2)
  else
    val parsing = Soaking.parsing(stated.head)
    var tried = 0
    var carried = 0
    var chained = 0
    var wrong = 0

    stated.tail.foreach: file =>
      val text = Soaking.read(file).tt
      val name = file.substring(file.lastIndexOf('/') + 1).nn

      Soak.source(parsing, file.tt, text) match
        case tally: Soak.Soaked =>
          tried += tally.tried
          carried += tally.carried
          chained += tally.chained
          wrong += tally.wrong

          out.println:
            s"$name: ${text.length} characters; ${tally.carried} of ${tally.tried} carried, " +
              s"and ${tally.chained} one after another; ${tally.wrong} wrong; " +
              s"${tally.carrying/1000} µs to carry or not, ${tally.parsing/1000} µs to parse"

        case _ =>
          out.println(s"$name: not tried, since it does not parse with these options")

    out.println(s"$carried of $tried carried, and $chained one after another; $wrong wrong")
    if wrong > 0 then java.lang.System.exit(1)

// A trial of what may be written within a mask (doc/lsp.md §4.4), on a source which is not
// the suite's:
//
//     java -Xmx4g -cp out/fever/test/assembly.dest/out.jar fever.promptSoak \
//         <options> <classpath> <rounds> <source> [<source>...]
//
// The first source is opened, and the rest are the module's. At each round the name after a
// dot is taken away, somewhere a member of something is named within a body, which leaves a
// text that does not parse; what may be written after the dot is asked for at once, as an
// editor asks with the key, and then again of the same text, which is answered without a
// run; and the name is put back. It says how long each took, and how many were answered
// with the name which was taken away among what may be written; and what the heap held
// before and after, which is to show whether a text typed in its place leaves anything:
// `FEVER_SOAK_AGAIN` is how many times each is asked again, once if it is not given.
@main
def promptSoak(arguments: String*): Unit =
  val out = java.lang.System.out.nn
  val stated: scala.List[String] = arguments.stdlib

  if stated.length < 4 then
    out.println("usage: fever.promptSoak <options> <classpath> <rounds> <source>...")
    java.lang.System.exit(2)
  else
    val ms: Long = 1000000L
    val rounds: Int = stated(2).toInt
    val sources: scala.List[String] = stated.drop(3)
    val file: String = sources.head
    val classpath = List(t"-classpath", Soaking.read(stated(1)).trim.nn.tt)
    val options = List.from(Soaking.words(Soaking.read(stated.head)).map(_.tt)) + classpath

    val answers: java.util.concurrent.LinkedBlockingQueue[(Text, Optional[Data])] =
      java.util.concurrent.LinkedBlockingQueue()

    object outlet extends Workspace.Outlet:
      def reached(document: Text, version: Int, count: Int, findings: Data): Unit = ()

      def answered(request: Text, version: Int, payload: Data): Unit =
        answers.put((request, payload))

      def failed(request: Text, reason: Text, detail: Text): Unit =
        answers.put((t"$reason: $detail", Unset))

    val workspace: Workspace =
      Workspace(t"soak", options, 32, outlet, List.from(sources.map(_.tt)), Agenda.Pace.usual)
      . or(panic(m"the compiler refused the options"))

    val text: String = Soaking.read(file)
    var version: Int = 1

    // What may be written at an offset of the text as it now is: how many candidates, whether
    // `wanted` is one of them, and how long the answer took; or why there is none.
    def prompted(id: String, offset: Int, wanted: String): (Int, Boolean, Long, Text) =
      val start: Long = java.lang.System.nanoTime
      val query: Data = pyrocosm.Counsels.payload(pyrocosm.Prompt(offset))

      val refused: Optional[Text] =
        workspace.ask(id.tt, file.tt, Workspace.completion, query, version)

      val said: Optional[(Text, Optional[Data])] =
        if refused.present then Unset
        else Optional(answers.poll(120L, java.util.concurrent.TimeUnit.SECONDS))

      val took: Long = java.lang.System.nanoTime - start
      val reason: Text = said.lay(refused.or(t"nothing"))(_(0))

      said.let(_(1)).let(pyrocosm.Counsels.candidates(_)).lay((0, false, took, reason)):
        candidates =>
          val labels: scala.List[String] = candidates.candidates.stdlib.map(_.label.s)
          (labels.length, labels.contains(wanted), took, t"")

    def heap(): Long =
      java.lang.System.gc()
      Thread.sleep(200L)
      val runtime = java.lang.Runtime.getRuntime.nn
      (runtime.totalMemory - runtime.freeMemory)/(1024L*1024L)

    val repeats: Int =
      Optional(java.lang.System.getenv("FEVER_SOAK_AGAIN")).lay(1)(Integer.parseInt(_))

    workspace.open(file.tt, text.tt, 1)
    val opened = prompted("first", 0, "")
    val before: Long = heap()

    out.println:
      s"${text.length} characters; ${opened(2)/ms} ms to its first typing; the heap holds " +
        s"$before MB"

    // Where a member is named after a dot, on a line which is within a body and has neither
    // a string nor a comment: the offset after the dot, and the name.
    val places: scala.List[(Int, String)] =
      val found: ArrayBuffer[(Int, String)] = ArrayBuffer()
      val pattern = java.util.regex.Pattern.compile("[a-z][A-Za-z0-9]*\\.([a-z][A-Za-z0-9]*)").nn
      var start: Int = 0

      while start < text.length do
        val next: Int = text.indexOf('\n', start)
        val end: Int = if next < 0 then text.length else next
        val line: String = text.substring(start, end).nn
        val plain: Boolean = !line.contains("\"") && !line.contains("//") && !line.contains("*")
        val bodily: Boolean = line.startsWith("    ") && !line.trim.nn.startsWith("import")

        if plain && bodily then
          val matcher = pattern.matcher(line).nn
          if matcher.find() then found += ((start + matcher.start(1), matcher.group(1).nn))

        start = end + 1

      found.toList

    val stride: Int = (places.length/rounds.max(1)).max(1)
    val chosen: scala.List[(Int, String)] = places.zipWithIndex.filter(_(1)%stride == 0).map(_(0))
    val first: ArrayBuffer[Long] = ArrayBuffer()
    val second: ArrayBuffer[Long] = ArrayBuffer()
    var answered: Int = 0
    var found: Int = 0
    var empty: Int = 0
    val refusals: ArrayBuffer[String] = ArrayBuffer()

    // `FEVER_SOAK_PLAIN` has the name left where it is, so that the text parses and has no
    // mask: which is to tell what a text typed in its place leaves from what any answer does.
    val plain: Boolean = java.lang.System.getenv("FEVER_SOAK_PLAIN") != null

    chosen.take(rounds).foreach: (offset, name) =>
      version += 1
      val taken: Text = if plain then name.tt else t""
      workspace.change(file.tt, version, List(Edit(offset, offset + name.length, taken)))
      val keyed = prompted(s"k$version", offset, name)
      var again = prompted(s"a$version", offset, name)
      var asked: Int = 1

      while asked < repeats do
        again = prompted(s"a$version.$asked", offset, name)
        asked += 1

      if keyed(3) == t"" then
        answered += 1
        first += keyed(2)
        second += again(2)
        if keyed(1) then found += 1
        if keyed(0) == 0 then empty += 1
      else if refusals.length < 5 then
        val line: Int = text.substring(0, offset).nn.count(_ == '\n') + 1
        refusals += s"line $line, after the dot before `$name`: ${keyed(3).s}"

      version += 1
      val back: Text = if plain then t"" else name.tt
      workspace.change(file.tt, version, List(Edit(offset, offset, back)))
      while !workspace.idle do Thread.sleep(10L)

    def at(times: ArrayBuffer[Long], part: Double): Long =
      val sorted = times.sorted
      if sorted.isEmpty then 0L else sorted(((sorted.length - 1)*part).toInt)/1000L

    out.println:
      s"${chosen.take(rounds).length} places: $answered answered, $found with the name which " +
        s"was there, $empty with nothing"

    out.println:
      s"asked with the key: ${at(first, 0.5)} µs at the median, ${at(first, 0.9)} µs for nine " +
        s"in ten, ${at(first, 1.0)} µs at the most"

    out.println:
      s"asked again: ${at(second, 0.5)} µs at the median, ${at(second, 0.9)} µs for nine in " +
        s"ten, ${at(second, 1.0)} µs at the most"

    refusals.foreach: refusal => out.println(s"    not answered: $refusal")
    while !workspace.idle do Thread.sleep(10L)

    out.println:
      s"the heap holds ${heap()} MB, in ${workspace.drivers} drivers; each was asked again " +
        s"$repeats times"

    workspace.shut()
    java.lang.System.exit(0)

// A long trial of the typer's level (doc/lsp.md §3.2, §14), on a module which is not the
// suite's: its sources are files, some of them are opened, and keys are typed into them one
// at a time, each taken back before the next, as fast as each is typed:
//
//     java -cp out/fever/test/assembly.dest/out.jar fever.typerSoak <options> <classpath> \
//         <rounds> <source>...
//
// where `<classpath>` is a file of the module's classpath, without its own output. A key is
// a letter, which leaves a text which parses and seldom types, or a bracket, which leaves one
// that does not parse. It says how long a run took, how many texts were typed and how many
// could not be, and what the heap held as it went; and it holds the typer to say of each text
// which was restored what it said of it at first. Its status is whether it ever said
// otherwise, or the heap came to hold more than one driver may gain before another is made
// in its place (`Typing.budget`).
@main
def typerSoak(arguments: String*): Unit =
  val out = java.lang.System.out.nn
  val stated: scala.List[String] = arguments.stdlib

  if stated.length < 4 then
    out.println("usage: fever.typerSoak <options> <classpath> <rounds> <source>...")
    java.lang.System.exit(2)
  else
    val ms: Long = 1000000L
    val rounds: Int = stated(2).toInt
    val sources: scala.List[String] = stated.drop(3)
    val classpath = List(t"-classpath", Soaking.read(stated(1)).trim.nn.tt)
    val options = List.from(Soaking.words(Soaking.read(stated.head)).map(_.tt)) + classpath

    val events: java.util.concurrent.LinkedBlockingQueue[(Text, Int, Int)] =
      java.util.concurrent.LinkedBlockingQueue()

    // `FEVER_SOAK_DETAIL` has the first of what is said of each text written out, and each
    // text which could not be typed.
    val detail: Boolean = java.lang.System.getenv("FEVER_SOAK_DETAIL") != null

    // What is said of the tokens: how many were answered, less than none if none were, or
    // that they are to be asked for again.
    val toned: java.util.concurrent.LinkedBlockingQueue[Int] =
      java.util.concurrent.LinkedBlockingQueue()

    // What is said of what is asked about a name: the request, and its answer or the reason
    // it has none.
    val named: java.util.concurrent.LinkedBlockingQueue[(Text, Optional[Data], Text)] =
      java.util.concurrent.LinkedBlockingQueue()

    object outlet extends Workspace.Outlet:
      def reached(document: Text, version: Int, count: Int, findings: Data): Unit = ()

      def answered(request: Text, version: Int, payload: Data): Unit =
        named.put((request, payload, t""))

      def failed(request: Text, reason: Text, detail: Text): Unit =
        if request.s.startsWith("n ") then named.put((request, Unset, t"$reason: $detail"))
        else toned.put(-1)

      override def answered(request: Text, version: Int, payload: Data, bulk: Optional[Data])
      :   Unit =

        toned.put(pyrocosm.Counsels.tokens(payload).lay(-1)(_.count))

      override def refresh(aspect: Text, document: Text): Unit = toned.put(-2)

      override def typed(document: Text, version: Int, count: Int, findings: Data): Unit =
        events.put((document, version, count))

        if detail then pyrocosm.Counsels.findings(findings).let: slice =>
          slice.findings.stdlib.take(3).foreach: finding =>
            out.println(s"    ${finding.start.or(-1)}: ${finding.message.s.linesIterator.next()}")

      override def untyped(document: Text, version: Int, reason: Text, crashed: Boolean): Unit =
        val name: String = document.s.substring(document.s.lastIndexOf('/') + 1).nn
        if crashed || detail then out.println(s"    $name $version was not typed: ${reason.s}")

    // `FEVER_SOAK_OPEN` is how many of the sources are opened, six if it is not given; and
    // `FEVER_SOAK_UNBOUNDED` has the driver kept however much it has typed, to see what one
    // driver comes to hold.
    val most: Int = Optional(java.lang.System.getenv("FEVER_SOAK_OPEN")).lay(6)(Integer.parseInt(_))

    val budget: Long =
      if java.lang.System.getenv("FEVER_SOAK_UNBOUNDED") != null then Long.MaxValue
      else Typing.budget

    val workspace: Workspace =
      Workspace
        ( t"soak", options, 32, outlet, List.from(sources.map(_.tt)), Agenda.Pace.usual, budget )

      . or(panic(m"the compiler refused the options"))

    // How many things the typer said of a version of a document; nothing, if the typer has
    // nothing more to do and has not typed it, which is a text it could not type.
    def typed(document: Text, version: Int): Optional[Int] =
      var found: Optional[Int] = Unset
      var waiting: Boolean = true

      while waiting do
        Optional(events.poll(20L, java.util.concurrent.TimeUnit.MILLISECONDS)) match
          case (name: Text, reached: Int, count: Int) =>
            if name == document && reached == version then
              found = count
              waiting = false

          // The typer says what it made of a run just after its agenda has nothing more to
          // do: so what is said is waited for once more.
          case _ =>
            if workspace.idle then
              Thread.sleep(100L)
              if events.isEmpty then waiting = false

      found

    def heap(): Long =
      java.lang.System.gc()
      Thread.sleep(200L)
      val runtime = java.lang.Runtime.getRuntime.nn
      (runtime.totalMemory - runtime.freeMemory)/(1024L*1024L)

    val open: scala.List[String] =
      sources.sortBy { file => -java.io.File(file).length }.take(most)

    val texts: scala.collection.mutable.HashMap[String, Text] = scala.collection.mutable.HashMap()
    val versions: scala.collection.mutable.HashMap[String, Int] = scala.collection.mutable.HashMap()
    val first: scala.collection.mutable.HashMap[String, Int] = scala.collection.mutable.HashMap()

    open.foreach: file =>
      val text: Text = Soaking.read(file).tt
      val start: Long = java.lang.System.nanoTime
      texts(file) = text
      versions(file) = 1
      workspace.open(file.tt, text, 1)
      val said: Optional[Int] = typed(file.tt, 1)
      first(file) = said.or(-1)
      val name: String = file.substring(file.lastIndexOf('/') + 1).nn

      out.println:
        s"$name: ${text.length} characters; ${said.or(-1)} said of it; " +
          s"${(java.lang.System.nanoTime - start)/ms} ms to its first typing"

    while !workspace.idle do Thread.sleep(50L)
    val before: Long = heap()
    out.println(s"${workspace.begun} runs to begin with; the heap holds $before MB")

    var seed: Long = 20261230L
    var done: Int = 0
    var skipped: Int = 0
    var wrong: Int = 0
    var slowest: Long = 0L
    var total: Long = 0L
    var highest: Long = before

    def chance(bound: Int): Int =
      seed = seed*6364136223846793005L + 1442695040888963407L
      ((seed >>> 33)%bound).toInt

    // One change to a document, and how many things the typer then says of it, if it types.
    def change(file: String, edit: Edit): Optional[Int] =
      val start: Long = java.lang.System.nanoTime
      versions(file) = versions(file) + 1
      texts(file) = Revision(texts(file), 0).revise(edit, 0).let(_.text).or(texts(file))
      workspace.change(file.tt, versions(file), List(edit))
      val said: Optional[Int] = typed(file.tt, versions(file))
      val took: Long = java.lang.System.nanoTime - start

      if said.present then
        done += 1
        total += took
        if took > slowest then slowest = took
      else
        skipped += 1

      said

    // The rounds before this one are passed over, and their keys chosen all the same: so
    // that a round which went wrong can be come to at once.
    val from: Int =
      Optional(java.lang.System.getenv("FEVER_SOAK_FROM")).lay(1)(Integer.parseInt(_))

    var drivers: Long = workspace.drivers

    for round <- 1 to rounds do
      val file: String = open(round%open.length)
      val text: String = texts(file).s
      var offset: Int = chance(text.length)
      def letter: Boolean = java.lang.Character.isLetter(text.charAt(offset))
      while offset < text.length && !letter do offset += 1
      val key: Text = if round%3 == 0 then t"(" else t"q"

      if detail && round >= from then
        val around: String =
          text.substring((offset - 30).max(0), (offset + 30).min(text.length)).nn
          . replace("\n", "⏎").nn

        val name: String = file.substring(file.lastIndexOf('/') + 1).nn
        out.println(s"round $round: ${key.s} at $offset of $name: $around")

      val restored: Optional[Int] =
        if round < from then first(file) else
          change(file, Edit(offset, offset, key))
          change(file, Edit(offset, offset + 1, t""))

      if restored.or(-1) != first(file) then
        wrong += 1
        val name: String = file.substring(file.lastIndexOf('/') + 1).nn
        out.println(s"round $round: $name was restored, and ${restored.or(-1)} is said of it")

      if workspace.drivers != drivers then
        drivers = workspace.drivers
        out.println(s"round $round: driver $drivers, after ${workspace.begun} runs")

      if round%50 == 0 then
        val held: Long = heap()
        if held > highest then highest = held

        out.println:
          s"round $round: ${workspace.begun} runs begun, ${workspace.abandoned} abandoned, " +
            s"${workspace.drivers} drivers; the heap holds $held MB"

    // Keys typed faster than they can be typed against, as a user's are, and an agent's: a
    // word put in a key at a time and taken out again, with no wait for the typer between
    // them, and then another document asked of at once. Runs are stopped by it, and what is
    // said of each document once all is quiet is to be what was said at first.
    val bursts: Int = rounds/10
    var stopped: Long = workspace.abandoned

    for burst <- 1 to bursts do
      val file: String = open(burst%open.length)
      val other: String = open((burst + 1)%open.length)
      val text: String = texts(file).s
      var offset: Int = chance(text.length)
      def letter: Boolean = java.lang.Character.isLetter(text.charAt(offset))
      while offset < text.length && !letter do offset += 1

      def key(edit: Edit, pause: Long): Unit =
        versions(file) = versions(file) + 1
        texts(file) = Revision(texts(file), 0).revise(edit, 0).let(_.text).or(texts(file))
        workspace.change(file.tt, versions(file), List(edit))
        Thread.sleep(pause)

      for index <- 0 until 12 do key(Edit(offset + index, offset + index, t"q"), 5L + chance(60))

      // Another document is changed while the first is yet to be typed, and changed back.
      versions(other) = versions(other) + 2
      workspace.change(other.tt, versions(other) - 1, List(Edit(0, 0, t" ")))
      workspace.change(other.tt, versions(other), List(Edit(0, 1, t"")))

      for index <- 11.to(0, -1)
      do key(Edit(offset + index, offset + index + 1, t""), 5L + chance(60))

      val restored: Optional[Int] = typed(file.tt, versions(file))
      while !workspace.idle do Thread.sleep(20L)

      if restored.or(-1) != first(file) then
        wrong += 1
        val name: String = file.substring(file.lastIndexOf('/') + 1).nn
        out.println(s"burst $burst: $name was restored, and ${restored.or(-1)} is said of it")

    stopped = workspace.abandoned - stopped

    // Every document is typed once more, and is to be as it was at first.
    open.foreach: file =>
      versions(file) = versions(file) + 2
      workspace.change(file.tt, versions(file) - 1, List(Edit(0, 0, t"\n")))
      workspace.change(file.tt, versions(file), List(Edit(0, 1, t"")))
      val said: Optional[Int] = typed(file.tt, versions(file))

      if said.or(-1) != first(file) then
        wrong += 1
        val name: String = file.substring(file.lastIndexOf('/') + 1).nn
        out.println(s"at the end: ${said.or(-1)} is said of $name")

    out.println(s"$bursts bursts of keys, in which $stopped runs were stopped")

    // The tokens of each document: the syntactic tier, which the parse gives; the typed tier,
    // which the typer's thread then makes of the run there is; and that tier once it is made.
    open.foreach: file =>
      while !workspace.idle do Thread.sleep(20L)
      val name: String = file.substring(file.lastIndexOf('/') + 1).nn

      def heard(): Int =
        Optional(toned.poll(60L, java.util.concurrent.TimeUnit.SECONDS)).or(-3)

      def asked(id: String): (Int, Long) =
        val start: Long = java.lang.System.nanoTime
        workspace.ask(s"$id $file".tt, file.tt, Workspace.tokens, Unset, Unset)
        val count: Int = heard()
        (count, (java.lang.System.nanoTime - start)/1000L)

      val syntactic = asked("s")
      val start: Long = java.lang.System.nanoTime
      val again: Int = heard()
      val made: Long = (java.lang.System.nanoTime - start)/1000L
      val typed = asked("t")

      // The text is given again, which is parsed again: and its tokens, now that the code
      // which makes them has run before, are made in the time they are to take.
      versions(file) = versions(file) + 1
      workspace.open(file.tt, texts(file), versions(file))
      val warm = asked("w")
      val later: Int = heard()

      out.println:
        s"$name: ${syntactic(0)} tokens of the syntactic tier in ${syntactic(1)} µs, and " +
          s"${warm(1)} µs once warm; the typed tier made in $made µs ($again, $later); " +
          s"${typed(0)} tokens of it in ${typed(1)} µs"

    // What is asked about a name, of each document as it now is: at places chosen by a
    // number which is the same each time, each of the methods. An answer which names
    // something is checked against the text: what a hover names is to be written where it
    // says, and what is defined in the document is to be written at its site.
    val chooser: java.util.Random = java.util.Random(7L)

    val asks: Int =
      Optional(java.lang.System.getenv("FEVER_SOAK_ASKS")).lay(40)(Integer.parseInt(_))

    open.foreach: file =>
      while !workspace.idle do Thread.sleep(20L)
      val name: String = file.substring(file.lastIndexOf('/') + 1).nn
      val text: String = texts(file).s
      var answered: Int = 0
      var subjects: Int = 0
      var refused: Int = 0
      var odd: Int = 0
      var offered: Long = 0L
      var longest: Long = 0L
      var spent: Long = 0L

      val reasons: scala.collection.mutable.LinkedHashSet[String] =
        scala.collection.mutable.LinkedHashSet()

      def word(start: Optional[Int], end: Optional[Int]): String =
        start.lay(""): start =>
          end.lay(""): end =>
            if start < 0 || end > text.length || start > end then ""
            else text.substring(start, end).nn

      def ask(method: Text, offset: Int): Optional[Data] =
        val id: Text = s"n ${method.s} $offset $file".tt

        val query: Data =
          if method == Workspace.completion then pyrocosm.Counsels.payload(pyrocosm.Prompt(offset))
          else if method == Workspace.inlay then pyrocosm.Counsels.payload(pyrocosm.Portion())
          else pyrocosm.Counsels.payload(pyrocosm.Spot(offset))

        val start: Long = java.lang.System.nanoTime
        val refusal: Optional[Text] = workspace.ask(id, file.tt, method, query, versions(file))

        val said: (Text, Optional[Data], Text) =
          if refusal.present then (id, Unset, refusal.or(t"")) else
            Optional(named.poll(120L, java.util.concurrent.TimeUnit.SECONDS))
            . or((id, Unset, t"nothing in two minutes"))

        val took: Long = (java.lang.System.nanoTime - start)/1000L
        spent += took
        if took > longest then longest = took
        if said(1).absent then { refused += 1; reasons += said(2).s } else answered += 1
        said(1)

      // A name of the text, near a place chosen by chance: most places are not names.
      def somewhere(): Int =
        var offset: Int = chooser.nextInt(text.length.max(1))
        var steps: Int = 0

        def letter: Boolean = java.lang.Character.isLetter(text.charAt(offset))

        while steps < 200 && offset < text.length - 1 && !letter do
          offset += 1
          steps += 1

        offset

      var round: Int = 0

      while round < asks do
        val offset: Int = somewhere()

        ask(Workspace.hover, offset).let(pyrocosm.Counsels.hover(_)).let: hover =>
          hover.subjects.stdlib.headOption.foreach: subject =>
            subjects += 1
            val written: String = word(hover.start, hover.end).replace("`", "").nn
            val known: String = subject.key.or(subject.name.or(t"")).s

            if written.isEmpty || !(known.endsWith(written) || known.isEmpty) then
              odd += 1
              if odd <= 3 then out.println(s"    $name $offset: `$written` is said to be $known")

        ask(Workspace.definition, offset).let(pyrocosm.Counsels.sites(_)).let: sites =>
          sites.sites.stdlib.foreach: site =>
            if site.path.absent && site.url.absent then
              val here: String = word(sites.start, sites.end).replace("`", "").nn
              val there: String = word(site.nameStart, site.nameEnd).replace("`", "").nn

              if here != there then
                odd += 1
                if odd <= 3 then out.println(s"    $name $offset: `$here` is defined as `$there`")

        ask(Workspace.typeDefinition, offset)
        ask(Workspace.highlight, offset)

        ask(Workspace.completion, offset).let(pyrocosm.Counsels.candidates(_)).let: candidates =>
          offered += candidates.candidates.stdlib.length

        round += 1

      // What is shown in the whole of the text which is not written there: each is to be
      // where such a thing may be, after a name or a bracket, or before an argument.
      var shown: Int = 0
      var misplaced: Int = 0

      val kinds: scala.collection.mutable.LinkedHashMap[String, Int] =
        scala.collection.mutable.LinkedHashMap()

      ask(Workspace.inlay, 0).let(pyrocosm.Counsels.inlays(_)).let: inlays =>
        inlays.inlays.stdlib.foreach: inlay =>
          shown += 1
          kinds(inlay.kind.s) = kinds.getOrElse(inlay.kind.s, 0) + 1
          val offset: Int = inlay.offset
          val label: String = inlay.label.s

          val before: Char =
            if offset <= 0 || offset > text.length then ' ' else text.charAt(offset - 1)

          var index: Int = offset - 1
          while index > 0 && java.lang.Character.isWhitespace(text.charAt(index)) do index -= 1
          val last: Char = if index < 0 || index >= text.length then ' ' else text.charAt(index)

          val placed: Boolean =
            offset >= 0 && offset <= text.length && inlay.kind.s.match
              case "type" =>
                label.startsWith(": ") &&
                  (java.lang.Character.isJavaIdentifierPart(before) || ")]`".indexOf(before) >= 0 ||
                    !java.lang.Character.isWhitespace(before))

              case "parameter" =>
                label.endsWith(" = ") && inlay.before && (last == '(' || last == ',')

              case "given" =>
                label.startsWith("(using ") && !java.lang.Character.isWhitespace(before)

              case _ =>
                false

          if !placed then misplaced += 1

          if !placed && misplaced <= 5 || shown%97 == 1 && detail then
            val from: Int = (offset - 30).max(0)
            val to: Int = (offset + 20).min(text.length)

            val context: String =
              (text.substring(from, offset).nn+"«"+label+"»"+text.substring(offset, to).nn)
              . replace("\n", "⏎").nn

            val fault: String = if placed then "" else "misplaced "
            out.println(s"    $name $offset $fault${inlay.kind.s}: $context")

      val counts: String =
        kinds.map { (kind, count) => s"$count $kind" }.mkString(" (", ", ", ")")

      out.println:
        s"$name: $shown things shown which are not written$counts, $misplaced of them " +
          "where no such thing may be"

      out.println:
        s"$name: of ${asks*5} asked about a name, $answered answered, in " +
          s"${spent/(asks*5L).max(1L)} µs each " +
          s"and $longest µs at most; $subjects hovers named something, $odd of what was named " +
          s"was not what is written; $offered candidates offered; $refused refused" +
          (if reasons.isEmpty then "" else reasons.take(3).mkString(" (", "; ", ")"))

    val after: Long = heap()
    workspace.shut()

    out.println:
      s"$done texts typed, ${total/done.max(1)/ms} ms each and $slowest ns the slowest; " +
        s"$skipped could not be typed; $wrong wrong"

    out.println(s"the heap held $before MB before, $highest MB at most, and $after MB after")

    // A driver gains some 250 bytes for each tree its runs make, until they have made its
    // budget and it is let go: the heap may hold that much more than it began with, and as
    // much again, and no more however long the soak.
    val allowance: Long = Typing.budget*Typing.residue*2L/(1024L*1024L)
    val grown: Boolean = budget == Typing.budget && highest > before + allowance
    if wrong > 0 || grown then java.lang.System.exit(1)
