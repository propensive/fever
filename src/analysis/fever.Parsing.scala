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
import scala.util.control.NonFatal

import dotty.tools.dotc.*, core.*, parsing.*, reporting.*, util.*
import dotty.tools.dotc.interfaces.Diagnostic as Level

import soundness.*

// The parser of one workspace (doc/lsp.md §3.1). It has a context of its own, made once from
// the workspace's options and kept, and apart from the typer's, so that parsing never waits
// for typing. The context has the classpath it is given, since the parser asks the definitions
// for a symbol where a capture set is empty or has two members (proscala#172), and they are
// read from there.
//
// A parser is used from one thread, the workspace's parser's thread, and from no other.
object Parsing:
  // The compiler's own way to a context from its options, which is a driver's.
  private object Setup extends Driver:
    override def sourcesRequired: Boolean = false

    def context(options: List[Text]): Optional[Contexts.Context] =
      val arguments: ArrayBuffer[String] = ArrayBuffer()
      options.each(arguments += _.s)

      setup(arguments.toArray, initCtx.fresh) match
        case scala.Some((_, context)) => Compiler().newRun(using context).runContext
        case _                        => Unset

  // A parser for the options of a workspace, if the compiler accepts them.
  def apply(options: List[Text]): Optional[Parsing] = Setup.context(options).let(new Parsing(_))

final class Parsing private (base: Contexts.Context):
  // `ContextBase.magicHeaderCache` gains an entry for every source a position is asked of. The
  // compiler empties it when a run begins (proscala#170, from Proscala 1.13.1), which mends a
  // driver; but this context makes one run and no other, so it would still hold the text of
  // every version an error had been reported in. The compiler keeps the map to its own
  // package, so it is reached here by its accessor, which the JVM does not hide.
  private val headers: scala.collection.mutable.Map[?, ?] =
    val accessor = Universal.getClass(base.base).getMethod("magicHeaderCache").nn
    Universal.cast[scala.collection.mutable.Map[?, ?]](accessor.invoke(base.base).nn)

  private val tidy: Runnable = () => headers.clear()

  // How many sources the context's base remembers: none, between parses. For the suite.
  def remembered: Int = headers.size

  // How many times a text has been parsed again with masks filled, to see whether it then
  // parses (`Masks`): a gauge of what a text which does not parse costs.
  private val tried: Atomic.Long = Atomic(0L)
  def trials: Long = tried()

  // A parse of a text. If the text does not parse, and `previous`, the last parse there is of
  // the same document, says what it is to be measured from, it is parsed again with masks
  // (`Masks`), until it parses or there is no more to mask: its tree is then the masked
  // text's. What the parser said of it is what it said of the text as it is, either way.
  def parse(path: Text, revision: Revision, previous: Optional[Parsed] = Unset): Parsed =
    val start: Long = java.lang.System.nanoTime
    val parsed = read(path, revision)

    if parsed.sound then parsed else
      previous.let(Masks.measure(_, revision)).lay(parsed): basis =>
        val masked =
          try mask(path, parsed, basis)
          catch case NonFatal(error) => parsed.based(forgetful(basis))
          finally headers.clear()

        masked.lasting(java.lang.System.nanoTime - start)

  // A basis whose pieces have no mask to try first.
  private def forgetful(basis: Masks.Basis): Masks.Basis =
    Masks.Basis(basis.reference, basis.damage.map(_.copy(chosen = Unset, fresh = false)), Nil)

  // The parse of a text which does not parse, with masks if any are found with which it does.
  // Each piece of the damage begins with the form its last mask had, or with the tightest if
  // it had none; a piece which has not changed since keeps that, while each which has is
  // tried a form wider at a time; and then every piece at its widest.
  private def mask(path: Text, parsed: Parsed, basis: Masks.Basis): Parsed =
    given context: Contexts.Context = base
    val text: Text = parsed.revision.text
    val damage: scala.List[Masks.Piece] = basis.damage.stdlib
    val unmasked: Parsed = parsed.based(forgetful(basis))

    if damage.isEmpty || damage.length > Masks.most then unmasked else
      val choices: scala.List[scala.List[Masks.Mask]] =
        damage.map(Masks.candidates(basis.reference, _, basis.damage, text).stdlib)

      if choices.exists(_.isEmpty) then unmasked else
        val begun: scala.List[Int] = damage.zip(choices).map: (piece, choice) =>
          val index = piece.chosen.lay(-1): chosen =>
            choice.indexWhere: mask => mask.was == chosen.was && mask.form == chosen.form

          if index < 0 then 0 else index

        val climbing: scala.List[Boolean] = damage.map: piece => piece.fresh || piece.chosen.absent

        val climbs: scala.List[Int] = choices.zip(begun).zip(climbing).map: (pair, climbs) =>
          if climbs then pair(0).length - pair(1) else 1

        val climb: Int = climbs.max

        def rung(step: Int): scala.List[Masks.Mask] =
          choices.zip(begun).zip(climbing).map: (pair, climbs) =>
            val index = if climbs then pair(1) + step else pair(1)
            pair(0)(if index < pair(0).length then index else pair(0).length - 1)

        val attempts: scala.List[scala.List[Masks.Mask]] =
          ((0 until climb).toList.map(rung(_)) :+ choices.map(_.last)).distinct

        var found: Optional[Parsed] = Unset
        var remaining = attempts

        while found.absent && !remaining.isEmpty do
          val attempt = remaining.head
          remaining = remaining.tail

          Masks.join(List.from(attempt)).let: masks =>
            if Masks.cover(masks) <= text.length/2 then
              val filled = Revision(Masks.fill(text, masks), parsed.version)
              val trial = read(path, filled)
              tried() = tried() + 1

              if trial.sound then
                val pieces = damage.zip(attempt).map: (piece, mask) =>
                  piece.copy(chosen = mask, fresh = false)

                found = parsed.masked(trial, Masks.Basis(basis.reference, List.from(pieces), masks))

        found.or(unmasked)

  private def read(path: Text, revision: Revision): Parsed =
    val start: Long = java.lang.System.nanoTime
    val source: SourceFile = SourceFile.virtual(path.s, revision.text.s)
    val reporter: StoreReporter = StoreReporter(null)

    val unit: CompilationUnit = CompilationUnit(source, false)(using base)
    given context: Contexts.Context = base.fresh.setReporter(reporter).setCompilationUnit(unit)

    val parser = Parsers.Parser(source)
    val tree = parser.parse()
    val remarks: ArrayBuffer[Remark] = ArrayBuffer()
    val comments: ArrayBuffer[Extent] = ArrayBuffer()

    // The comments are the parser's own scanner's, which has read the whole text once.
    parser.in.comments.foreach: comment =>
      if comment.span.exists then comments += Extent(comment.span.start, comment.span.end)

    reporter.removeBufferedMessages.foreach: diagnostic =>
      val severity = diagnostic.level match
        case Level.ERROR   => Remark.Severity.Error
        case Level.WARNING => Remark.Severity.Warning
        case _             => Remark.Severity.Information

      val position = diagnostic.pos

      val extent =
        if position.exists then Extent(position.start, position.end) else Extent(0, 0)

      remarks += Remark(extent, severity, diagnostic.msg.errorId.errorNumber, diagnostic.message.tt)

    headers.clear()

    new Parsed
      ( revision, tree, Nil, List.from(remarks), List.from(comments),
        java.lang.System.nanoTime - start, source, context, tidy, Unset, Unset, Unset )

  // A parse carried through the edits which were made to its text since, to `revision`, which
  // is the text they left; or nothing, if any of them could have changed the tree (`Carry`),
  // and the text is to be parsed.
  def carry(parsed: Parsed, edits: List[Edit], revision: Revision): Optional[Parsed] =
    given context: Contexts.Context = base

    val carried =
      try
        edits.fuse(Optional(parsed)):
          state.let: parsed =>
            parsed.revision.revise(next, revision.version).let(Carry(parsed, next, _))
      finally headers.clear()

    // The text the edits left is the one asked about, or nothing is known of it.
    carried.let: carried =>
      if carried.revision.text != revision.text then Unset
      else carried.carry(revision, Shift(0, 0, 0))

  // The shape of a parse's tree: for each tree of it which has an extent, in the order they
  // are met, what it is and where, in the offsets of the parse's text. For the suite, which
  // holds a carried parse to be of the same shape as a parse of the text it was carried to.
  def shape(parsed: Parsed): List[Text] =
    given context: Contexts.Context = base
    val found: ArrayBuffer[Text] = ArrayBuffer()

    val shaping = new ast.untpd.UntypedTreeTraverser:
      def traverse(tree: ast.untpd.Tree)(using Contexts.Context): Unit =
        if tree.span.exists then
          val extent = parsed.place(Extent(tree.span.start, tree.span.end))
          val name = Universal.getClass(tree).getSimpleName.nn
          found += t"$name ${extent.start} ${extent.end}"

        traverseChildren(tree)

    shaping.traverse(parsed.tree)
    List.from(found)

  // For each offset, the extents which enclose it, the innermost first.
  def chains(parsed: Parsed, offsets: List[Int]): List[List[Extent]] =
    given context: Contexts.Context = base
    offsets.map(Outline.chain(parsed, _))
