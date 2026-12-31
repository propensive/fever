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

import scala.collection.mutable.{ArrayBuffer, HashMap, HashSet}
import scala.util.control.NonFatal

import dotty.tools.dotc.*, ast.{tpd, untpd}, core.*
import dotty.tools.dotc.interactive.InteractiveDriver.Outcome
import dotty.tools.dotc.interfaces.Diagnostic as Level
import dotty.tools.dotc.reporting.Diagnostic
import dotty.tools.dotc.util.Spans

import soundness.*

import anthology.driver.Interactive

// The compiler's side of the typer level of one workspace (doc/lsp.md §3.2, §9.1): anthology's
// interactive session, which is Proscala's `InteractiveDriver` with a thread of its own, and
// what Fever makes of each run of it. It is the `Typist` of the workspace's `TypeLoop`, whose
// thread is the only one to ask anything of it but `cancel`.
//
// **What is typed.** A text which parses is typed as it is. One which does not is typed with
// its masks (`Masks`), if each can be stood for: the text given to the compiler is the filled
// one, which is as long as the document's, and between the parser and the typer each
// placeholder is replaced by `???` ascribed the type of what it stands in for (§4.2). That
// type is the declared one, for the body of a definition which declares it; and otherwise
// that of the same extent of the **reference**, the typed tree of the last text which parsed,
// typed in this driver for the purpose if it has not been. The reference may have errors of
// its own, where the design asks for one with none: a text being written usually has, and a
// type which has an error in it is not carried. A text which neither parses nor
// can be masked is not typed (`Skipped`): the driver keeps what it last typed of the document,
// which is what the other documents go on seeing.
//
// **What is spared** (§14.3). A text which differs from the last one typed whole only within
// the bodies of definitions whose types are declared — which is to say, has its shape — is
// typed **briefly**: every such body whose text is what it was then is replaced by `???`
// between the parser and the typer, as a mask's is, and what the typer said within it when
// it was last typed is said of it still, where it now is. So an edit within a body costs
// that body and the document's signatures, a twelfth of the whole for a large one (§11). The
// text last typed whole is the source's **ground**, and it is so for as long as nothing the
// source was typed against has changed: another source's shape, or a file. A brief run's
// tree is not the document's whole one: what is asked of a place it spared, or of the whole
// of it, waits for a run of the whole, which the agenda makes when it is asked for, when the
// text is saved, and on the longer pause.
//
// **What a mask may not be** (§4.1, fact 19): within an inline definition, or an argument of
// an inline call; of a type which names something local, or which is no value's; in place of
// a member, or of text which was taken away. Such a text is skipped, for now, where the
// design would take the mask out to the next form.
//
// **What the others see.** A run types one source, and what the workspace's other documents
// were typed against is what the driver had of it before. So each run says whether the
// source's **shape** has changed: what it puts at the top of each package, and its text
// without the bodies whose types are declared, which no other source can see into. A shape
// which has changed makes the other documents stale (`moved`); one which has lost something
// from the top of a package asks for a new driver (`taken`), since the driver would go on
// seeing it (fact 21). This is exact in the direction which matters, and wide in the other:
// the interface digests of §3.2, which say which documents refer to what changed, wait on a
// session whose compiler has the pickler.
object Typing:
  // What a finished run made of a document: the version it typed, what the typer said of it
  // which the parser had not, whether it was typed with masks, and what became of its shape.
  // `colours` is the typed tier of its tokens, but for its comments (`Colours`), if it was
  // typed without masks and they have been made, which is when they are wanted and not with
  // the run (`colour`); and `tint` what changes when they do.
  case class Typed
    ( version: Int,
      remarks: List[Remark],
      masked:  Boolean,
      moved:   Boolean,
      taken:   Boolean,
      nanos:   Long,
      colours: Optional[Array[Int]^{}] = Unset,
      tint:    Text                    = t"" )

  // What the typist asks of its workspace: the file a document is, the last parse of a
  // document, and the text of every document which is open, by its file.
  trait Host:
    def file(document: Text): Text
    def parsed(document: Text): Optional[Parsed]
    def buffers(): List[(Text, Text)]

    // The parse of a version of a document, which is waited for a while if it is not made
    // yet and the document still has that text.
    def awaited(document: Text, version: Int): Optional[Parsed] =
      parsed(document).let: parsed => if parsed.version == version then parsed else Unset

    // The files of the open documents whose newest text is not known to parse: which are
    // not typed while that is so.
    def unsound(): List[Text] = Nil

    // The version of the text an editor has of a file, if `text` is that text: for the
    // editor which has `document`, since another's versions are its own.
    def version(document: Text, file: Text, text: Text): Optional[Int] = Unset

  // What a source shows the others.
  private case class Shape(tops: List[Sources.Top], digest: Text):
    def lacks(that: Shape): Boolean = tops.stdlib.exists(!that.tops.stdlib.contains(_))

  // The typed tree of a text which parsed, and that text; and whether bodies of it were
  // spared, whose expressions it then has not.
  private case class Reference(text: Text, tree: tpd.Tree, spared: Boolean)

  // The text of a source which was last typed whole, with its shape and what the typer said
  // of it: what a brief run is measured from.
  // `bodies` are the extents of the bodies no other source can see into, in their order.
  private case class Ground
    ( text: Text, shape: Shape, bodies: scala.List[(Int, Int)], remarks: scala.List[Remark] )

  // A body which was spared: where it is, and where it began in the ground.
  private case class Spared(start: Int, end: Int, was: Int)

  // What a run's replacement found, written on the session's thread and read when the run has
  // returned: the source's shape, the extents of the bodies no other source can see into,
  // and those of them which were spared.
  private final class Note:
    val shape: Atomic[Optional[Shape]] = Atomic(Unset)
    val bodies: ArrayBuffer[(Int, Int)] = ArrayBuffer()
    val spared: ArrayBuffer[Spared] = ArrayBuffer()
    val reached: ArrayBuffer[(Masks.Mask, Masks.Mask)] = ArrayBuffer()

  // What stands for a mask, and the extent of the text it stands for: the mask's own, or
  // that of an expression about it, where nothing can stand for the mask alone.
  private case class Stood(tree: untpd.Tree, extent: Extent)

  // The type which is carried for a mask, and what it is the type of: an extent of the text
  // as it is, and of the reference's. The whole body of a definition whose type is declared
  // needs none.
  private case class Carried(tpe: Optional[Types.Type], extent: Extent, was: Extent)

  // Every driver which has been made, and every one of them the collector has taken back
  // (doc/lsp.md §14.5). They differ by the drivers there are; and by any which was let go and
  // is held still, which is a leak, and is what this is counted to find.
  private val cleaner: java.lang.ref.Cleaner = java.lang.ref.Cleaner.create().nn
  private val born: juca.AtomicLong = juca.AtomicLong()
  private val gone: juca.AtomicLong = juca.AtomicLong()

  def made: Long = born.get
  def reclaimed: Long = gone.get

  private def enrol(driver: Interactive): Unit =
    born.incrementAndGet()
    cleaner.register(driver, () => gone.incrementAndGet().unit).unit

  // Whether bodies are spared at all: they are, unless the JVM is told `-Dfever.sparing=off`,
  // which is there for telling a fault of sparing from one of the compiler's.
  private val sparing: Boolean = java.lang.System.getProperty("fever.sparing") != "off"

  // A driver is made again when it has made this many runs: it has some 130,000 (fact 13).
  private val runs: Long = 100000L

  // And when its runs have made this many trees. Each run of a source leaves what the run
  // before it made of that source where the compiler can still reach it — the symbols, and
  // with them their trees, which whatever was typed against them still refers to, and which
  // refer in their turn to what was there when they were typed — and nothing in the compiler
  // lets go of it. What is left is some 180 to 360 bytes for each tree of the run's typed
  // tree, much the same of a source full of givens and macros as of a plain one, where by
  // the character one leaves six times what the other does (doc/lsp.md §15). So a driver is
  // let go when what its runs have left is some eighth of what the JVM may have: four
  // drivers' leavings are then the service's allowance (`Counsellor.Means`).
  val residue: Long = 256L
  val budget: Long = (java.lang.Runtime.getRuntime.nn.maxMemory/8L/residue).max(500000L)

  // What is asked of a driver leaves something too, which nothing in the compiler lets go
  // of while the driver lives: what may be written, some 30 KB each time it is asked for;
  // and a mask's text typed in its place, some 100 KB more (`promptSoak`, of a source of
  // 200,000 characters, each place asked of a hundred times). Each is counted against the
  // budget as the trees which would leave as much.
  val prompted: Long = 30L*1024L/residue
  val placed: Long = 100L*1024L/residue

  // The compiler keeps, in the base of a context, the header of every source a position has
  // been asked of, and so the source, until a run begins there (`Parsing`): and no run does
  // in the base the driver parses in. It keeps the map to its own package, so it is reached
  // by its accessor, which the JVM does not hide.
  private def tidy(context: Contexts.Context): Unit =
    try
      val accessor = Universal.getClass(context.base).getMethod("magicHeaderCache").nn
      Universal.cast[scala.collection.mutable.Map[?, ?]](accessor.invoke(context.base).nn).clear()
    catch case NonFatal(error) => ()

  private def digest(text: String): Text =
    val hash = java.security.MessageDigest.getInstance("SHA-256").nn
    val bytes = hash.digest(text.getBytes(java.nio.charset.StandardCharsets.UTF_8)).nn
    val builder = java.lang.StringBuilder(64)

    bytes.foreach: byte =>
      builder.append("0123456789abcdef".charAt((byte >> 4) & 15))
      builder.append("0123456789abcdef".charAt(byte & 15))

    builder.toString.tt

  private def named(tree: untpd.Tree): String = tree match
    case untpd.Ident(name)             => name.toString
    case untpd.Select(qualifier, name) => named(qualifier)+"."+name.toString
    case _                             => ""

  // A piece of a text which is left out of its shape, or stands as another text in it.
  private case class Cut(start: Int, end: Int, instead: String)

  // What a source shows the others, read from its untyped tree. `text` is the text the tree
  // is of, and `stood` what each mask of it stands in for, as the reference's text has it:
  // a masked text has the shape of its reference, wherever the rest of it is the same. The
  // extents of the bodies it leaves out are added to `bodies`, if that is given.
  private def shape
    ( tree:   untpd.Tree,
      text:   String,
      stood:  scala.List[Cut],
      bodies: Optional[ArrayBuffer[(Int, Int)]] = Unset )
    ( using Contexts.Context )
  :   Shape =

    val tops: ArrayBuffer[Sources.Top] = ArrayBuffer()
    val cuts: ArrayBuffer[Cut] = ArrayBuffer()
    cuts ++= stood

    def literal(tree: untpd.Tree): String =
      if !tree.span.exists then "" else text.substring(tree.span.start, tree.span.end).nn

    // A definition's body, if no other source can see into it: its type is declared, and it
    // is not inline.
    def body(tree: untpd.ValOrDefDef): Unit =
      val rhs = tree.rhs

      if !tree.tpt.isEmpty && !rhs.isEmpty && rhs.span.exists && !tree.mods.is(Flags.Inline) then
        cuts += Cut(rhs.span.start, rhs.span.end, "")
        bodies.let(_ += ((rhs.span.start, rhs.span.end)))

    def member(tree: untpd.Tree): Unit = tree match
      case tree: untpd.ValOrDefDef => body(tree)
      case tree: untpd.ModuleDef   => tree.impl.body.foreach(member(_))

      case tree: untpd.TypeDef =>
        tree.rhs match
          case template: untpd.Template => template.body.foreach(member(_))
          case _                        => ()

      case untpd.ExtMethods(_, methods) => methods.foreach(member(_))
      case _                            => ()

    def top(pack: String, tree: untpd.Tree): Unit =
      tree match
        case untpd.PackageDef(pid, statements) =>
          val name = named(pid)

          val nested =
            if name == "<empty>" then pack else if pack.isEmpty then name else pack+"."+name

          statements.foreach(top(nested, _))

        case untpd.Thicket(trees) =>
          trees.foreach(top(pack, _))

        case tree: untpd.ModuleDef =>
          tops += Sources.Top(pack.tt, tree.name.toString.tt, true)

        case tree: untpd.TypeDef =>
          tops += Sources.Top(pack.tt, tree.name.toString.tt, false)

        case tree: untpd.ValOrDefDef =>
          tops += Sources.Top(pack.tt, tree.name.toString.tt, true)

        case untpd.ExtMethods(_, methods) =>
          methods.foreach(top(pack, _))

        case _: untpd.Import =>
          ()

        // Whatever else puts names at the top of a package is known by its text: if that
        // changes, something may have been taken away.
        case tree =>
          if tree.span.exists then tops += Sources.Top(pack.tt, literal(tree).tt, true)

      member(tree)

    top("", tree)

    // The cuts in their order, and none within another: of two which meet, the one which
    // begins first is kept, and reaches as far as either.
    val sorted = cuts.toList.sortBy: cut => (cut.start, -cut.end)
    val builder = java.lang.StringBuilder()
    var index = 0

    sorted.foreach: cut =>
      if cut.start >= index then
        builder.append(text, index, cut.start)
        builder.append('\u0000')
        builder.append(cut.instead)
        builder.append('\u0000')

      if cut.end > index then index = cut.end.min(text.length)

    if index < text.length then builder.append(text, index, text.length)
    Shape(List.from(tops.distinct), digest(builder.toString))

  // Whether a type could stand for a mask in another run (fact 19): it names nothing which
  // is within a method or a value, and nothing the typer has yet to decide.
  private def portable(tpe: Types.Type)(using Contexts.Context): Boolean =
    val bound: ArrayBuffer[Types.Type] = ArrayBuffer()

    val accumulator = new Types.TypeAccumulator[Boolean]:
      def local(symbol: Symbols.Symbol): Boolean =
        symbol.exists &&
          symbol.ownersIterator.exists: owner => owner.isTerm && !owner.is(Flags.Package)

      def apply(sound: Boolean, tpe: Types.Type): Boolean =
        if !sound then false else tpe match
          case tpe: Types.NamedType =>
            if local(tpe.symbol) && !tpe.symbol.is(Flags.Module) then false
            else foldOver(sound, tpe)

          case tpe: Types.ThisType =>
            !local(tpe.cls)

          case tpe: Types.LambdaType =>
            bound += tpe
            foldOver(sound, tpe)

          case tpe: Types.ParamRef =>
            bound.exists(_ eq tpe.binder)

          case _: Types.TypeVar | _: Types.SkolemType | _: Types.ErrorType =>
            false

          case Types.NoType | _: Types.WildcardType =>
            false

          case _ =>
            foldOver(sound, tpe)

    accumulator(true, tpe)

  private def undefined(span: Spans.Span)(using Contexts.Context): untpd.Tree =
    untpd.TypedSplice(tpd.ref(Symbols.defn.Predef_undefined).withSpan(span))

  private def ascribed(span: Spans.Span, tpe: Types.Type)(using Contexts.Context): untpd.Tree =
    untpd.Typed(undefined(span), untpd.TypedSplice(tpd.TypeTree(tpe).withSpan(span))).withSpan(span)

  // The type of what a mask stands in for, in the reference, and what it is the type of:
  // the expression the mask is of, or, where that has no type which can be carried, the
  // nearest expression about it which has (doc/lsp.md §4.1). A method which is not yet
  // applied has none, and its application has; a value of something local has its own type
  // only where it is, and is carried by the type it is declared with; and nothing within a
  // call which was inlined stands for anything, since what the call is given may be read
  // as it is written, so that the mask goes out to the whole call. It goes no further than
  // the member it is in, nor about another mask; and only to an expression the text as it
  // now is has too, which `fits` says of an extent of it.
  private def carried
    ( reference: Reference,
      mask:      Masks.Mask,
      others:    List[Masks.Mask],
      fits:      Extent => Boolean )
    ( using Contexts.Context )
  :   Optional[Carried] =

    val span = Spans.Span(mask.was.start, mask.was.end)
    val path = interactive.Interactive.pathTo(reference.tree, span)
    val source = reference.tree.source
    val shift: Int = mask.extent.start - mask.was.start
    val grown: Int = mask.extent.length - mask.was.length

    def called(tree: tpd.Tree): Boolean = tree match
      case tree: tpd.Inlined => !tree.call.isEmpty
      case _                 => false

    // A function which has no name is no member: a mask may go out about one.
    val member: scala.List[tpd.Tree] = path.takeWhile:
      case tree: tpd.DefDef  => tree.symbol.isAnonymousFunction
      case _: tpd.TypeDef    => false
      case _: tpd.Template   => false
      case _: tpd.PackageDef => false
      case _                 => true

    val about: scala.List[tpd.Tree] =
      Optional(path.findLast(called(_)).orNull).lay(member): call => member.dropWhile(_ ne call)

    def clear(tree: tpd.Tree): Boolean = others.stdlib.forall: other =>
      other == mask || other.was.end < tree.span.start || other.was.start > tree.span.end

    def typed(tree: tpd.Tree): Optional[Types.Type] =
      val found: Types.Type = tree.tpe

      if !found.widen.isValueType then Unset
      else if found.isStable && portable(found) then found
      else
        val wide: Types.Type = found.widenTermRefExpr
        if wide.isValueType && portable(wide) then wide else Unset

    // Whether a tree is the whole body of a definition whose type is declared, and which
    // is not inline: `???` stands for such a one, whatever its type names.
    def declared(tree: tpd.Tree): Boolean = path.dropWhile(_ ne tree).drop(1).headOption.exists:
      case parent: tpd.ValOrDefDef =>
        val written: Boolean = parent.tpt match
          case _: tpd.InferredTypeTree => false
          case _                       => true

        written && (parent.rhs eq tree) && !parent.symbol.is(Flags.Inline)

      case _ =>
        false

    def candidate(tree: tpd.Tree): Optional[Carried] =
      val named: Boolean = tree match
        case _: tpd.NamedArg => true
        case _               => false

      val whole: Boolean =
        tree.isTerm && !named && tree.span.exists && (tree.source eq source) &&
          tree.span.start <= span.start && tree.span.end >= span.end

      if !whole || !clear(tree) then Unset else
        val extent: Extent = Extent(tree.span.start + shift, tree.span.end + shift + grown)

        val was: Extent = Extent(tree.span.start, tree.span.end)

        if extent != mask.extent && !fits(extent) then Unset
        else if declared(tree) then Carried(Unset, extent, was)
        else typed(tree).let(Carried(_, extent, was))

    about.view.map(candidate(_)).find(_.present).getOrElse(Unset)

  // Whether a tree has an expression of exactly an extent.
  private def spanned(tree: untpd.Tree, extent: Extent)(using Contexts.Context): Boolean =
    val found: Atomic.Int = Atomic(0)

    object finder extends untpd.UntypedTreeTraverser:
      def traverse(tree: untpd.Tree)(using Contexts.Context): Unit =
        if found() == 0 then
          val exact: Boolean =
            tree.span.exists && tree.span.start == extent.start && tree.span.end == extent.end

          val outside: Boolean =
            tree.span.exists && (tree.span.end < extent.start || tree.span.start > extent.end)

          if exact && tree.isTerm then found() = 1 else if !outside then traverseChildren(tree)

    finder.traverse(tree)
    found() != 0

  // The tree of a filled text with each placeholder replaced by what stands for its mask; or
  // nothing, if one of them cannot be stood for. `body` is what stands for the whole body of
  // a definition whose type is declared, which needs no type of its own, and `expression`
  // for anything else, if something can: which may stand for an expression about the
  // placeholder, and is then put in place of the outermost expression of that extent.
  private def stand
    ( tree:       untpd.Tree,
      masks:      List[Masks.Mask],
      body:       Masks.Mask => untpd.Tree,
      expression: Masks.Mask => Optional[Stood] )
    ( using Contexts.Context )
  :   Optional[untpd.Tree] =

    val named: HashMap[Int, Masks.Mask] = HashMap()
    masks.each: mask => if mask.named then named(mask.extent.start) = mask
    val found: Atomic.Int = Atomic(0)
    val missing: Atomic.Int = Atomic(0)
    val wide: HashMap[(Int, Int), untpd.Tree] = HashMap()

    def placeholder(tree: untpd.Tree): Optional[Masks.Mask] = tree match
      case tree: untpd.Ident if tree.span.exists && tree.span.end == tree.span.start + 1 =>
        named.getOrElse(tree.span.start, Unset)

      case _ =>
        Unset

    def declared(tree: untpd.ValOrDefDef): Optional[untpd.Tree] =
      if tree.tpt.isEmpty then Unset else placeholder(tree.rhs).let: mask =>
        found() = found() + 1
        body(mask)

    object mapper extends untpd.UntypedTreeMap:
      private val depth: Atomic.Int = Atomic(0)

      private def other(tree: untpd.Tree)(using Contexts.Context): untpd.Tree =
        placeholder(tree).lay(super.transform(tree)): mask =>
          found() = found() + 1
          val stood: Optional[Stood] = if depth() > 0 then Unset else expression(mask)
          if stood.absent then missing() = 1

          stood.lay(tree): stood =>
            if stood.extent == mask.extent then stood.tree else
              wide((stood.extent.start, stood.extent.end)) = stood.tree
              tree

      override def transform(tree: untpd.Tree)(using Contexts.Context): untpd.Tree = tree match
        case tree: untpd.ValOrDefDef if tree.mods.is(Flags.Inline) =>
          depth() = depth() + 1
          try super.transform(tree) finally depth() = depth() - 1

        case tree: untpd.ValDef =>
          declared(tree).lay(super.transform(tree)): rhs => cpy.ValDef(tree)(rhs = rhs)

        case tree: untpd.DefDef =>
          declared(tree).lay(super.transform(tree)): rhs => cpy.DefDef(tree)(rhs = rhs)

        case _ =>
          other(tree)

    object widener extends untpd.UntypedTreeMap:
      override def transform(tree: untpd.Tree)(using Contexts.Context): untpd.Tree =
        val standing: Optional[untpd.Tree] =
          if !tree.span.exists || !tree.isTerm then Unset
          else Optional(wide.remove((tree.span.start, tree.span.end)).orNull)

        standing.or(super.transform(tree))

    val mapped = mapper.transform(tree)

    if missing() != 0 || found() != named.size then Unset
    else if wide.isEmpty then mapped
    else
      val widened = widener.transform(mapped)
      if wide.isEmpty then widened else Unset

  // The tree with `???` for the body of each definition whose body is one of `those`, which
  // are bodies no other source can see into, as `shape` has them. Nothing within a
  // definition is looked at: what is local to a body is typed with it or spared with it.
  private def spare(tree: untpd.Tree, those: scala.collection.Set[(Int, Int)])
    ( using Contexts.Context )
  :   untpd.Tree =

    def apart(tree: untpd.ValOrDefDef): Boolean =
      val rhs = tree.rhs

      !tree.tpt.isEmpty && !rhs.isEmpty && rhs.span.exists && !tree.mods.is(Flags.Inline) &&
        those.contains((rhs.span.start, rhs.span.end))

    object mapper extends untpd.UntypedTreeMap:
      override def transform(tree: untpd.Tree)(using Contexts.Context): untpd.Tree = tree match
        case tree: untpd.ValDef =>
          if apart(tree) then cpy.ValDef(tree)(rhs = undefined(tree.rhs.span)) else tree

        case tree: untpd.DefDef =>
          if apart(tree) then cpy.DefDef(tree)(rhs = undefined(tree.rhs.span)) else tree

        case tree: untpd.TypeDef =>
          tree.rhs match
            case template: untpd.Template => super.transform(tree)
            case _                        => tree

        case _: untpd.PackageDef | _: untpd.ModuleDef | _: untpd.Template =>
          super.transform(tree)

        case _: untpd.ExtMethods | _: untpd.Thicket =>
          super.transform(tree)

        case _ =>
          tree

    mapper.transform(tree)

  // The bodies of a text which are, each, the text of the body which was in its place in the
  // ground: there are as many, since the two have one shape, and they are in one order.
  private def unchanged(ground: Ground, text: String, bodies: scala.List[(Int, Int)])
  :   scala.List[Spared] =

    if ground.bodies.length != bodies.length then scala.Nil else
      bodies.lazyZip(ground.bodies).flatMap: (now, before) =>
        val length: Int = now(1) - now(0)

        val same: Boolean =
          length == before(1) - before(0) && now(1) <= text.length &&
            before(1) <= ground.text.length &&
            text.regionMatches(now(0), ground.text.s, before(0), length)

        if same then scala.List(Spared(now(0), now(1), before(0))) else scala.Nil

  // How many trees a source's typed tree is of: what a run of it is taken to leave.
  private def weigh(driver: Interactive, file: Text): Long =
    try
      driver.ask: session =>
        given Contexts.Context = session.context
        val count: juca.AtomicLong = juca.AtomicLong()
        import tpd.foreachSubTree
        Optional(session.tree(file.s)).let(_.foreachSubTree { tree => count.incrementAndGet() })
        count.get
    catch case NonFatal(error) => 0L

  private def span(mask: Masks.Mask): Spans.Span =
    Spans.Span(mask.extent.start, mask.extent.end)

  // What the compiler is given beside a configuration's options. When it says that a given
  // or a member is not found, it looks through the whole classpath for an import which
  // would find one, for as long as eight seconds: which a text has at every key while a
  // name is half written, and which has been seen to exhaust the stack (doc/lsp.md §15).
  // It is not to look, as the compiler's own presentation compiler has it not, unless the
  // configuration itself says for how long.
  private val suggestion: Text = t"-Ximport-suggestion-timeout"

  private[fever] def arguments(options: List[Text]): List[Text] =
    if options.has(suggestion) then t"-color:never" :: options
    else t"-color:never" :: suggestion :: t"0" :: options

  // The compiler's driver, when a run ends, gives an error for its info to whatever the
  // typed tree names which nothing has completed. Every constructor names `scala.Unit`, so a
  // driver whose first source does not write it has it spoiled for good, and a later run
  // which joins it with another type throws (proscala#181). It is completed before anything
  // is typed.
  private def complete(driver: Interactive): Unit =
    try
      driver.ask: session =>
        given context: Contexts.Context = session.context
        Symbols.defn.UnitClass.denot.ensureCompleted()
    catch case NonFatal(error) => ()

  // A text of a source as the driver is given it: the text, which is filled if it has masks;
  // the masks; the text their types are carried from; the text as it is written, if that is
  // another; whether it may be typed briefly; and, once it has been, the extents of the
  // bodies which were spared.
  private case class Draft
    ( text:   Text,
      masks:  List[Masks.Mask],
      basis:  Optional[Text],
      source:  Optional[Text]                         = Unset,
      brief:   Boolean                                = false,
      spared:  scala.List[Spared]                     = scala.Nil,
      reached: scala.List[(Masks.Mask, Masks.Mask)] = scala.Nil ):

    def written: Text = source.or(text)

    // The masks as the typed tree has them: each where what stands for it is, which is
    // about the mask where nothing could stand for the mask alone.
    def standing: List[Masks.Mask] = masks.map: mask =>
      reached.findLast(_(0) == mask).map(_(1)).getOrElse(mask)

  // Whether a draft can be typed: it can; it could, if its reference were typed in this
  // driver; or it cannot, and why.
  private enum Verdict:
    case Ready, Wanting
    case Never(reason: Text)

  // How mending a source went: it is as it was last typed; the run was stopped; or there is
  // nothing to mend it with, and the driver is to be made again.
  private enum Mending:
    case Mended, Stopped, Hopeless

final class Typing
  ( options: List[Text], sources: List[Text], host: Typing.Host, budget: Long = Typing.budget )
extends TypeLoop.Typist:

  import Typing.{Cut, Draft, Ground, Mending, Note, Reference, Shape, Spared, Stood, Typed, Verdict}

  private val session: juca.AtomicReference[Interactive] = juca.AtomicReference()
  private val generation: juca.AtomicLong = juca.AtomicLong()
  private val made: juca.AtomicLong = juca.AtomicLong()
  private val done: juca.AtomicLong = juca.AtomicLong()
  private val spent: juca.AtomicLong = juca.AtomicLong()

  // What the last whole run of each source made, in trees, and how long it took: a run
  // which is stopped is taken to have made as much of that as it had the time for.
  private val wholes: HashMap[Text, (Long, Long)] = HashMap()
  private val results: juc.ConcurrentHashMap[Text, Typed] = juc.ConcurrentHashMap()

  // What was last offered for each document, which is of the driver there is, and is let go
  // with it; how many offers have been made; and what no other typer's offers begin with,
  // so that a reference which was made before this one began is not taken for one of its own.
  private val offers: juc.ConcurrentHashMap[Text, Inquiry.Offer] = juc.ConcurrentHashMap()

  // And what was last shown in each document which is not written there, with the version
  // of the text it was shown of: its places are of that text, and no other.
  private val shows: juc.ConcurrentHashMap[Text, (Int, Inquiry.Shown)] = juc.ConcurrentHashMap()
  private val offered: juca.AtomicInteger = juca.AtomicInteger()
  private val stamp: Text = java.lang.Long.toHexString(java.lang.System.nanoTime).nn.tt

  // The sources of the module which are files, as they are known to be now.
  private val files: juc.ConcurrentHashMap[Text, java.lang.Boolean] = juc.ConcurrentHashMap()
  sources.each(files.put(_, java.lang.Boolean.TRUE))

  // What the driver there now is has of each source: its shape when it was last typed, and
  // the text the driver was given for it when it was made, which is what it has read of a
  // source it has not been asked to type. The typer's thread's alone.
  private val shapes: HashMap[Text, Shape] = HashMap()
  private val handed: HashMap[Text, Text] = HashMap()

  // The shape of a source as it is on the disk, where that has been read: it is true of any
  // driver, since each reads the file.
  private val disk: HashMap[Text, Shape] = HashMap()
  private val references: HashMap[Text, Reference] = HashMap()

  // The text of each source which was last typed whole in the driver there is, while what
  // it was typed against is as it was; and how many runs have been brief.
  private val grounds: HashMap[Text, Ground] = HashMap()
  private val briefs: juca.AtomicLong = juca.AtomicLong()

  // What the driver last finished a run of, for each source; and the sources whose last run
  // did not finish. A run which is stopped has entered the source's definitions and not
  // typed them, and whatever is typed against them before the source is typed again is
  // wrong: so such a source is mended, by a run of what it last finished, before any other
  // source is typed (§3.2).
  private val settled: HashMap[Text, Draft] = HashMap()
  private val marred: HashSet[Text] = HashSet()

  // The sources the driver was made with a text of which does not parse: nothing is to be
  // had by typing them as they were given.
  private val unfit: HashSet[Text] = HashSet()

  // ── the gauges ───────────────────────────────────────────────────────────────────────────

  // How many drivers have been made, and how many runs the one there is has made.
  def drivers: Long = made.get
  def runs: Long = done.get
  def brief: Long = briefs.get
  def weight: Long = spent.get
  def live: Boolean = session.get != null
  override def worn: Boolean = spent.get >= budget

  // (Written so as not to pass the greatest number there is, which a budget of no end is.)
  override def threadbare: Boolean = spent.get - budget >= budget/4L

  // What the last finished run made of a document.
  def result(document: Text): Optional[Typed] = Optional(results.get(document))

  // ── the driver ───────────────────────────────────────────────────────────────────────────

  private def absolute(file: Text): String =
    java.nio.file.Paths.get(file.s).nn.toAbsolutePath.nn.toString

  // The driver, made if there is none: with every open document as its buffer, and every
  // other source of the module as its file. Nothing, if the compiler refuses the options.
  private def driver(): Optional[Interactive] =
    Optional(session.get).or:
      val buffers = host.buffers()
      val open: scala.List[Text] = buffers.map(_(0)).stdlib
      val rest: ArrayBuffer[String] = ArrayBuffer()
      files.forEach: (file, known) => if !open.contains(file.nn) then rest += file.nn.s

      val fresh = new Interactive(null)
      shapes.clear()
      handed.clear()
      references.clear()
      grounds.clear()
      settled.clear()
      marred.clear()
      unfit.clear()
      results.clear()
      offers.clear()
      shows.clear()
      buffers.each: (file, text) => handed(file) = text
      val arguments: scala.List[String] = Typing.arguments(options).map(_.s).stdlib
      val texts: scala.List[(String, String)] = buffers.stdlib.map: (file, text) => (file.s, text.s)
      val accepted = fresh.open(arguments, texts, rest.toList)

      if !accepted then
        fresh.shut()
        Unset
      else
        Typing.complete(fresh)
        Typing.enrol(fresh)
        made.incrementAndGet()
        done.set(0L)
        spent.set(0L)
        session.set(fresh)
        fresh

  // The driver is let go, and the next run makes another. **On the typer's thread alone**: a
  // session which has been shut answers nothing that is asked of it afterwards, not even
  // with a failure, so whoever asks waits for good; and it is the typer's thread which asks.
  private def drop(): Unit =
    generation.incrementAndGet()
    Optional(session.getAndSet(null)).let(_.shut())

  def cancel(): Unit = Optional(session.get).let(_.cancel().unit)

  // On the typer's thread: the driver is let go, and with it everything which is of it, so
  // that nothing here holds what it made while there is none (doc/lsp.md §14.2).
  def renew(): Unit =
    drop()
    shapes.clear()
    handed.clear()
    references.clear()
    grounds.clear()
    settled.clear()
    marred.clear()
    unfit.clear()
    results.clear()
    offers.clear()
    shows.clear()

  // The driver's run is stuck, and so is the thread which asked for it: it is let go from
  // another, and whatever that run comes to is not kept. It is not shut from here: the
  // thread which is in the run shuts it when the run is back (`attempt`), and if it never
  // is, shutting it would end nothing.
  def forsake(): Unit =
    generation.incrementAndGet()
    session.set(null)

  // The driver is let go for good: on the typer's thread, as it ends; or with none.
  override def shut(): Unit = drop()

  // ── a run ────────────────────────────────────────────────────────────────────────────────

  private def remark(diagnostic: Diagnostic): Remark =
    val severity = diagnostic.level match
      case Level.ERROR   => Remark.Severity.Error
      case Level.WARNING => Remark.Severity.Warning
      case _             => Remark.Severity.Information

    val position = diagnostic.pos
    val extent = if position.exists then Extent(position.start, position.end) else Extent(0, 0)
    Remark(extent, severity, diagnostic.msg.errorId.errorNumber, diagnostic.message.tt)

  // What a run said of the source it typed: not what it said of another it read, nor the
  // compiler's count of what it had said already.
  private def remarks(diagnostics: scala.List[Diagnostic], file: Text): scala.List[Remark] =
    val path = absolute(file)

    diagnostics.collect:
      case diagnostic if diagnostic.pos.exists && diagnostic.pos.source.file.nn.path == path =>
        remark(diagnostic)

      case diagnostic if !diagnostic.pos.exists && diagnostic.level == Level.ERROR =>
        remark(diagnostic)

  // The shape of a text which the driver has and Fever has not typed in it, by a parse of
  // its own.
  private def outline(driver: Interactive, file: Text, text: Text): Shape =
    val parsed = driver.parse(file.s, text.s)

    try Typing.shape(parsed.tree, text.s, scala.Nil)(using parsed.context)
    finally Typing.tidy(parsed.context)

  // What the driver has of a source which it has not been asked to type: the buffer it was
  // made with, or the file.
  private def read(file: Text): Optional[Text] =
    try
      val path = java.nio.file.Paths.get(file.s).nn

      if !files.containsKey(file) || !java.nio.file.Files.isRegularFile(path) then Unset
      else java.nio.file.Files.readString(path).nn.tt
    catch case NonFatal(error) => Unset

  private def reference(file: Text, draft: Draft): Optional[Reference] =
    references.getOrElse(file, Unset).let: reference =>
      if draft.basis.lay(false)(_ == reference.text) then reference else Unset

  // Whether a draft can be typed, found without a run: a run which was begun and then
  // stopped would have to be mended. The filled text is parsed apart, and each mask which
  // wants a type is looked up in the reference.
  private def verdict(driver: Interactive, file: Text, draft: Draft): Verdict =
    val parsed = driver.parse(file.s, draft.text.s)

    if parsed.diagnostics.exists(_.level == Level.ERROR) then
      Typing.tidy(parsed.context)
      Verdict.Never(t"the text does not parse")
    else if draft.masks.nil then
      Verdict.Ready
    else
      val wanted: ArrayBuffer[Masks.Mask] = ArrayBuffer()

      def want(mask: Masks.Mask): Optional[Stood] =
        wanted += mask
        Stood(untpd.EmptyTree, mask.extent)

      def fits(extent: Extent): Boolean = Typing.spanned(parsed.tree, extent)(using parsed.context)

      val stood: Optional[untpd.Tree] =
        try
          Typing.stand(parsed.tree, draft.masks, mask => untpd.EmptyTree, want(_))
            ( using parsed.context )
        finally Typing.tidy(parsed.context)

      if stood.absent then Verdict.Never(t"a mask cannot be stood for")
      else if wanted.isEmpty then Verdict.Ready
      else
        reference(file, draft).lay(Verdict.Wanting): reference =>
          val carried: Boolean = driver.ask: session =>
            wanted.forall: mask =>
              Typing.carried(reference, mask, draft.masks, fits(_))(using session.context).present

          // A reference some of whose bodies were spared has not what was in them: it is
          // typed whole, and asked again.
          if carried then Verdict.Ready
          else if reference.spared then Verdict.Wanting
          else Verdict.Never(t"a mask cannot be stood for")

  // One run of the driver over a draft of a source, and what was noted of it. A run which
  // finishes is what the source is from now on; one which does not leaves it marred.
  private def attempt(driver: Interactive, file: Text, draft: Draft): (Outcome, Note) =
    val note: Note = Note()
    val carrying: Optional[Reference] = reference(file, draft)

    val ground: Optional[Ground] =
      if draft.brief && Typing.sparing then grounds.getOrElse(file, Unset) else Unset

    val stood: scala.List[Cut] = draft.masks.stdlib.map: mask =>
      val instead: String =
        draft.basis.lay(""): basis =>
          if mask.was.start < 0 || mask.was.end > basis.length then ""
          else basis.s.substring(mask.was.start, mask.was.end).nn

      Cut(mask.extent.start, mask.extent.end, instead)

    val replace: (untpd.Tree, Contexts.Context) => untpd.Tree = (tree, context) =>
      given Contexts.Context = context

      def expression(mask: Masks.Mask): Optional[Stood] =
        carrying.let(Typing.carried(_, mask, draft.masks, Typing.spanned(tree, _))).let: carried =>
          val span: Spans.Span = Spans.Span(carried.extent.start, carried.extent.end)

          if carried.extent != mask.extent then
            val about: Masks.Mask =
              Masks.Mask(carried.extent, Masks.Form.Expression, carried.was, true)

            note.reached += ((mask, about))

          val standing: untpd.Tree =
            carried.tpe.lay(Typing.undefined(span))(Typing.ascribed(span, _))

          Stood(standing, carried.extent)

      val replaced: Optional[untpd.Tree] =
        if draft.masks.nil then tree else
          try
            Typing.stand
              ( tree, draft.masks, mask => Typing.undefined(Typing.span(mask)), expression(_) )
          catch case NonFatal(error) => Unset

      // What was found to stand for every mask no longer does: the run is stopped, and the
      // source mended.
      if replaced.absent then
        driver.cancel()
        tree
      else
        val bodies: ArrayBuffer[(Int, Int)] = ArrayBuffer()
        val shape: Shape = Typing.shape(tree, draft.text.s, stood, bodies)
        note.shape() = shape
        note.bodies ++= bodies.sortBy(_(0))

        // A draft which has the shape of its ground differs from it only within bodies no
        // other source can see into, and those of them which do not differ are spared.
        val brief: Optional[untpd.Tree] =
          ground.let: ground =>
            if ground.shape != shape then Unset else
              val same: scala.List[Spared] =
                Typing.unchanged(ground, draft.text.s, note.bodies.toList)

              if same.isEmpty then Unset else
                try
                  val those = same.map { body => (body.start, body.end) }.toSet
                  val spared: untpd.Tree = Typing.spare(replaced.or(tree), those)
                  note.spared ++= same
                  spared
                catch case NonFatal(error) => Unset

        brief.or(replaced.or(tree))

    // A driver which was let go while a run of it was stuck (`forsake`) is asked nothing
    // more, by the thread whose run that was, once the run is back: it is shut here, by
    // that thread, and nothing is made of the run.
    if !Universal.eq(session.get, driver) then (Outcome.Cancelled, note) else
      done.incrementAndGet()
      val began: Long = java.lang.System.nanoTime
      val outcome: Outcome = driver.typecheck(file.s, draft.text.s, replace)
      val took: Long = java.lang.System.nanoTime - began

      if Universal.eq(session.get, driver) then conclude(driver, file, draft, note, outcome, took)
      else
        driver.shut()
        (Outcome.Cancelled, note)

  // What a run which is back is made of.
  private def conclude
    ( driver: Interactive, file: Text, draft: Draft, note: Note, outcome: Outcome, took: Long )
  :   (Outcome, Note) =

    // What the run is taken to have left (`Typing.budget`): the trees it made, which are
    // counted if it finished. One which did not has made some part of what the source's
    // last whole run did, or of a tree for every three characters, which is what sources
    // come to.
    outcome match
      case Outcome.Finished(_) =>
        val weight: Long = Typing.weigh(driver, file)
        if note.spared.isEmpty then wholes(file) = (weight, took.max(1L))
        spent.addAndGet(weight)

      case _ =>
        val (weight, whole) = wholes.getOrElse(file, (draft.text.length.toLong/3L, 0L))
        spent.addAndGet(if whole <= 0L || took >= whole then weight else weight*took/whole)

    outcome match
      // A run whose tree was never offered for replacement was of a text the parser had an
      // error in, which the driver has typed as the parser recovered it.
      case Outcome.Finished(diagnostics) =>
        if note.shape().absent then marred += file else
          val spared: scala.List[Spared] = note.spared.toList
          marred -= file
          settled(file) = draft.copy(spared = spared, reached = note.reached.toList)

          note.shape().let: shape =>
            // What the other sources were typed against is no longer so, if this one shows
            // them something else, or was not known to show them this: they have no ground.
            if shapes.getOrElse(file, Unset).lay(true)(_ != shape)
            then grounds.filterInPlace: (other, ground) => other == file

            shapes(file) = shape

            // A text typed whole, which parses, is the ground from now on.
            if spared.isEmpty && draft.masks.nil then
              grounds(file) =
                Ground(draft.text, shape, note.bodies.toList, remarks(diagnostics, file))

          if !spared.isEmpty then briefs.incrementAndGet()
          if draft.masks.nil then refer(driver, file, draft.text, !spared.isEmpty)

      // A run which was stopped, or which threw, has entered what the source defines and
      // not typed it.
      case _ =>
        marred += file

    (outcome, note)

  // A source whose last run did not finish is typed again as it last finished one: or, if
  // it never has in this driver, as the driver first had it.
  private def mend(driver: Interactive, file: Text): Mending =
    val draft: Optional[Draft] =
      settled.getOrElse(file, Unset).or:
        handed.getOrElse(file, Unset).or(read(file)).let(Draft(_, Nil, Unset))

    draft.lay(Mending.Hopeless): draft =>
      attempt(driver, file, draft)(0) match
        case Outcome.Cancelled =>
          Mending.Stopped

        case Outcome.Finished(_) =>
          if marred.contains(file) then Mending.Hopeless else Mending.Mended

        case _ =>
          Mending.Hopeless

  // Whether a source the driver was made with as a buffer has yet to be typed in it, and
  // can be: the text it was given parses.
  private def waiting(driver: Interactive, file: Text): Boolean =
    !settled.contains(file) && !unfit.contains(file) && handed.getOrElse(file, Unset).lay(false):
      text =>
        val ready: Boolean = verdict(driver, file, Draft(text, Nil, Unset)) == Verdict.Ready
        if !ready then unfit += file
        ready

  // Every marred source but one is mended. And so is every source of a document whose text
  // does not parse, and which this driver has not typed: such a document is not typed while
  // it is so, and a source which is never typed is one the others come to by the compiler's
  // reading of it when it is first referred to, in the midst of their own runs — which, in
  // the soak, had them throw an assertion of the compiler's in each new driver. It is
  // typed as the driver was given it, which is as it last parsed.
  private def restore(driver: Interactive, but: Text): Mending =
    val untyped: scala.List[Text] =
      host.unsound().stdlib.filter: file =>
        file != but && !marred.contains(file) && waiting(driver, file)

    (marred.toList.filter(_ != but) ++ untyped).foldLeft(Mending.Mended): (state, file) =>
      if state != Mending.Mended then state else mend(driver, file)

  def run(document: Text, revision: Revision, whole: Boolean): TypeLoop.Ending =
    val start = java.lang.System.nanoTime
    val epoch = generation.get
    if done.get >= Typing.runs then drop()

    driver().lay(TypeLoop.Ending.Failed(t"the compiler refused the options")): driver =>
      val file = host.file(document)

      val parsed: Optional[Parsed] = host.awaited(document, revision.version)

      val masks: List[Masks.Mask] = parsed.lay(Nil)(_.masks)
      val unsound: Boolean = parsed.lay(false)(!_.sound)
      val basis: Optional[Text] = parsed.let(_.basis).let(_.reference.revision.text)

      // What a mask may be here: something which stands for an expression, or for nothing
      // where there was nothing.
      val standable: Boolean = masks.stdlib.forall: mask =>
        mask.named || (mask.form == Masks.Form.Insertion && mask.was.nil)

      val draft: Draft =
        if masks.nil then Draft(revision.text, Nil, Unset, brief = !whole)
        else Draft(Masks.fill(revision.text, masks), masks, basis, revision.text, !whole)

      // A text which is not to be typed leaves its source as it was: which is to be mended,
      // if its last run was stopped.
      def skipped(reason: Text): TypeLoop.Ending =
        if !marred.contains(file) && !waiting(driver, file)
        then TypeLoop.Ending.Skipped(reason)
        else mend(driver, file) match
          case Mending.Mended   => TypeLoop.Ending.Skipped(reason)
          case Mending.Stopped  => TypeLoop.Ending.Cancelled
          case Mending.Hopeless => TypeLoop.Ending.Unfit

      // The compiler passes over what is between the parser and the typer when the parser
      // has reported an error, so a text is typed only if it is known to parse: by the
      // parser's thread, or, where that has yet to say, by a parse here.
      def ready: Verdict =
        if parsed.lay(false)(_.sound) then Verdict.Ready else verdict(driver, file, draft)

      // The reference a mask wants a type of is typed, and the draft looked at again.
      def referred(basis: Text): Verdict =
        attempt(driver, file, Draft(basis, Nil, Unset))(0) match
          case Outcome.Finished(_) =>
            if reference(file, draft).absent then Verdict.Never(t"a mask cannot be stood for")
            else verdict(driver, file, draft)

          case _ =>
            Verdict.Wanting

      restore(driver, file) match
        case Mending.Stopped  => TypeLoop.Ending.Cancelled
        case Mending.Hopeless => TypeLoop.Ending.Unfit

        case Mending.Mended =>
          if unsound && (masks.nil || !standable) then skipped(t"the text does not parse") else
            val before: Optional[Shape] =
              shapes.getOrElse(file, Unset).or(seen(driver, file, draft.text))

            val first: Verdict = ready

            val second: Verdict =
              if first != Verdict.Wanting then first else basis.lay(first)(referred(_))

            second match
              case Verdict.Never(reason) => skipped(reason)
              case Verdict.Wanting       => TypeLoop.Ending.Cancelled

              case Verdict.Ready =>
                typed(driver, document, file, revision, draft, parsed, before, start, epoch)

  // The run of a draft which is ready, and what is made of it.
  private def typed
    ( driver:   Interactive,
      document: Text,
      file:     Text,
      revision: Revision,
      draft:    Draft,
      parsed:   Optional[Parsed],
      before:   Optional[Shape],
      start:    Long,
      epoch:    Long )
  :   TypeLoop.Ending =

    val (outcome, note) = attempt(driver, file, draft)

    if generation.get != epoch then TypeLoop.Ending.Cancelled else outcome match
      case Outcome.Finished(diagnostics) if note.shape().absent =>
        TypeLoop.Ending.Skipped(t"the text does not parse")

      case Outcome.Finished(diagnostics) =>
        val spared: scala.List[Spared] = note.spared.toList
        val own: scala.List[Remark] = if draft.masks.nil then scala.Nil else within(driver, file)
        val said = remarks(diagnostics, file) ++ kept(file, spared) ++ own
        val parsers: scala.List[Remark] = parsed.lay(scala.Nil)(_.remarks.stdlib)
        val typers = said.filter(!parsers.contains(_)).distinct
        val after: Optional[Shape] = note.shape()
        val moved: Boolean = after.lay(true): after => before.lay(true)(_ != after)
        val taken: Boolean = after.lay(false): after => before.lay(false)(_.lacks(after))
        val partial: Boolean = !draft.masks.nil || !spared.isEmpty

        results.put
          ( document,
            Typed
              ( revision.version, List.from(typers), partial, moved, taken,
                java.lang.System.nanoTime - start ) )

        // A run which spared something is not the document's whole one, which is still to
        // be made.
        TypeLoop.Ending.Finished(!spared.isEmpty)

      case Outcome.Cancelled =>
        TypeLoop.Ending.Cancelled

      case Outcome.Failed(error) =>
        TypeLoop.Ending.Failed(TypeLoop.reason(error))

  // What the typer says within the masks of the draft which was just typed (§4.7): of each
  // which stands for an expression, and whose text is of more than a line, since no less
  // has a statement which is whole and another after it. Its text is typed in its place,
  // which is counted as any other answer from a mask is. On the typer's thread.
  private def within(driver: Interactive, file: Text): scala.List[Remark] =
    settled.getOrElse(file, Unset).lay(scala.Nil): draft =>
      val text: String = draft.written.s

      def several(mask: Masks.Mask): Boolean =
        val end: Int = mask.extent.end.min(text.length)
        mask.named && text.substring(mask.extent.start.min(end), end).nn.trim.nn.indexOf('\n') >= 0

      val masks: scala.List[Masks.Mask] = draft.standing.stdlib.toList.filter(several(_))

      if masks.isEmpty then scala.Nil else
        try
          val found: scala.List[Remark] | Null = driver.ask: session =>
            Optional(session.unit(file.s)).lay(scala.Nil): unit =>
              given context: Contexts.Context = session.context.fresh.setCompilationUnit(unit)

              masks.flatMap: mask =>
                try
                  Inquiry.apart(unit.tpdTree, draft.written, mask).lay(scala.Nil): apart =>
                    spent.addAndGet(Typing.placed)
                    Inquiry.remarked(apart).map(remark(_))
                catch case NonFatal(error) => scala.Nil

          Optional(found).or(scala.Nil)
        catch case NonFatal(error) => scala.Nil

  // The shape the driver has of a source which Fever has not typed in it: nothing to
  // compare, if what it has is this very text; and nothing known, if it has nothing.
  private def seen(driver: Interactive, file: Text, text: Text): Optional[Shape] =
    val had: Optional[Text] = handed.getOrElse(file, Unset).or(read(file))

    had.let: had =>
      try outline(driver, file, had) catch case NonFatal(error) => Unset

  // The tree of a run of a text which parsed is what masks are measured from, until the
  // next. It may have errors of its own: a type which has one in it is not carried
  // (`portable`), and every other is what the typer made of that text.
  private def refer(driver: Interactive, file: Text, text: Text, spared: Boolean): Unit =
    Optional(driver.ask(_.tree(file.s))).lay(references.remove(file).unit): tree =>
      references(file) = Reference(text, tree, spared)

  // What the typer said, when a source's ground was typed, within the bodies a brief run
  // spared: each where it now is, since a spared body is as it was, and has moved by as
  // much as the text before it has grown.
  private def kept(file: Text, spared: scala.List[Spared]): scala.List[Remark] =
    grounds.getOrElse(file, Unset).lay(scala.Nil): ground =>
      ground.remarks.flatMap: remark =>
        val within: Option[Spared] = spared.find: body =>
          body.was <= remark.extent.start && remark.extent.end <= body.was + body.end - body.start

        within.toList.map: body =>
          val moved: Int = body.start - body.was
          remark.copy(extent = Extent(remark.extent.start + moved, remark.extent.end + moved))

  // ── what is not open ─────────────────────────────────────────────────────────────────────

  // A source of the module as it now is on the disk: one which has changed, one which is
  // new, one which is gone, or a document which has been closed and is its file again. It is
  // typed once more in the driver which is kept (§5, §6). `true` if the driver is to be made
  // again instead: something may have been taken from the top of a package.
  override def reread(file: Text): Boolean =
    val known: Boolean = files.containsKey(file)
    val exists: Boolean = java.nio.file.Files.isRegularFile(java.nio.file.Paths.get(file.s).nn)
    val before: Optional[Shape] = shapes.getOrElse(file, Unset).or(disk.getOrElse(file, Unset))
    if exists then files.put(file, java.lang.Boolean.TRUE) else files.remove(file)
    shapes.remove(file)
    handed.remove(file)
    references.remove(file)

    // What every source was typed against is no longer so: none of them has a ground.
    grounds.clear()

    Optional(session.get).lay(false): driver =>
      if !exists then
        disk.remove(file)
        settled.remove(file)
        driver.ask(_.close(file.s))
        known || before.lay(false)(!_.tops.nil) || marred.contains(file)
      else
        val after: Optional[Shape] =
          read(file).let: text =>
            try outline(driver, file, text) catch case NonFatal(error) => Unset

        after.lay(disk.remove(file).unit)(disk(file) = _)
        val renew: Boolean = after.lay(true): after => before.lay(known)(_.lacks(after))

        // The source is typed as its file, and is marred no longer, if that run finishes.
        if renew then true else
          done.incrementAndGet()
          settled.remove(file)

          driver.close(file.s) match
            case Outcome.Finished(_) => marred.remove(file)
            case _                   => marred += file

          marred.contains(file)

  // The typed tier of a source's tokens, from the trees of its last run, which finished and
  // was of the text as it is: made on the session's thread, where those trees are good.
  private def paint(driver: Interactive, file: Text): Optional[Array[Int]^{}] =
    try
      driver.ask: session =>
        Optional(session.unit(file.s)).let: unit =>
          val context = session.context.fresh.setCompilationUnit(unit)
          Colours.typed(unit.source, unit.untpdTree, unit.tpdTree)(using context)
    catch case NonFatal(error) => Unset

  // The typed tier of a document's tokens is made, if it has not been, from the last run of
  // it: which is to have been of `revision`, whole and without masks, and the last of its
  // source.
  // `true` if there are now tokens which there were not. Asked on the typer's thread.
  def colour(document: Text, revision: Revision): Boolean =
    val file = host.file(document)

    val fit: Boolean = !marred.contains(file) && settled.getOrElse(file, Unset).lay(false): draft =>
      draft.masks.nil && draft.spared.isEmpty && draft.text == revision.text

    Optional(results.get(document)).lay(false): result =>
      if !fit || result.version != revision.version || result.masked || result.colours.present
      then false
      else Optional(session.get).lay(false): driver =>
        paint(driver, file).lay(false): colours =>
          results.put(document, result.copy(colours = colours, tint = Colours.stamp(colours)))
          true

  // Whether what is asked is not to be had from the last run of a document, though it was
  // of `revision`, because the run was brief: the place is within a body it spared, or what
  // is asked is of the whole document. A run of the whole is then what answers it. Asked on
  // the typer's thread.
  def wanting(document: Text, revision: Revision, method: Text, offset: Int): Boolean =
    val file = host.file(document)

    !marred.contains(file) && settled.getOrElse(file, Unset).lay(false): draft =>
      val fit: Boolean =
        draft.written == revision.text &&
          Optional(results.get(document)).lay(false)(_.version == revision.version)

      val entire: Boolean = method == Workspace.highlight || method == Workspace.inlay
      def within: Boolean = draft.spared.exists: body => body.start <= offset && offset <= body.end
      fit && !draft.spared.isEmpty && (entire || within)

  // What is asked about an offset of a document (`Inquiry`), or an extent of it which ends
  // at `until`, from the last run of it: which is to have been of `revision`, and the last
  // of its source. An offset within a mask is of nothing, since what was typed there is not
  // what the text has. Nothing, if there is no such run. Asked on the typer's thread.
  def inquire(document: Text, revision: Revision, method: Text, offset: Int, until: Int)
  :   Optional[Data] =

    val file = host.file(document)

    val draft: Optional[Draft] =
      if marred.contains(file) || wanting(document, revision, method, offset) then Unset
      else settled.getOrElse(file, Unset)

    draft.let: draft =>
      val fit: Boolean =
        draft.written == revision.text &&
          Optional(results.get(document)).lay(false)(_.version == revision.version)

      val standing: List[Masks.Mask] = draft.standing
      val masks: List[(Int, Int)] = standing.map: mask => (mask.extent.start, mask.extent.end)

      def about(mask: Masks.Mask): Boolean =
        mask.extent.start <= offset && offset <= mask.extent.end

      val mask: Optional[Masks.Mask] = Optional(standing.stdlib.find(about(_)).orNull)

      val masked: Boolean = mask.present

      if !fit then Unset else Optional(session.get).let: driver =>
        val others: Inquiry.Sources = sources(driver, document)

        try
          driver.ask: session =>
            Optional(session.unit(file.s)).let: unit =>
              given context: Contexts.Context = session.context.fresh.setCompilationUnit(unit)
              val here: String = unit.source.file.nn.path
              val tree: tpd.Tree = unit.tpdTree

              // What is within a mask was not typed with the document: its text is typed
              // now, in its place (§4.4), and what is asked of a place within it is asked
              // of that. Nothing, if the compiler makes nothing of it.
              def placed(mask: Masks.Mask): Optional[Inquiry.Apart] =
                val found: Optional[Inquiry.Apart] =
                  try Inquiry.apart(tree, draft.written, mask)
                  catch case NonFatal(error) => Unset

                if found.present then spent.addAndGet(Typing.placed)
                found

              // What is asked of the whole text is asked of every mask, and not of one.
              val apart: Optional[Inquiry.Apart] =
                if method == Workspace.highlight || method == Workspace.inlay then Unset
                else mask.let(placed(_))

              if method == Workspace.completion then spent.addAndGet(Typing.prompted)

              method match
                case Workspace.hover =>
                  if !masked then Payloads.hover(Inquiry.hover(tree, offset))
                  else Payloads.hover:
                    apart.lay(pyrocosm.Hover(Nil)): apart =>
                      Inquiry.hover(apart.root, offset)(using apart.context)

                // A name is used in the document's tree and in the text of each mask: one
                // within a mask whose text cannot be typed is not known, and nothing is said
                // of it; and what is used within such a mask is not said.
                case Workspace.highlight =>
                  val within: Optional[Inquiry.Apart] = mask.let(placed(_))

                  if masked && within.absent then Payloads.marks(pyrocosm.Marks(Nil)) else
                    val others: scala.List[Inquiry.Apart] =
                      standing.stdlib.toList.filter(!about(_)).flatMap: other =>
                        placed(other).lay(scala.Nil)(scala.List(_))

                    Payloads.marks(Inquiry.marks(tree, offset, masks, within, others))

                // Where a mask's text cannot be typed, nothing is known of what may be
                // written there: more typing may find what is not here.
                case Workspace.completion =>
                  if masked && apart.absent
                  then Payloads.candidates(pyrocosm.Candidates(offset, offset, true, Nil))
                  else
                    val tag: Text = t"$stamp.${offered.incrementAndGet().toString.tt}"
                    val offer: Inquiry.Offer = Inquiry.candidates(offset, tag, apart)
                    offers.put(document, offer)
                    Payloads.candidates(offer.said)

                case Workspace.signature =>
                  if !masked then Payloads.alternatives(Inquiry.alternatives(tree, offset))
                  else Payloads.alternatives:
                    apart.lay(pyrocosm.Alternatives(Nil, Nil)): apart =>
                      Inquiry.alternatives(apart.root, offset)(using apart.context)

                // What is shown within a mask is of its text, typed in its place, as far
                // as the parser read it as it is written.
                case Workspace.inlay =>
                  val whole: Inquiry.Hints = Inquiry.inlays(tree, offset, until, masks)

                  def within(mask: Masks.Mask): Boolean =
                    mask.extent.start <= until && offset <= mask.extent.end

                  val every: Inquiry.Hints =
                    standing.stdlib.toList.filter(within(_)).foldLeft(whole): (said, mask) =>
                      placed(mask).lay(said): apart =>
                        val from: Int = offset.max(mask.extent.start)
                        val to: Int = until.min(mask.extent.end)

                        val unsound: List[(Int, Int)] = List((apart.sound, mask.extent.end))

                        val part: Inquiry.Hints =
                          Inquiry.inlays(apart.root, from, to, unsound, apart.source)
                            ( using apart.context )

                        Inquiry.joined(said, part)

                  val tag: Text = t"$stamp.${offered.incrementAndGet().toString.tt}"
                  val shown: Inquiry.Shown = Inquiry.shown(tag, every)
                  shows.put(document, (revision.version, shown))
                  Payloads.inlays(shown.said)

                case _ =>
                  val typal: Boolean = method == Workspace.typeDefinition

                  if !masked then Payloads.sites(Inquiry.sites(tree, offset, typal, here, others))
                  else Payloads.sites:
                    apart.lay(pyrocosm.Sites(Nil, Nil)): apart =>
                      Inquiry.sites(apart.root, offset, typal, here, others)(using apart.context)
        catch case NonFatal(error) => Unset

  // What text the driver has of another source, and so what a place in it is of: a
  // version of the editor's buffer, if it is that; the digest of the text, if it is
  // known; and nothing, for a source which is not the module's, and does not change.
  private def sources(driver: Interactive, document: Text): Inquiry.Sources =
    new Inquiry.Sources:
      private def text(path: Text): Optional[Text] =
        val other: Text = driver.name(path.s).tt

        settled.getOrElse(other, Unset).let(_.written).or(handed.getOrElse(other, Unset)).or:
          if files.containsKey(other) then read(other) else Unset

      def basis(path: Text): Optional[Inquiry.Basis] =
        text(path).lay(Inquiry.Basis()): text =>
          val version: Optional[Int] = host.version(document, driver.name(path.s).tt, text)

          if version.present then Inquiry.Basis(version)
          else Inquiry.Basis(Unset, Inquiry.digest(text))

      def parsed(path: Text): Optional[untpd.Tree] =
        text(path).let: text =>
          val parsed = driver.parse(driver.name(path.s), text.s)
          Typing.tidy(parsed.context)
          parsed.tree

  // More of a candidate which was offered for a document, by its reference: which is to be
  // of the last offer made for the document, and of the driver there is, since what a
  // candidate is of is the driver's. Nothing, if it is not. Asked on the typer's thread.
  def picked(document: Text, reference: Text): Optional[Data] =
    val file = host.file(document)

    Optional(offers.get(document)).let(_(reference)).let: offered =>
      Optional(session.get).let: driver =>
        try
          driver.ask: session =>
            Optional(session.unit(file.s)).let: unit =>
              given context: Contexts.Context = session.context.fresh.setCompilationUnit(unit)
              Payloads.hover(Inquiry.picked(offered))
        catch case NonFatal(error) => Unset

  // More of something which was shown in a document and is not written there, by its
  // reference: which is to be of what was last shown there, of the text of `version`, which
  // is the one the document is typed at, and of the driver there is. Nothing, if it is
  // not. Asked on the typer's thread.
  def detailed(document: Text, version: Int, reference: Text): Optional[Data] =
    val file = host.file(document)

    val made: Optional[Inquiry.Made] = Optional(shows.get(document)).let: (shown, hints) =>
      if shown != version then Unset else hints(reference)

    made.let: made =>
      Optional(session.get).let: driver =>
        val others: Inquiry.Sources = sources(driver, document)

        try
          driver.ask: session =>
            Optional(session.unit(file.s)).let: unit =>
              given context: Contexts.Context = session.context.fresh.setCompilationUnit(unit)
              Payloads.inlaid(Inquiry.detailed(made, unit.source.file.nn.path, others))
        catch case NonFatal(error) => Unset

  // A document is closed: what was made of it is let go.
  def close(document: Text): Unit =
    results.remove(document)
    offers.remove(document)
    shows.remove(document).unit
