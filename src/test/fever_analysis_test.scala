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

import soundness.*

import affirmations.trueFalseAffirmation
import dysasymptotics.linearSize

// The analysis (doc/lsp.md §8): the half of the language server which knows the compiler.
object AnalysisTests extends Suite(m"Fever analysis tests"):
  // Where the Scala library was loaded from, which under fume and under plain `java` alike is
  // the suite's own jar: the classpath the parser's definitions are read from.
  val library: Text =
    val domain = Universal.getClass(scala.Predef).getProtectionDomain.nn
    java.io.File(domain.getCodeSource.nn.getLocation.nn.toURI).getPath.nn.tt

  // Soundness's own syntax, which is what Fever is for: capture sets among it.
  val options: List[Text] =
    List
      ( t"-classpath", library, t"-new-syntax", t"-experimental", t"-Ycc-new",
        t"-language:experimental.captureChecking", t"-language:experimental.separationChecking" )

  val sound: Text = t"""package example

import scala.collection.mutable

// A comment
object Greeter:
  val greeting: String = "Hello"

  def greet(name: String): String =
    val message = greeting + ", " + name
    message

class Holder(val first: Object^, val second: Object^, val none: Object^{}):
  def both: Object^{first, second} = first
"""

  // Each kind of definition an outline has, and each kind of fold.
  val rich: Text = t"""package example.inner

import scala.collection.mutable
import scala.util.Try

/** A greeter,
 *  documented.
 */
object Greeter:
  val greeting: String = "Hello"
  var count = 0
  val (left, right) = (1, 2)

  // one
  // two
  @deprecated("use greet", "1.0")
  def hail(name: String): String = greet(name)

  def greet(name: String): String =
    val message = greeting + ", " + name
    message

trait Shape:
  type Area
  def area: Area

enum Colour:
  case Red, Green
  case Custom(hex: String)

class Holder[element](val first: element):
  given ordering: Ordering[Int] = Ordering.Int

  extension (value: Int)
    def twice: Int = value*2

  def choose(flag: Boolean): Int = flag match
    case true  => 1
    case false => 0
"""

  // Definitions which have no parameters, and some which have.
  val plain: Text = t"""package p

object Plain:
  val one: Int = 1

object Braced { val two: Int = 2 }

object Extending extends Runnable:
  def run(): Unit = ()

class Bare:
  def three: Int = 3

class Empty()

class Typed[item](first: item) extends Runnable:
  def run(): Unit = ()

trait Shape:
  def area: Double

trait Sized[size] extends Shape

enum Colour:
  case Red
"""

  // Givens which have no names.
  val nameless: Text = t"""package p

given Ordering[String]:
  def compare(left: String, right: String): Int = left.compareTo(right)

given Ordering[Int] = Ordering.Int

given Ordering[Long] with
  def compare(left: Long, right: Long): Int = 0

given Ordering[scala.collection.immutable.Map[String, scala.collection.immutable.Seq[Int]]]:
  def compare(left: Map[String, Seq[Int]], right: Map[String, Seq[Int]]): Int = 0
"""

  // A text to be broken: a body of several statements, a call with arguments, a comment.
  val ample: Text = t"""package example

import scala.collection.mutable

/* A comment */
object Greeter:
  val greeting: String = "Hello"

  def greet(name: String): String =
    val message = greeting + ", " + name
    message

  def twice(n: Int): Int = compute(n, 2)

class Holder(val first: Object^, val second: Object^, val none: Object^{}):
  def both: Object^{first, second} = first
"""

  def run(): Unit =
    suite(m"Extents"):
      val insertion = Edit(10, 10, t"abc")
      val deletion = Edit(10, 14, t"")

      test(m"an extent before an edit stays"):
        Extent(2, 10).after(insertion)

      . assert(_ == Extent(2, 10))

      test(m"an extent after an edit moves by its change in length"):
        (Extent(10, 12).after(insertion), Extent(14, 20).after(deletion))

      . assert(_ == (Extent(13, 15), Extent(10, 16)))

      test(m"an extent which encloses an edit grows or shrinks by it"):
        (Extent(4, 20).after(insertion), Extent(4, 20).after(deletion))

      . assert(_ == (Extent(4, 23), Extent(4, 16)))

      test(m"an extent which an edit cuts across is not guessed at"):
        Extent(12, 20).after(deletion)

      . assert(_ == Unset)

    suite(m"Revisions"):
      val revision = Revision(t"one\ntwo\r\nthree", 1)

      test(m"an edit replaces what is between its offsets"):
        revision.revise(Edit(4, 7, t"deux"), 2).let(_.text)

      . assert(_ == t"one\ndeux\r\nthree")

      test(m"a revision has the version it was made with"):
        revision.revise(Edit(0, 0, t""), 7).let(_.version)

      . assert(_ == 7)

      test(m"the edits of one change are each in the offsets the last one left"):
        revision.revise(List(Edit(0, 3, t"1"), Edit(2, 5, t"2")), 2).let(_.text)

      . assert(_ == t"1\n2\r\nthree")

      test(m"an edit past the end of the text is refused"):
        revision.revise(Edit(10, 99, t"x"), 2)

      . assert(_ == Unset)

      test(m"an edit whose end is before its start is refused"):
        revision.revise(Edit(5, 4, t"x"), 2)

      . assert(_ == Unset)

      test(m"a line is found from an offset"):
        List(0, 3, 4, 8, 9, 14).map(revision.line(_))

      . assert(_ == List(0, 0, 1, 1, 2, 2))

      test(m"a line's extent has neither its line feed nor its carriage return"):
        List(0, 1, 2).map(revision.extent(_))

      . assert(_ == List(Extent(0, 3), Extent(4, 7), Extent(9, 14)))

      test(m"a text which ends with a line break has an empty last line"):
        val ended = Revision(t"one\n", 1)
        (ended.line(4), ended.extent(1))

      . assert(_ == (1, Extent(4, 4)))

    suite(m"Parsing"):
      val parsing: Parsing = Parsing(options).or(panic(m"the compiler refused the options"))
      def parse(text: Text): Parsed = parsing.parse(t"/example/Example.scala", Revision(text, 1))

      test(m"a sound text, with capture sets of none and of two, has no remarks"):
        parse(sound).remarks

      . assert(_ == Nil)

      test(m"a text is read in every syntax before its module's options are known"):
        val text: Text =
          t"""package example

class Box(tracked val value: AnyRef^):
  consume def take(): Unit = ()
  update def put(next: Int): Unit = ()

def kept(erased proof: Int): Unit = ()
def lent(box: Box^): Box^{box} = box
"""

        Parsing(Counsellor.standing).let: parsing =>
          parsing.parse(t"/example/Box.scala", Revision(text, 1)).remarks.map(_.message)

      . assert(_ == Nil)

      test(m"an editor's compiler is given a module's options without its plugins"):
        Counsellor.editing
          ( List
              ( t"-deprecation", t"-Xplugin:/store/flare.jar", t"-P:flare:strict",
                t"-language:experimental.modularity", t"-Xplugin:/store/probably.jar" ) )

      . assert(_ == List(t"-deprecation", t"-language:experimental.modularity"))

      test(m"a parse is of the revision it was given"):
        parsing.parse(t"/example/Example.scala", Revision(sound, 12)).version

      . assert(_ == 12)

      test(m"a syntax error is a remark, with where it is"):
        parse(t"object Broken:\n  def f(x: Int: Int = x\n").remarks.map: remark =>
          (remark.severity, remark.extent)

      . assert(_ == List((Remark.Severity.Error, Extent(29, 30))))

      test(m"every token has an extent within the text, and they are in order"):
        val lexemes = parse(sound).lexemes
        var ordered = lexemes.size > 40
        var index = 0

        while index < lexemes.size do
          val start = lexemes.starts.readUnchecked(index)
          val end = lexemes.ends.readUnchecked(index)
          if start > end || end > sound.length then ordered = false
          if index > 0 && lexemes.starts.readUnchecked(index - 1) > start then ordered = false
          index += 1

        ordered

      . assert(_ == true)

      test(m"a comment is kept with the parse, and is no token"):
        parse(sound).comments.map: extent => sound.s.substring(extent.start, extent.end).nn.tt

      . assert(_ == List(t"// A comment"))

      test(m"the parser's context keeps no source between parses, even of texts with errors"):
        for index <- 1 to 20 do
          val parsed = parse(t"object Broken$index:\n  def f(x: Int: Int = \"x\n")
          parsed.lexemes
          parsed.outline

        parsing.remembered

      . assert(_ == 0)

    suite(m"Outlines"):
      val parsing: Parsing = Parsing(options).or(panic(m"the compiler refused the options"))
      def parse(text: Text): Parsed = parsing.parse(t"/example/Example.scala", Revision(text, 1))

      val parsed: Parsed = parse(rich)
      val items: List[Outline.Item] = parsed.outline.items
      def slice(extent: Extent): Text = rich.s.substring(extent.start, extent.end).nn.tt
      def item(index: Int): Outline.Item = items.stdlib(index)

      test(m"the varied text parses with no remarks"):
        parsed.remarks

      . assert(_ == Nil)

      test(m"each member is an item, in the order of the text, and bodies' locals are not"):
        items.map(_.name)

      . assert:
          _ ==
            List
              ( t"example.inner", t"Greeter", t"greeting", t"count", t"left", t"right", t"hail",
                t"greet", t"Shape", t"Area", t"area", t"Colour", t"Red", t"Green", t"Custom",
                t"Holder", t"ordering", t"extension (value: Int)", t"twice", t"choose" )

      test(m"an item's address has `#` after a type and `.` after a term or a package"):
        items.map(_.key.or(t"-"))

      . assert:
          _ ==
            List
              ( t"example.inner", t"example.inner.Greeter", t"example.inner.Greeter.greeting",
                t"example.inner.Greeter.count", t"example.inner.Greeter.left",
                t"example.inner.Greeter.right", t"example.inner.Greeter.hail",
                t"example.inner.Greeter.greet", t"example.inner.Shape",
                t"example.inner.Shape#Area", t"example.inner.Shape#area", t"example.inner.Colour",
                t"example.inner.Colour.Red", t"example.inner.Colour.Green",
                t"example.inner.Colour.Custom", t"example.inner.Holder",
                t"example.inner.Holder#ordering", t"-", t"example.inner.Holder#twice",
                t"example.inner.Holder#choose" )

      test(m"a definition with no name has no address, and nor has what is within it"):
        val text = t"package p\n\ngiven Ordering[Int]:\n  def compare(a: Int, b: Int): Int = 0\n"
        parse(text).outline.items.map(_.key.or(t"-"))

      . assert(_ == List(t"p", t"-", t"-"))

      test(m"a nested package's address is within the outer's, and a top-level name's is itself"):
        val text = t"val top = 1\n\npackage outer:\n  package inner:\n    object Thing\n"
        parse(text).outline.items.map(_.key.or(t"-"))

      . assert(_ == List(t"top", t"outer", t"outer.inner", t"outer.inner.Thing"))

      test(m"an item's ordinal is its place among them"):
        items.map(_.ordinal)

      . assert(_ == List.from(0 to 19))

      test(m"each item names the item it is within"):
        items.map(_.parent.or(-1))

      . assert(_ == List(-1, 0, 1, 1, 1, 1, 1, 1, 0, 8, 8, 0, 11, 11, 11, 0, 15, 15, 17, 15))

      test(m"each item has its sort"):
        items.map(_.sort)

      . assert:
          import Outline.Sort.*

          _ ==
            List
              ( Package, Object, Value, Variable, Value, Value, Method, Method, Trait, Type,
                Method, Enum, Case, Case, Case, Class, Given, Extension, Method, Method )

      test(m"a definition's detail is what is written between its name and its body"):
        List(2, 3, 7, 14, 15, 16).map(item(_).detail)

      . assert:
          _ ==
            List
              ( t": String", t"", t"(name: String): String", t"(hex: String)",
                t"[element](val first: element)", t": Ordering[Int]" )

      test(m"a class, a trait, an enumeration or an object with no parameters has no detail"):
        val wanted =
          List
            ( t"Plain", t"Braced", t"Extending", t"Bare", t"Empty", t"Typed", t"Shape", t"Sized",
              t"Colour" )

        parse(plain).outline.items.filter { item => wanted.has(item.name) }.map(_.detail)

      . assert(_ == List(t"", t"", t"", t"", t"()", t"[item](first: item)", t"", t"[size]", t""))

      test(m"a given which has no name is called by what is written of it before its body"):
        parse(nameless).outline.items.filter(_.sort == Outline.Sort.Given).map(_.name)

      . assert:
          _ ==
            List
              ( t"given Ordering[String]", t"given Ordering[Int]", t"given Ordering[Long]",
                t"given Ordering[scala.collection.immutable.Map[S…" )

      test(m"an item's naming extent is of its name"):
        items.filter(_.sort != Outline.Sort.Extension).all: item => slice(item.naming) == item.name

      . assert(_ == true)

      test(m"an item's extent is of the whole definition, annotations and body included"):
        slice(item(6).extent)

      . assert:
          val annotation = t"@deprecated(\"use greet\", \"1.0\")\n"
          _ == annotation + t"  def hail(name: String): String = greet(name)"

      test(m"only what is annotated as deprecated is deprecated"):
        items.filter(_.deprecated).map(_.name)

      . assert(_ == List(t"hail"))

      test(m"what is on several lines folds: imports, comments, definitions and blocks"):
        parsed.outline.folds.map: fold =>
          val revision = parsed.revision
          (fold.sort, revision.line(fold.extent.start), revision.line(fold.extent.end))

      . assert:
          import Outline.Folding.*

          _ ==
            List
              ( (Imports, 2, 3), (Comment, 5, 7), (Region, 8, 20), (Comment, 13, 14),
                (Region, 15, 16), (Region, 18, 20), (Region, 19, 20), (Region, 22, 24),
                (Region, 26, 28), (Region, 30, 38), (Region, 33, 34), (Region, 36, 38) )

      val within: Int = rich.s.indexOf("greeting +") + 3
      val chain: List[Extent] = parsing.chains(parsed, List(within)).head.or(Nil)

      test(m"the innermost extent about an offset is the token it is in"):
        chain.head.let(slice(_))

      . assert(_ == t"greeting")

      test(m"each extent of a chain encloses the one before it, and is not the same"):
        chain.zip(chain.skip(1)).all: (inner, outer) => outer.encloses(inner) && outer != inner

      . assert(_ == true)

      test(m"a chain passes through the expression and the object about the offset"):
        List(t"greeting + \", \" + name", t"object Greeter:").map: start =>
          chain.exists(slice(_).starts(start))

      . assert(_ == List(true, true))

      test(m"a chain ends with the whole text"):
        chain.last

      . assert(_ == Extent(0, rich.length))

    suite(m"Carrying"):
      val parsing: Parsing = Parsing(options).or(panic(m"the compiler refused the options"))
      val path: Text = t"/example/Example.scala"

      // The parse of a text, carried through an edit to it, if it may be.
      def carry(text: Text, edit: Edit): Optional[Parsed] =
        val before = Revision(text, 1)
        val after = before.revise(edit, 2).or(panic(m"the edit is not of the text"))
        parsing.carry(parsing.parse(path, before), List(edit), after)

      // The edit which puts one text for the first of another within a text.
      def swap(text: Text, old: Text, replacement: Text): Edit =
        val start = text.s.indexOf(old.s)

        if start < 0 then panic(m"the text has no $old")
        else Edit(start, start + old.length, replacement)

      def carried(text: Text, old: Text, replacement: Text): Boolean =
        carry(text, swap(text, old, replacement)).present

      // Everything which is asked of a parse: of a carried parse it is to be what it is of a
      // parse of the same text.
      def told(parsed: Parsed): List[Text] = Soak.told(parsing, parsed, 5)

      def fresh(parsed: Parsed): Parsed = parsing.parse(path, parsed.revision)

      // Where `name` is used in a body, as the argument of `greet(name)`.
      val used: Int = rich.s.indexOf("greet(name)") + 6

      test(m"a comment which is written further is carried"):
        carried(rich, t"// one", t"// one, and more")

      . assert(_ == true)

      test(m"a comment of several lines which is edited within a line is carried"):
        carried(rich, t"A greeter,", t"A  greeter, of sorts")

      . assert(_ == true)

      test(m"a comment which is ended early is not carried"):
        carried(rich, t"A greeter,", t"A */ greeter,")

      . assert(_ == false)

      test(m"a comment which gains a line is not carried"):
        carried(rich, t"// one", t"// one\n  // and a half")

      . assert(_ == false)

      test(m"a name which is used in a body, and is written further, is carried"):
        carried(rich, t"greet(name)", t"greet(names)")

      . assert(_ == true)

      test(m"a name which a definition has is not carried, since the outline shows it"):
        carried(rich, t"def hail", t"def hails")

      . assert(_ == false)

      test(m"a parameter's name is not carried, since the outline shows it in the detail"):
        carried(rich, t"flag: Boolean", t"flags: Boolean")

      . assert(_ == false)

      test(m"a name which becomes a keyword is not carried"):
        carried(rich, t"+ name", t"+ new")

      . assert(_ == false)

      test(m"a name which becomes one the parser knows by its spelling is not carried"):
        carried(rich, t"+ name", t"+ inline")

      . assert(_ == false)

      test(m"a name which gains a capital is not carried, since a pattern is read by that"):
        carried(rich, t"+ name", t"+ Name")

      . assert(_ == false)

      test(m"a name which becomes two is not carried"):
        carried(rich, t"+ name", t"+ na me")

      . assert(_ == false)

      test(m"the text of a string in a body is carried"):
        carried(rich, t"\"Hello\"", t"\"Hello there\"")

      . assert(_ == true)

      test(m"a string which is ended early is not carried"):
        carried(rich, t"\"Hello\"", t"\"Hel\"lo\"")

      . assert(_ == false)

      test(m"a string which becomes an interpolated one is not carried"):
        carried(rich, t"\"Hello\"", t"s\"Hello\"")

      . assert(_ == false)

      test(m"a string in an annotation is not carried, since the outline reads the annotation"):
        carried(rich, t"use greet", t"use greeting")

      . assert(_ == false)

      test(m"the text of an interpolated string is not carried"):
        val text = "object One:\n  def one(n: Int) = s\"a $n b\"\n".tt
        carried(text, "a $".tt, "aa $".tt)

      . assert(_ == false)

      test(m"more space between two tokens which had some is carried"):
        carried(rich, t"greeting + \", \"", t"greeting  + \", \"")

      . assert(_ == true)

      test(m"the first space between two tokens which had none is not carried"):
        carried(rich, t"value*2", t"value *2")

      . assert(_ == false)

      test(m"the last space between two tokens is not carried"):
        carried(rich, t"greeting + \", \"", t"greeting+ \", \"")

      . assert(_ == false)

      test(m"space which begins a line is not carried, since it is the line's indentation"):
        carried(rich, t"    message\n", t"     message\n")

      . assert(_ == false)

      test(m"a text with markup in it is not carried"):
        val text = t"object One:\n  val one = <a>b</a> // one\n"
        carried(text, t"// one", t"// ones")

      . assert(_ == false)

      test(m"an edit which leaves the text as it was is carried"):
        carry(rich, Edit(14, 18, t"e.in")).let(_.version)

      . assert(_ == 2)

      test(m"a carried parse has the tree of the parse it was carried from, and the new text"):
        carry(rich, Edit(used + 4, used + 4, t"s")).let: parsed =>
          (parsed.carried, parsed.shifts, parsed.revision.text.s.contains("greet(names)"))

      . assert(_ == (true, List(Shift(used, used + 4, 1)), true))

      test(m"what is asked of a carried parse is what a parse of the same text gives"):
        carry(rich, swap(rich, t"greet(name)", t"greet(names)")).let: parsed =>
          told(parsed) == told(fresh(parsed))

      . assert(_ == true)

      test(m"a line put again with one name in it written further is carried, as that name is"):
        val line = t"  def hail(name: String): String = greet(name)"
        val again = t"  def hail(name: String): String = greet(names)"
        carry(rich, swap(rich, line, again)).let(_.shifts)

      . assert(_ == List(Shift(used, used + 4, 1)))

      test(m"edits to one piece, one after another, are one shift"):
        val first = Edit(used + 4, used + 4, t"s")
        val second = Edit(used + 5, used + 5, t"x")
        val third = Edit(used, used + 1, t"")
        val before = Revision(rich, 1)
        val after = before.revise(List(first, second, third), 2).or(panic(m"not of the text"))

        parsing.carry(parsing.parse(path, before), List(first, second, third), after).let: parsed =>
          (parsed.shifts, told(parsed) == told(fresh(parsed)))

      . assert(_ == (List(Shift(used, used + 4, 1)), true))

      // Every edit of one character which can be made to the text: a letter, a space, a quote
      // or a star put in at each offset, and the character at each taken out. Whatever is
      // carried is held to what a parse of the same text gives; and a good many are carried.
      test(m"of every edit of one character, none is carried to anything a parse would not give"):
        val before = Revision(rich, 1)
        val parsed = parsing.parse(path, before)
        var carries = 0
        var wrong: List[Text] = Nil
        val texts = List(t"x", t" ", t"\"", t"*", t"/", t"_", t"X")

        def attempt(edit: Edit): Unit =
          before.revise(edit, 2).let: after =>
            parsing.carry(parsed, List(edit), after).let: carried =>
              carries += 1

              if told(carried) != told(fresh(carried))
              then wrong = t"${edit.start}-${edit.end} '${edit.text}'" :: wrong

        for offset <- 0 to rich.length do
          texts.each: text => attempt(Edit(offset, offset, text))
          if offset < rich.length then attempt(Edit(offset, offset + 1, t""))

        (wrong.reverse, carries > 500)

      . assert(_ == (Nil, true))

      // Edits made one after another, wherever a rule of chance puts them, each to the text
      // the last carried one left: a parse is carried from a carried parse, through pieces
      // which differ, and is held each time to what a parse of the same text gives. An edit
      // which is not carried is not made, so the text stays one which parses.
      test(m"of edits made one after another, each carried parse is what a parse would give"):
        var seed = 20261230L
        var current = parsing.parse(path, Revision(rich, 1))
        var carries = 0
        var most = 0
        var wrong: List[Text] = Nil
        val texts = List(t"x", t" ", t"y", t"e", t"  ", t"X", t"_", t"1")

        def chance(bound: Int): Int =
          seed = seed*6364136223846793005L + 1442695040888963407L
          ((seed >>> 33)%bound).toInt

        for step <- 1 to 1500 do
          val length = current.revision.length
          val offset = chance(length + 1)

          val edit =
            if chance(4) == 0 && offset < length then Edit(offset, offset + 1, t"")
            else Edit(offset, offset, texts.stdlib(chance(8)))

          current.revision.revise(edit, step + 1).let: after =>
            parsing.carry(current, List(edit), after).let: carried =>
              carries += 1
              most = most.max(carried.shifts.stdlib.length)
              if told(carried) != told(fresh(carried)) then wrong = t"step $step" :: wrong
              current = carried

          // A parse which has been carried through as many pieces as may be is made again.
          if current.shifts.stdlib.length >= Carry.most then current = fresh(current)

        (wrong.reverse, carries > 300, most > 16)

      . assert(_ == (Nil, true, true))

    suite(m"Masks"):
      val parsing: Parsing = Parsing(options).or(panic(m"the compiler refused the options"))
      val path: Text = t"/example/Example.scala"
      import Masks.{Form, Mask, Piece}

      // A text with one text put for the first of another within it.
      def swap(text: Text, old: Text, replacement: Text): Text =
        val start = text.s.indexOf(old.s)

        if start < 0 then panic(m"the text has no $old") else
          (text.s.substring(0, start).nn + replacement.s + text.s.substring(start + old.length)).tt

      // The parse of the last of these texts, each parsed with the parse of the one before.
      def follow(texts: List[Text]): Parsed =
        var parsed: Optional[Parsed] = Unset
        var version = 0

        texts.each: text =>
          version += 1
          parsed = parsing.parse(path, Revision(text, version), parsed)

        parsed.or(panic(m"no text was given"))

      // The masks of a parse, each as its form and what of the text it covers.
      def masks(parsed: Parsed): List[(Form, Text)] =
        parsed.masks.map: mask =>
          (mask.form, parsed.revision.text.s.substring(mask.extent.start, mask.extent.end).nn.tt)

      def masked(old: Text, replacement: Text): List[(Form, Text)] =
        masks(follow(List(ample, swap(ample, old, replacement))))

      def names(parsed: Parsed): List[Text] = parsed.outline.items.map(_.name)

      val all: List[Text] =
        List(t"example", t"Greeter", t"greeting", t"greet", t"twice", t"Holder", t"both")

      val unclosed: Text = swap(ample, t"compute(n, 2)", t"compute(n, 2")
      val both: Text = swap(unclosed, t"greeting + ", t"greeting + (")
      val three: Text = swap(both, t"+ name", t"+ name +")

      test(m"two texts which are the same differ nowhere"):
        Masks.differ(ample, ample)

      . assert(_ == Unset)

      test(m"two texts differ between the start they share and the end they share"):
        Masks.differ(t"val a = foo(1)\n", t"val a = foo(1, 22)\n")

      . assert(_ == Piece(Extent(13, 13), Extent(13, 17), Unset, true))

      test(m"text taken out is a piece which is now nothing"):
        Masks.differ(t"val a = foo(1)\n", t"val a = foo(1\n")

      . assert(_ == Piece(Extent(13, 14), Extent(13, 13), Unset, true))

      // The line put in begins as the line after it does, so it is the same text at five
      // places: it is taken to be the whole line.
      test(m"a line put in which begins as the next does is taken to be that line"):
        Masks.differ(t"a\n  bar\n  baz\n", t"a\n  bar\n  bat(\n  baz\n")

      . assert(_ == Piece(Extent(8, 8), Extent(8, 15), Unset, true))

      val damage: List[Piece] = List(Piece(Extent(10, 12), Extent(10, 15), Unset, false))

      test(m"a change after a piece of damage leaves it, and is a piece of its own"):
        Masks.compose(damage, Piece(Extent(20, 20), Extent(20, 21), Unset, true))

      . assert(_ == damage + List(Piece(Extent(17, 17), Extent(20, 21), Unset, true)))

      val moved: Piece = Piece(Extent(10, 12), Extent(8, 13), Unset, false)

      test(m"a change before a piece of damage moves it"):
        Masks.compose(damage, Piece(Extent(2, 4), Extent(2, 2), Unset, true))

      . assert(_ == List(Piece(Extent(2, 4), Extent(2, 2), Unset, true), moved))

      test(m"a change which touches a piece of damage is one piece with it"):
        Masks.compose(damage, Piece(Extent(15, 15), Extent(15, 16), Unset, true))

      . assert(_ == List(Piece(Extent(10, 12), Extent(10, 16), Unset, true)))

      test(m"a change which reaches beyond a piece of damage is one piece with it"):
        Masks.compose(damage, Piece(Extent(8, 18), Extent(8, 9), Unset, true))

      . assert(_ == List(Piece(Extent(8, 15), Extent(8, 9), Unset, true)))

      test(m"a piece which is as it was is no piece"):
        Masks.trim(Piece(Extent(2, 5), Extent(2, 5), Unset, true), t"a bcd e", t"a bcd e")

      . assert(_ == Unset)

      test(m"a piece is no more than what differs"):
        Masks.trim(Piece(Extent(2, 5), Extent(2, 6), Unset, true), t"a bcd e", t"a bxxd e")

      . assert(_ == Piece(Extent(3, 4), Extent(3, 5), Unset, true))

      val filling: List[Mask] =
        List
          ( Mask(Extent(4, 13), Form.Expression, Extent(4, 13), true),
            Mask(Extent(14, 17), Form.Insertion, Extent(14, 14), false) )

      test(m"a text which is filled is as long, has its line breaks, and a name for an expression"):
        Masks.fill(t"a = foo(\n  1) bcd e", filling)

      . assert(_ == t"a = x   \n         e")

      test(m"a tree which ends with the placeholder ends, in the text, where its mask does"):
        val mask = Mask(Extent(4, 13), Form.Expression, Extent(4, 13), true)
        (mask.stretch(Extent(4, 5)), mask.stretch(Extent(0, 5)), mask.stretch(Extent(0, 3)))

      . assert(_ == (Extent(4, 13), Extent(0, 13), Extent(0, 3)))

      test(m"of two masks, one within the other, the one which encloses is kept"):
        Masks.join(List(Mask(Extent(6, 8), Form.Expression, Extent(6, 8), true)) + filling)

      . assert(_ == filling)

      test(m"masks which overlap, neither within the other, are no masks"):
        Masks.join(List(Mask(Extent(10, 15), Form.Expression, Extent(10, 15), true)) + filling)

      . assert(_ == Unset)

      test(m"an argument which is being added masks the expression it follows"):
        masked(t"compute(n, 2)", t"compute(n, 2, )")

      . assert(_ == List((Form.Expression, t"2, ")))

      test(m"a bracket which is not closed masks the expression it opens"):
        masked(t"greeting + ", t"greeting + (")

      . assert(_ == List((Form.Expression, t"(\", \"")))

      test(m"a string which is not closed masks the body it is"):
        masked(t"\"Hello\"", t"\"Hello")

      . assert(_ == List((Form.Body, t"\"Hello")))

      test(m"a statement put into a body, which does not parse, is an insertion"):
        masked(t"    message\n", t"    foo(\n    message\n")

      . assert(_ == List((Form.Insertion, t"    foo(\n")))

      test(m"a member put between two, which does not parse, is an insertion"):
        masked(t"  def twice", t"  def broken(x: Int: Int = x\n\n  def twice")

      . assert(_ == List((Form.Insertion, t"  def broken(x: Int: Int = x\n\n")))

      test(m"a definition begun at the end of the text is an insertion"):
        masked(t"= first\n", t"= first\n\ndef f(\n")

      . assert(_ == List((Form.Insertion, t"\ndef f(\n")))

      val member: Text =
        t"def greet(name: String: String =\n    val message = greeting + \", \" + name\n    message"

      test(m"a signature which does not parse masks its member"):
        masked(t"(name: String): String", t"(name: String: String")

      . assert(_ == List((Form.Member, member)))

      test(m"a comment whose end is taken away is masked whole"):
        masked(t"/* A comment */", t"/* A comment /")

      . assert(_ == List((Form.Insertion, t"/* A comment /")))

      test(m"a comment which is ended early is masked with what then follows it"):
        masked(t"/* A comment */", t"/* A */ comment */")

      . assert(_ == List((Form.Insertion, t"/* A */ comment */")))

      test(m"a class whose header does not parse is not masked"):
        masked(t"class Holder(val first", t"class Holder(val first:")

      . assert(_ == Nil)

      test(m"the outline of a text with a mask is of everything outside it"):
        names(follow(List(ample, swap(ample, t"    message\n", t"    foo(\n    message\n"))))

      . assert(_ == all)

      test(m"a member which is masked is not in the outline, and every other is"):
        names(follow(List(ample, swap(ample, t"(name: String): String", t"(name: String: String"))))

      . assert(_ == all.filter(_ != t"greet"))

      test(m"without a mask, what follows the fault is lost to the outline"):
        names(follow(List(unclosed)))

      . assert(_ == List(t"example", t"Greeter", t"greeting", t"greet", t"twice"))

      test(m"a text which has never parsed has no masks"):
        (follow(List(unclosed)).masks, follow(List(unclosed, both)).masks)

      . assert(_ == (Nil, Nil))

      // A definition typed a key at a time, each text parsed with the parse of the one before:
      // the damage is one piece, and what is masked at the end is the body which is unfinished.
      test(m"of a definition typed a key at a time, the body is masked, and its name is known"):
        val typed: Text = t"  val x = foo(1, "

        val texts: List[Text] = List.from(1 to typed.length).map: count =>
          swap(ample, t"  def twice", t"${typed.s.substring(0, count).nn}\n\n  def twice")

        val parsed = follow(List(ample) + texts)
        (masks(parsed), names(parsed).has(t"x"), parsed.basis.lay(0)(_.damage.stdlib.length))

      . assert(_ == (List((Form.Body, t"foo(1, ")), true, 1))

      test(m"two faults, made one after the other, are two masks"):
        masks(follow(List(ample, unclosed, both)))

      . assert(_ == List((Form.Expression, t"(\", \""), (Form.Body, t"compute(n, 2")))

      test(m"and a third is a third, the two before it keeping theirs"):
        masks(follow(List(ample, unclosed, both, three)))

      . assert(_.stdlib.map(_(1)) == scala.List(t"(\", \"", t"name +", t"compute(n, 2"))

      test(m"more pieces of damage than a few have no masks"):
        val fourth = swap(three, t"\"Hello\"", t"\"Hello")
        val fifth = swap(fourth, t"= first", t"= (first")
        val parsed = follow(List(ample, unclosed, both, three, fourth, fifth))
        (parsed.masks, parsed.basis.lay(0)(_.damage.stdlib.length))

      . assert(_ == (Nil, 5))

      // Seventeen brackets, each put in on a line of its own and each parsed: the damage is in
      // seventeen places, which is one more than are kept apart.
      test(m"damage in more places than are kept apart is one piece"):
        def lines(count: Int): List[Text] = List.from(1 to 40).map: line =>
          val open = if line%2 == 0 && line <= count*2 then t"(" else t""
          t"val v$line = $open$line\n"

        val parsed = follow(List.from(0 to 17).map(lines(_).join))
        (parsed.sound, parsed.masks, parsed.basis.lay(0)(_.damage.stdlib.length))

      . assert(_ == (false, Nil, 1))

      test(m"a text which is mended has no masks, and is measured from nothing"):
        val parsed = follow(List(ample, unclosed, both, unclosed, ample))
        (parsed.sound, parsed.masks, parsed.basis.absent)

      . assert(_ == (true, Nil, true))

      test(m"what the parser says of a masked text is what it says of the text as it is"):
        val parsed = follow(List(ample, unclosed, both))
        (parsed.remarks == parsing.parse(path, parsed.revision).remarks, parsed.remarks.nil)

      . assert(_ == (true, false))

      test(m"the extents about an offset within a mask are the mask, and not what stands for it"):
        val text = swap(ample, t"compute(n, 2)", t"compute(n, 2, )")
        val parsed = follow(List(ample, text))
        val offset = text.s.indexOf("2, )") + 2

        parsing.chains(parsed, List(offset)).stdlib.head.stdlib.take(3).map: extent =>
          text.s.substring(extent.start, extent.end).nn.tt

      . assert(_ == scala.List(t",", t"2, ", t"compute(n, 2, )"))

      // The body which is masked is the last of its definition, which ends where it does.
      test(m"a definition whose body is masked reaches, in the outline, to the end of it"):
        val text = swap(ample, t"compute(n, 2)", t"compute(n, 2")
        val parsed = follow(List(ample, text))

        parsed.outline.items.filter(_.name == t"twice").map: item =>
          text.s.substring(item.extent.start, item.extent.end).nn.tt

      . assert(_ == List(t"def twice(n: Int): Int = compute(n, 2"))

      test(m"the only member of a class is masked by a name, since a class may not be empty"):
        val parsed = follow(List(ample, swap(ample, t"def both: ", t"def both(: ")))
        (parsed.masks.map(_.form), parsed.masks.map(_.named), names(parsed))

      . assert(_ == (List(Form.Member), List(true), all.filter(_ != t"both")))

      test(m"the extents about every offset of a text are each within the next"):
        val parsed = parsing.parse(path, Revision(rich, 1))

        List.from(0 to rich.length).filter: offset =>
          Soak.loose(parsing.chains(parsed, List(offset)).stdlib.head)

      . assert(_ == Nil)

      // Every edit of one character which can be made to the text: a bracket, a brace, a
      // quote, a letter, a space put in at each offset, and the character at each taken out.
      // Whatever comes of it is held to what is said of masks (`Soak.faults`); and of the
      // texts which no longer parse, most are masked.
      test(m"of every edit of one character, the masks are sound, and most faults are masked"):
        val before = Revision(ample, 1)
        val root = parsing.parse(path, before)
        var broken = 0
        var covered = 0
        var wrong: List[Text] = Nil
        val texts = List(t"(", t")", t"{", t"\"", t"x", t" ", t".", t"=")

        def attempt(edit: Edit): Unit =
          before.revise(edit, 2).let: after =>
            val parsed = parsing.parse(path, after, root)
            if !parsed.sound then broken += 1
            if !parsed.masks.nil then covered += 1

            Soak.faults(parsing, path, parsed, 7).each: fault =>
              wrong = t"${edit.start}-${edit.end} '${edit.text}': $fault" :: wrong

        for offset <- 0 to ample.length do
          texts.each: text => attempt(Edit(offset, offset, text))
          if offset < ample.length then attempt(Edit(offset, offset + 1, t""))

        (wrong.reverse, broken > 1000, covered*10 > broken*6)

      . assert(_ == (Nil, true, true))

      // Edits made one after another, wherever a rule of chance puts them, each parsed with
      // the parse of the text before: the damage is added to, piece by piece, and is held each
      // time to be what differs from the last text which parsed. When there are too many
      // pieces to mask, the text is put back as it was.
      test(m"of edits made one after another, the damage and the masks are sound each time"):
        var seed = 20261230L
        val root = parsing.parse(path, Revision(ample, 1))
        var current = root
        var covered = 0
        var several = 0
        var wrong: List[Text] = Nil
        val texts = List(t"(", t")", t"{", t"\"", t"x", t" ", t".", t"=", t"\n", t"y")

        def chance(bound: Int): Int =
          seed = seed*6364136223846793005L + 1442695040888963407L
          ((seed >>> 33)%bound).toInt

        for step <- 1 to 1200 do
          val length = current.revision.length
          val offset = chance(length + 1)

          val edit =
            if chance(3) == 0 && offset < length then Edit(offset, offset + 1, t"")
            else Edit(offset, offset, texts.stdlib(chance(10)))

          current.revision.revise(edit, step + 1).let: after =>
            val parsed = parsing.parse(path, after, current)
            if !parsed.masks.nil then covered += 1
            if parsed.masks.stdlib.length > 1 then several += 1
            val faults = Soak.faults(parsing, path, parsed, 11)
            faults.each: fault => wrong = t"step $step: $fault" :: wrong
            current = parsed

          if current.basis.lay(false)(_.damage.stdlib.length > Masks.most) then current = root

        (wrong.reverse, covered > 300, several > 50)

      . assert(_ == (Nil, true, true))

    suite(m"Documents"):
      val parsing: Parsing = Parsing(options).or(panic(m"the compiler refused the options"))
      val path: Text = t"/example/One.scala"
      val millisecond: Long = 1000000L

      // A parse of the text a document has, which is said to have taken five milliseconds.
      def parse(documents: Documents, path: Text): Parsed =
        val revision = documents.revision(path).or(panic(m"the document is not open"))
        parsing.parse(path, revision).lasting(5*millisecond)

      // What a step is, as plain values.
      def show(step: Documents.Step): Text = step match
        case Documents.Step.Parse(path, revision, _) => t"parse $path ${revision.version}"
        case Documents.Step.Wait(nanos)              => t"wait ${nanos/millisecond}"
        case Documents.Step.Idle                     => t"idle"

        case Documents.Step.Carry(path, parsed, edits, revision) =>
          val made = edits.map { edit => t"${edit.start}-${edit.end}" }.join(t",")
          t"carry $path ${parsed.version} to ${revision.version} by $made"

        case Documents.Step.Answer(path, parsed, requests) =>
          t"answer $path ${parsed.version} ${requests.join(t",")}"

      // One document, opened and parsed, at the time nought.
      def opened(): Documents =
        val documents = Documents(8)
        documents.open(path, t"object One\n", 1, 0L)
        documents.store(path, parse(documents, path))
        documents

      test(m"a document which is opened is parsed at once"):
        val documents = Documents(8)
        documents.open(path, t"object One\n", 1, 0L)
        show(documents.step(0L))

      . assert(_ == t"parse /example/One.scala 1")

      test(m"a parse of the text a document has is the parse level reached"):
        val documents = Documents(8)
        documents.open(path, t"object One\n", 1, 0L)
        documents.store(path, parse(documents, path))

      . assert(_ == true)

      // What a text which does not parse is measured from (`Masks`).
      def measured(step: Documents.Step): Text = step match
        case Documents.Step.Parse(_, revision, previous) =>
          t"${revision.version} from ${previous.lay(0)(_.version)}"

        case _ =>
          t"not a parse"

      test(m"a document which is first parsed has no parse to be measured from"):
        val documents = Documents(8)
        documents.open(path, t"object One\n", 1, 0L)
        measured(documents.step(0L))

      . assert(_ == t"1 from 0")

      test(m"a text which is to be parsed is given the last parse there is of its document"):
        val documents = opened()
        documents.change(path, List(Edit(7, 10, t"Two")), 2, 100*millisecond)
        documents.uncarried(path, 2)
        measured(documents.step(200*millisecond))

      . assert(_ == t"2 from 1")

      test(m"once it is parsed there is nothing to do"):
        show(opened().step(0L))

      . assert(_ == t"idle")

      test(m"the parse of a text which has changed is to be carried to it, without a pause"):
        val documents = opened()
        documents.change(path, List(Edit(7, 10, t"Two")), 2, 100*millisecond)
        show(documents.step(100*millisecond))

      . assert(_ == t"carry /example/One.scala 1 to 2 by 7-10")

      test(m"a parse is carried through every edit since it, the earliest first"):
        val documents = opened()
        documents.change(path, List(Edit(7, 10, t"Two"), Edit(0, 0, t" ")), 2, 100*millisecond)
        documents.change(path, List(Edit(3, 4, t"")), 3, 101*millisecond)
        show(documents.step(101*millisecond))

      . assert(_ == t"carry /example/One.scala 1 to 3 by 7-10,0-0,3-4")

      test(m"a parse which is carried is the level reached, and nothing is left to do"):
        val documents = Documents(8)
        documents.open(path, t"object One:\n  val one = 1 // one\n", 1, 0L)
        documents.store(path, parse(documents, path))
        documents.change(path, List(Edit(30, 30, t"s")), 2, 100*millisecond)

        val reached = documents.step(100*millisecond) match
          case Documents.Step.Carry(path, parsed, edits, revision) =>
            parsing.carry(parsed, edits, revision).lay(false)(documents.store(path, _))

          case _ =>
            false

        (reached, show(documents.step(100*millisecond)), documents.parses, documents.carries)

      . assert(_ == (true, t"idle", 1L, 1L))

      test(m"a text which has had more edits than are kept is parsed, and not carried"):
        val documents = opened()
        val edits = List.from(1 to 17).map: index => Edit(7, 10, t"Two")
        documents.change(path, edits, 2, 100*millisecond)
        show(documents.step(100*millisecond))

      . assert(_ == t"wait 5")

      test(m"once a parse could not be carried, it is not tried again for a later text"):
        val documents = opened()
        documents.change(path, List(Edit(7, 10, t"Two")), 2, 100*millisecond)
        documents.uncarried(path, 2)
        documents.change(path, List(Edit(7, 10, t"Six")), 3, 101*millisecond)
        show(documents.step(101*millisecond))

      . assert(_ == t"wait 5")

      test(m"a changed text which is not carried waits for a pause as long as its last parse"):
        val documents = opened()
        documents.change(path, List(Edit(7, 10, t"Two")), 2, 100*millisecond)
        documents.uncarried(path, 2)
        List(100, 103, 105).map: time => show(documents.step(time*millisecond))

      . assert(_ == List(t"wait 5", t"wait 2", t"parse /example/One.scala 2"))

      test(m"a pause is counted from the last change, and only the newest text is parsed"):
        val documents = opened()
        documents.change(path, List(Edit(7, 10, t"Two")), 2, 100*millisecond)
        documents.change(path, List(Edit(7, 10, t"Three")), 3, 104*millisecond)
        documents.uncarried(path, 3)
        List(105, 109).map: time => show(documents.step(time*millisecond))

      . assert(_ == List(t"wait 4", t"parse /example/One.scala 3"))

      test(m"a parse of a text which has since changed is not the level reached, and is carried"):
        val documents = opened()
        documents.change(path, List(Edit(7, 10, t"Two")), 2, 100*millisecond)
        val parsed = parse(documents, path)
        documents.change(path, List(Edit(7, 10, t"Three")), 3, 106*millisecond)
        (documents.store(path, parsed), show(documents.step(111*millisecond)))

      . assert(_ == (false, t"carry /example/One.scala 2 to 3 by 7-10"))

      test(m"the edits of a change which are not of the text Fever has are refused"):
        opened().change(path, List(Edit(40, 50, t"x")), 2, 0L)

      . assert(_ == false)

      test(m"a document whose text is sent again is parsed again"):
        val documents = opened()
        documents.open(path, t"object Mended\n", 5, 200*millisecond)
        show(documents.step(200*millisecond))

      . assert(_ == t"parse /example/One.scala 5")

      test(m"a change to a document which is not open is refused"):
        Documents(8).change(path, Nil, 2, 0L)

      . assert(_ == false)

      test(m"a fresh request does not wait for the pause, and is answered from the newest text"):
        val documents = opened()
        documents.change(path, List(Edit(7, 10, t"Two")), 2, 100*millisecond)
        documents.request(path, t"q1", true)
        documents.uncarried(path, 2)
        val first = show(documents.step(100*millisecond))
        documents.store(path, parse(documents, path))
        List(first, show(documents.step(100*millisecond)), show(documents.step(100*millisecond)))

      . assert(_ == List(t"parse /example/One.scala 2", t"answer /example/One.scala 2 q1", t"idle"))

      test(m"a settled request is answered at once from the last parse, whatever has changed"):
        val documents = opened()
        documents.change(path, List(Edit(7, 10, t"Two")), 2, 100*millisecond)
        documents.request(path, t"q1", false)
        documents.request(path, t"q2", false)
        show(documents.step(100*millisecond))

      . assert(_ == t"answer /example/One.scala 1 q1,q2")

      test(m"a request about a document which is not open is refused"):
        Documents(8).request(path, t"q1", true)

      . assert(_ == false)

      test(m"a request which is withdrawn is not answered"):
        val documents = opened()
        documents.change(path, List(Edit(7, 10, t"Two")), 2, 100*millisecond)
        documents.request(path, t"q1", true)
        val withdrawn = documents.withdraw(t"q1")
        documents.uncarried(path, 2)
        (withdrawn, documents.withdraw(t"q1"), show(documents.step(100*millisecond)))

      . assert(_ == (true, false, t"wait 5"))

      test(m"closing a document returns the requests which were waiting on it"):
        val documents = opened()
        documents.change(path, List(Edit(7, 10, t"Two")), 2, 100*millisecond)
        documents.request(path, t"q1", true)
        (documents.close(path), documents.size, show(documents.step(100*millisecond)))

      . assert(_ == (List(t"q1"), 0, t"idle"))

      test(m"no more parses are held than may be, and the least recently used gives its up"):
        val documents = Documents(2)
        val paths = List(t"/example/A.scala", t"/example/B.scala", t"/example/C.scala")

        paths.each: path =>
          documents.open(path, t"object Thing\n", 1, 0L)
          documents.store(path, parse(documents, path))

        (documents.size, documents.held, paths.map(documents.parsed(_).present))

      . assert(_ == (3, 2, List(false, true, true)))

      test(m"a document whose parse was given up is not parsed again until it is asked about"):
        val documents = Documents(1)
        val other = t"/example/Other.scala"
        documents.open(path, t"object One\n", 1, 0L)
        documents.store(path, parse(documents, path))
        documents.open(other, t"object Other\n", 1, 0L)
        documents.store(other, parse(documents, other))
        val idle = show(documents.step(0L))
        documents.request(path, t"q1", false)
        (idle, show(documents.step(0L)))

      . assert(_ == (t"idle", t"parse /example/One.scala 1"))

    suite(m"The parser's thread"):
      val path: Text = t"/example/One.scala"
      val seconds = java.util.concurrent.TimeUnit.SECONDS

      // A workspace's documents and its parser's thread, whose listener writes down, in
      // order, what it is told; and the first of those not yet read, waited for.
      class Bench():
        val events: java.util.concurrent.LinkedBlockingQueue[Text] =
          java.util.concurrent.LinkedBlockingQueue()

        val parsing: Parsing = Parsing(options).or(panic(m"the compiler refused the options"))
        val documents: Documents = Documents(8)

        val listener: ParseLoop.Listener = new ParseLoop.Listener:
          def reached(path: Text, parsed: Parsed, current: Boolean): Unit =
            events.put(t"reached ${parsed.version} $current")

          def answer(path: Text, parsed: Parsed, request: Text): Unit =
            val thread: Text = Thread.currentThread.nn.getName.nn.tt
            val chain = parsing.chains(parsed, List(7)).head.or(Nil)
            events.put(t"answer $request ${parsed.version} ${chain.size} on $thread")

          def failed(path: Text, request: Text, reason: Text): Unit =
            events.put(t"failed $request")

        val loop: ParseLoop =
          ParseLoop(t"parser", parsing, documents, () => java.lang.System.nanoTime, listener)

        def next(): Text = Optional(events.poll(20, seconds)).or(t"nothing in twenty seconds")
        def now: Long = java.lang.System.nanoTime

      test(m"a document which is opened is parsed, on the parser's thread, and the level told"):
        val bench = Bench()
        bench.documents.open(path, t"object One\n", 1, bench.now)
        val event = bench.next()
        bench.loop.close()
        event

      . assert(_ == t"reached 1 true")

      test(m"a request is answered on the parser's thread, from the newest text"):
        val bench = Bench()
        bench.documents.open(path, t"object One\n", 1, bench.now)
        bench.next()
        bench.documents.change(path, List(Edit(7, 10, t"Two")), 2, bench.now)
        bench.documents.request(path, t"q1", true)
        val events = List(bench.next(), bench.next())
        bench.loop.close()
        events

      . assert(_ == List(t"reached 2 true", t"answer q1 2 3 on parser"))

      test(m"of many changes made quickly the last is parsed, and not each of them"):
        val bench = Bench()

        val body =
          List.from(1 to 400).map: index => t"  def method$index(x: Int): Int = x + $index\n"

        bench.documents.open(path, t"object One:\n" + body.join, 1, bench.now)
        bench.next()

        for version <- 2 to 601 do
          bench.documents.change(path, List(Edit(7, 10, t"One")), version, bench.now)

        var parses = 0
        var last = t""

        while last != t"reached 601 true" && last != t"nothing in twenty seconds" do
          last = bench.next()
          parses += 1

        bench.loop.close()
        (last, parses < 600, bench.parsing.remembered)

      . assert(_ == (t"reached 601 true", true, 0))

      test(m"a change which cannot change the tree is carried on the parser's thread, not parsed"):
        val bench = Bench()
        bench.documents.open(path, t"object One:\n  val one = 1 // one\n", 1, bench.now)
        val opened = bench.next()
        bench.documents.change(path, List(Edit(30, 30, t"s")), 2, bench.now)
        val changed = bench.next()
        val counts = (bench.documents.parses, bench.documents.carries)
        bench.loop.close()
        (opened, changed, counts)

      . assert(_ == (t"reached 1 true", t"reached 2 true", (1L, 1L)))

      test(m"a change which may change the tree is parsed, once it is found that it may"):
        val bench = Bench()
        bench.documents.open(path, t"object One:\n  val one = 1 // one\n", 1, bench.now)
        val opened = bench.next()
        bench.documents.change(path, List(Edit(24, 24, t" + 1")), 2, bench.now)
        val changed = bench.next()
        val counts = (bench.documents.parses, bench.documents.carries)
        bench.loop.close()
        (opened, changed, counts)

      . assert(_ == (t"reached 1 true", t"reached 2 true", (2L, 0L)))

      test(m"closing ends the thread"):
        val bench = Bench()
        bench.loop.close()
        var waited = 0

        while bench.loop.alive && waited < 200 do
          Thread.sleep(10)
          waited += 1

        bench.loop.alive

      . assert(_ == false)

    suite(m"The typer's agenda"):
      val one: Text = t"/example/One.scala"
      val two: Text = t"/example/Two.scala"
      val ms: Long = 1000000L
      val pace: Agenda.Pace = Agenda.Pace(150*ms, 2000*ms, 60000*ms, 3000*ms)

      def brief(path: Text): Text = if path == one then t"One" else t"Two"

      // What a turn is, and what a watch is, as plain values.
      def show(turn: Agenda.Turn): Text = turn match
        case Agenda.Turn.Renew        => t"renew"
        case Agenda.Turn.Reread(file) => t"reread ${brief(file)}"
        case Agenda.Turn.Wait(nanos)  => t"wait ${nanos/ms}"
        case Agenda.Turn.Idle         => t"idle"

        case Agenda.Turn.Type(path, version, cause) =>
          t"type ${brief(path)} $version ${cause.toString.tt}"

        case Agenda.Turn.Answer(path, version, requests) =>
          t"answer ${brief(path)} $version ${requests.join(t",")}"

      def watched(watch: Agenda.Watch): Text = watch match
        case Agenda.Watch.Stuck       => t"stuck"
        case Agenda.Watch.Wait(nanos) => t"wait ${nanos/ms}"
        case Agenda.Watch.Idle        => t"idle"

      // An agenda, and how many times it has told a run to stop.
      class Desk():
        val stops: java.util.concurrent.atomic.AtomicInteger =
          java.util.concurrent.atomic.AtomicInteger(0)

        val agenda: Agenda = Agenda(pace, () => { stops.incrementAndGet(); () })

        // A run of the text a document has, begun and finished at once.
        def run(path: Text, version: Int, took: Long = 5*ms, masked: Boolean = false): Boolean =
          agenda.finish(agenda.begin(path, version, Agenda.Cause.Background, 0L), masked, took)

      // One document, opened and typed, at the time nought.
      def typed(took: Long = 5*ms): Desk =
        val desk = Desk()
        desk.agenda.open(one, 1, 0L)
        desk.run(one, 1, took)
        desk

      test(m"a document which is opened is typed in the background, at once"):
        val desk = Desk()
        desk.agenda.open(one, 1, 0L)
        show(desk.agenda.step(0L))

      . assert(_ == t"type One 1 Background")

      test(m"nothing else is begun while a run is in progress"):
        val desk = Desk()
        desk.agenda.open(one, 1, 0L)
        desk.agenda.open(two, 1, 0L)
        desk.agenda.begin(one, 1, Agenda.Cause.Background, 0L)
        show(desk.agenda.step(0L))

      . assert(_ == t"idle")

      test(m"a run of the text a document has is the typer level reached"):
        val desk = Desk()
        desk.agenda.open(one, 1, 0L)
        desk.run(one, 1)

      . assert(_ == true)

      test(m"a run of a text which has been replaced is not"):
        val desk = Desk()
        desk.agenda.open(one, 1, 0L)
        val id = desk.agenda.begin(one, 1, Agenda.Cause.Background, 0L)
        desk.agenda.change(one, 2, 10*ms)
        desk.agenda.finish(id, false, 5*ms)

      . assert(_ == false)

      test(m"a text replaced while it is typed stops the run, once"):
        val desk = Desk()
        desk.agenda.open(one, 1, 0L)
        desk.agenda.begin(one, 1, Agenda.Cause.Background, 0L)
        desk.agenda.change(one, 2, 10*ms)
        desk.agenda.change(one, 3, 20*ms)
        desk.stops.get

      . assert(_ == 1)

      test(m"a text which has changed is typed after the pause"):
        val desk = typed()
        desk.agenda.change(one, 2, 1000*ms)
        List(show(desk.agenda.step(1000*ms)), show(desk.agenda.step(1150*ms)))

      . assert(_ == List(t"wait 150", t"type One 2 Edited"))

      test(m"the pause is a quarter of the last run, if that is longer"):
        val desk = typed(2000*ms)
        desk.agenda.change(one, 2, 10000*ms)
        show(desk.agenda.step(10000*ms))

      . assert(_ == t"wait 500")

      test(m"of edits made faster than they are typed, one run is made at a time, of the newest"):
        val desk = typed()
        desk.agenda.change(one, 2, 1000*ms)
        val id = desk.agenda.begin(one, 2, Agenda.Cause.Edited, 1150*ms)
        desk.agenda.change(one, 3, 1200*ms)
        desk.agenda.change(one, 4, 1210*ms)
        val during = show(desk.agenda.step(1300*ms))
        desk.agenda.abandoned(id)
        List(during, show(desk.agenda.step(1300*ms)), show(desk.agenda.step(1360*ms)))

      . assert(_ == List(t"idle", t"wait 60", t"type One 4 Edited"))

      test(m"a fresh request has its document typed at once, with no pause"):
        val desk = typed()
        desk.agenda.change(one, 2, 1000*ms)
        desk.agenda.request(one, t"q1", true, 1000*ms)
        show(desk.agenda.step(1000*ms))

      . assert(_ == t"type One 2 Asked")

      test(m"and is answered once that run has finished"):
        val desk = typed()
        desk.agenda.change(one, 2, 1000*ms)
        desk.agenda.request(one, t"q1", true, 1000*ms)
        desk.agenda.finish(desk.agenda.begin(one, 2, Agenda.Cause.Asked, 1000*ms), false, 5*ms)
        show(desk.agenda.step(1005*ms))

      . assert(_ == t"answer One 2 q1")

      test(m"a fresh request about a text already typed is answered at once"):
        val desk = typed()
        desk.agenda.request(one, t"q1", true, 0L)
        show(desk.agenda.step(0L))

      . assert(_ == t"answer One 1 q1")

      test(m"a settled request is answered from the last run, though the text is newer"):
        val desk = typed()
        desk.agenda.change(one, 2, 1000*ms)
        desk.agenda.request(one, t"q1", false, 1000*ms)
        show(desk.agenda.step(1000*ms))

      . assert(_ == t"answer One 1 q1")

      test(m"a settled request about a document never typed has it typed at once"):
        val desk = Desk()
        desk.agenda.open(one, 1, 0L)
        desk.agenda.request(one, t"q1", false, 0L)
        show(desk.agenda.step(0L))

      . assert(_ == t"type One 1 Asked")

      test(m"requests are answered before anything is typed, in the order they were made"):
        val desk = typed()
        desk.agenda.open(two, 1, 0L)
        desk.agenda.request(one, t"q1", false, 0L)
        desk.agenda.request(one, t"q2", false, 0L)
        show(desk.agenda.step(0L))

      . assert(_ == t"answer One 1 q1,q2")

      test(m"a request does not stop a background run, which would have to be made again"):
        val desk = typed()
        desk.agenda.open(two, 1, 0L)
        desk.agenda.begin(two, 1, Agenda.Cause.Background, 0L)
        desk.agenda.request(one, t"q1", true, 0L)
        desk.stops.get

      . assert(_ == 0)

      test(m"nor the run of a document which was edited"):
        val desk = typed()
        desk.agenda.open(two, 1, 0L)
        desk.run(two, 1)
        desk.agenda.change(two, 2, 1000*ms)
        desk.agenda.begin(two, 2, Agenda.Cause.Edited, 1150*ms)
        desk.agenda.request(one, t"q1", true, 1200*ms)
        desk.stops.get

      . assert(_ == 0)

      test(m"a document's pause passing does not stop a background run either"):
        val desk = typed()
        desk.agenda.open(two, 1, 0L)
        desk.agenda.change(one, 2, 1000*ms)
        desk.agenda.begin(two, 1, Agenda.Cause.Background, 1000*ms)
        val after = watched(desk.agenda.watch(1150*ms))
        (after, desk.stops.get)

      . assert(_ == (t"wait 59850", 0))

      test(m"nothing is begun in the background until no text has changed for the pause"):
        val desk = typed()
        desk.agenda.open(two, 1, 0L)
        desk.run(two, 1)
        desk.agenda.stale(List(two))
        desk.agenda.change(one, 2, 1000*ms)
        val during = show(desk.agenda.step(1100*ms))
        desk.agenda.finish(desk.agenda.begin(one, 2, Agenda.Cause.Edited, 1150*ms), false, 5*ms)
        (during, show(desk.agenda.step(1150*ms)))

      . assert(_ == (t"wait 50", t"type Two 1 Background"))

      test(m"of the documents not yet typed, the most recently used is typed first"):
        val desk = Desk()
        desk.agenda.open(one, 1, 0L)
        desk.agenda.open(two, 1, 0L)
        show(desk.agenda.step(0L))

      . assert(_ == t"type Two 1 Background")

      test(m"a stale document is typed again, in the background"):
        val desk = typed()
        desk.agenda.stale(List(one))
        show(desk.agenda.step(0L))

      . assert(_ == t"type One 1 Background")

      test(m"and nothing is answered from what was typed of it before"):
        val desk = typed()
        desk.agenda.stale(List(one))
        desk.agenda.request(one, t"q1", false, 0L)
        show(desk.agenda.step(0L))

      . assert(_ == t"type One 1 Asked")

      test(m"a document typed with masks is typed whole after the longer pause"):
        val desk = Desk()
        desk.agenda.open(one, 1, 0L)
        desk.run(one, 1, masked = true)
        List(show(desk.agenda.step(0L)), show(desk.agenda.step(2000*ms)))

      . assert(_ == List(t"wait 2000", t"type One 1 Whole"))

      test(m"and with no pause when it is saved as it is, but not when an older text was"):
        val desk = Desk()
        desk.agenda.open(one, 2, 0L)
        desk.run(one, 2, masked = true)
        desk.agenda.save(one, 1)
        val older = show(desk.agenda.step(0L))
        desk.agenda.save(one, 2)
        List(older, show(desk.agenda.step(0L)))

      . assert(_ == List(t"wait 2000", t"type One 2 Whole"))

      test(m"and not again at the same version"):
        val desk = Desk()
        desk.agenda.open(one, 1, 0L)
        desk.run(one, 1, masked = true)
        desk.agenda.finish(desk.agenda.begin(one, 1, Agenda.Cause.Whole, 2000*ms), true, 5*ms)
        show(desk.agenda.step(5000*ms))

      . assert(_ == t"idle")

      test(m"a run which throws has the driver made again, and what waited for it returned"):
        val desk = Desk()
        desk.agenda.open(one, 1, 0L)
        desk.agenda.request(one, t"q1", true, 0L)
        val first = desk.agenda.fail(desk.agenda.begin(one, 1, Agenda.Cause.Asked, 0L))
        val renew = show(desk.agenda.step(0L))
        desk.agenda.renewed()
        val again = show(desk.agenda.step(0L))
        val second = desk.agenda.fail(desk.agenda.begin(one, 1, Agenda.Cause.Asked, 0L))
        (first.absent, renew, again, second.or(Nil), show(desk.agenda.step(0L)))

      . assert(_ == (true, t"renew", t"type One 1 Asked", List(t"q1"), t"renew"))

      test(m"and its text is not tried a third time until it changes"):
        val desk = Desk()
        desk.agenda.open(one, 1, 0L)
        desk.agenda.fail(desk.agenda.begin(one, 1, Agenda.Cause.Background, 0L))
        desk.agenda.renewed()
        desk.agenda.fail(desk.agenda.begin(one, 1, Agenda.Cause.Background, 0L))
        desk.agenda.renewed()
        val before = show(desk.agenda.step(0L))
        desk.agenda.change(one, 2, 1000*ms)
        List(before, show(desk.agenda.step(1000*ms)), show(desk.agenda.step(1150*ms)))

      . assert(_ == List(t"idle", t"wait 150", t"type One 2 Background"))

      test(m"a new driver has typed nothing, and every document is typed again"):
        val desk = typed()
        desk.agenda.open(two, 1, 0L)
        desk.run(two, 1)
        val before = show(desk.agenda.step(0L))
        desk.agenda.renewed()
        List(before, show(desk.agenda.step(0L)))

      . assert(_ == List(t"idle", t"type Two 1 Background"))

      test(m"a document which is closed has its run stopped, and its requests returned"):
        val desk = Desk()
        desk.agenda.open(one, 1, 0L)
        desk.agenda.request(one, t"q1", true, 0L)
        desk.agenda.begin(one, 1, Agenda.Cause.Asked, 0L)
        (desk.agenda.close(one, 0L), desk.stops.get)

      . assert(_ == (List(t"q1"), 1))

      test(m"a request which is withdrawn is not answered"):
        val desk = typed()
        desk.agenda.request(one, t"q1", false, 0L)
        (desk.agenda.withdraw(t"q1"), show(desk.agenda.step(0L)))

      . assert(_ == (true, t"idle"))

      test(m"a run which is not back three seconds after it was stopped is stuck"):
        val desk = Desk()
        desk.agenda.open(one, 1, 0L)
        desk.agenda.begin(one, 1, Agenda.Cause.Background, 0L)
        desk.agenda.change(one, 2, 100*ms)
        List(watched(desk.agenda.watch(3099*ms)), watched(desk.agenda.watch(3100*ms)))

      . assert(_ == List(t"wait 1", t"stuck"))

      test(m"a run which has gone on for a minute is stopped"):
        val desk = Desk()
        desk.agenda.open(one, 1, 0L)
        desk.agenda.begin(one, 1, Agenda.Cause.Background, 0L)
        val before = watched(desk.agenda.watch(59999*ms))
        (before, watched(desk.agenda.watch(60000*ms)), desk.stops.get)

      . assert(_ == (t"wait 1", t"wait 3000", 1))

      test(m"the end of a run which was given up for stuck is not the end of the next"):
        val desk = Desk()
        desk.agenda.open(one, 1, 0L)
        val id = desk.agenda.begin(one, 1, Agenda.Cause.Background, 0L)
        desk.agenda.change(one, 2, 100*ms)
        desk.agenda.renewed()
        desk.agenda.begin(one, 2, Agenda.Cause.Background, 4000*ms)
        (desk.agenda.finish(id, false, 5*ms), desk.agenda.busy)

      . assert(_ == (false, true))

      test(m"nothing is held for a document which is closed"):
        val desk = typed()
        desk.agenda.request(one, t"q1", true, 0L)
        desk.agenda.close(one, 0L)
        (desk.agenda.size, desk.agenda.awaited)

      . assert(_ == (0, 0))

      test(m"nothing is due when every document is typed"):
        val desk = typed()
        show(desk.agenda.step(0L))

      . assert(_ == t"idle")

      test(m"a text which cannot be typed is not tried again, and the driver is kept"):
        val desk = Desk()
        desk.agenda.open(one, 1, 0L)
        desk.agenda.request(one, t"q1", true, 0L)
        val waiting = desk.agenda.skip(desk.agenda.begin(one, 1, Agenda.Cause.Asked, 0L))
        (waiting, show(desk.agenda.step(0L)))

      . assert(_ == (List(t"q1"), t"idle"))

      test(m"it is tried again when the parser has said more of it, and when it changes"):
        val desk = Desk()
        desk.agenda.open(one, 1, 0L)
        desk.agenda.skip(desk.agenda.begin(one, 1, Agenda.Cause.Background, 0L))
        desk.agenda.retry(one, 1)
        val retried = show(desk.agenda.step(0L))
        desk.agenda.skip(desk.agenda.begin(one, 1, Agenda.Cause.Background, 0L))
        desk.agenda.change(one, 2, 0L)
        List(retried, show(desk.agenda.step(150*ms)))

      . assert(_ == List(t"type One 1 Background", t"type One 2 Background"))

      test(m"a document typed again after a text which could not be is typed from the last"):
        val desk = typed()
        desk.agenda.change(one, 2, 0L)
        desk.agenda.skip(desk.agenda.begin(one, 2, Agenda.Cause.Edited, 200*ms))
        desk.agenda.request(one, t"q1", false, 200*ms)
        show(desk.agenda.step(200*ms))

      . assert(_ == t"answer One 1 q1")

      test(m"a source to be read again is read before anything is typed in the background"):
        val desk = Desk()
        desk.agenda.open(one, 1, 0L)
        desk.agenda.reread(two)
        desk.agenda.reread(two)
        val steps: List[Text] = List(show(desk.agenda.step(0L)), show(desk.agenda.step(0L)))
        steps + List(desk.agenda.pending.toString.tt)

      . assert(_ == List(t"reread Two", t"type One 1 Background", t"0"))

      test(m"and after a document which was edited or asked about"):
        val desk = typed()
        desk.agenda.reread(two)
        desk.agenda.request(one, t"q1", true, 0L)
        desk.agenda.change(one, 2, 0L)
        val first = show(desk.agenda.step(0L))
        desk.run(one, 2)
        List(first, show(desk.agenda.step(0L)), show(desk.agenda.step(0L)))

      . assert(_ == List(t"type One 2 Asked", t"answer One 2 q1", t"reread Two"))

      test(m"what every document may refer to having changed, each but its source is stale"):
        val desk = typed()
        desk.agenda.open(two, 1, 0L)
        desk.run(two, 1)
        desk.agenda.disturb(two)
        val first = show(desk.agenda.step(0L))
        desk.run(one, 1)
        List(first, show(desk.agenda.step(0L)))

      . assert(_ == List(t"type One 1 Background", t"idle"))

      test(m"a request which waits for the whole document has it typed whole at once"):
        val desk = typed()
        desk.agenda.change(one, 2, 0L)
        desk.run(one, 2, masked = true)
        val deferred = desk.agenda.entirely(one, t"q1")
        val next = show(desk.agenda.step(0L))
        val id = desk.agenda.begin(one, 2, Agenda.Cause.Whole, 0L)
        desk.agenda.finish(id, false, 5*ms)
        (deferred, next, show(desk.agenda.step(0L)), desk.agenda.awaited)

      . assert(_ == (true, t"type One 2 Whole", t"answer One 2 q1", 0))

      test(m"nothing waits for the whole of a document which was typed whole"):
        val desk = typed()
        (desk.agenda.entirely(one, t"q1"), show(desk.agenda.step(0L)), desk.agenda.awaited)

      . assert(_ == (false, t"idle", 0))

      test(m"what waits for the whole of a text which then changes waits for the new one's"):
        val desk = typed()
        desk.agenda.change(one, 2, 0L)
        desk.run(one, 2, masked = true)
        desk.agenda.entirely(one, t"q1")
        desk.agenda.change(one, 3, 0L)
        val first = show(desk.agenda.step(0L))
        desk.run(one, 3, masked = true)
        val second = show(desk.agenda.step(0L))
        val id = desk.agenda.begin(one, 3, Agenda.Cause.Whole, 0L)
        desk.agenda.finish(id, false, 5*ms)
        (first, second, show(desk.agenda.step(0L)))

      . assert(_ == (t"type One 3 Asked", t"type One 3 Whole", t"answer One 3 q1"))

      test(m"what waits for the whole of a document which is closed is given back"):
        val desk = typed()
        desk.agenda.change(one, 2, 0L)
        desk.run(one, 2, masked = true)
        desk.agenda.entirely(one, t"q1")
        desk.agenda.close(one, 0L)

      . assert(_ == List(t"q1"))

      test(m"a new driver which is asked for stops the run there is, and is made next"):
        val desk = typed()
        desk.agenda.change(one, 2, 0L)
        val id = desk.agenda.begin(one, 2, Agenda.Cause.Edited, 200*ms)
        desk.agenda.renew(200*ms)
        val stops = desk.stops.get
        desk.agenda.abandoned(id)
        val next = show(desk.agenda.step(200*ms))
        desk.agenda.renewed()
        (stops, next, show(desk.agenda.step(200*ms)))

      . assert(_ == (1, t"renew", t"type One 2 Background"))

      test(m"an agenda which rests lets its driver go, and types nothing until it is stirred"):
        val desk = typed()
        desk.agenda.rest(0L)
        val first = show(desk.agenda.step(0L))
        desk.agenda.renewed()
        val second = show(desk.agenda.step(1000*ms))
        val rested = desk.agenda.rested
        val idle = desk.agenda.idle
        desk.agenda.change(one, 2, 2000*ms)
        (first, second, rested, idle, desk.agenda.rested, show(desk.agenda.step(3000*ms)))

      . assert(_ == (t"renew", t"idle", true, true, false, t"type One 2 Background"))

      test(m"an agenda which rests stops the run there is"):
        val desk = typed()
        desk.agenda.change(one, 2, 0L)
        val id = desk.agenda.begin(one, 2, Agenda.Cause.Edited, 200*ms)
        desk.agenda.rest(200*ms)
        val stops = desk.stops.get
        desk.agenda.abandoned(id)
        val next = show(desk.agenda.step(200*ms))
        desk.agenda.renewed()
        (stops, next, show(desk.agenda.step(5000*ms)), desk.agenda.rested)

      . assert(_ == (1, t"renew", t"idle", true))

      test(m"a request waiting when an agenda comes to rest is answered, and it rests no longer"):
        val desk = typed()
        desk.agenda.change(one, 2, 0L)
        desk.agenda.request(one, t"q1", true, 0L)
        desk.agenda.rest(0L)
        val rested = desk.agenda.rested
        val first = show(desk.agenda.step(0L))
        desk.agenda.renewed()
        (rested, first, show(desk.agenda.step(0L)), desk.agenda.rested)

      . assert(_ == (true, t"renew", t"type One 2 Asked", false))

      test(m"a source is not read again while an agenda rests, and is when it is stirred"):
        val desk = typed()
        desk.agenda.rest(0L)
        desk.agenda.step(0L)
        desk.agenda.renewed()
        desk.agenda.reread(two)
        val first = show(desk.agenda.step(1000*ms))
        desk.agenda.change(one, 2, 2000*ms)
        (first, show(desk.agenda.step(3000*ms)))

      . assert(_ == (t"idle", t"reread Two"))

    suite(m"The typer's thread"):
      val one: Text = t"/example/One.scala"
      val ms: Long = 1000000L
      val seconds = java.util.concurrent.TimeUnit.SECONDS

      // A typist which is a script, an agenda and the typer's thread, whose listener writes
      // down, in order, what it is told. A run of a text which says `slow` does not return
      // until it is told to stop; of one which says `stuck`, not until the rig is done with;
      // and of one which says `throw`, throws.
      class Rig():
        val events: java.util.concurrent.LinkedBlockingQueue[Text] =
          java.util.concurrent.LinkedBlockingQueue()

        val texts: java.util.concurrent.ConcurrentHashMap[Text, Revision] =
          java.util.concurrent.ConcurrentHashMap()

        val stopped: java.util.concurrent.Semaphore = java.util.concurrent.Semaphore(0)
        val released: java.util.concurrent.CountDownLatch = java.util.concurrent.CountDownLatch(1)

        val typist: TypeLoop.Typist = new TypeLoop.Typist:
          def run(path: Text, revision: Revision, whole: Boolean): TypeLoop.Ending =
            val thread: Text = Thread.currentThread.nn.getName.nn.tt
            events.put(t"run ${revision.version} on $thread")

            if revision.text.contains(t"throw") then throw RuntimeException("thrown")
            else if revision.text.contains(t"deep") then throw StackOverflowError("deep")
            else if revision.text.contains(t"skip") then TypeLoop.Ending.Skipped(t"it is not typed")
            else if revision.text.contains(t"stuck") then
              released.await()
              TypeLoop.Ending.Cancelled
            else if revision.text.contains(t"slow") then
              stopped.acquire()
              TypeLoop.Ending.Cancelled
            else
              TypeLoop.Ending.Finished(false)

          def cancel(): Unit = stopped.release()
          def renew(): Unit = events.put(t"renew")

          override def shut(): Unit =
            events.put(t"shut on ${Thread.currentThread.nn.getName.nn.tt}")

        val listener: TypeLoop.Listener = new TypeLoop.Listener:
          def reached(path: Text, version: Int, current: Boolean): Unit =
            events.put(t"reached $version $current")

          def answer(path: Text, version: Int, request: Text): Unit =
            events.put(t"answer $request $version")

          def failed(path: Text, request: Text, reason: Text): Unit =
            val place: Int = reason.s.indexOf(" [")
            val said: String = if place < 0 then reason.s else reason.s.substring(0, place).nn
            events.put(t"failed $request $said")

          override def refused(path: Text, request: Text, reason: Text): Unit =
            events.put(t"refused $request $reason")

          def stuck(): Unit = events.put(t"stuck")

        val agenda: Agenda =
          Agenda(Agenda.Pace(0L, 0L, 60000*ms, 20*ms), () => typist.cancel())

        val loop: TypeLoop =
          TypeLoop
            ( t"typer", agenda, typist, path => Optional(texts.get(path)),
              () => java.lang.System.nanoTime, listener )

        def now: Long = java.lang.System.nanoTime
        def next(): Text = Optional(events.poll(20, seconds)).or(t"nothing in twenty seconds")

        def open(text: Text, version: Int): Unit =
          texts.put(one, Revision(text, version))
          agenda.open(one, version, now)

        def change(text: Text, version: Int): Unit =
          texts.put(one, Revision(text, version))
          agenda.change(one, version, now)

        def close(): Unit =
          released.countDown()
          loop.close()

      test(m"a document which is opened is typed, on the typer's thread, and the level told"):
        val rig = Rig()
        rig.open(t"object One\n", 1)
        val events = List(rig.next(), rig.next())
        rig.close()
        events

      . assert(_ == List(t"run 1 on typer", t"reached 1 true"))

      test(m"the driver is let go by the typer's thread, as it ends, and by no other"):
        val rig = Rig()
        rig.open(t"object One\n", 1)
        val events = List(rig.next(), rig.next())
        rig.close()
        (events.stdlib.length, rig.next())

      . assert(_ == (2, t"shut on typer"))

      test(m"a thread whose run was stuck leaves the driver be when the run is back"):
        val rig = Rig()
        rig.open(t"object One // stuck\n", 1)
        val first = rig.next()
        rig.change(t"object Two\n", 2)
        val stuck = rig.next()
        rig.loop.retire()
        rig.close()
        var waits: Int = 0

        while rig.loop.alive && waits < 200 do
          Thread.sleep(25L)
          waits += 1

        val said: Optional[Text] =
          Optional(rig.events.poll(200L, java.util.concurrent.TimeUnit.MILLISECONDS))

        (first, stuck, rig.loop.alive, said)

      . assert(_ == (t"run 1 on typer", t"stuck", false, Unset))

      test(m"a request is answered from a run of the newest text"):
        val rig = Rig()
        rig.open(t"object One\n", 1)
        rig.next()
        rig.next()
        rig.change(t"object Two\n", 2)
        rig.agenda.request(one, t"q1", true, rig.now)
        var events: List[Text] = Nil

        while !events.has(t"answer q1 2") && !events.has(t"nothing in twenty seconds")
        do events = events + List(rig.next())

        rig.close()
        events.filter(_ != t"run 2 on typer")

      . assert(_ == List(t"reached 2 true", t"answer q1 2"))

      test(m"a text replaced while it is typed stops the run, and the newest is typed"):
        val rig = Rig()
        rig.open(t"object One // slow\n", 1)
        val first = rig.next()
        rig.change(t"object Two\n", 2)
        val events = List(first, rig.next(), rig.next())
        rig.close()
        events

      . assert(_ == List(t"run 1 on typer", t"run 2 on typer", t"reached 2 true"))

      test(m"a run which throws is tried in a new driver, and what waited for it then told"):
        val rig = Rig()
        rig.texts.put(one, Revision(t"object One // throw\n", 1))
        rig.agenda.open(one, 1, rig.now)
        rig.agenda.request(one, t"q1", true, rig.now)
        var events: List[Text] = Nil

        def renewed: Int = events.filter(_ == t"renew").stdlib.length

        while renewed < 2 && !events.has(t"nothing in twenty seconds")
        do events = events + List(rig.next())

        rig.close()
        events.filter(_ != t"run 1 on typer")

      . assert(_ == List(t"renew", t"failed q1 java.lang.RuntimeException: thrown", t"renew"))

      test(m"a run which exhausts the stack is one which throws, and its thread goes on"):
        val rig = Rig()
        rig.texts.put(one, Revision(t"object One // deep\n", 1))
        rig.agenda.open(one, 1, rig.now)
        rig.agenda.request(one, t"q1", true, rig.now)
        var events: List[Text] = Nil

        def renewed: Int = events.filter(_ == t"renew").stdlib.length

        while renewed < 2 && !events.has(t"nothing in twenty seconds")
        do events = events + List(rig.next())

        rig.change(t"object One\n", 2)
        val after: List[Text] = List(rig.next(), rig.next())
        rig.close()
        (events.filter(_ != t"run 1 on typer"), after)

      . assert: said =>
          said ==
            ( List(t"renew", t"failed q1 java.lang.StackOverflowError: deep", t"renew"),
              List(t"run 2 on typer", t"reached 2 true") )

      test(m"a text which cannot be typed refuses what waited for it, and what asks after"):
        val rig = Rig()
        rig.texts.put(one, Revision(t"object One // skip\n", 1))
        rig.agenda.open(one, 1, rig.now)
        rig.agenda.request(one, t"q1", true, rig.now)
        val events = List(rig.next(), rig.next())
        val later: Boolean = rig.agenda.request(one, t"q2", true, rig.now)
        rig.close()
        (events, later)

      . assert(_ == (List(t"run 1 on typer", t"refused q1 it is not typed"), false))

      test(m"a run which does not come back when it is stopped is said to be stuck"):
        val rig = Rig()
        rig.open(t"object One // stuck\n", 1)
        val first = rig.next()
        rig.change(t"object Two\n", 2)
        val events = List(first, rig.next())
        rig.loop.retire()
        rig.close()
        events

      . assert(_ == List(t"run 1 on typer", t"stuck"))

      test(m"closing ends the typer's thread"):
        val rig = Rig()
        rig.close()
        var waited = 0

        while rig.loop.alive && waited < 200 do
          Thread.sleep(10)
          waited += 1

        rig.loop.alive

      . assert(_ == false)

    suite(m"The module's sources"):
      val parsing: Parsing = Parsing(options).or(panic(m"the compiler refused the options"))

      val directory: Text =
        java.nio.file.Files.createTempDirectory("fever-sources").nn.toString.tt

      def file(name: Text): Text = t"$directory/$name.scala"

      // A source as it is on the disk.
      def write(name: Text, text: Text): Text =
        java.nio.file.Files.writeString(java.nio.file.Path.of(file(name).s), text.s)
        file(name)

      // What a text puts at the top of each package, by Fever's outline of it.
      def tops(text: Text): List[Sources.Top] =
        Sources.tops(parsing.parse(t"/example/Any.scala", Revision(text, 1)).outline)

      def show(tops: List[Sources.Top]): List[Text] =
        tops.map: top => t"${top.pack}:${top.name}:${if top.term then t"term" else t"type"}"

      // A driver over the sources, and the first line of each error it has of a text. The
      // driver is reached by reflection: to name `InteractiveDriver` in a source which is
      // capture-checked stops Proscala 1.13.1 (a cyclic reference involving `Run`).
      class Typer(sources: Sources):
        private val kind: Class[?] =
          Class.forName("dotty.tools.dotc.interactive.InteractiveDriver").nn

        private val driver: AnyRef =
          val stated: List[Text] =
            options + List(t"-color:never", t"-Ylogical-package-loading", t"-sourcepath", directory)

          val late: AnyRef = kind.getMethod("$lessinit$greater$default$4").nn.invoke(null).nn

          Universal.cast[AnyRef]:
            kind.getConstructors.nn.head.nn
            . newInstance(stated.map(_.s).stdlib, sources.cached, java.lang.Boolean.TRUE, late)

        def uri(path: Text): java.net.URI = java.nio.file.Path.of(path.s).nn.toUri.nn

        def errors(path: Text, text: Text): List[Text] =
          val compile = kind.getMethod("compile", classOf[java.net.URI], classOf[String]).nn

          compile.invoke(driver, uri(path), text.s) match
            case outcome: scala.Product if outcome.productPrefix == "Finished" =>
              val diagnostics =
                Universal.cast[scala.List[dotty.tools.dotc.reporting.Diagnostic]]:
                  outcome.productElement(0)

              val failing: Int = dotty.tools.dotc.interfaces.Diagnostic.ERROR
              val errors = diagnostics.filter(_.level == failing)
              List.from(errors.map { diagnostic => diagnostic.message.linesIterator.next().tt })

            case _ =>
              List(t"the run did not finish")

        def close(path: Text): Unit =
          kind.getMethod("close", classOf[java.net.URI]).nn.invoke(driver, uri(path))

      val first: Text = t"package p\nobject A:\n  def a: Int = 1\n"
      val more: Text = t"package p\nobject A:\n  def a: Int = 1\n  def extra: Int = 2\n"
      val second: Text = t"package p\nobject A:\n  def a: Int = 1\nobject Also\n"
      val moved: Text = t"package q\nobject A:\n  def a: Int = 1\n"
      val user: Text = t"package p\nobject B:\n  def b: Int = A.a\n"
      val wanting: Text = t"package p\nobject B:\n  def b: Int = A.extra\n"

      test(m"what a source puts at the top of each package is known from its outline"):
        val nested = t"package c:\n  def three: Int = 3\n  type Four = Int\n"
        show(tops(t"package a.b\nobject One\nclass Two\n$nested"))

      . assert(_ == List(t"a.b:One:term", t"a.b:Two:type", t"a.b.c:three:term", t"a.b.c:Four:type"))

      test(m"a source with no package clause is of the package with no name"):
        show(tops(t"object Bare:\n  def inner: Int = 1\n"))

      . assert(_ == List(t":Bare:term"))

      test(m"a source which is not open is read through the package, from its file"):
        val sources = Sources()
        sources.disk(write(t"A1", first), tops(first))
        Typer(sources).errors(file(t"B1"), user)

      . assert(_ == Nil)

      test(m"a document which is open is read from its buffer, and not from its file"):
        val sources = Sources()
        sources.disk(write(t"A2", first), tops(first))
        val before = Typer(sources).errors(file(t"B2"), wanting).stdlib.length
        sources.open(file(t"A2"), more, tops(more))
        (before, Typer(sources).errors(file(t"B2"), wanting))

      . assert(_ == (1, Nil))

      test(m"a document which is closed is read from its file again"):
        val sources = Sources()
        sources.disk(write(t"A3", first), tops(first))
        sources.open(file(t"A3"), more, tops(more))
        sources.disk(file(t"A3"), tops(first), closed = true)
        Typer(sources).errors(file(t"B3"), wanting).stdlib.length

      . assert(_ == 1)

      test(m"a source is of each package it puts something in"):
        val sources = Sources()
        val both = t"package p\nobject Outer\npackage q:\n  object Inner:\n    def i: Int = 1\n"
        sources.open(file(t"A4"), both, tops(both))
        Typer(sources).errors(file(t"B4"), t"package p.q\nobject B:\n  def b: Int = Inner.i\n")

      . assert(_ == Nil)

      test(m"a body changed in an open document asks nothing of the driver"):
        val sources = Sources()
        sources.open(file(t"A"), first, tops(first))
        sources.open(file(t"A"), more, tops(more))

      . assert(_ == Sources.Effect.Kept)

      test(m"nor does a definition added at the top"):
        val sources = Sources()
        sources.open(file(t"A"), first, tops(first))
        sources.open(file(t"A"), second, tops(second))

      . assert(_ == Sources.Effect.Kept)

      test(m"a definition deleted from the top asks for a new driver"):
        val sources = Sources()
        sources.open(file(t"A"), second, tops(second))
        sources.open(file(t"A"), first, tops(first))

      . assert(_ == Sources.Effect.Renew)

      test(m"so does a package clause which changes"):
        val sources = Sources()
        sources.open(file(t"A"), first, tops(first))
        sources.open(file(t"A"), moved, tops(moved))

      . assert(_ == Sources.Effect.Renew)

      test(m"a source first seen on the disk, or changed there, is to be typed once"):
        val sources = Sources()
        val seen = sources.disk(write(t"A5", first), tops(first))
        (seen, sources.disk(write(t"A5", more), tops(more)))

      . assert(_ == (Sources.Effect.Retype, Sources.Effect.Retype))

      test(m"a source which changes on the disk while it is open asks nothing"):
        val sources = Sources()
        sources.open(file(t"A"), first, tops(first))
        sources.disk(file(t"A"), tops(moved))

      . assert(_ == Sources.Effect.Kept)

      test(m"a document closed with more in its buffer than its file asks for a new driver"):
        val sources = Sources()
        sources.disk(write(t"A6", first), tops(first))
        sources.open(file(t"A6"), second, tops(second))
        sources.disk(file(t"A6"), tops(first), closed = true)

      . assert(_ == Sources.Effect.Renew)

      test(m"a source which goes asks for a new driver, and one never seen asks nothing"):
        val sources = Sources()
        sources.disk(write(t"A7", first), tops(first))
        (sources.remove(file(t"A7")), sources.remove(file(t"Never")))

      . assert(_ == (Sources.Effect.Renew, Sources.Effect.Kept))

      test(m"a source which has gone is not read by a new driver"):
        val sources = Sources()
        sources.disk(write(t"A8", first), tops(first))
        sources.remove(file(t"A8"))
        Typer(sources).errors(file(t"B8"), user).stdlib.length

      . assert(_ == 1)

      test(m"a driver which is kept sees a source changed on the disk once it is typed"):
        val sources = Sources()
        val text = t"package p\nobject D:\n  def d: Int = 1\n"
        val changed = t"package p\nobject D:\n  def d: String = \"\"\n"
        val uses = t"package p\nobject U:\n  def u: Int = D.d - 1\n"
        sources.disk(write(t"D9", text), tops(text))
        val typer = Typer(sources)
        val before = typer.errors(file(t"U9"), uses).stdlib.length
        val effect = sources.disk(write(t"D9", changed), tops(changed))
        val unseen = typer.errors(file(t"U9"), uses).stdlib.length
        typer.errors(file(t"D9"), changed)
        typer.close(file(t"D9"))
        (before, effect, unseen, typer.errors(file(t"U9"), uses).stdlib.length)

      . assert(_ == (0, Sources.Effect.Retype, 0, 1))

      test(m"how many sources there are, and how many are buffers, is counted"):
        val sources = Sources()
        sources.disk(write(t"A10", first), tops(first))
        sources.open(file(t"B10"), user, tops(user))
        (sources.size, sources.buffers)

      . assert(_ == (2, 1))

    suite(m"The typer's level"):
      val ms: Long = 1000000L
      val pace: Agenda.Pace = Agenda.Pace(10*ms, 100*ms, 60000*ms, 3000*ms)

      val directory: Text =
        java.nio.file.Files.createTempDirectory("fever-typer").nn.toString.tt

      def file(name: Text): Text = t"$directory/$name.scala"

      def write(name: Text, text: Text): Text =
        java.nio.file.Files.writeString(java.nio.file.Path.of(file(name).s), text.s)
        file(name)

      // A workspace with a typer, whose documents are files of the directory, and what its
      // typer's level is said to have reached: for a document and a version, the first line
      // of each thing the typer said.
      class Bench(sources: List[Text]):
        val events: java.util.concurrent.LinkedBlockingQueue[(Text, Int, List[Text])] =
          java.util.concurrent.LinkedBlockingQueue()

        val texts: java.util.concurrent.ConcurrentHashMap[Text, Text] =
          java.util.concurrent.ConcurrentHashMap()

        object outlet extends Workspace.Outlet:
          def reached(document: Text, version: Int, count: Int, findings: Data): Unit = ()
          def answered(request: Text, version: Int, payload: Data): Unit = ()
          def failed(request: Text, reason: Text, detail: Text): Unit = ()

          override def typed(document: Text, version: Int, count: Int, findings: Data): Unit =
            val said: List[Text] = pyrocosm.Counsels.findings(findings).lay(Nil): slice =>
              slice.findings.map: finding => finding.message.s.linesIterator.next().trim.nn.tt

            events.put((document, version, said))

        val workspace: Workspace =
          Workspace(t"bench", options, 8, outlet, sources, pace)
          . or(panic(m"the compiler refused the options"))

        def open(name: Text, text: Text, version: Int): Unit =
          texts.put(file(name), text)
          workspace.open(file(name), text, version)

        // One piece of a document's text is replaced by another.
        def edit(name: Text, version: Int, from: Text, to: Text): Boolean =
          val text: Text = texts.get(file(name)).nn
          val start: Int = text.s.indexOf(from.s)
          val edit: Edit = Edit(start, start + from.length, to)
          texts.put(file(name), text.s.replace(from.s, to.s).nn.tt)
          start >= 0 && workspace.change(file(name), version, List(edit))

        // What the typer next says of this version of a document, waited for; what it says of
        // any other meanwhile is passed over.
        def typed(name: Text, version: Int, millis: Long = 30000L): List[Text] =
          val limit: Long = java.lang.System.nanoTime + millis*ms
          var found: Optional[List[Text]] = Unset

          while found.absent && java.lang.System.nanoTime < limit do
            val wait: Long = (limit - java.lang.System.nanoTime)/ms

            Optional(events.poll(wait.max(1L), java.util.concurrent.TimeUnit.MILLISECONDS)).let:
              event => if event(0) == file(name) && event(1) == version then found = event(2)

          found.or(List(t"nothing typed"))

        // Waits until no run has begun for a while, and says how many have in all.
        def settled(): Long =
          var runs: Long = -1L

          while runs != workspace.begun do
            runs = workspace.begun
            Thread.sleep(300L)

          runs

      // What a message begins with, before its first colon.
      def heading(said: Text): Text = said.s.takeWhile(_ != ':').tt

      val first: Text = t"package p\nobject A:\n  def a: Int = 1\n  val list = List(1, 2)\n"
      val user: Text = t"package p\nobject B:\n  def b: Int = A.a + A.list.head\n"
      val wrong: Text = t"package p\nobject C:\n  def c: Int = \"no\"\n"

      val bench: Bench = Bench(Nil)

      test(m"a document which types has reached the typer's level, with nothing said of it"):
        bench.open(t"A", first, 1)
        bench.typed(t"A", 1)

      . assert(_ == Nil)

      test(m"a second document is typed against the first's buffer, which is no file"):
        bench.open(t"B", user, 1)
        bench.typed(t"B", 1)

      . assert(_ == Nil)

      test(m"what the typer says of a text is its slice"):
        bench.open(t"C", wrong, 1)
        bench.typed(t"C", 1).map(heading(_))

      . assert(_ == List(t"Found"))

      test(m"an edit within a body whose type is declared types its document, and no other"):
        val before: Long = bench.settled()
        bench.edit(t"A", 2, t"def a: Int = 1", t"def a: Int = 2")
        val said: List[Text] = bench.typed(t"A", 2)
        (said, bench.settled() - before)

      . assert(_ == (Nil, 1L))

      test(m"an edit to what a document shows the others has them typed again"):
        bench.edit(t"A", 3, t"def a: Int = 2", t"def a: String = \"\"")
        val said: List[Text] = bench.typed(t"A", 3)
        (said, bench.typed(t"B", 1).stdlib.length)

      . assert(_ == (Nil, 1))

      test(m"and again when it is mended"):
        bench.edit(t"A", 4, t"def a: String = \"\"", t"def a: Int = 1")
        (bench.typed(t"A", 4), bench.typed(t"B", 1))

      . assert(_ == (Nil, Nil))

      test(m"a definition put at the top of a package is taken in by the driver there is"):
        bench.edit(t"A", 5, t"package p\n", t"package p\nobject Also\n")
        (bench.typed(t"A", 5), bench.workspace.drivers)

      . assert(_ == (Nil, 1L))

      test(m"one which is taken away has a new driver made, and every document typed in it"):
        bench.edit(t"A", 6, t"object Also\n", t"")
        (bench.typed(t"B", 1), bench.settled() > 0L, bench.workspace.drivers)

      . assert(_ == (Nil, true, 2L))

      test(m"a text which does not parse is typed with its mask, and says nothing false"):
        bench.typed(t"A", 6, 2000L)
        bench.edit(t"A", 7, t"def a: Int = 1", t"def a: Int = (1 +")
        bench.typed(t"A", 7)

      . assert(_ == Nil)

      test(m"what the typer says of a text which parses again is said"):
        bench.edit(t"A", 8, t"def a: Int = (1 +", t"def a: Int = 1\n  def head: String = list.head")
        bench.typed(t"A", 8).map(heading(_))

      . assert(_ == List(t"Found"))

      // Were the mask to stand for nothing known, `list` would be a `Nothing`, and its head
      // no error.
      test(m"a mask where no type is declared has its reference's, and the rest is still true"):
        bench.edit(t"A", 9, t"List(1, 2)", t"List(1, ")
        bench.typed(t"A", 9).map(heading(_))

      . assert(_ == List(t"Found"))

      test(m"a text which neither parses nor can be masked is not typed until it is mended"):
        bench.open(t"D", t"object D:\n  def d(: Int = 1\n", 1)
        val unsaid: List[Text] = bench.typed(t"D", 1, 1000L)
        bench.edit(t"D", 2, t"def d(: Int", t"def d: Int")
        (unsaid, bench.typed(t"D", 2))

      . assert(_ == (List(t"nothing typed"), Nil))

      // Nothing can stand for the expression which is broken, whose type is of a class
      // which is local: so the mask goes out to the whole body, and what is wrong with a
      // statement of it which is whole would not be said, were the body's text not typed in
      // its place.
      val local: Text =
        t"package p\nobject M:\n  def m(n: Int): Int =\n    class Local(count: Int)\n" +
          t"    val wrong: String = n\n    val made = Local(n)\n    n\n"

      test(m"what is wrong within a mask is said, of a statement the parser read whole"):
        bench.open(t"M", local, 1)
        val sound: List[Text] = bench.typed(t"M", 1).map(heading(_))
        bench.edit(t"M", 2, t"Local(n)", t"Local(n")
        (sound, bench.typed(t"M", 2).map(heading(_)))

      . assert(_ == (List(t"Found"), List(t"Found")))

      test(m"a workspace which is shut has let its driver go"):
        bench.workspace.shut()
        (bench.workspace.typed, bench.workspace.size)

      . assert(_ == (true, 0))

      // A document typed against Frontier, whose jars the build has named: a search which
      // fails there is explained by Frontier's given, as a compilation of Soundness's is.
      // What is said of it is kept whole.
      val explained: Text =
        t"package r\n\nimport frontier.context.given\n\ntrait Needed\ntrait Wanted\n\n" +
          t"object Chain:\n  given wanted: (needed: Needed) => Wanted = new Wanted {}\n" +
          t"  def use(using Wanted): Int = 1\n  val found: Int = use\n"

      test(m"a search which fails is explained as Frontier explains it, in plain text"):
        val listed: java.io.InputStream =
          Optional(getClass.getResourceAsStream("/fever/explained.classpath"))
          . or(panic(m"the build has not named Frontier's jars"))

        val separator: String = java.io.File.pathSeparator.nn
        val jars: Text = String(listed.readAllBytes, "UTF-8").linesIterator.mkString(separator).tt

        val said: java.util.concurrent.LinkedBlockingQueue[List[Text]] =
          java.util.concurrent.LinkedBlockingQueue()

        object outlet extends Workspace.Outlet:
          def reached(document: Text, version: Int, count: Int, findings: Data): Unit = ()
          def answered(request: Text, version: Int, payload: Data): Unit = ()
          def failed(request: Text, reason: Text, detail: Text): Unit = ()

          override def typed(document: Text, version: Int, count: Int, findings: Data): Unit =
            said.put(pyrocosm.Counsels.findings(findings).lay(Nil)(_.findings.map(_.message)))

        val asked: List[Text] =
          List
            ( t"-classpath", jars, t"-new-syntax", t"-experimental", t"-Zdiagnostic-givens",
              t"-Zexplanation-givens" )

        val workspace: Workspace =
          Workspace(t"explained", asked, 8, outlet, Nil, pace)
          . or(panic(m"the compiler refused the options"))

        workspace.open(file(t"r.Chain"), explained, 1)

        val messages: List[Text] =
          Optional(said.poll(120L, java.util.concurrent.TimeUnit.SECONDS))
          . or(List(t"nothing typed"))

        workspace.shut()
        val message: Text = messages.stdlib.headOption.getOrElse(t"")

        ( messages.stdlib.length, message.s.linesIterator.next(),
          message.s.contains("resolving r.Wanted"), message.s.contains("candidate r.Chain.wanted"),
          message.s.contains("└─ ✗ requires r.Needed"), message.s.contains("\u001b") )

      . assert(_ == (1, "contextual value not found: r.Needed", true, true, true, false))

      val disk: Text = t"package q\nobject A:\n  def a: Int = 1\n"
      val other: Text = t"package q\nobject A:\n  def a: String = \"\"\n"
      val reader: Text = t"package q\nobject B:\n  def b: Int = A.a\n"
      val module: Bench = Bench(List(write(t"q.A", disk)))

      test(m"a source which is not open is read from its file"):
        module.open(t"q.B", reader, 1)
        module.typed(t"q.B", 1)

      . assert(_ == Nil)

      test(m"once it is open it is its buffer, and what was typed against the file is stale"):
        module.open(t"q.A", other, 1)
        (module.typed(t"q.A", 1), module.typed(t"q.B", 1).stdlib.length)

      . assert(_ == (Nil, 1))

      test(m"once it is closed it is its file again"):
        module.workspace.close(file(t"q.A"))
        (module.typed(t"q.B", 1), module.workspace.drivers)

      . assert(_ == (Nil, 1L))

      test(m"a source which changes on the disk is typed again in the driver which is kept"):
        write(t"q.A", other)
        module.workspace.disk(file(t"q.A"))
        (module.typed(t"q.B", 1).stdlib.length, module.workspace.drivers)

      . assert(_ == (1, 1L))

      test(m"a source which is new on the disk is seen without a new driver"):
        module.workspace.disk(write(t"q.N", t"package q\nobject N:\n  def n: Int = 1\n"))
        module.settled()
        module.edit(t"q.B", 2, t"A.a", t"N.n")
        (module.typed(t"q.B", 2), module.workspace.drivers)

      . assert(_ == (Nil, 1L))

      test(m"a source which is gone from the disk has a new driver made"):
        java.nio.file.Files.delete(java.nio.file.Path.of(file(t"q.N").s))
        module.workspace.disk(file(t"q.N"))
        val said: Int = module.typed(t"q.B", 2).stdlib.length
        module.workspace.shut()
        (said, module.workspace.drivers)

      . assert(_ == (1, 2L))

      // The compiler's driver gives an error to `scala.Unit` if the first source it types
      // does not write it, and a later source which joins it with another type then throws
      // (proscala#181): which a second driver would hide, and not mend.
      test(m"a driver whose first source names no `Unit` types one which joins it with another"):
        val unit: Bench = Bench(Nil)
        unit.open(t"u.A", t"package u\nobject A\n", 1)
        val first: List[Text] = unit.typed(t"u.A", 1)
        val joins: Text = t"package u\nobject B:\n  def b(x: Boolean) = if x then () else \"\"\n"
        unit.open(t"u.B", joins, 1)
        val second: List[Text] = unit.typed(t"u.B", 1)
        unit.settled()
        unit.workspace.shut()
        (first, second, unit.workspace.drivers)

      . assert(_ == (Nil, Nil, 1L))

      // A driver made while a document's text does not parse has that document's last good
      // text typed in it, so that the others are typed against a source which has been.
      test(m"a new driver types, as it last parsed, a document which cannot now be typed"):
        val late: Bench = Bench(Nil)
        late.open(t"r.A", t"package r\nobject A:\n  def a: Int = 1\n", 1)
        late.open(t"r.B", t"package r\nobject B:\n  def b: Int = A.a\n", 1)
        late.open(t"r.C", t"package r\nobject C\n", 1)
        late.typed(t"r.C", 1)
        late.settled()
        late.edit(t"r.A", 2, t"def a: Int = 1", t"de( a: Int = 1")
        val broken: List[Text] = late.typed(t"r.A", 2, 1500L)
        late.edit(t"r.C", 2, t"object C", t"object D")
        late.typed(t"r.C", 2)
        late.settled()
        val drivers: Long = late.workspace.drivers
        val runs: Long = late.workspace.runs
        late.edit(t"r.B", 2, t"A.a", t"A.a + 1")
        val said: List[Text] = late.typed(t"r.B", 2)
        late.workspace.shut()
        (broken, drivers, runs >= 3L, said)

      . assert(_ == (List(t"nothing typed"), 2L, true, Nil))

    suite(m"A workspace shut while it types"):
      // A driver which has been shut answers nothing that is asked of it afterwards, and
      // the typer's thread asks it things when a run is back: so a workspace shut from
      // another thread, at whatever moment of a run, is to leave no thread waiting on one.
      test(m"a workspace which is shut at any moment of a run leaves no thread of its typer"):
        val ms: Long = 1000000L
        val quick: Agenda.Pace = Agenda.Pace(1*ms, 1*ms, 60000*ms, 3000*ms)

        val text: Text =
          t"package shut\n\nobject S:\n  def one: Int = 1\n  def two: Int = one + 1\n"

        object silent extends Workspace.Outlet:
          def reached(document: Text, version: Int, count: Int, findings: Data): Unit = ()
          def answered(request: Text, version: Int, payload: Data): Unit = ()
          def failed(request: Text, reason: Text, detail: Text): Unit = ()

        (0 until 24).foreach: index =>
          val workspace: Workspace =
            Workspace(t"shutting ${index.toString.tt}", options, 8, silent, Nil, quick)
            . or(panic(m"the compiler refused the options"))

          workspace.open(t"/example/shutting/S.scala", text, 1)
          Thread.sleep(index*25L)
          workspace.shut()

        def left: Int =
          var count: Int = 0

          Thread.getAllStackTraces.nn.keySet.nn.forEach: thread =>
            if thread.nn.getName.nn.contains("shutting") && thread.nn.isAlive then count += 1

          count

        var waits: Int = 0

        while left > 0 && waits < 100 do
          Thread.sleep(100L)
          waits += 1

        left

      . assert(_ == 0)

    suite(m"What the typer's compiler is given"):
      test(m"it is not to look for an import to suggest"):
        Typing.arguments(List(t"-feature"))

      . assert(_ == List(t"-color:never", t"-Ximport-suggestion-timeout", t"0", t"-feature"))

      test(m"unless the configuration says for how long it may"):
        Typing.arguments(List(t"-Ximport-suggestion-timeout", t"500", t"-feature"))

      . assert(_ == List(t"-color:never", t"-Ximport-suggestion-timeout", t"500", t"-feature"))

    suite(m"A body typed, and the rest spared"):
      val ms: Long = 1000000L
      val seconds = java.util.concurrent.TimeUnit.SECONDS

      // The longer pause is a minute: a document is typed whole only when that is asked for.
      val pace: Agenda.Pace = Agenda.Pace(10*ms, 60000*ms, 60000*ms, 3000*ms)

      val text: Text =
        t"package s\n\nobject S:\n  def one: Int = 1\n  def two: Int = \"two\"\n" +
          t"  def three: Int =\n    val local: Int = one\n    local + 3\n"

      // A workspace of one document, and what is said of it: for each version the typer
      // reaches, where each thing it said begins and what that begins with; and for each
      // request, what was answered.
      class Desk(name: Text, first: Text = text, budget: Long = Typing.budget):
        val path: Text = t"/example/spared/$name.scala"

        val slices: java.util.concurrent.LinkedBlockingQueue[(Int, List[(Int, Text)])] =
          java.util.concurrent.LinkedBlockingQueue()

        val answers: java.util.concurrent.LinkedBlockingQueue[(Text, Optional[Data])] =
          java.util.concurrent.LinkedBlockingQueue()

        val held: java.util.concurrent.atomic.AtomicReference[Text] =
          java.util.concurrent.atomic.AtomicReference(first)

        object outlet extends Workspace.Outlet:
          def reached(document: Text, version: Int, count: Int, findings: Data): Unit = ()

          def answered(request: Text, version: Int, payload: Data): Unit =
            answers.put((request, payload))

          def failed(request: Text, reason: Text, detail: Text): Unit =
            answers.put((t"$request $reason", Unset))

          override def typed(document: Text, version: Int, count: Int, findings: Data): Unit =
            val said: List[(Int, Text)] = pyrocosm.Counsels.findings(findings).lay(Nil): slice =>
              slice.findings.map: finding =>
                (finding.start.or(-1), finding.message.s.takeWhile(_ != ':').trim.nn.tt)

            slices.put((version, said))

        val workspace: Workspace =
          Workspace(t"spared $name", options, 8, outlet, Nil, pace, budget)
          . or(panic(m"the compiler refused the options"))

        def now: Text = held.get.nn
        def place(word: Text): Int = now.s.indexOf(word.s)

        def edit(version: Int, from: Text, to: Text): Boolean =
          val start: Int = place(from)
          held.set(now.s.replace(from.s, to.s).nn.tt)
          start >= 0 && workspace.change(path, version, List(Edit(start, start + from.length, to)))

        // What the typer next says of a version, in the order of the text.
        def typed(version: Int): List[(Int, Text)] =
          var found: Optional[List[(Int, Text)]] = Unset
          var waits: Int = 0

          while found.absent && waits < 30 do
            Optional(slices.poll(1L, seconds)).let: slice =>
              if slice(0) == version then found = List.from(slice(1).stdlib.sortBy(_(0)))

            waits += 1

          found.or(List((-1, t"nothing typed")))

        // What a name is said to be, at a version; or what was said of the request.
        def hover(id: Text, word: Text, version: Int): Text =
          val query: Data = pyrocosm.Counsels.payload(pyrocosm.Spot(place(word) + 1))
          workspace.ask(id, path, Workspace.hover, query, version)

          Optional(answers.poll(30L, seconds)).lay(t"nothing answered"): answer =>
            answer(1).let(pyrocosm.Counsels.hover(_)).lay(answer(0))(_.signature)

        workspace.open(path, first, 1)

      val desk: Desk = Desk(t"S")

      test(m"a document is typed whole at first, and what is said of it is where it is"):
        val said = desk.typed(1)
        (said, desk.workspace.brief)

      . assert(_ == (List((text.s.indexOf("\"two\""), t"Found")), 0L))

      test(m"an edit within a body types that body, and what was said of another is said still"):
        desk.edit(2, t"def one: Int = 1", t"def one: Int = 11")
        val wanted: List[(Int, Text)] = List((desk.place(t"\"two\""), t"Found"))
        val said = desk.typed(2)
        (said == wanted, desk.workspace.brief)

      . assert(_ == (true, 1L))

      test(m"what the typer says within the body which was edited is said with it"):
        desk.edit(3, t"def one: Int = 11", t"def one: Int = true")

        val wanted: List[(Int, Text)] =
          List((desk.place(t"true"), t"Found"), (desk.place(t"\"two\""), t"Found"))

        val said = desk.typed(3)
        (said == wanted, desk.workspace.brief)

      . assert(_ == (true, 2L))

      test(m"a name which was not spared is answered from that run, and no other is made"):
        val before: Long = desk.workspace.begun
        val said = desk.hover(t"h1", t"one: Int = true", 3)
        (said, desk.workspace.begun - before)

      . assert(_ == (t"def one: Int", 0L))

      test(m"a name within a body which was spared waits for the whole document, and is answered"):
        val before: Long = desk.workspace.begun
        val said: Text = desk.hover(t"h2", t"local + 3", 3)
        (said, desk.workspace.begun - before, desk.workspace.brief)

      . assert(_ == (t"val local: Int", 1L, 2L))

      test(m"a document which has been typed whole is the ground of what follows"):
        desk.edit(4, t"local + 3", t"local + 33")

        val wanted: List[(Int, Text)] =
          List((desk.place(t"true"), t"Found"), (desk.place(t"\"two\""), t"Found"))

        val said = desk.typed(4)
        (said == wanted, desk.workspace.brief)

      . assert(_ == (true, 3L))

      test(m"an edit to a signature types the whole document"):
        desk.edit(5, t"def two: Int", t"def two: String")
        val said = desk.typed(5)
        (said == List((desk.place(t"true"), t"Found")), desk.workspace.brief)

      . assert(_ == (true, 3L))

      test(m"an edit which mends a body is said to have, and the rest is as it was"):
        desk.edit(6, t"def one: Int = true", t"def one: Int = 1")
        val said = desk.typed(6)
        (said, desk.workspace.brief)

      . assert(_ == (Nil, 4L))

      test(m"a text which does not parse within a body is typed with its mask, and briefly"):
        desk.edit(7, t"local + 33", t"local + (")
        val said = desk.typed(7)
        (said, desk.workspace.brief)

      . assert(_ == (Nil, 5L))

      test(m"a workspace which is shut has nothing waiting"):
        desk.workspace.shut()
        desk.workspace.awaited

      . assert(_ == 0)

      val between: Text =
        t"package t\n\nobject T:\n  def one: Int = 1\n  def two: Int =\n" +
          t"    val inner: Int = \"two\"\n    inner\n\n  def three: Int = 3\n"

      val other: Desk = Desk(t"T", between)

      test(m"bodies which are edited either side of another leave it spared"):
        val first = other.typed(1)
        other.edit(2, t"def one: Int = 1", t"def one: Int = 111")
        val second = other.typed(2)
        other.edit(3, t"def three: Int = 3", t"def three: Int = 33")
        val wanted: List[(Int, Text)] = List((other.place(t"\"two\""), t"Found"))
        val third = other.typed(3)
        (first.stdlib.length, second == wanted, third == wanted, other.workspace.brief)

      . assert(_ == (1, true, true, 2L))

      test(m"and what is asked within it is answered once the document is typed whole"):
        val before: Long = other.workspace.begun
        val said: Text = other.hover(t"h3", t"inner: Int", 3)
        other.workspace.shut()
        (said, other.workspace.begun - before)

      . assert(_ == (t"val inner: Int", 1L))

      test(m"a driver whose runs have made as many trees as it may is made again"):
        val worn: Desk = Desk(t"W", between, 10L)
        val first = worn.typed(1)
        worn.edit(2, t"def one: Int = 1", t"def one: Int = 111")
        val second = worn.typed(2)
        val wanted: List[(Int, Text)] = List((worn.place(t"\"two\""), t"Found"))
        val drivers: Long = worn.workspace.drivers
        val weight: Long = worn.workspace.weight
        worn.workspace.shut()
        (first.stdlib.length, second == wanted, drivers >= 2L, weight > 0L && weight < 400L)

      . assert(_ == (1, true, true, true))

    suite(m"The tokens"):
      val ms: Long = 1000000L
      val pace: Agenda.Pace = Agenda.Pace(10*ms, 100*ms, 60000*ms, 3000*ms)
      type Said = (Text, Int, Optional[pyrocosm.Tokens], Optional[Data])

      // A workspace, with a typer if it has sources, and what it answers and asks to be asked
      // again.
      class Painter(sources: Optional[List[Text]]):
        val answers: java.util.concurrent.LinkedBlockingQueue[Said] =
          java.util.concurrent.LinkedBlockingQueue()

        val refreshes: java.util.concurrent.LinkedBlockingQueue[Text] =
          java.util.concurrent.LinkedBlockingQueue()

        val typings: java.util.concurrent.LinkedBlockingQueue[(Text, Int)] =
          java.util.concurrent.LinkedBlockingQueue()

        object outlet extends Workspace.Outlet:
          def reached(document: Text, version: Int, count: Int, findings: Data): Unit = ()
          def answered(request: Text, version: Int, payload: Data): Unit = ()

          override def answered
            ( request: Text, version: Int, payload: Data, bulk: Optional[Data] )
          :   Unit =

            answers.put((request, version, pyrocosm.Counsels.tokens(payload), bulk))

          def failed(request: Text, reason: Text, detail: Text): Unit =
            answers.put((t"$request $reason", 0, Unset, Unset))

          override def typed(document: Text, version: Int, count: Int, findings: Data): Unit =
            typings.put((document, version))

          override def refresh(aspect: Text, document: Text): Unit =
            refreshes.put(t"$aspect $document")

        val workspace: Workspace =
          Workspace(t"painter", options, 8, outlet, sources, pace)
          . or(panic(m"the compiler refused the options"))

        def ask
          ( id:       Text,
            document: Text,
            portion:  Optional[pyrocosm.Portion] = Unset,
            version:  Optional[Int]              = Unset,
            method:   Text                       = Workspace.tokens )
        :   Said =

          workspace.ask(id, document, method, portion.let(pyrocosm.Counsels.payload(_)), version)

          Optional(answers.poll(20L, java.util.concurrent.TimeUnit.SECONDS))
          . or((t"nothing answered", 0, Unset, Unset))

        def typed(document: Text, version: Int): Boolean =
          var found = false
          var waiting = true

          while !found && waiting do
            val event = Optional(typings.poll(30L, java.util.concurrent.TimeUnit.SECONDS))
            if event.absent then waiting = false
            event.let: event => found = event(0) == document && event(1) == version

          found

        def refreshed(): Text =
          Optional(refreshes.poll(20L, java.util.concurrent.TimeUnit.SECONDS)).or(t"no refresh")

      // Each token as its text, its kind and its modifiers.
      def render(text: Text, bulk: Optional[Data]): List[Text] =
        bulk.let(pyrocosm.Counsels.numbers(_)).lay(List(t"no tokens")): numbers =>
          val found: scala.collection.mutable.ArrayBuffer[Text] =
            scala.collection.mutable.ArrayBuffer()

          var index = 0
          var start = 0

          while index + 4 <= numbers.length do
            // `index` and the three after it are less than the length
            start += numbers.readUnchecked(index)
            val word = text.s.substring(start, start + numbers.readUnchecked(index + 1)).nn
            val kind = pyrocosm.Legend.kinds.stdlib(numbers.readUnchecked(index + 2))
            val bits = numbers.readUnchecked(index + 3)

            val modifiers = pyrocosm.Legend.modifiers.stdlib.zipWithIndex.collect:
              case (name, place) if (bits & (1 << place)) != 0 => name.s

            found += (s"$word $kind" + modifiers.map(" " + _).mkString).tt
            index += 4

          List.from(found)

      val text: Text =
        t"package p\n\n// A note.\nobject A:\n  val one:\tInt = 1 /* in\n  two */\n" +
          t"  def twice(n: Int): String = \"x\"\n  def other: Int = one\n"

      val plain: Painter = Painter(Unset)

      test(m"the syntactic tier has each word, each name by what the tree says, each comment"):
        plain.workspace.open(t"A", text, 1)
        val said = plain.ask(t"q1", t"A")
        (said(0), said(1), said(2).let(_.count), render(text, said(3)))

      . assert:
          _ == ( t"q1",
                 1,
                 28,
                 List
                   ( t"package keyword", t"p package", t"// A note. comment", t"object keyword",
                     t"A object definition", t": operator", t"val keyword",
                     t"one val definition", t": operator", t"Int typal", t"1 number",
                     t"/* in comment", t"  two */ comment", t"def keyword",
                     t"twice def definition", t"( operator", t"n parameter definition",
                     t": operator", t"Int typal", t") operator", t": operator", t"String typal",
                     t"\"x\" string", t"def keyword", t"other def definition", t": operator",
                     t"Int typal", t"one term" ) )

      test(m"an asker which has the tokens there are is sent none"):
        val first = plain.ask(t"q2", t"A")
        val stamp = first(2).let(_.stamp)
        val again = plain.ask(t"q3", t"A", pyrocosm.Portion(previous = stamp))
        (again(2).let(_.stamp) == stamp, again(3).absent, first(3).present)

      . assert(_ == (true, true, true))

      test(m"a part of the text has the tokens which are within it"):
        val start = text.s.indexOf("def twice")
        val part = pyrocosm.Portion(start, start + 14)
        val said = plain.ask(t"q4", t"A", part, 1, Workspace.ranged)
        render(text, said(3))

      . assert: said =>
          said ==
            List
              ( t"def keyword", t"twice def definition", t"( operator",
                t"n parameter definition", t": operator", t"Int typal" )

      test(m"and is not answered for a version the text no longer is"):
        val said = plain.ask(t"q5", t"A", pyrocosm.Portion(0, 10), 7, Workspace.ranged)
        plain.workspace.shut()
        said(0)

      . assert(_ == t"q5 stale")

      val directory: Text = java.nio.file.Files.createTempDirectory("fever-tokens").nn.toString.tt
      val file: Text = t"$directory/A.scala"
      val typed: Painter = Painter(Nil)

      test(m"before the typer has typed a text its tokens are the syntactic tier's"):
        typed.workspace.open(file, text, 1)
        val said = typed.ask(t"t1", file)
        (said(0), render(text, said(3)).filter(_.s.startsWith("one ")))

      . assert(_ == (t"t1", List(t"one val definition", t"one term")))

      test(m"when it has, the editor is told to ask again, and the tokens are the typed tier's"):
        val refreshed = typed.refreshed()
        val said = typed.ask(t"t2", file)
        (refreshed == t"tokens $file", render(text, said(3)).filter(_.s.startsWith("one ")))

      . assert(_ == (true, List(t"one val definition", t"one val")))

      // The typed tier is made once the typer's slice has been said: it is there when the
      // tokens are asked for, or the editor is told to ask again when it is.
      test(m"a text typed after its tokens were asked for has its typed tier made unasked"):
        val changed = text.s.replace("other: Int = one", "other: Int = one + 1").nn.tt
        val start = text.s.indexOf("= one") + 5
        typed.workspace.change(file, 2, List(Edit(start, start, t" + 1")))
        val reached = typed.typed(file, 2)
        val first = typed.ask(t"t3", file)

        val said =
          if render(changed, first(3)).has(t"one val") then first else
            typed.refreshed()
            typed.ask(t"t4", file)

        typed.workspace.shut()
        (reached, said(1), render(changed, said(3)).filter(_.s.startsWith("one ")))

      . assert(_ == (true, 2, List(t"one val definition", t"one val")))

    suite(m"What is asked about a name"):
      val ms: Long = 1000000L
      val pace: Agenda.Pace = Agenda.Pace(10*ms, 100*ms, 60000*ms, 3000*ms)
      type Said = (Text, Int, Optional[Data])

      val directory: Text = java.nio.file.Files.createTempDirectory("fever-names").nn.toString.tt
      def file(name: Text): Text = t"$directory/$name.scala"

      val library: Text =
        t"package p\n\nobject B:\n  def twice(n: Int): Int = n*2\n" +
          t"  def twice(n: String): String = n + n\n  class Box[T](val item: T)\n" +
          t"  transparent inline def both(inline n: Int): Int = n + n\n"

      val text: Text =
        t"package p\n\nobject A:\n  val one: Int = 1\n  def other: Int = B.twice(one)\n" +
          t"  def boxed(count: Int): B.Box[Int] =\n    var total = count\n" +
          t"    total = total + one\n    B.Box(total)\n  val many: Option[Int] = None\n"

      java.nio.file.Files.writeString(java.nio.file.Path.of(file(t"B").s), library.s)

      object outlet extends Workspace.Outlet:
        val answers: java.util.concurrent.LinkedBlockingQueue[Said] =
          java.util.concurrent.LinkedBlockingQueue()

        def reached(document: Text, version: Int, count: Int, findings: Data): Unit = ()

        def answered(request: Text, version: Int, payload: Data): Unit =
          answers.put((request, version, payload))

        def failed(request: Text, reason: Text, detail: Text): Unit =
          answers.put((t"$request $reason", 0, Unset))

      val workspace: Workspace =
        Workspace(t"asker", options, 8, outlet, List(file(t"B")), pace)
        . or(panic(m"the compiler refused the options"))

      // The offset of the `nth` time a word is written in a text, and a place within it.
      def place(text: Text, word: Text, nth: Int = 1): Int =
        var found: Int = -1
        var count: Int = 0

        while count < nth do
          found = text.s.indexOf(word.s, found + 1)
          count += 1

        found + 1

      def ask(id: Text, method: Text, offset: Int, version: Optional[Int] = 1): Said =
        val query: Data = pyrocosm.Counsels.payload(pyrocosm.Spot(offset))
        workspace.ask(id, file(t"A"), method, query, version)

        Optional(outlet.answers.poll(30L, java.util.concurrent.TimeUnit.SECONDS))
        . or((t"nothing answered", 0, Unset))

      def hover(id: Text, offset: Int): Optional[pyrocosm.Hover] =
        ask(id, Workspace.hover, offset)(2).let(pyrocosm.Counsels.hover(_))

      def sites(id: Text, method: Text, offset: Int): Optional[pyrocosm.Sites] =
        ask(id, method, offset)(2).let(pyrocosm.Counsels.sites(_))

      // A subject as its sort, its role, its address or its name, and whether it says which
      // declaration it is.
      def subject(subject: pyrocosm.Subject): Text =
        val sort: Text = pyrocosm.Counsels.word(subject.sort)
        val role: Text = pyrocosm.Counsels.word(subject.role)
        val named: Text = subject.key.or(t"(${subject.name.or(t"?")})")
        val which: Text = if subject.overload.lay(false)(_.length == 12) then t" #" else t""
        t"$sort $role $named$which"

      def word(text: Text, start: Optional[Int], end: Optional[Int]): Text =
        start.lay(t"?"): start =>
          end.lay(t"?")(text.s.substring(start, _).nn.tt)

      workspace.open(file(t"A"), text, 1, group = t"otter")

      test(m"a method which is used has its address, which declaration it is, and its type"):
        val said = hover(t"h1", place(text, t"twice")).or(pyrocosm.Hover(Nil))

        ( said.subjects.map(subject(_)), said.signature, said.typed,
          word(text, said.start, said.end), said.origin )

      . assert: said =>
          said == (List(t"def use p.B.twice #"), t"def twice(n: Int): Int", t"Int", t"twice", Unset)

      test(m"a value where it is defined"):
        val said = hover(t"h2", place(text, t"one")).or(pyrocosm.Hover(Nil))
        (said.subjects.map(subject(_)), said.signature, said.typed)

      . assert(_ == (List(t"val definition p.A.one"), t"val one: Int", t"Int"))

      test(m"what is within a method has no address, and is known by its name"):
        val said = hover(t"h3", place(text, t"total", 3)).or(pyrocosm.Hover(Nil))
        (said.subjects.map(subject(_)), said.signature, said.typed)

      . assert(_ == (List(t"var use (total)"), t"var total: Int", t"Int"))

      test(m"a class of the standard library says which archive it is of"):
        val said = hover(t"h4", place(text, t"Option")).or(pyrocosm.Hover(Nil))

        ( said.subjects.map(subject(_)), said.signature, said.typed,
          said.origin.present )

      . assert(_ == (List(t"class use scala.Option"), t"class Option[A]", t"", true))

      test(m"a place which is no name is nothing's"):
        hover(t"h5", place(text, t"= 1") - 1).let(_.subjects)

      . assert(_ == Nil)

      test(m"a name of the same text is defined in it, and its file is not named"):
        val said = sites(t"d1", Workspace.definition, place(text, t"one", 2))

        said.lay(Nil): said =>
          said.sites.map: site =>
            (word(text, site.nameStart, site.nameEnd), site.path, site.version, site.digest)

      . assert(_ == List((t"one", Unset, Unset, Unset)))

      test(m"one of another source is defined there, in the text of its digest"):
        val said = sites(t"d2", Workspace.definition, place(text, t"twice"))

        said.lay(Nil): said =>
          said.sites.map: site =>
            ( word(library, site.nameStart, site.nameEnd), site.path == file(t"B"), site.version,
              site.digest == Inquiry.digest(library), site.start == site.nameStart )

      . assert(_ == List((t"twice", true, Unset, true, true)))

      test(m"an object is defined where its name is, in a source which was read or typed"):
        val read = sites(t"o1", Workspace.definition, place(text, t"B.twice") - 1)
        val typed = sites(t"o2", Workspace.typeDefinition, place(text, t"object A") + 7)

        ( read.lay(Nil)(_.sites.map { site => word(library, site.nameStart, site.nameEnd) }),
          typed.lay(Nil)(_.sites.map { site => word(text, site.nameStart, site.nameEnd) }) )

      . assert(_ == (List(t"B"), List(t"A")))

      test(m"the type of a name is defined where its class is"):
        val said = sites(t"d3", Workspace.typeDefinition, place(text, t"boxed"))

        said.lay(Nil): said =>
          said.sites.map: site =>
            (word(library, site.nameStart, site.nameEnd), site.path == file(t"B"))

      . assert(_ == List((t"Box", true)))

      test(m"what has no source has no site"):
        sites(t"d4", Workspace.definition, place(text, t"Int")).let: said =>
          (said.subjects.stdlib.length, said.sites.stdlib.length)

      . assert(_ == (1, 0))

      test(m"every place a name is written is marked: a write where it is given a value"):
        val said = ask(t"m1", Workspace.highlight, place(text, t"total", 2))

        said(2).let(pyrocosm.Counsels.marks(_)).lay(Nil): marks =>
          marks.marks.map: mark =>
            t"${text.s.substring(mark.start, mark.end).nn} ${pyrocosm.Counsels.word(mark.access)}"

      . assert(_ == List(t"total write", t"total write", t"total read", t"total read"))

      test(m"an offset of a version the text no longer is, is not answered"):
        ask(t"s1", Workspace.hover, 30, 7)(0)

      . assert(_ == t"s1 stale")

      // What may be written, each as its label and its sort.
      def written(id: Text, offset: Int): (List[Text], Optional[pyrocosm.Candidates]) =
        val query: Data = pyrocosm.Counsels.payload(pyrocosm.Prompt(offset))
        workspace.ask(id, file(t"A"), Workspace.completion, query, 1)

        val said: Optional[pyrocosm.Candidates] =
          Optional(outlet.answers.poll(30L, java.util.concurrent.TimeUnit.SECONDS)).let: said =>
            said(2).let(pyrocosm.Counsels.candidates(_))

        val shown: List[Text] = said.lay(Nil): said =>
          said.candidates.map: candidate =>
            t"${candidate.label} ${pyrocosm.Counsels.word(candidate.sort)}"

        (shown, said)

      test(m"after a dot, what may be written is what the thing before it has"):
        val (shown, said) = written(t"c1", place(text, t"twice") - 1)
        val twice = said.lay(Nil)(_.candidates.filter(_.label == t"twice"))

        ( shown.filter(_.s.startsWith("tw")), said.let(_.start) == place(text, t"twice") - 1,
          twice.map(_.key), twice.map(_.overload).stdlib.distinct.length, said.let(_.partial),
          shown.has(t"Box class") )

      . assert: said =>
          said ==
            ( List(t"twice def", t"twice def"), true, List(t"p.B.twice", t"p.B.twice"), 2, false,
              true )

      test(m"within a name, it is what begins as the name does so far"):
        val (shown, said) = written(t"c2", place(text, t"twice") + 1)
        (shown, said.let(_.start) == place(text, t"twice") - 1, said.let(_.end))

      . assert(_ == (List(t"twice def", t"twice def"), true, place(text, t"twice") + 1))

      test(m"where a name begins, it is what is in scope which begins so"):
        val (shown, said) = written(t"c3", place(text, t"one", 2))
        val subjects = said.lay(Nil)(_.subjects.filter(_.key == t"p.A.one"))
        (shown.has(t"one val"), shown.has(t"other def"), subjects.map(_.sort))

      . assert(_ == (true, true, List(pyrocosm.Sort.Val)))

      // Whether one thing which may be written is offered, and before another.
      def sooner(shown: List[Text], first: Text, second: Text): Boolean =
        val one: Int = shown.stdlib.indexOf(first)
        val other: Int = shown.stdlib.indexOf(second)
        one >= 0 && other >= 0 && one < other

      test(m"after a dot, what the thing declares is before what everything has"):
        val (shown, said) = written(t"c4", place(text, t"twice") - 1)

        ( sooner(shown, t"twice def", t"toString def"), sooner(shown, t"Box class", t"equals def"),
          said.lay(Nil)(_.candidates.map(_.rank)) == List.from(shown.stdlib.indices) )

      . assert(_ == (true, true, true))

      test(m"in scope, what is local is first, then the object's own, then what packages hold"):
        val (shown, said) = written(t"c5", place(text, t"one", 3) - 1)

        ( sooner(shown, t"total var", t"one val"), sooner(shown, t"count parameter", t"other def"),
          sooner(shown, t"other def", t"Option object"),
          sooner(shown, t"one val", t"toString def") )

      . assert(_ == (true, true, true, true))

      // The words of the language which may be written where a text has `begun` a name.
      val wordy: Text =
        t"package p\n\nobject K:\n  va\n  def run(flag: Boolean): Int =\n    wh\n" +
          t"    val picked = B.twice(tr)\n    val kind: tr = B.de\n" +
          t"    val n = if flag then 1 else 2\n    n ma\n    n\n"

      def words(id: Text, begun: Text): List[Text] =
        val offset: Int = wordy.s.indexOf(begun.s) + begun.length
        val query: Data = pyrocosm.Counsels.payload(pyrocosm.Prompt(offset))
        workspace.ask(id, file(t"K"), Workspace.completion, query, 1)

        Optional(outlet.answers.poll(30L, java.util.concurrent.TimeUnit.SECONDS))
        . let(_(2)).let(pyrocosm.Counsels.candidates(_)).lay(List(t"nothing answered")): said =>
            said.candidates.filter(_.sort == pyrocosm.Sort.Keyword).map(_.label)

      test(m"among a class's members a word which begins a declaration may be written"):
        workspace.open(file(t"K"), wordy, 1, group = t"otter")
        words(t"k1", t"  va")

      . assert(_ == List(t"val", t"var"))

      test(m"where a statement is, one which begins a declaration or an expression"):
        words(t"k2", t"    wh")

      . assert(_ == List(t"while"))

      test(m"where an expression is and no statement, only one which begins an expression"):
        words(t"k3", t"twice(tr")

      . assert(_ == List(t"true", t"try"))

      test(m"after an expression, one which goes on from it"):
        words(t"k4", t"n ma")

      . assert(_ == List(t"match"))

      test(m"and none where a type is, nor after a dot"):
        (words(t"k5", t"kind: tr"), words(t"k6", t"B.de"))

      . assert(_ == (Nil, Nil))

      test(m"a word is as near as what the class declares, and after what is local"):
        val offset: Int = wordy.s.indexOf("twice(tr") + 7
        val query: Data = pyrocosm.Counsels.payload(pyrocosm.Prompt(offset))
        workspace.ask(t"k7", file(t"K"), Workspace.completion, query, 1)

        Optional(outlet.answers.poll(30L, java.util.concurrent.TimeUnit.SECONDS))
        . let(_(2)).let(pyrocosm.Counsels.candidates(_)).lay(Nil): said =>
            val shown: List[Text] = said.candidates.map: candidate =>
              t"${candidate.label} ${pyrocosm.Counsels.word(candidate.sort)}"

            List(sooner(shown, t"try keyword", t"toString def"), said.subjects.nil)

      . assert(_ == List(true, false))

      // More of something which may be written, by its reference; and the references of
      // what was offered under a label.
      def more(id: Text, name: Text, reference: Text): Said =
        val query: Data = pyrocosm.Counsels.payload(pyrocosm.Pick(reference))
        workspace.ask(id, file(name), Workspace.resolve, query, Unset)

        Optional(outlet.answers.poll(30L, java.util.concurrent.TimeUnit.SECONDS))
        . or((t"nothing answered", 0, Unset))

      def references(said: Optional[pyrocosm.Candidates], label: Text): scala.List[Text] =
        said.lay(Nil)(_.candidates.filter(_.label == label)).stdlib.map(_.reference.or(t"none"))

      test(m"more is said of what may be written, by its reference: what it is, and its type"):
        val (shown, said) = written(t"r1", place(text, t"one", 2))
        val other: Text = references(said, t"other").headOption.getOrElse(t"none")

        more(t"r2", t"A", other)(2).let(pyrocosm.Counsels.hover(_)).let: hover =>
          ( hover.subjects.map(_.key), hover.subjects.map(_.sort), hover.signature, hover.typed,
            hover.start, hover.origin )

      . assert: said =>
          said ==
            (List(t"p.A.other"), List(pyrocosm.Sort.Def), t"def other: Int", t"Int", Unset, Unset)

      test(m"of what a release has, the release is said too"):
        val (shown, said) = written(t"r3", place(text, t"one", 3) - 1)
        val option: Text = references(said, t"Option").headOption.getOrElse(t"none")

        more(t"r4", t"A", option)(2).let(pyrocosm.Counsels.hover(_)).let: hover =>
          (hover.subjects.map(_.key), hover.signature, hover.typed, hover.origin.present)

      . assert(_ == (List(t"scala.Option"), t"object Option", t"", true))

      test(m"each of several of one name has a reference of its own"):
        val (shown, said) = written(t"r5", place(text, t"twice") - 1)

        val signatures: scala.List[Text] =
          references(said, t"twice").zipWithIndex.map: (reference, index) =>
            more(t"r6.${index.toString.tt}", t"A", reference)(2).let(pyrocosm.Counsels.hover(_))
            . lay(t"nothing"): hover =>
                t"${hover.signature} ${hover.subjects.map(_.overload.present).stdlib.mkString.tt}"

        signatures.map(_.s).sorted

      . assert: said =>
          said == scala.List("def twice(n: Int): Int true", "def twice(n: String): String true")

      test(m"a reference is of the last answer its document was given, and of no other"):
        val (first, before) = written(t"r7", place(text, t"one", 2))
        val old: Text = references(before, t"other").headOption.getOrElse(t"none")
        val (second, after) = written(t"r8", place(text, t"one", 2))
        val fresh: Text = references(after, t"other").headOption.getOrElse(t"none")

        ( old != fresh, more(t"r9", t"A", old)(0), more(t"r10", t"K", fresh)(0),
          more(t"r11", t"A", t"nothing")(0), more(t"r12", t"A", fresh)(2).present )

      . assert(_ == (true, t"r9 stale", t"r10 stale", t"r11 stale", true))

      test(m"a word of the language has no reference, and what is named has one"):
        val offset: Int = wordy.s.indexOf("twice(tr") + 7
        val query: Data = pyrocosm.Counsels.payload(pyrocosm.Prompt(offset))
        workspace.ask(t"r13", file(t"K"), Workspace.completion, query, 1)

        Optional(outlet.answers.poll(30L, java.util.concurrent.TimeUnit.SECONDS))
        . let(_(2)).let(pyrocosm.Counsels.candidates(_)).lay(Nil): said =>
            val words = said.candidates.filter(_.sort == pyrocosm.Sort.Keyword)
            val named = said.candidates.filter(_.sort != pyrocosm.Sort.Keyword)
            val unnamed: Boolean = words.stdlib.forall(_.reference.absent)
            List(words.nil, unnamed, named.nil, named.stdlib.forall(_.reference.present))

      . assert(_ == List(false, true, false, true))

      // What may be written at a place of another document, which is opened for it: the
      // receiver's subject, as its address and its sort, and where an import may be put.
      def prompted(id: Text, name: Text, written: Text, before: Text)
      :   Optional[(Optional[Text], Optional[Int])] =

        val offset: Int = written.s.indexOf(before.s) + before.length
        val query: Data = pyrocosm.Counsels.payload(pyrocosm.Prompt(offset))
        workspace.open(file(name), written, 1, group = t"otter")
        workspace.ask(id, file(name), Workspace.completion, query, 1)

        Optional(outlet.answers.poll(30L, java.util.concurrent.TimeUnit.SECONDS))
        . let(_(2)).let(pyrocosm.Counsels.candidates(_)).let: said =>
            val receiver: Optional[Text] = said.receiver.let: ordinal =>
              val found: List[Text] = said.subjects.filter(_.ordinal == ordinal).map: subject =>
                t"${subject.key.or(t"")} ${pyrocosm.Counsels.word(subject.sort)}"

              found.stdlib.mkString(";").tt

            (receiver, said.importsAt)

      val importer: Text =
        t"package p\n\nimport scala.collection.mutable\nimport scala.util.Try\n\n" +
          t"object M:\n  val made = mutable.ArrayBuffer(1).app\n  val more = made\n"

      test(m"after a dot the receiver's type is a subject, and an import goes after the last"):
        prompted(t"i1", t"M", importer, t").app")

      . assert: said =>
          said ==
            ( t"scala.collection.mutable.ArrayBuffer class",
              importer.s.indexOf("\nobject M") )

      test(m"with no dot there is no receiver, and with no import it goes after the package"):
        val (shown, said) = written(t"i2", place(text, t"one", 2))
        said.let: said => (said.receiver, said.importsAt)

      . assert(_ == (Unset, text.s.indexOf("\nobject A")))

      val unpacked: Text =
        t"// A source of no package.\n\n/** What it is. */\nobject N:\n  val n = 1.toS\n" +
          t"  val m = n\n"

      test(m"and with neither, before the first statement and the comment which is above it"):
        prompted(t"i3", t"N", unpacked, t"1.toS")

      . assert(_ == (t"scala.Int class", unpacked.s.indexOf("/** What")))

      test(m"within a call, each declaration it may be of, the one it is, and the parameter"):
        val query: Data = pyrocosm.Counsels.payload(pyrocosm.Prompt(place(text, t"twice") + 5))
        workspace.ask(t"g1", file(t"A"), Workspace.signature, query, 1)

        val said: Optional[pyrocosm.Alternatives] =
          Optional(outlet.answers.poll(30L, java.util.concurrent.TimeUnit.SECONDS)).let: said =>
            said(2).let(pyrocosm.Counsels.alternatives(_))

        said.let: said =>
          val labels: List[Text] = said.alternatives.map(_.label)

          val slots: List[Text] = said.alternatives.map: alternative =>
            val names: List[String] = alternative.slots.map: slot =>
              alternative.label.s.substring(slot.start, slot.end).nn

            names.stdlib.mkString(";").tt

          ( labels.stdlib.map(_.s).sorted, slots.stdlib.map(_.s).sorted,
            said.subjects.map(_.key.or(t"")).stdlib.distinct, labels.stdlib(said.active),
            said.argument )

      . assert: said =>
          said ==
            ( scala.List("twice(n: Int): Int", "twice(n: String): String"),
              scala.List("n: Int", "n: String"), scala.List(t"p.B.twice"), t"twice(n: Int): Int",
              0 )

      // What is shown in a text which is not written there, each as its kind, the four
      // characters before it, what it shows, and the three after.
      def hints
        ( id:      Text,
          name:    Text,
          written: Text,
          portion: pyrocosm.Portion = pyrocosm.Portion(),
          version: Int              = 1 )
      :   List[Text] =

        val query: Data = pyrocosm.Counsels.payload(portion)
        workspace.ask(id, file(name), Workspace.inlay, query, version)

        val said: Said =
          Optional(outlet.answers.poll(30L, java.util.concurrent.TimeUnit.SECONDS))
          . or((t"nothing answered", 0, Unset))

        said(2).let(pyrocosm.Counsels.inlays(_)).lay(List(said(0))): inlays =>
          inlays.inlays.map: inlay =>
            val before: Text = written.s.substring((inlay.offset - 4).max(0), inlay.offset).nn.tt
            val end: Int = (inlay.offset + 3).min(written.length)
            val after: Text = written.s.substring(inlay.offset, end).nn.tt
            val side: Text = if inlay.before then t"<" else t">"
            t"${inlay.kind} $before$side${inlay.label}|$after"

      val implied: Text =
        t"package p\n\nobject C:\n  given depth: Int = 3\n" +
          t"  def deep(label: String)(using level: Int) = label.length + level\n" +
          t"  val shown = deep(\"x\")\n" +
          t"  def pair(left: Int, right: Int) = (left, right)\n" +
          t"  val both = pair(1, right = 2)\n  val left = 4\n  val same = pair(left, 5)\n"

      test(m"a type which is not written is shown, a parameter's name, and what was given"):
        workspace.open(file(t"C"), implied, 1, group = t"otter")
        hints(t"i1", t"C", implied)

      . assert: said =>
          val shown: List[Text] =
            List
              ( t"type Int)>: Int| = ", t"type hown>: Int| = ", t"parameter eep(<label = |\"x\"",
                t"given \"x\")>(using depth)|\n  ", t"type Int)>: (Int, Int)| = ",
                t"type both>: (Int, Int)| = ", t"parameter air(<left = |1, ",
                t"type left>: Int| = ", t"type same>: (Int, Int)| = ",
                t"parameter ft, <right = |5)\n" )

          said == shown

      test(m"each is of something: its type, the method whose parameter it is, the given"):
        val query: Data = pyrocosm.Counsels.payload(pyrocosm.Portion())
        workspace.ask(t"i1s", file(t"C"), Workspace.inlay, query, 1)

        Optional(outlet.answers.poll(30L, java.util.concurrent.TimeUnit.SECONDS))
        . let(_(2)).let(pyrocosm.Counsels.inlays(_)).lay(Nil): said =>
            val numbered: Boolean =
              said.subjects.map(_.ordinal) == List.from(said.subjects.stdlib.indices)

            val told: scala.List[Text] = said.inlays.stdlib.map: inlay =>
              val of: Text = inlay.ordinal.lay(t"nothing"): ordinal =>
                subject(said.subjects.stdlib(ordinal))

              t"${inlay.label} of $of"

            List.from(t"numbered: ${numbered.toString.tt}" :: told.distinct)

      . assert: said =>
          said ==
            List
              ( t"numbered: true", t": Int of class use scala.Int",
                t"label =  of def use p.C.deep #", t"(using depth) of given use p.C.depth",
                t": (Int, Int) of class use scala.Tuple2", t"left =  of def use p.C.pair #",
                t"right =  of def use p.C.pair #" )

      test(m"only what is within the extent asked about"):
        val start: Int = place(implied, t"val both")
        val end: Int = place(implied, t"val left")
        hints(t"i2", t"C", implied, pyrocosm.Portion(start, end))

      . assert(_ == List(t"type both>: (Int, Int)| = ", t"parameter air(<left = |1, "))

      // More of something which is shown, by its label: its parts, each with what it names,
      // and the names in `written` or in the library where those are defined.
      def detail(id: Text, name: Text, written: Text, label: Text, version: Int = 1)
      :   (List[Text], List[Text]) =

        val every: Data = pyrocosm.Counsels.payload(pyrocosm.Portion())
        workspace.ask(id, file(name), Workspace.inlay, every, version)

        val shown: Said =
          Optional(outlet.answers.poll(30L, java.util.concurrent.TimeUnit.SECONDS))
          . or((t"nothing answered", 0, Unset))

        val reference: Text =
          shown(2).let(pyrocosm.Counsels.inlays(_)).lay(t"none"): inlays =>
            inlays.inlays.filter(_.label == label).stdlib.headOption.map(_.reference.or(t"none"))
            . getOrElse(t"none")

        detailed(t"${id}r", name, written, reference)

      def detailed(id: Text, name: Text, written: Text, reference: Text)
      :   (List[Text], List[Text]) =

        val query: Data = pyrocosm.Counsels.payload(pyrocosm.Pick(reference))
        workspace.ask(id, file(name), Workspace.detail, query, Unset)

        val said: Said =
          Optional(outlet.answers.poll(30L, java.util.concurrent.TimeUnit.SECONDS))
          . or((t"nothing answered", 0, Unset))

        val reason: List[Text] = List(said(0))
        val none: List[Text] = Nil
        val refused: (List[Text], List[Text]) = (reason, none)

        said(2).let(pyrocosm.Counsels.inlaid(_)).lay(refused): inlaid =>
          val parts: List[Text] = inlaid.parts.map: part =>
            part.ordinal.lay(part.text): ordinal =>
              val named: pyrocosm.Subject = inlaid.subjects.stdlib(ordinal)
              t"${part.text}@${named.key.or(named.name.or(t"?"))}"

          val sites: List[Text] = inlaid.sites.map: site =>
            val text: Text = if site.path.absent then written else library
            t"${site.ordinal.toString.tt} ${word(text, site.nameStart, site.nameEnd)}"

          (parts, sites)

      test(m"more is said of a type which is shown: its names, each of what it names"):
        detail(t"i5", t"C", implied, t": (Int, Int)")

      . assert(_ == (List(t": (", t"Int@scala.Int", t", ", t"Int@scala.Int", t")"), Nil))

      test(m"of a parameter's name, which leads to the parameter"):
        detail(t"i6", t"C", implied, t"label = ")

      . assert(_ == (List(t"label@label", t" = "), List(t"0 label")))

      test(m"and of what was given, which leads to the given"):
        detail(t"i7", t"C", implied, t"(using depth)")

      . assert(_ == (List(t"(using ", t"depth@p.C.depth", t")"), List(t"0 depth")))

      val boxing: Text = t"package p\n\nobject E:\n  val box = B.Box(1)\n"

      test(m"a name which is of another source leads there"):
        workspace.open(file(t"E"), boxing, 1, group = t"otter")
        detail(t"i8", t"E", boxing, t": Box[Int]")

      . assert: said =>
          said == (List(t": ", t"Box@p.B.Box", t"[", t"Int@scala.Int", t"]"), List(t"0 Box"))

      test(m"what was shown of a text which is no longer the one typed is not said more of"):
        val every: Data = pyrocosm.Counsels.payload(pyrocosm.Portion())
        workspace.ask(t"i9", file(t"E"), Workspace.inlay, every, 1)

        val before: Said =
          Optional(outlet.answers.poll(30L, java.util.concurrent.TimeUnit.SECONDS))
          . or((t"nothing answered", 0, Unset))

        val reference: Text =
          before(2).let(pyrocosm.Counsels.inlays(_)).lay(t"none"): inlays =>
            inlays.inlays.stdlib.headOption.map(_.reference.or(t"none")).getOrElse(t"none")

        val grown: Text = t"$boxing  val more = 1\n"
        val added: Edit = Edit(boxing.length, boxing.length, t"  val more = 1\n")
        workspace.change(file(t"E"), 2, List(added))
        val known: (List[Text], List[Text]) = detail(t"i10", t"E", grown, t": Int", 2)
        val past: (List[Text], List[Text]) = detailed(t"i11", t"E", grown, reference)
        workspace.close(file(t"E"))
        (known(0), past(0))

      . assert(_ == (List(t": ", t"Int@scala.Int"), List(t"i11 stale")))

      val mended: Text =
        t"package p\n\nobject D:\n  val whole = 1\n\n  def after = B.twice(whole)\n"

      val fault: Text = t"  def broken(x: Int: Int = x\n"
      val gap: Int = place(mended, t"\n  def after")
      val broken: Text = t"${mended.s.substring(0, gap).nn}$fault${mended.s.substring(gap).nn}"

      test(m"of a text with a mask, what is not within the mask is shown"):
        workspace.open(file(t"D"), mended, 1, group = t"otter")
        val first: List[Text] = hints(t"i3", t"D", mended)
        workspace.change(file(t"D"), 2, List(Edit(gap, gap, fault)))
        (first, hints(t"i3b", t"D", broken, version = 2))

      . assert: said =>
          val shown: List[Text] =
            List(t"type hole>: Int| = ", t"type fter>: Int| = ", t"parameter ice(<n = |who")

          said == (shown, shown)

      test(m"and a name of it which is not within the mask is what it is"):
        val query: Data = pyrocosm.Counsels.payload(pyrocosm.Spot(place(broken, t"twice")))
        workspace.ask(t"i4", file(t"D"), Workspace.hover, query, 2)

        val said: Said =
          Optional(outlet.answers.poll(30L, java.util.concurrent.TimeUnit.SECONDS))
          . or((t"nothing answered", 0, Unset))

        (said(0), said(2).let(pyrocosm.Counsels.hover(_)).let(_.signature))

      . assert(_ == (t"i4", t"def twice(n: Int): Int"))

      // A document one expression of which is written anew, and no longer parses: what is
      // asked of a place within it is asked of the mask's text, typed in its place.
      val sound: Text =
        t"package p\n\nobject X:\n  val items = scala.List(1, 2, 3)\n\n" +
          t"  def total(scale: Int): Int =\n    val doubled = items.map(_*scale)\n" +
          t"    doubled.size\n\n  val rest = B.twice(4)\n"

      def swapped(to: Text): Text = sound.s.replace("doubled.size", to.s).nn.tt

      def turned(version: Int, before: Text, after: Text): Boolean =
        workspace.change(file(t"X"), version, List(Edit(0, before.length, after)))

      def queried(id: Text, method: Text, query: Data, version: Int): Said =
        workspace.ask(id, file(t"X"), method, query, version)

        Optional(outlet.answers.poll(30L, java.util.concurrent.TimeUnit.SECONDS))
        . or((t"nothing answered", 0, Unset))

      def offered(id: Text, offset: Int, version: Int)
      :   (List[Text], Optional[pyrocosm.Candidates]) =

        val query: Data = pyrocosm.Counsels.payload(pyrocosm.Prompt(offset))
        val said: Said = queried(id, Workspace.completion, query, version)
        val candidates = said(2).let(pyrocosm.Counsels.candidates(_))

        val shown: List[Text] = candidates.lay(List(said(0))): said =>
          said.candidates.map: candidate =>
            t"${candidate.label} ${pyrocosm.Counsels.word(candidate.sort)}"

        (shown, candidates)

      val dotted: Text = swapped(t"doubled.")

      test(m"after a dot which nothing follows, what the thing before it has may be written"):
        workspace.open(file(t"X"), sound, 1, group = t"otter")
        offered(t"m0", sound.s.indexOf("doubled.size") + 8, 1)
        turned(2, sound, dotted)
        val (shown, said) = offered(t"m1", dotted.s.indexOf("doubled.\n") + 8, 2)

        val receiver: Optional[Text] = said.let: said =>
          said.receiver.let: ordinal =>
            said.subjects.filter(_.ordinal == ordinal).map(_.key.or(t"")).stdlib.mkString.tt

        (shown.has(t"size def"), shown.has(t"map def"), receiver, said.let(_.partial))

      . assert(_ == (true, true, t"scala.collection.immutable.List", false))

      val begun: Text = swapped(t"doubled.map(sc")

      test(m"what is local where the mask is, is in scope within it"):
        turned(3, dotted, begun)
        val (shown, said) = offered(t"m2", begun.s.indexOf("map(sc") + 6, 3)
        shown.has(t"scale parameter")

      . assert(_ == true)

      val worded: Text = swapped(t"doubled ma")

      test(m"a word may be written where the text does not parse"):
        turned(4, begun, worded)
        val (shown, said) = offered(t"m3", worded.s.indexOf("doubled ma") + 10, 4)
        shown.filter(_.s.endsWith(" keyword"))

      . assert(_ == List(t"match keyword"))

      val chained: Text = swapped(t"doubled.map(_ + scale).")

      test(m"what is asked about a name within a mask is asked of the mask's text"):
        turned(5, worded, chained)
        val spot: Int = chained.s.indexOf("_ + scale") + 5
        val query: Data = pyrocosm.Counsels.payload(pyrocosm.Spot(spot))
        val hover = queried(t"m4", Workspace.hover, query, 5)(2).let(pyrocosm.Counsels.hover(_))
        val name: Int = chained.s.indexOf("doubled.map") + 2
        val named: Data = pyrocosm.Counsels.payload(pyrocosm.Spot(name))
        val said: Said = queried(t"m5", Workspace.definition, named, 5)

        val sites: List[Text] = said(2).let(pyrocosm.Counsels.sites(_)).lay(Nil): said =>
          said.sites.map: site =>
            t"${word(chained, site.nameStart, site.nameEnd)} ${site.nameStart.or(-1).toString.tt}"

        (hover.let(_.signature), hover.let(_.typed), sites)

      . assert: said =>
          val defined: Int = chained.s.indexOf("val doubled") + 4
          said == (t"scale: Int", t"Int", List(t"doubled ${defined.toString.tt}"))

      def marked(id: Text, offset: Int, version: Int): List[Text] =
        val query: Data = pyrocosm.Counsels.payload(pyrocosm.Spot(offset))

        queried(id, Workspace.highlight, query, version)(2).let(pyrocosm.Counsels.marks(_))
        . lay(Nil): said =>
            said.marks.map: mark =>
              val access: Text = pyrocosm.Counsels.word(mark.access)
              t"${chained.s.substring(mark.start - 2, mark.end).nn} $access"

      test(m"a name within a mask is marked there, and wherever else it is written"):
        marked(t"m4a", chained.s.indexOf("_ + scale") + 5, 5)

      . assert(_ == List(t"l(scale write", t"_*scale read", t"+ scale read"))

      test(m"and a name which is not within one is marked within it too"):
        marked(t"m4b", chained.s.indexOf("val doubled") + 5, 5)

      . assert(_ == List(t"l doubled write", t"  doubled read"))

      val hinted: Text = swapped(t"B.twice(scale).")

      test(m"what is shown which is not written is shown within a mask too"):
        turned(6, chained, hinted)
        val shown: List[Text] = hints(t"m4c", t"X", hinted, version = 6)
        (shown.has(t"parameter ice(<n = |4)\n"), shown.has(t"parameter ice(<n = |sca"))

      . assert(_ == (true, true))

      val called: Text = swapped(t"B.twice(")

      test(m"and within a call which is not closed, the declarations it may be of"):
        turned(7, hinted, called)
        val open: Int = called.s.indexOf("B.twice(\n") + 8
        val query: Data = pyrocosm.Counsels.payload(pyrocosm.Prompt(open))
        val said: Said = queried(t"m6", Workspace.signature, query, 7)

        said(2).let(pyrocosm.Counsels.alternatives(_)).lay(scala.Nil): said =>
          said.alternatives.stdlib.map(_.label.s).sorted

      . assert(_ == scala.List("twice(n: Int): Int", "twice(n: String): String"))

      val membered: Text =
        t"${sound.s.replace("  def total", "  val more = items.\n\n  def total").nn}"

      test(m"a member which is being written is typed among the members it is put with"):
        turned(8, called, membered)
        val (shown, said) = offered(t"m7", membered.s.indexOf("items.\n") + 6, 8)
        (shown.has(t"map def"), shown.has(t"total def"))

      . assert(_ == (true, false))

      val topped: Text = t"${sound}\nva\n"

      test(m"and a name alone at the top of a source may be a word which begins a definition"):
        turned(9, membered, topped)
        val (shown, said) = offered(t"m8", topped.length - 1, 9)
        shown.filter(_.s.endsWith(" keyword"))

      . assert(_ == List(t"val keyword", t"var keyword"))

      // Where nothing can stand for a mask alone, it goes out to the nearest expression
      // about it for which something can.
      val reaching: Text =
        t"package p\n\nobject Y:\n  def run(count: Int): Int =\n" +
          t"    val items = scala.List(count)\n    val copy = items\n" +
          t"    val twice = B.twice(count)\n    val both = B.both(count)\n" +
          t"    twice + both + copy.size\n"

      def reached(id: Text, version: Int, before: Text, from: Text, to: Text, after: Text)
      :   (Text, List[Text]) =

        val next: Text = reaching.s.replace(from.s, to.s).nn.tt
        val offset: Int = next.s.indexOf(after.s) + after.length
        val query: Data = pyrocosm.Counsels.payload(pyrocosm.Prompt(offset))
        workspace.change(file(t"Y"), version, List(Edit(0, before.length, next)))
        workspace.ask(id, file(t"Y"), Workspace.completion, query, version)

        val said: Said =
          Optional(outlet.answers.poll(30L, java.util.concurrent.TimeUnit.SECONDS))
          . or((t"nothing answered", 0, Unset))

        val shown: List[Text] =
          said(2).let(pyrocosm.Counsels.candidates(_)).lay(List(said(0))): said =>
            said.candidates.map: candidate =>
              t"${candidate.label} ${pyrocosm.Counsels.word(candidate.sort)}"

        (next, shown)

      test(m"a value of something local is stood for by the type it is declared with"):
        workspace.open(file(t"Y"), reaching, 1, group = t"otter")
        val query: Data = pyrocosm.Counsels.payload(pyrocosm.Prompt(reaching.length - 1))
        workspace.ask(t"y0", file(t"Y"), Workspace.completion, query, 1)
        outlet.answers.poll(30L, java.util.concurrent.TimeUnit.SECONDS)
        val dotted: Text = t"copy = items."
        val (next, shown) = reached(t"y1", 2, reaching, t"copy = items", dotted, t"items.")
        (shown.has(t"map def"), shown.has(t"size def"))

      . assert(_ == (true, true))

      test(m"a method which is not yet applied, by its application"):
        val before: Text = reaching.s.replace("copy = items", "copy = items.").nn.tt
        val (next, shown) = reached(t"y2", 3, before, t"B.twice(count)", t"B.(count)", t"= B.")
        (shown.has(t"twice def"), shown.has(t"Box class"))

      . assert(_ == (true, true))

      test(m"and what a call which is inlined is given, by the whole call"):
        val before: Text = reaching.s.replace("B.twice(count)", "B.(count)").nn.tt
        val dotted: Text = t"B.both(count.)"
        val (next, shown) = reached(t"y3", 4, before, t"B.both(count)", dotted, t"(count.")
        (shown.has(t"toDouble def"), shown.has(t"twice def"))

      . assert(_ == (true, false))

      val imports: Text =
        t"package p\n\nimport B.{Box, twice}\n" +
          t"import scala.collection.mutable.{ArrayBuffer as Buffer}\n\nobject C:\n" +
          t"  val box: Box[Int] = Box(twice(1))\n  val buffer: Buffer[Int] = Buffer()\n"

      def bringing(id: Text, method: Text, offset: Int): Optional[Data] =
        val query: Data = pyrocosm.Counsels.payload(pyrocosm.Spot(offset))
        workspace.ask(id, file(t"C"), method, query, 1)

        Optional(outlet.answers.poll(30L, java.util.concurrent.TimeUnit.SECONDS))
        . let(_(2))

      test(m"a name in an import is what the import brings in: the class, if there is one"):
        workspace.open(file(t"C"), imports, 1, group = t"otter")

        val said: pyrocosm.Hover =
          bringing(t"m1", Workspace.hover, place(imports, t"Box"))
          . let(pyrocosm.Counsels.hover(_)).or(pyrocosm.Hover(Nil))

        (said.subjects.map(subject(_)), said.signature, word(imports, said.start, said.end))

      . assert(_ == (List(t"class use p.B.Box"), t"class Box[T]", t"Box"))

      test(m"a term which an import brings in has the type it is declared with"):
        val said: pyrocosm.Hover =
          bringing(t"m2", Workspace.hover, place(imports, t"twice"))
          . let(pyrocosm.Counsels.hover(_)).or(pyrocosm.Hover(Nil))

        (said.subjects.map(_.key), word(imports, said.start, said.end), said.typed.length > 0)

      . assert(_ == (List(t"p.B.twice"), t"twice", true))

      test(m"the name an import gives a thing is that thing's"):
        val said: pyrocosm.Hover =
          bringing(t"m3", Workspace.hover, place(imports, t"as Buffer") + 3)
          . let(pyrocosm.Counsels.hover(_)).or(pyrocosm.Hover(Nil))

        (said.subjects.map(subject(_)), said.signature, word(imports, said.start, said.end))

      . assert: said =>
          said ==
            ( List(t"class use scala.collection.mutable.ArrayBuffer"), t"class ArrayBuffer[A]",
              t"Buffer" )

      test(m"a name in an import is defined where what it brings in is"):
        bringing(t"m4", Workspace.definition, place(imports, t"Box"))
        . let(pyrocosm.Counsels.sites(_)).lay(Nil): said =>
            said.sites.map: site =>
              (site.path == file(t"B"), word(library, site.nameStart, site.nameEnd))

      . assert(_ == List((true, t"Box")))

      test(m"where a name is imported is one of the places it is named"):
        bringing(t"m6", Workspace.highlight, place(imports, t"Box", 2))
        . let(pyrocosm.Counsels.marks(_)).lay(Nil): said =>
            said.marks.map: mark =>
              t"${mark.start.toString.tt} ${imports.s.substring(mark.start, mark.end).nn.tt}"

      . assert: said =>
          said ==
            List
              ( t"${imports.s.indexOf("Box").toString.tt} Box",
                t"${imports.s.indexOf("Box[Int]").toString.tt} Box",
                t"${imports.s.indexOf("Box(twice").toString.tt} Box" )

      test(m"and of a thing which is given a name there, so is that name"):
        bringing(t"m7", Workspace.highlight, place(imports, t"Buffer()"))
        . let(pyrocosm.Counsels.marks(_)).lay(Nil): said =>
            said.marks.map: mark => imports.s.substring(mark.start, mark.end).nn.tt

      . assert(_ == List(t"ArrayBuffer", t"Buffer", t"Buffer"))

      test(m"a class applied as if it had a companion is named where it is applied"):
        bringing(t"m8", Workspace.hover, place(imports, t"Box", 3))
        . let(pyrocosm.Counsels.hover(_)).or(pyrocosm.Hover(Nil)).subjects.map(subject(_))

      . assert(_ == List(t"class use p.B.Box"))

      test(m"a wildcard in an import is nothing's"):
        workspace.close(file(t"C"))
        val wild: Text = t"package p\n\nimport B.*\n\nobject C:\n  val two: Int = twice(1)\n"
        workspace.open(file(t"C"), wild, 1, group = t"otter")

        bringing(t"m5", Workspace.hover, place(wild, t"B.*") + 2)
        . let(pyrocosm.Counsels.hover(_)).lay(List(t"nothing answered"))(_.subjects.map(subject(_)))

      . assert(_ == Nil)

      test(m"a source an editor has open is named by the version it has there"):
        workspace.open(file(t"B"), library, 4, group = t"otter")
        val said = sites(t"d5", Workspace.definition, place(text, t"twice"))
        said.lay(Nil)(_.sites.map { site => (site.path == file(t"B"), site.version, site.digest) })

      . assert(_ == List((true, 4, Unset)))

      test(m"and by its digest for another editor, whose versions are its own"):
        workspace.open(t"other", text, 9, file(t"A"), t"stoat")
        val query: Data = pyrocosm.Counsels.payload(pyrocosm.Spot(place(text, t"twice")))
        workspace.ask(t"d6", t"other", Workspace.definition, query, 9)

        val said: Optional[pyrocosm.Sites] =
          Optional(outlet.answers.poll(30L, java.util.concurrent.TimeUnit.SECONDS)).let: said =>
            said(2).let(pyrocosm.Counsels.sites(_))

        workspace.shut()
        said.lay(Nil)(_.sites.map { site => (site.version, site.digest.present) })

      . assert(_ == List((Unset, true)))
