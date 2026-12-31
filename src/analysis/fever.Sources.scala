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

import java.util.concurrent.ConcurrentHashMap

import scala.collection.mutable.{ArrayBuffer, HashMap}

import dotty.tools.dotc.interactive.{CachedLogicalPackage, LogicalPackage}
import dotty.tools.io.{AbstractFile, VirtualFile}

import soundness.*

// The sources of one module as the typer is to see them (doc/lsp.md §5): for a document
// which is open, its buffer; for any other, its file. It is the compiler's `LogicalPackage`,
// made by Fever: which packages a source is of is known from Fever's own outline of it, made
// in the parser's context, and a buffer is given for a file which is open, which the
// compiler's own maker of one could not do.
//
// It also says what each change asks of a driver which is kept (§6). A driver takes in what
// is added or changed, and not what is taken away (§1, fact 21): so a definition gone from
// the top of a package, by being deleted, by its source going, or by its package clause
// changing, asks for a new driver; and anything else, of a source which is not open, asks
// only that the source be typed once in the driver which is kept, and closed.
//
// The compiler reads the packages on the typer's thread, in the midst of a run, while they
// are changed from another: what it reads is a list made at that moment from maps which may
// be read as they are written, and what changes them does so under a lock, as one.
object Sources:
  // What a source puts at the top of a package: a term of this name, or a type.
  case class Top(pack: Text, name: Text, term: Boolean)

  // What a change asks of a driver which is kept.
  enum Effect:
    // Nothing: an open document's change is taken in by its own next run.
    case Kept

    // The source, which is not open, is to be typed once in the driver, and closed.
    case Retype

    // Something was taken away, which the driver would go on seeing: a new driver.
    case Renew

  // What an outline says a source puts at the top of each package it is of. A definition
  // without a name puts nothing there that another source could name.
  def tops(outline: Outline): List[Top] =
    val items: scala.List[Outline.Item] = outline.items.stdlib
    val packages: HashMap[Int, Text] = HashMap()
    val found: ArrayBuffer[Top] = ArrayBuffer()

    items.foreach: item =>
      val within: Optional[Text] = item.parent.lay(t"")(packages.getOrElse(_, Unset))

      within.let: pack =>
        if item.sort == Outline.Sort.Package then packages(item.ordinal) = item.key.or(item.name)
        else if !item.name.nil then found += Top(pack, item.name, term(item.sort))

    List.from(found.distinct)

  // Whether a definition of this sort is a term: an object is one, and its class is not
  // another's to name.
  private def term(sort: Outline.Sort): Boolean = sort match
    case Outline.Sort.Class | Outline.Sort.Trait | Outline.Sort.Enum | Outline.Sort.Type => false
    case _                                                                               => true

  // A buffer's text as a file the compiler may read: encoded if it is read, and not before,
  // since most are replaced by the next key before anything asks for them.
  private final class Leaf(path: Text, text: Text)
  extends VirtualFile(path.s, new scala.Array[scala.Byte](0)):
    private def bytes: scala.Array[scala.Byte] =
      text.s.getBytes(java.nio.charset.StandardCharsets.UTF_8).nn

    override def input: java.io.InputStream = java.io.ByteArrayInputStream(bytes)

  // One package: its name, the packages within it, and the sources which put something in it.
  private final class Node(val name: String) extends LogicalPackage:
    val children: ConcurrentHashMap[String, Node] = ConcurrentHashMap()
    val files: ConcurrentHashMap[Text, AbstractFile] = ConcurrentHashMap()

    def packages: scala.collection.immutable.Seq[LogicalPackage] =
      val found: ArrayBuffer[LogicalPackage] = ArrayBuffer()
      children.values.nn.forEach(found += _.nn)
      found.toList

    def sources: scala.collection.immutable.Seq[AbstractFile] =
      val found: ArrayBuffer[AbstractFile] = ArrayBuffer()
      files.values.nn.forEach(found += _.nn)
      found.toList

    def getPackage(name: String): scala.Option[LogicalPackage] =
      Optional(children.get(name)).lay(scala.None)(scala.Some(_))

    def child(name: String): Node = children.computeIfAbsent(name, name => Node(name.nn)).nn

  // What is held for one source: what it puts at the top of each package, and whether it is
  // an editor's buffer.
  private case class Entry(tops: List[Top], open: Boolean)

final class Sources():
  import Sources.{Effect, Entry, Leaf, Node, Top}

  private val lock: Mutex = Mutex()
  private val top: Node = Node("")
  private val entries: HashMap[Text, Entry] = HashMap()

  // The root of the packages, as the compiler asks for it; and as a driver is given it.
  def root: LogicalPackage = top
  def cached: CachedLogicalPackage = CachedLogicalPackage(_ ?=> scala.Some(top))

  private def node(pack: Text): Node =
    if pack.nil then top else
      pack.s.split('.').nn.foldLeft(top): (node, part) => node.child(part.nn)

  private def packs(tops: List[Top]): scala.List[Text] = tops.map(_.pack).stdlib.distinct

  // The source is of these packages from now on, as this file.
  private def place(path: Text, before: List[Top], after: List[Top], file: AbstractFile): Unit =
    packs(before).filter(!packs(after).contains(_)).foreach(node(_).files.remove(path))
    packs(after).foreach(node(_).files.put(path, file))

  private def taken(before: List[Top], after: List[Top]): Boolean =
    before.stdlib.exists(!after.stdlib.contains(_))

  // A document an editor has open, or whose buffer has changed: this text is what the typer
  // reads of it from now on.
  def open(path: Text, text: Text, tops: List[Top]): Effect = lock:
    val before = entries.getOrElse(path, Entry(Nil, false)).tops
    place(path, before, tops, Leaf(path, text))
    entries(path) = Entry(tops, true)
    if taken(before, tops) then Effect.Renew else Effect.Kept

  // A source as it now is on the disk: one first seen, one which has changed, or a document
  // which has been closed, and is its file again. Nothing is done for a document which is
  // open, whose buffer is what is read.
  def disk(path: Text, tops: List[Top], closed: Boolean = false): Effect = lock:
    val entry = entries.getOrElse(path, Entry(Nil, false))

    if entry.open && !closed then Effect.Kept else
      place(path, entry.tops, tops, AbstractFile.getFile(path.s).nn)
      entries(path) = Entry(tops, false)
      if taken(entry.tops, tops) then Effect.Renew else Effect.Retype

  // A source which has gone from the disk, or from the module.
  def remove(path: Text): Effect = lock:
    val before = entries.getOrElse(path, Entry(Nil, false)).tops
    packs(before).foreach(node(_).files.remove(path))
    entries.remove(path)
    if before.nil then Effect.Kept else Effect.Renew

  // How many sources there are, and how many of them are buffers: for the gauges.
  def size: Int = lock(entries.size)
  def buffers: Int = lock(entries.valuesIterator.count(_.open))
