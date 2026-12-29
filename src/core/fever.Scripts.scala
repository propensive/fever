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

import charsets.utf8Charset
import filesystemBackends.javaBaseFilesystem
import filesystemOptions.deleteRecursively
import filesystemOptions.dereferenceSymlinks
import filesystemTraversal.preOrderTraversal
import pyrocosm.Runtime  // not `java.lang`'s, which the root import would otherwise supply
import pyrocosm.standardRendering.given
import pyrocosm.{Block, Classpaths, Digests, Inline, Manner, TerminalRenderer, Timing, Tool}
import systems.javaBaseSystem
import textSanitizers.skipSanitizer

// A script, end to end: read, split, validated, compiled unless cached, checked for its entry
// point, and run with a `Runtime` made from the invocation. Every failure is a status (the
// manpage's EXIT STATUS lists them), reported on the client's stderr: Pyrocosm's where it is a
// condition every tool has, a script which cannot be read (`Tool.Missing`) or does not compile
// (`Tool.Failed`), and otherwise one of Fever's own.
//
// What Fever says of a script is one thing, and what the script says is another. The problems
// of its header and the compiler's diagnostics are a report, printed as every tool prints one
// (`Fever.report`) in the `manner` the invocation asks for: rich at a terminal, a line for each
// where the output is piped, an agent asked or `--terse` was given, and with annotations in a
// GitHub Actions workflow. The script's own output goes to `streams`, which are the
// invocation's as they are, and is never restyled.
object Scripts:
  type Outcome =
    Exit | Tool.Missing.type | InvalidHeader.type | Tool.Failed.type | NoEntryPoint.type |
      ScriptFailed.type

  def run
    ( path:      Text,
      arguments: List[Text],
      force:     Boolean,
      manner:    Manner,
      streams:   Stdio )
    ( using Stdio, Environment, WorkingDirectory, Monitor )
  :   Outcome =

    // Every invocation is the occasion to unload residents nobody has used for a while.
    Residents.daemon.sweep(Residents.now())

    // The script's text, for a report of its header. Defined here, not within the handler below,
    // where capture checking does not accept the path's decoding.
    def source: Optional[Text] = safely(path.as[Path on Linux].read[Text])

    recover:
      case error: Path.Error =>
        Err.println(t"fever: $path: ${error.labelled.text}")
        Tool.Missing

      case error: Io.Error =>
        Err.println(t"fever: $path: ${error.labelled.text}")
        Tool.Missing

      case error: Script.Error =>
        report(path, source, error, manner)
        InvalidHeader

      case error: Compiler.Error =>
        Err.println(t"fever: ${error.labelled.text}")
        Tool.Failed

      case error: Async.Error =>
        Err.println(t"fever: ${error.labelled.text}")
        Tool.Failed

      case error: Launch.Error =>
        Err.println(t"fever: $path: ${error.labelled.text}")
        NoEntryPoint

    . protect:
        val file = path.as[Path on Linux]
        val text = file.read[Text]
        val parsed = Script.parse(text)
        val entries = Compile.entries(file, parsed.header)
        val key = Compile.key(text, entries)
        val out = Compile.cache(key)

        // The whole-file fast path (fury.md §12a): a script Fever has compiled before, against
        // the same classpath, runs from its cached classes with nothing compiled.
        def cached: Boolean = !force && Compile.marker(out).existent()

        if parsed.header.resident then
          val real = Residents.canonical(file.encode)
          val stamps = Digests.stamp(entries)

          // `--force` unloads as well as recompiles: the resident is the cached classes, loaded.
          if force then Residents.daemon.stop(real)

          // A resident which still matches the file runs at once; otherwise the file is compiled
          // unless cached, loaded, and kept.
          Residents.daemon.lookup(real, key, stamps).let(invoke(_, arguments, streams)).or:
            if cached || compile(file, parsed, entries, out, manner) then
              val resident =
                Residents.Resident(real, key, stamps, program(out, entries), Residents.now())

              invoke(Residents.daemon.admit(resident), arguments, streams)
            else
              Tool.Failed

        else if cached || compile(file, parsed, entries, out, manner) then
          invoke(program(out, entries), arguments, streams)
        else
          Tool.Failed

  // The residents, as `fever ps` shows them: one row each, with how long it has been loaded,
  // how long since it last ran, and how many times it has.
  def list(width: Int)(using Stdio, Environment): Unit =
    val now = Residents.now()
    Residents.daemon.sweep(now)
    val residents = Residents.daemon.all

    if residents.nil then Out.println(t"fever: no scripts are resident") else
      val columns: List[Block.Column] = List(
        Block.Column(Inline.text(t"Script"), sizing = Block.Sizing.Stretch),
        Block.Column(Inline.text(t"Loaded"), sizing = Block.Sizing.Rigid),
        Block.Column(Inline.text(t"Idle"), sizing = Block.Sizing.Rigid),
        Block.Column(Inline.text(t"Runs"), Block.Alignment.End, Block.Sizing.Rigid, numeric = true))

      val rows: List[Block.Row] = residents.map: resident =>
        Block.Row(List(
          Block.Cell(Inline.text(resident.path)),
          Block.Cell(Inline.text(Timing.show(now - resident.since))),
          Block.Cell(Inline.text(Timing.show(now - resident.last))),
          Block.Cell(Inline.text(resident.runs.show))))

      val table: Block = Block.Table(columns, rows)
      TerminalRenderer().printOut(List(table), width)

  // Unloads the resident for the script, reporting whether there was one.
  def stop(path: Text)(using Stdio): Boolean =
    val real = Residents.canonical(path)
    val stopped = Residents.daemon.stop(real)

    if stopped then Out.println(t"fever: unloaded $real")
    else Err.println(t"fever: ${FeverBolts(FeverBolts.notResident).label} $real is not resident")

    stopped

  def stopAll()(using Stdio): Unit =
    val count = Residents.daemon.stopAll()
    val noun = if count == 1 then t"script" else t"scripts"
    Out.println(t"fever: unloaded ${count.show} resident $noun")

  // A duration as `fever about` shows its uptime: `1h 2m 3s`.
  // A throwable's trace, rendered as every tool renders one.
  def trace(error: Throwable, width: Int)(using Stdio): Unit =
    TerminalRenderer().print(List(Block.Trace.of(StackTrace(error))), width)

  // A header's problems, each a diagnostic as every tool says a fault in a TEL document
  // (`pyrocosm.Tels.diagnostics`): where in the script, what, and the lines of the header
  // around it, highlighted as TEL, with the place marked. The keyword path the fault names
  // follows what it says, since a validator's rejection says nothing else about its field.
  private def report(path: Text, source: Optional[Text], error: Script.Error, manner: Manner)
    ( using Stdio, Environment )
  :   Unit =

    error.reason match
      case Script.Error.Reason.Invalid(header, faults) =>
        val diagnostics: List[Block] =
          pyrocosm.Tels.diagnostics(path, header, faults, source = source)
            ( fault => t"${fault.error.message.text} (at ${fault.pointer})", Script.bolt(_) )

        Fever.report(diagnostics, manner, TerminalRenderer())

      case _ =>
        Err.println(t"fever: $path: ${error.labelled.text}")

  private def compile
    ( file:    Path on Linux,
      parsed:  Script.Parsed,
      entries: List[Text],
      out:     Path on Linux,
      manner:  Manner )
    ( using Stdio, Monitor, Environment )
  :   Boolean raises Compiler.Error raises Async.Error raises Io.Error =

    if out.existent() then out.wipe()
    out.create[Directory](CreateFlag.Parents)

    val flags = parsed.header.language.flag
    val classpath = Compile.classpath(entries)
    val process = Compile.compile(file.encode, parsed.body, flags, classpath, out)
    val result = process.complete()

    // The excerpts' highlighting is a courtesy: a failure in it is reported, and the notices
    // are shown without their excerpts, rather than losing the run.
    val lines: List[Block.Line] =
      if process.notices.nil then Nil else
        try Compile.lines(parsed.body) catch case error: Throwable =>
          Err.println(t"fever: the script could not be highlighted: ${Text(error.toString)}")
          Nil

    val diagnostics: List[Block] = process.notices.map(Compile.diagnostic(_, file.encode, lines))
    Fever.report(diagnostics, manner, TerminalRenderer())

    result match
      case Compiler.Result.Success =>
        Compile.marker(out).create[File]()
        true

      case Compiler.Result.Failure =>
        false

      // The crash's own chain of causes, since a compiler which cannot start — a classpath
      // the daemon's host cannot see, say — says why only there.
      case Compiler.Result.Crash(error) =>
        def causes(trace: StackTrace): List[Text] =
          t"${trace.className}: ${trace.message.text}" :: trace.cause.lay(Nil)(causes(_))

        val label = FeverBolts(FeverBolts.compilerCrash).label
        Err.println(t"fever: $label the compiler crashed: ${causes(error).join(t"; caused by ")}")
        false

  // The compiled script, loaded: its entry point found in its TASTy, and its classes and the
  // header's entries in a classloader of their own.
  private def program(out: Path on Linux, entries: List[Text])
    ( using Environment )
  :   Launch.Loaded raises Launch.Error raises Io.Error =

    val tastyFiles = out.descendants.to[List].map(_.encode).filter(_.ends(t".tasty"))

    val classpath: List[Text] = Compile.classpath(entries).entries.bind: entry =>
      Classpaths.path(entry).lay(Nil)(List(_))

    val entryPoint = Launch.entryPoint(tastyFiles, classpath)

    Launch.load(out, entries, entryPoint).lest:
      val detail = t"the class `$entryPoint` could not be loaded"
      Launch.Error(Launch.Error.Reason.Uninspectable(detail))

  // Runs `main` with a `Runtime` made from the invocation, once (`program`) or again
  // (`resident`). The script's streams are `streams`, and not those Fever's own report is
  // printed through: what a script writes is the script's, byte for byte.
  private def invoke
    ( program: Launch.Program | Residents.Resident, arguments: List[Text], streams: Stdio )
    ( using Environment, WorkingDirectory )
  :   Exit | ScriptFailed.type =

    given Stdio = streams
    val runtime = Runtime(arguments, summon[Environment], summon[WorkingDirectory], streams)

    try
      program match
        case resident: Residents.Resident => resident.invoke(runtime, Residents.now())
        case program: Launch.Program      => program.invoke(runtime)

      Exit.Ok
    catch case error: java.lang.reflect.InvocationTargetException =>
      // The script's own exception, unwrapped from reflection's: its trace is what the author
      // needs, and it goes where the script's other stray output does, as the JVM itself would
      // have printed it had the script been run by `java`. The exception type is reflection's
      // (see `Launch.Loaded`), which is all that says the failure was the script's own.
      error.getCause.nn.printStackTrace(streams.err)
      ScriptFailed
