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

// `pyrocosm.Tool` is imported explicitly, so that it outranks the `Tool` the `soundness.*`
// wildcard exports (anthology's).
import interpreters.posixInterpreter
import pyrocosm.{ambient, operands, strays, Manner, Medium, Tool}
import systems.javaBaseSystem
import threads.platformThreads

// Fever as a Pyrocosm tool (fever.md): the Scala compiler service — a resident daemon that
// performs compilations and other source-code operations, `scalac` but faster, and in time most
// of an LSP server's work. Everything that knows what a `.scala` file is lives here, never in
// Fury, which reaches Fever only through the `lira.tool` contract. One Fever is released per
// Scala version, against that compiler's API. Its first working feature is scripts (fever.md
// §6a): a single file whose TEL header precedes its Scala source, run directly through
// `#!/usr/bin/env fever`. A script whose header says `resident` stays loaded in the daemon
// between runs (Residents); `ps` and `stop` show and unload them.
val Fever: Tool =
  Tool
    ( t"fever",
      prose    = t"Fever is the Scala compiler service for Fury and for editors: a resident " +
        t"daemon that compiles Scala through the lira.tool contract, one release per Scala " +
        t"version, and runs single-file Scala scripts.",
      services = List(Counsel.service) )

// Fever's part in the language server (doc/lsp.md §2), which every daemon of Fever runs from
// its start: it links to the machine's hub, where the front is, and answers it. Its release is
// the tool's own, read as `Tool#version` reads it, since the tool is made with it.
object Counsel:
  private def release: Text =
    pyrocosm.Resources.text(t"META-INF/pyrocosm/fever/version").let(_.trim).or(t"unknown")

  val service: Counsellor = Counsellor.daemon(release, Script.own)

// Fever's own exit statuses, numbered from 32 as every tool's own are. The conditions every tool
// has are Pyrocosm's, and Fever declares none for them: a script which does not compile ends with
// `Tool.Failed`, one which cannot be read with `Tool.Missing`, and a failure nothing here
// anticipates with `Tool.Crashed`.
object InvalidHeader extends Status(32, t"the script's header is not valid")
object NoEntryPoint extends Status(33, t"the script defines no `main(using Runtime): Unit`")
object ScriptFailed extends Status(34, t"the script threw an exception")
object NotResident extends Status(35, t"the script is not resident")
object NoLanguageServer extends Status(36, t"the machine's hub could not be reached")

object ui:
  val Run = Subcommand("run", "compile a script, unless it is cached, and run it")
  val Compile = Subcommand("compile", "compile Scala sources once, as scalac would")
  val Lsp = Subcommand("lsp", "run the language server over stdio")
  val Ps = Subcommand("ps", "list the resident scripts the daemon has loaded")
  val Stop = Subcommand("stop", "unload a resident script from the daemon, or all of them")
  val Force = Flag[Unit]("force", false, List('f'), "recompile the script even if it is cached")
  val All = Flag[Unit]("all", false, List('a'), "unload every resident script")

// Where the script is on the command line of `run`: its first operand. What is before it is
// Fever's, and the script and everything after it, options included, are the script's, so that
// `fever run hello --force --help` gives both flags to `hello`.
private def scripted(arguments: List[Argument]): Optional[Int] = arguments.operands() match
  case script :: _ => script.position
  case _           => Unset

// In an object, for its `uses` clause: `cli` supervises under the global `threads`, and watches
// its state files with the default `Watcher`, and both are capabilities a definition at the top
// level may not reach undeclared. The launcher's `fever.fever` calls `Client.run()`.
object Client uses parasite.threads, surveillance.Watcher:
  // What escapes a command is reported, on standard error and with `Tool.Crashed`, and never
  // silently.
  given Backstop = Fever.backstop

  // The executive supervises under the global `threads`, which its type records, while `cli`
  // takes a pure one; `Client` declares that use itself, so the capture is vouched away here.
  given executive: exoskeleton.executives.CompletionsExecutive =
    scala.caps.unsafe.unsafeAssumePure(executives.completionsExecutive)

  def run(): Unit =
    // The block given to `standard` is checked as an argument, though `standard` is inline and
    // expands it in place: it holds the `Cli`, the `Resident` and the `Monitor` which `standard`
    // is given too, and separation checking refuses that. It is vouched pure, since `standard`
    // does no more with it than call it.
    cli:
      val work: Configurator -> Execution =
        scala.caps.unsafe.unsafeAssumePure: (configurator: Configurator) =>
          given Configurator = configurator
          dispatch()

      Fever.standard(work(summon[Configurator]))

// The dispatch is a method, called from the function which is vouched pure, rather than the
// body of the `cli` block.
private def dispatch()(using Cli, Resident, Monitor, Configurator): Execution =
  // `Pathname` resolves a path argument against the INVOKING shell's directory, not the
  // daemon's, and registers filename completions for it.
  import workingDirectories.daemonClientWorkingDirectory

  arguments match
    case ui.Run() :: rest =>
      // Read outside `execute`, where completion mode registers them; but a flag is present
      // wherever on the line it is, and `--force` and `--terse` are Fever's only before the
      // script.
      ui.Force()
      Tool.terse
      val start: Optional[Int] = scripted(rest)
      val own: List[Argument] = start.lay(rest): start => rest.filter(_.position < start)
      val operands: List[Argument] = start.lay(Nil): start => rest.filter(_.position >= start)
      val strays: List[Text] = own.strays(List(ui.Force, Tool.ui.Terse))
      val force: Boolean = own.strays(List(Tool.ui.Terse)) != strays
      val terse: Boolean = own.strays(List(ui.Force)) != strays

      operands match
        case Pathname(file) :: scriptArguments if strays.nil =>
          script(file, scriptArguments.map(_()), force, terse)

        case _ =>
          misuse(t"fever run [--force] [--terse] <file> [arguments...]", strays)

    case ui.Ps() :: rest =>
      val strays: List[Text] = rest.strays(Nil)
      if strays.nil && rest.operands().nil then ps() else misuse(t"fever ps", strays)

    // The script's classes and state are unloaded from the daemon; the next invocation
    // compiles nothing (the classes are cached) but loads afresh. This `stop` is of resident
    // scripts, and stays a subcommand of its own: `serve stop`, which every tool with a web
    // front-end has, stops that, and `quit` the daemon.
    case ui.Stop() :: rest =>
      val all = ui.All().present
      val strays: List[Text] = rest.strays(List(ui.All))
      val synopsis: Text = t"fever stop <file> | fever stop --all"

      rest.operands() match
        case _ if !strays.nil              => misuse(synopsis, strays)
        case Pathname(file) :: Nil if !all => stop(file)
        case Nil if all                    => stopAll()
        case _                             => misuse(synopsis)

    // The shebang form: `#!/usr/bin/env fever` runs `fever <path> [arguments...]`, and a path
    // as the shell resolves it — `./hello`, `scripts/hello`, `/usr/local/bin/hello` — always
    // contains a `/`. A bare word never does, so it is always a subcommand, and a script in
    // the working directory named like one is reached as `./name` or through `run`. Everything
    // after the path is the script's, untouched: `./hello --help` asks the script for help.
    case (argument @ Argument(head)) :: scriptArguments if head.contains(t"/") =>
      argument match
        case Pathname(file) => script(file, scriptArguments.map(_()), false, false)
        case _              => misuse(t"fever <file> [arguments...]")

    case ui.Compile() :: _ => unimplemented(t"compile")
    case ui.Lsp() :: _     => lsp()
    case _                 => usage()

// Runs a script with the invocation's streams, environment and directory — which the daemon's
// own are not — projected once by `ambient`. Every failure `Scripts.run` anticipates is a
// status; anything else is a bug in Fever, and is reported with its trace rather than vanishing
// into the daemon, under a code of its own which carries the throwable's, if it has one, and
// ends as every tool's unexpected failure does, with `Tool.Crashed`.
//
// The streams `ambient` gives are those Fever prints its own words through, and Pyrocosm takes
// the escape sequences out of what goes down an error stream which is redirected from a
// terminal. That is right for a report and wrong for a script, whose bytes are its own, so the
// script is given the invocation's streams as they are: with the termcap of `ambient`'s, so
// that what a script styles is plain where its output is not a terminal, as Fever's is; and,
// where both streams are the terminal, with the one route `ambient`'s have too
// (`Medium.joined`), so that what it writes to each is seen in the order it was written.
private def script(file: Path on Local, arguments: List[Text], force: Boolean, terse: Boolean)
  ( using Cli, Resident, Monitor )
:   Execution =

  val width: Int = Fever.columns

  ambient:
    val raw: Stdio = scala.caps.unsafe.unsafeAssumePure(summon[Invocation].stdio)

    val joined: Boolean =
      Medium.joined(summon[Resident].cliOutput, summon[Resident].cliError)

    val streams: Stdio =
      Stdio(raw.out, if joined then raw.out else raw.err, raw.in, summon[Stdio].termcap)

    try Scripts.run(file.encode, arguments, force, Manner.detect(terse), streams)
    catch case error: Throwable =>
      val code: fulminate.Bolt = error match
        case error: fulminate.Error => FeverBolts(FeverBolts.unanticipated).carrying(error.bolt)
        case _                      => FeverBolts(FeverBolts.unanticipated)

      Err.println(t"fever: $file: ${code.label} ${Text(error.toString)}")
      Scripts.trace(error, width)
      Tool.Crashed

// The `execute` blocks live in methods of their own, as `usage` does, rather than inline in the
// dispatch: expanded inside `standard`, a block's `Invocation` is a fresh capability the pure
// `Stdio` that `Err.println` wants cannot be projected from under capture checking.
private def unimplemented(subcommand: Text)(using Cli, Resident): Execution =
  ambient(Fever.unimplemented(t"fever $subcommand"))

// An editor's language server (doc/lsp.md §2): the editor speaks to this command's standard
// streams, which are carried to the machine's hub and back until either end closes. The hub
// serves the protocol; nothing of it is read here, and nothing but it is written to standard
// output.
private def lsp()(using Cli, Resident, Monitor): Execution =
  import probates.cancelProbate

  ambient:
    // `Exit.Ok` is named in full, as in `stop`.
    val outcome: rudiments.Exit.Ok.type | NoLanguageServer.type =
      if pyrocosm.Editorway.launch(t"fever") then rudiments.Exit.Ok else
        // A hub older than the language server has no door for an editor. It is replaced as
        // the editor is started, unless it could not be asked to go, or another tool's took
        // its place twice; so the hub there is is named, and what starts it again from this
        // build.
        val hub: Text =
          pyrocosm.pyrocosm.record.lay(t"no hub is running"): record =>
            t"the hub is of Pyrocosm ${record.version}"

        Err.println(t"fever: the language server in this machine's hub could not be reached ($hub)")
        Err.println(t"fever: `fever hub restart` starts the hub again, from this build of Fever")
        NoLanguageServer

    outcome

private def ps()(using Cli, Resident): Execution =
  val width: Int = Fever.columns

  ambient:
    Scripts.list(width)
    Exit.Ok

private def stop(file: Path on Local)(using Cli, Resident): Execution =
  ambient:
    // `Exit.Ok` is named in full: in a type position the bare name resolves through soundness's
    // export, a different path from the term's, and the two singletons do not unify.
    val outcome: rudiments.Exit.Ok.type | NotResident.type =
      if Scripts.stop(file.encode) then rudiments.Exit.Ok else NotResident

    outcome

private def stopAll()(using Cli, Resident): Execution =
  ambient:
    Scripts.stopAll()
    Exit.Ok

// What a command line which names no subcommand is answered with, Fever's bare action: the
// usage every tool prints, and after it the shebang form, which is how a script is usually run
// and is no subcommand.
private def usage()(using Cli, Resident): Execution =
  ambient:
    val status: Tool.UsageError.type = Fever.usage(List(ui.Run, ui.Compile, ui.Lsp, ui.Ps, ui.Stop))
    Err.println(t"")
    Err.println(t"A script is run by its path, which contains a `/`: fever <file> [arguments...]")
    status

// A command line which was not understood, said as every tool says it.
private def misuse(synopsis: Text, strays: List[Text] = Nil)(using Cli, Resident): Execution =
  ambient(Fever.misuse(synopsis, strays))
