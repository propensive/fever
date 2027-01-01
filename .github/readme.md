# Fever

__Fever__ is the Scala compiler service for [Fury](https://github.com/propensive/fury) and for
editors: the compiler wrapper that Fury delegates Scala edges to, and a long-running service for
one-off compilations and other source-code operations. It implements the `lira.tool` contract of
[LIRA](https://github.com/propensive/lira), one release per Scala version. Its design is
[`doc/fever.md`](../doc/fever.md).

Fever runs as an [Ethereal](https://soundness.dev/ethereal/) daemon and is a
[Pyrocosm](https://github.com/propensive/pyrocosm) tool, so the subcommands and configuration
files every Pyrocosm tool shares are fever's too.

Fever's first working feature is **scripts**: a single file whose TEL header precedes its Scala
source, executable directly through an interpreter directive. Its design is [`fever.md`](../doc/fever.md) §6a and
Fury's [`fury.md`](https://github.com/propensive/fury/blob/main/doc/fury.md) §12a; the header's schema is
[`script.schema.tel`](../src/core/resources/fever/script.schema.tel).

```text
#!/usr/bin/env fever
tel 1.0

language scala
  flag -deprecation

##

def main(using Runtime): Unit =
  Out.println(t"Hello world")
```

The header is in Fury's vocabulary, so the same file will run under `fury` unchanged. `language`
names the body's form (`scala`), with the compiler's flags beneath it; `classpath` entries,
relative to the script's directory, join the compile and run classpath. Every problem with a
header is reported at once, as is every diagnostic of the compiler's: with the lines around it
at a terminal; as `file:line:column: error: ...`, one to a line, where the output is piped, an
agent ran the script or `fever run --terse` asks; and as annotations too in a GitHub Actions
workflow. What the script itself writes is never touched. The body is compiled against Soundness
and Pyrocosm's `Runtime`, both already imported; it must define a top-level
`def main(using Runtime): Unit`, which is checked on the compiled TASTy. `Runtime` is the
script's arguments, environment, working directory and standard streams, and is itself the
`Stdio`, `Environment` and `WorkingDirectory` a body needs, so `Out.println` works with nothing
imported. A script Fever has seen before — same file, same classpath — runs from its cached
classes with nothing compiled.

A script is run by its shebang (`./hello`), as `fever ./hello`, or as `fever run hello`: a bare
operand is a script only when it contains a `/`, so a file named like a subcommand is reached
through `run` or as `./name`. Everything after the file is the script's, options included:
`./hello --help` asks the script for help, and `fever run --force hello` is how Fever is given
an option of its own.

A script whose header says `resident` stays loaded in the daemon between runs, with its
top-level state, until its file or its classpath changes. `fever ps` lists the resident scripts,
and `fever stop <file>` unloads one, or `fever stop --all` every one. That `stop` is of scripts
alone: it is not the `serve stop` a Pyrocosm tool with a web front-end stops serving it with,
nor `fever hub stop`, which stops the one hub every Pyrocosm tool on the machine is linked to;
and it leaves the daemon running, which `fever quit` stops.

`fever lsp` is a language server for Scala, over its standard streams, for an editor to run. The
server itself is in Pyrocosm's hub, which every Pyrocosm tool on the machine shares, and `fever
lsp` carries an editor's bytes there and back; Fever's daemon answers what the hub asks of it.
From a source's text alone it gives the outline, folding, selections, the tokens and syntax
errors, as the text is typed; and from the typer, for a source whose configuration it knows, type
errors, hover, definitions, where else in the source a name is used, completion, the help for a
call's parameters and inlay hints. A script's configuration is its header's. [`zed`](../zed) is an
extension which has Zed run it.

`compile` is not yet implemented.

Every failure Fever reports is named by a [bolt code](https://github.com/propensive/bolt), shown
before its message as `↯/f.15.2.3`: Fever's codes are `↯/f.15` (its core) and `↯/f.16` (its
launcher), whose meanings are recorded in Pyrocosm's `bolt.tel`. A failure on account of another,
such as a header which is not TEL, carries that one's code after its own,
`↯/f.15.2/s.118.1/t.1.7`.

A run ends with the script's success, `0`, or with a status which says what stopped it. Those
every Pyrocosm tool has are Pyrocosm's: `1` when the script did not compile, `2` when the command
line was not understood, `3` when the script could not be read, and `18` when Fever itself failed
unexpectedly. Fever's own begin at `32`: `32` for a header which is not valid, `33` for a script
with no `main(using Runtime): Unit`, `34` for a script which threw an exception, and `35` for
`fever stop` of a script which is not resident. `fever help` and the manpage list them all.

## Usage

```sh
./hello arg...     # run a script through its #!/usr/bin/env fever line
fever ./hello      # the same, by hand; the operand must contain a /
fever run hello    # the same, unambiguously
fever run -f hello # recompile even if the script is cached
fever run -t hello # report a problem with the script on one line, as when piped
fever ps           # list the resident scripts the daemon has loaded
fever stop ./hello # unload a resident script; --all unloads every one
fever compile      # compile Scala sources once, as scalac would (not yet implemented)
fever lsp          # run the language server over stdio, for an editor
fever help         # how fever, or one of its subcommands, is used; --help and -h too
fever install      # install tab-completions and the manpage
fever about        # fever's version, and the daemon serving it
fever --version    # the version alone
fever quit         # stop the daemon
```

## Installing

```sh
curl -fsSL https://propensive.dev/fever | sh
```

## Building

The libraries fever builds against (Soundness, Pyrocosm and lira) are pinned in
[`etc/refs`](../etc/refs), and the tools it runs in [`etc/tools`](../etc/tools).

```sh
make sync-deps   # install the pinned releases into ~/.ivy2/local
make fever       # build the native executable for this machine
make install     # copy it to ~/.local/bin
make test        # run the suite with fume
make check       # check the sources with flare
```

A release is cut by a signed tag on a commit CI has passed; the tag is the only place the
version is declared:

```sh
git tag -s X.Y.Z && git push --tags
```
