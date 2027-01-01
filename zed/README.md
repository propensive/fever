# Fever for Zed

A [Zed](https://zed.dev) extension which makes [Fever](../.github/readme.md) a language server
for Scala. [`src/lib.rs`](src/lib.rs) tells Zed to run `fever lsp`, the `fever` it finds on the
`PATH`, and the rest is what Zed is told of the language:

- [`extension.toml`](extension.toml) names the server, the `Scala` language it is for, and the
  grammar, [`tree-sitter-scala`](https://github.com/tree-sitter/tree-sitter-scala).
- [`languages/scala`](languages/scala) has the language's configuration and the queries a
  source is coloured, outlined and indented by. They are those of Zed's
  [Scala extension](https://github.com/scalameta/metals-zed) (0.2.5, Apache-2.0), with the
  differences each file says. A Fever script, which has no suffix, is known by its first line.
- [`semantic_token_rules.json`](languages/scala/semantic_token_rules.json) gives a style to
  the kinds of token Fever has which LSP does not: an object, an opaque type, a given, an
  extension and a constructor.

So a source is coloured with this extension alone. Zed's Scala extension is not needed, and
where it is installed as well it defines `Scala` too, and brings Metals: Zed runs every server
a language has unless it is told which to run.

## Installing it

1. Install Fever, so that `fever` is on the `PATH` which Zed inherits (Zed takes your login
   shell's environment):

   ```sh
   curl -fsSL https://propensive.dev/fever | sh
   ```

2. Install Rust with [rustup](https://rustup.rs). Zed compiles an extension to WebAssembly,
   and adds the target it needs (`wasm32-wasip2`) to a Rust which rustup installed; a Rust from
   Homebrew will not do.

3. In Zed, run **`zed: install dev extension`** from the command palette, and choose this
   directory.

4. In Zed's settings, say which servers Scala has, and that Fever's tokens are shown. To run
   Fever, and not Metals if the Scala extension is installed too:

   ```json
   {
     "languages": {
       "Scala": {
         "language_servers": ["fever", "!metals"],
         "semantic_tokens": "combined"
       }
     }
   }
   ```

   `semantic_tokens` is off unless it is set. `"combined"` lays Fever's tokens over the
   grammar's highlighting, and `"full"` shows Fever's alone. Until a source is typed, and in a
   script's header, which is not Scala, the grammar's is what there is.

## What to expect

Open a Scala source. The first time, `fever lsp` starts Fever's daemon and, if no Pyrocosm tool
is running, the hub, which takes a few seconds; after that an editor is answered at once. A
Fever which has never been run fetches what it is made of first, which may take a minute: run
`fever about` once after installing it, and an editor does not wait for that.

- **From the text alone**, for every source: the outline, folding, expanding a selection, the
  tokens, and a syntax error as it is typed.
- **From the typer**, for a source whose configuration is known: type errors, hover, going to a
  definition, where else in the source a name is used, completion, the help for a call's
  parameters, and inlay hints. A script's configuration is its header's. A source of a build
  has one when the build tool says it, which Fury does not do yet.

## Settings

`lsp.fever.binary` names another `fever`, its arguments and its environment. That is how a
build of Fever which is not installed is tried, apart from the tools which are:

```json
{
  "lsp": {
    "fever": {
      "binary": {
        "path": "/path/to/fever/fever",
        "env": {
          "XDG_STATE_HOME": "/path/to/a/directory/state",
          "XDG_RUNTIME_DIR": "/path/to/a/directory/run"
        }
      }
    }
  }
}
```

A daemon and the hub are found beneath `XDG_RUNTIME_DIR`, or beneath `XDG_STATE_HOME` where
that is not set. With directories of its own, that Fever starts a daemon and a hub of its own,
and leaves the installed tools' alone. Stop them with `fever hub stop` and then `fever quit`, in
the same environment.

## When it does not work

- **`fever` was not found.** The `PATH` Zed has is your login shell's. Name the command in
  `lsp.fever.binary.path` if that is not where `fever` is.
- **The server ends after ten seconds, with status 36.** The hub which is running was started
  by a Pyrocosm tool older than the language server, and has no door for an editor. Stop it with
  `fever hub stop`; the next `fever lsp` starts a hub of Fever's own version.
- **To see what is said**, run **`dev: open language server logs`** and choose Fever; `zed: open
  log` shows Zed's own log, in which a server which would not start says why.
- **After installing another Fever**, run `fever quit` so that the next session starts the new
  daemon, and **`editor: restart language server`** in Zed.
