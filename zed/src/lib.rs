use zed_extension_api::{
    self as zed, serde_json, settings::LspSettings, Command, LanguageServerId, Result, Worktree,
};

// The name the server has in `extension.toml`, by which its settings are found: `lsp.fever`.
const SERVER: &str = "fever";

struct FeverExtension;

impl zed::Extension for FeverExtension {
    fn new() -> Self {
        FeverExtension
    }

    // The server is `fever lsp`: the `fever` on the PATH, which carries an editor's bytes to
    // the language server in Pyrocosm's hub and back. A setting may name another `fever`, its
    // arguments and its environment (`lsp.fever.binary`), which is how a build of Fever that
    // is not installed is tried.
    fn language_server_command(
        &mut self,
        _language_server_id: &LanguageServerId,
        worktree: &Worktree,
    ) -> Result<Command> {
        let binary = LspSettings::for_worktree(SERVER, worktree)
            .ok()
            .and_then(|settings| settings.binary);

        let chosen = binary.as_ref().and_then(|binary| binary.path.clone());

        let command = chosen.or_else(|| worktree.which("fever")).ok_or_else(|| {
            "`fever` was not found on your PATH. Install it with \
             `curl -fsSL https://propensive.dev/fever | sh`, and check that where it is \
             installed is on the PATH which Zed inherits; or name it in Zed's settings, \
             as `lsp.fever.binary.path`."
                .to_string()
        })?;

        let args = binary
            .as_ref()
            .and_then(|binary| binary.arguments.clone())
            .unwrap_or_else(|| vec!["lsp".to_string()]);

        // The shell's environment, and over it whatever the setting gives.
        let mut env = worktree.shell_env();

        if let Some(given) = binary.and_then(|binary| binary.env) {
            for (name, value) in given {
                env.retain(|(existing, _)| existing != &name);
                env.push((name, value));
            }
        }

        Ok(Command { command, args, env })
    }

    // What `lsp.fever.initialization_options` and `lsp.fever.settings` say is passed on as it
    // is written. Fever reads neither yet.
    fn language_server_initialization_options(
        &mut self,
        _language_server_id: &LanguageServerId,
        worktree: &Worktree,
    ) -> Result<Option<serde_json::Value>> {
        Ok(LspSettings::for_worktree(SERVER, worktree)
            .ok()
            .and_then(|settings| settings.initialization_options))
    }

    fn language_server_workspace_configuration(
        &mut self,
        _language_server_id: &LanguageServerId,
        worktree: &Worktree,
    ) -> Result<Option<serde_json::Value>> {
        Ok(LspSettings::for_worktree(SERVER, worktree)
            .ok()
            .and_then(|settings| settings.settings))
    }
}

zed::register_extension!(FeverExtension);
