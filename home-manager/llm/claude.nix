# Claude Code rewrites ~/.claude/settings.json itself -- `/model`, `/config`,
# permission rules accepted from a prompt -- so, as with Codex (see codex.nix),
# rendering it with `home.file.text` is the wrong shape: the store copy is
# read-only and every in-app settings change fails with EROFS.
#
# mkOutOfStoreSymlink points at the checkout instead, so Claude's own edits land
# in the repo and show up as a plain `git diff`.
#
# The settings live under machines/<host>/ to match codex-config.toml; a model
# or permission allowlist is a per-machine choice as often as not.
#
# The default worktree location is ~/code/myme/dotfiles/<host>. Set
# myme.dev.llm.claude.checkout when the worktree is elsewhere. Only the checkout
# path is lowercased -- machines/<host>/ keeps the hostname's own case.
{
  config,
  lib,
  osConfig,
  ...
}:

let
  cfg = config.myme.dev;
  host = osConfig.networking.hostName;
in
{
  options.myme.dev.llm.claude.checkout = lib.mkOption {
    type = lib.types.str;
    default = "${config.home.homeDirectory}/code/myme/dotfiles/${lib.toLower host}";
    description = "Absolute path to the dotfiles checkout containing the Claude Code settings.";
  };

  config = lib.mkIf (cfg.llm.enable && cfg.llm.claude.enable) {
    home.file.".claude/settings.json".source =
      config.lib.file.mkOutOfStoreSymlink "${cfg.llm.claude.checkout}/machines/${host}/claude-settings.json";
  };
}
