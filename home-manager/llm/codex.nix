# Codex rewrites ~/.codex/config.toml itself -- trusted projects, model
# selection, TUI nudge counters -- so rendering it with `home.file.text` is the
# wrong shape: the store copy is read-only and activation aborts ("would be
# clobbered") the moment codex has replaced it with its own version.
#
# mkOutOfStoreSymlink points at the checkout instead. Codex writes through the
# symlink in place rather than renaming a temp file over it, so its own edits
# land directly in the repo and show up as a plain `git diff`.
#
# The config lives under machines/<host>/ because most of what codex persists is
# machine-local: trusted project paths, and which repos are checked out where.
#
# The default worktree location is ~/code/myme/dotfiles/<host>. Set
# myme.dev.llm.codex.checkout when the worktree is elsewhere.
# The worktree directories are lowercase while
# `networking.hostName` need not be (Tuple -> .../dotfiles/tuple), so only the
# checkout path is lowercased -- machines/<host>/ keeps the hostname's own case.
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
  options.myme.dev.llm.codex.checkout = lib.mkOption {
    type = lib.types.str;
    default = "${config.home.homeDirectory}/code/myme/dotfiles/${lib.toLower host}";
    description = "Absolute path to the dotfiles checkout containing the Codex config.";
  };

  config = lib.mkIf (cfg.llm.enable && cfg.llm.codex.enable) {
    home.file.".codex/config.toml".source =
      config.lib.file.mkOutOfStoreSymlink "${cfg.llm.codex.checkout}/machines/${host}/codex-config.toml";
  };
}
