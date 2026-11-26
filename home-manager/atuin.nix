{
  config,
  lib,
  options,
  ...
}:

let
  cfg = config.myme.atuin;
in
{
  options.myme.atuin = {
    enable = lib.mkEnableOption "Atuin shell history synced with nuckie";
    configFile = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = ''
        Absolute path to a writable Atuin config.toml. When set, Atuin reads
        and writes this file in place of the TOML generated from programs.atuin.settings.
      '';
    };
  };

  config = lib.mkIf cfg.enable (
    lib.mkMerge [
      {
        programs.atuin = {
          enable = true;
          daemon.enable = lib.mkDefault (config.systemd.user.enable || config.launchd.enable);
          settings = lib.mkIf (cfg.configFile == null) {
            auto_sync = lib.mkDefault true;
            sync_address = lib.mkDefault "https://nuckie.myme.no/atuin";
            sync_frequency = lib.mkDefault "5m";
            search_mode = lib.mkDefault "fulltext";
            threads = lib.mkIf (lib.versionAtLeast config.programs.atuin.package.version "18.24.0") {
              capture = lib.mkDefault true;
            };
          };
        };
      }
      (lib.mkIf (cfg.configFile != null) {
        xdg.configFile."atuin/config.toml".source = lib.mkForce (
          config.lib.file.mkOutOfStoreSymlink cfg.configFile
        );
      })
      (
        if options.programs.fzf ? historyWidget then
          {
            programs.fzf.historyWidget.command = "";
          }
        else
          {
            # Stable Home Manager lacks the fzf history widget command option.
            home.sessionVariables.FZF_CTRL_R_COMMAND = "";
          }
      )
    ]
  );
}
