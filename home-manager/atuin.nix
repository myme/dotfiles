{
  config,
  lib,
  options,
  ...
}:

{
  options.myme.atuin.enable = lib.mkEnableOption "Atuin shell history synced with nuckie";

  config = lib.mkIf config.myme.atuin.enable (
    lib.mkMerge [
      {
        programs.atuin = {
          enable = true;
          daemon.enable = lib.mkDefault (config.systemd.user.enable || config.launchd.enable);
          settings = {
            auto_sync = lib.mkDefault true;
            sync_address = lib.mkDefault "https://nuckie.myme.no/atuin";
            sync_frequency = lib.mkDefault "5m";
            search_mode = lib.mkDefault "prefix";
          };
        };
      }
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
