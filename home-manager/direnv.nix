{
  config,
  lib,
  pkgs,
  ...
}:

let
  inherit (pkgs) direnv;

  # Bash aborts the hook on Ctrl+C before applying direnv's failed-load
  # diff, so the next prompt immediately starts the same load again.
  # Backport https://github.com/direnv/direnv/pull/1665.
  hasFix = builtins.any (
    patch:
    let
      name = baseNameOf "${patch}";
    in
    lib.hasInfix "b8121688" name || name == "1665.patch"
  ) (direnv.patches or [ ]);
  testedVersion = "2.38.2";
  needsPatch = direnv.version == testedVersion && !hasFix;
in
{
  programs.direnv = {
    enable = lib.mkDefault config.myme.defaultPrograms;
    enableNushellIntegration = true;
    nix-direnv.enable = true;
    stdlib = builtins.readFile ./direnvrc;
    package =
      lib.warnIf (hasFix || lib.versionOlder testedVersion direnv.version)
        ''
          Re-test direnv Ctrl+C cancellation with nixpkgs direnv ${direnv.version}.
          If it works, remove the programs.direnv.package override in
          home-manager/direnv.nix and delete home-manager/direnv-bash-sigint.patch.
        ''
        (
          if needsPatch then
            direnv.overrideAttrs (old: {
              patches = (old.patches or [ ]) ++ [ ./direnv-bash-sigint.patch ];
            })
          else
            direnv
        );
  };
}
