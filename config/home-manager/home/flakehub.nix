{ config, pkgs, ... }:

let
  stateDir = "${config.xdg.stateHome}/flakehub";
  cacheConfig = "${config.xdg.configHome}/flakehub/cache.conf";
in
{
  xdg.configFile."nix/nix.conf".text = ''
    ${builtins.readFile ../../nix/nix.conf}
    !include ${stateDir}/active.conf
    !include ${config.xdg.configHome}/nix/nix.local.conf
  '';

  xdg.configFile."flakehub/cache.conf".text = ''
    netrc-file = ${stateDir}/netrc
    ${builtins.readFile ../../nix/flakehub-cache.conf}
  '';

  home.packages = [
    (pkgs.writeShellApplication {
      name = "flakehub-cache-login";
      runtimeInputs = [
        pkgs.coreutils
        pkgs.curl
      ];
      text = ''
        state_dir=${pkgs.lib.escapeShellArg stateDir}
        cache_config=${pkgs.lib.escapeShellArg cacheConfig}
        ${builtins.readFile ../../../scripts/flakehub-cache-login.sh}
      '';
    })
  ];
}
