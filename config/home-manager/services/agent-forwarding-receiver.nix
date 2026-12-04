{
  config,
  lib,
  pkgs,
  ...
}:
let
  runtimeDirectory = "/run/user/1001";
  sshSocket = "${runtimeDirectory}/dotfiles-agents/current/ssh";
  settings = pkgs.writeText "agent-forwarding-receiver.json" (
    builtins.toJSON {
      inherit runtimeDirectory;
      gpgconf = "${config.programs.gpg.package}/bin/gpgconf";
    }
  );
  receiver = pkgs.writeShellScriptBin "dotfiles-agent-receiver" ''
    exec ${pkgs.python3}/bin/python3 ${../../../scripts/agent_forwarding.py} receive ${settings} "$@"
  '';
  agentUnits = [
    "gpg-agent.service"
    "gpg-agent.socket"
    "gpg-agent-extra.socket"
    "gpg-agent-browser.socket"
    "gpg-agent-ssh.socket"
  ];
in
{
  assertions = [
    {
      assertion = pkgs.stdenv.isLinux && config.home.username == "claude";
      message = "The agent receiver profile is for claude (UID 1001) on chetter.";
    }
  ];

  # Disable Home Manager's service AND mask distribution-provided socket units.
  # Otherwise GPG or systemd can replace the forwarded socket during an outage.
  services.gpg-agent.enable = lib.mkForce false;
  home = {
    packages = [ receiver ];
    sessionVariables.SSH_AUTH_SOCK = sshSocket;
    file."${config.programs.gpg.homedir}/common.conf".source = ../../gnupg/receiver-common.conf;
  };
  xdg.configFile =
    lib.listToAttrs (
      map (unit: {
        name = "systemd/user/${unit}";
        value.source = config.lib.file.mkOutOfStoreSymlink "/dev/null";
      }) agentUnits
    )
    // {
      "agent-forwarding/ssh-auth-sock".text = sshSocket + "\n";
    };

  programs = {
    gpg = {
      settings.no-autostart = true;
      gpgsmSettings.no-autostart = true;
    };
    tmux.extraConfig = lib.mkAfter ''
      # Attaching from SSH or VS Code must not restore a connection-specific socket.
      set -g update-environment "DISPLAY SSH_ASKPASS SSH_AGENT_PID SSH_CONNECTION WINDOWID XAUTHORITY"
      set-environment -g SSH_AUTH_SOCK ${sshSocket}
      # Session values (including removal markers) override the global value.
      run-shell -C '#{S:set-environment -u -t #{session_id} SSH_AUTH_SOCK ; }'
    '';
  };
}
