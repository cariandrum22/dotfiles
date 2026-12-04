{
  config,
  lib,
  pkgs,
  ...
}:
let
  home = config.home.homeDirectory;
  sshAgentSocket = "${home}/Library/Group Containers/2BUA8C4S2C.com.1password/t/agent.sock";
  sshConfig = pkgs.writeText "agent-forwarding-ssh.conf" ''
    Host chetter.stultitia.me
      HostName chetter.stultitia.me
      User claude
      Port 22
      IdentityAgent "${sshAgentSocket}"
      BatchMode yes
      StrictHostKeyChecking yes
      ForwardAgent no
      ExitOnForwardFailure yes
      ControlMaster no
      ControlPath none
      ConnectTimeout 10
      ServerAliveInterval 15
      ServerAliveCountMax 3
  '';
  settings = pkgs.writeText "agent-forwarding-source.json" (
    builtins.toJSON {
      inherit sshAgentSocket sshConfig;
      ssh = "${pkgs.openssh}/bin/ssh";
      gpgconf = "${config.programs.gpg.package}/bin/gpgconf";
      connectAgent = "${config.programs.gpg.package}/bin/gpg-connect-agent";
      host = "chetter.stultitia.me";
      runtimeDirectory = "/run/user/1001";
      receiver = "/home/claude/.nix-profile/bin/dotfiles-agent-receiver";
      stateDirectory = "${home}/.local/state/dotfiles-agent-forwarding";
    }
  );
  launcher = pkgs.writeShellScriptBin "dotfiles-agent-forwarding" ''
    exec ${pkgs.python3}/bin/python3 ${../../../scripts/agent_forwarding.py} source ${settings}
  '';
in
{
  assertions = [
    {
      assertion = pkgs.stdenv.isDarwin;
      message = "The agent forwarding source profile requires macOS.";
    }
  ];

  home = {
    packages = [ launcher ];

    # Manage the configuration without adding a second agent supervisor or
    # restarting the running agent. PIN caching remains scdaemon's responsibility.
    file."${config.programs.gpg.homedir}/gpg-agent.conf".text = ''
      pinentry-program ${pkgs.pinentry_mac}/bin/pinentry-mac
      pinentry-timeout 300
    '';

    activation.agentForwardingLogDirectory = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
      run mkdir -p ${lib.escapeShellArg "${home}/Library/Logs"}
    '';
  };

  launchd.agents.agent-forwarding = {
    enable = true;
    config = {
      ProgramArguments = [ "${launcher}/bin/dotfiles-agent-forwarding" ];
      RunAtLoad = true;
      KeepAlive = true;
      # A failed connection is retried at most once every 15 seconds. No agent
      # restart, sleep/wake hook, or network-interface polling is needed.
      ThrottleInterval = 15;
      StandardErrorPath = "${home}/Library/Logs/dotfiles-agent-forwarding.log";
    };
  };
}
