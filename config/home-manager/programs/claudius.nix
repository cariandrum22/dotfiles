{
  config,
  lib,
  pkgs,
  system,
  ...
}@args:

let
  isHeadless = args ? isHeadless && args.isHeadless;
  claudiusConfig = import ../lib/claudius.nix {
    inherit lib system isHeadless;
  };
  claudiusSource = ../../claudius;
  claudiusExe = lib.getExe' pkgs.claudius "claudius";
  syncGlobalContext = pkgs.writeShellApplication {
    name = "claudius-global-context";
    text = ''
      exec ${pkgs.python3}/bin/python3 -I -B \
        ${claudiusSource + "/bin/sync-global-context.py"} ${claudiusExe} "$@"
    '';
  };
  syncOpenCodeMcp = pkgs.writeShellApplication {
    name = "claudius-sync-opencode";
    runtimeInputs = [
      pkgs.claudius
      pkgs.jq
    ];
    text = builtins.readFile (claudiusSource + "/bin/sync-opencode-mcp");
  };
  openaiCodex = pkgs.writeShellApplication {
    name = "openai";
    runtimeInputs = [ (pkgs.callPackage ../home/packages/codex.nix { }) ];
    text = builtins.readFile (claudiusSource + "/bin/openai");
  };
  codexApi = pkgs.writeShellApplication {
    name = "codex-api";
    runtimeInputs = [
      pkgs.bash
      pkgs.coreutils
      pkgs.claudius
      (pkgs.callPackage ../home/packages/codex.nix { })
    ];
    text = builtins.readFile (claudiusSource + "/bin/codex-api");
  };
  codexCloudflare = pkgs.writeShellApplication {
    name = "codex-cloudflare";
    runtimeInputs = [
      pkgs.bash
      pkgs.claudius
      (pkgs.callPackage ../home/packages/codex.nix { })
    ];
    text = builtins.readFile (claudiusSource + "/bin/codex-cloudflare");
  };
  syncAgentConfig = pkgs.writeShellApplication {
    name = "claudius-sync-agent-config";
    text = ''
      exec ${pkgs.python3.withPackages (ps: [ ps.tomli-w ])}/bin/python3 \
        ${claudiusSource + "/bin/sync-agent-config.py"} "$@"
    '';
  };
  retireLegacyAntigravitySkills = pkgs.writeShellApplication {
    name = "claudius-retire-legacy-antigravity-skills";
    text = ''
      exec ${pkgs.python3}/bin/python3 -B \
        ${claudiusSource + "/bin/retire-legacy-antigravity-skills.py"} "$@"
    '';
  };
  jsonFormat = pkgs.formats.json { };
  tomlFormat = pkgs.formats.toml { };
  baseMcpServers = builtins.fromJSON (builtins.readFile (claudiusSource + "/mcpServers.json"));
  nonHeadlessMcpServerNames = [
    "figma"
    "notion"
    "recraft"
    "todoist"
    "ux-pilot"
  ];
  # These servers either need a local desktop app or browser-mediated
  # authentication, so do not publish them on headless hosts.
  filteredMcpServers =
    if isHeadless then
      lib.filterAttrs (name: _: !(lib.elem name nonHeadlessMcpServerNames)) baseMcpServers.mcpServers
    else
      baseMcpServers.mcpServers;
  playwrightArgs =
    filteredMcpServers.playwright.args
    ++ lib.optionals (claudiusConfig.isLinux && !isHeadless) [
      "--executable-path=${pkgs.google-chrome}/bin/google-chrome-stable"
    ];
  managedMcpServers = baseMcpServers // {
    mcpServers = filteredMcpServers // {
      playwright = filteredMcpServers.playwright // {
        args = playwrightArgs;
      };
    };
  };
  mcpSource = jsonFormat.generate "claudius-mcpServers.json" managedMcpServers;
  baseAgy = builtins.fromJSON (builtins.readFile (claudiusSource + "/antigravity.settings.json"));
  # Agy matches the literal executable token. Cover Nix profile paths without
  # allowing an executable of the same name in an arbitrary directory.
  agySource = jsonFormat.generate "claudius-antigravity.settings.json" (
    baseAgy
    // {
      permissions = baseAgy.permissions // {
        allow =
          baseAgy.permissions.allow
          ++ map (tool: "command(${config.home.profileDirectory}/bin/${tool})") [
            "gh"
            "rg"
          ]
          ++ lib.optionals claudiusConfig.isLinux [
            "command(regex:/run/current-system/sw/bin/(grep|ls|mkdir|rg))"
          ]
          ++ lib.optionals claudiusConfig.isDarwin [
            "command(/bin/ls)"
            "command(/bin/mkdir)"
            "command(/usr/bin/grep)"
          ];
      };
    }
  );
  claudeSource = claudiusSource + "/claude.settings.json";
  baseCodexSettings = builtins.fromTOML (builtins.readFile (claudiusSource + "/codex.settings.toml"));
  # Policy-only tables must not reintroduce servers omitted on headless hosts.
  managedCodexSettings = baseCodexSettings // {
    mcp_servers = lib.filterAttrs (
      name: _: builtins.hasAttr name filteredMcpServers
    ) baseCodexSettings.mcp_servers;
  };
  apiCodexSettings = lib.recursiveUpdate managedCodexSettings (
    builtins.fromTOML (builtins.readFile (claudiusSource + "/codex-profiles/api.config.toml"))
  );
  codexSource = tomlFormat.generate "claudius-codex.settings.toml" managedCodexSettings;
  # Render once in a clean home. Claudius needs global mode for Agy settings.
  # No user state, credentials or skill directories enter the derivation.
  renderedAgents = pkgs.runCommand "claudius-agent-configs" { } ''
    export HOME="$PWD" XDG_CONFIG_HOME="$PWD/.config"
    mkdir -p .config/claudius
    cp ${mcpSource} .config/claudius/mcpServers.json
    cp ${agySource} .config/claudius/antigravity.settings.json
    cp ${claudeSource} .config/claudius/claude.settings.json
    cp ${codexSource} .config/claudius/codex.settings.toml
    for agent in antigravity claude-code codex; do
      ${claudiusExe} config sync --global --agent "$agent"
    done
    mkdir "$out"
    cp .gemini/antigravity-cli/settings.json "$out/agy.json"
    cp .gemini/config/mcp_config.json "$out/agy-mcp.json"
    cp .claude/settings.json "$out/claude.json"
    cp .claude.json "$out/claude-mcp.json"
    mv .codex/config.toml "$out/codex.toml"
    cp --remove-destination ${tomlFormat.generate "api-settings.toml" apiCodexSettings} .config/claudius/codex.settings.toml
    ${claudiusExe} config sync --global --agent codex
    cp .codex/config.toml "$out/api.toml"
  '';
  # Native settings remain writable for project trust and other agent state.
  writableAgentConfigs = {
    ".gemini/antigravity-cli/settings.json" = "${renderedAgents}/agy.json";
    ".gemini/config/mcp_config.json" = "${renderedAgents}/agy-mcp.json";
    ".claude/settings.json" = "${renderedAgents}/claude.json";
    ".claude.json" = "${renderedAgents}/claude-mcp.json";
    ".codex/config.toml" = "${renderedAgents}/codex.toml";
    ".codex/cloudflare.config.toml" = claudiusSource + "/codex-profiles/cloudflare.config.toml";
    ".codex/openai-daybreak.config.toml" =
      claudiusSource + "/codex-profiles/openai-daybreak.config.toml";
    ".codex-api/config.toml" = "${renderedAgents}/api.toml";
    ".codex-api/daybreak.config.toml" = claudiusSource + "/codex-profiles/openai-daybreak.config.toml";
  };
  mutableClaudiusRelativeDirs = [
    ".claude"
    "credentials"
    "credentials/codex-api"
    "credentials/google"
    "credentials/mcp"
    "credentials/mcp/brave-search"
    "credentials/mcp/github"
    "credentials/mcp/google-personal"
    "credentials/mcp/google-workspace"
    "credentials/mcp/x"
  ];
  managedSkillSyncAgents = [
    "antigravity"
    "claude-code"
    "codex"
    "opencode"
  ];
  managedSkillTargetRelativeDirs = [
    ".gemini/config/skills"
    ".claude/skills"
    ".agents/skills"
    ".config/opencode/skills"
  ];
in
{
  xdg.configFile = {
    "claudius/bin" = {
      source = claudiusSource + "/bin";
      recursive = true;
    };
    "claudius/rules" = {
      source = claudiusSource + "/rules";
      recursive = true;
    };
    "claudius/global_context.toml".source = claudiusSource + "/global_context.toml";
    # Keep only actual syncable skill directories under config/claudius/skills.
    # Design notes and catalogs belong outside that tree because Claudius treats
    # top-level Markdown files there as legacy skills during agent sync.
    "claudius/skills" = {
      source = claudiusSource + "/skills";
      recursive = true;
    };

    "claudius/antigravity.settings.json".source = agySource;
    "claudius/claude.settings.json".source = claudeSource;
    "claudius/codex.settings.toml".source = codexSource;
    "claudius/codex.managed_config.toml".source = claudiusSource + "/codex.managed_config.toml";
    "claudius/codex.requirements.toml".source = claudiusSource + "/codex.requirements.toml";
    # The local model endpoint and name stay out of this file; OpenCode reads
    # them from ~/.config/opencode/local-model (see programs/opencode.nix).
    # The provider timeout bounds a single inference request; raise it if the
    # local model legitimately needs longer.
    "claudius/opencode.settings.json".source = claudiusSource + "/opencode.settings.json";
    "claudius/mcpServers.json".source = mcpSource;
    "claudius/config.toml".text = claudiusConfig.claudiusConfigText;
  };

  home = {
    packages = [
      pkgs.github-mcp-server
      syncGlobalContext
      syncOpenCodeMcp
      openaiCodex
      codexApi
      codexCloudflare
    ];

    activation = {
      # Only previously migrated homes participate. Check the final agent settings.
      syncClaudiusGlobalContext =
        lib.hm.dag.entryAfter
          [
            "linkGeneration"
            "syncCodexWritableConfigs"
            "syncClaudiusAgentConfigs"
            "syncClaudiusOpenCodeMcp"
          ]
          ''
            run ${lib.getExe syncGlobalContext} activate
          '';

      # Codex discovers only regular directory entries. home.file symlinks
      # are skipped even though execpolicy check -r follows them.
      syncCodexRules = lib.hm.dag.entryAfter [ "linkGeneration" ] ''
        for codex_home in "$HOME/.codex" "$HOME/.codex-api"; do
          run ${lib.getExe syncAgentConfig} ${claudiusSource + "/codex.rules"} \
            "$codex_home/rules/claudius.rules"
        done
      '';

      syncClaudiusAgentConfigs = lib.hm.dag.entryAfter [ "linkGeneration" ] (
        lib.concatStringsSep "\n" (
          lib.mapAttrsToList (target: source: ''
            run ${lib.getExe syncAgentConfig} ${source} "$HOME"/${lib.escapeShellArg target}
          '') writableAgentConfigs
        )
      );

      retireLegacyCodexProfiles = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
        for profile_name in openai openai-search openai-search-daybreak; do
          profile_path="$HOME/.codex/$profile_name.config.toml"
          if [ -e "$profile_path" ] || [ -L "$profile_path" ]; then
            # Preserve any personal settings while removing the selectable profile.
            backup_path="$profile_path.retired.$(date -u +%Y%m%dT%H%M%S).$$"
            run mv -- "$profile_path" "$backup_path"
          fi
        done
      '';

      ensureClaudiusStateDirs = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
        claudius_config_dir="$HOME/.config/claudius"

        for relative_dir in ${lib.concatStringsSep " " (map lib.escapeShellArg mutableClaudiusRelativeDirs)}; do
          mkdir -p "$claudius_config_dir/$relative_dir"
        done

        chmod 700 \
          "$claudius_config_dir/credentials" \
          "$claudius_config_dir/credentials/codex-api" \
          "$claudius_config_dir/credentials/google" \
          "$claudius_config_dir/credentials/mcp" \
          "$claudius_config_dir/credentials/mcp/brave-search" \
          "$claudius_config_dir/credentials/mcp/github" \
          "$claudius_config_dir/credentials/mcp/google-personal" \
          "$claudius_config_dir/credentials/mcp/google-workspace" \
          "$claudius_config_dir/credentials/mcp/x"
      '';

      pruneLegacyClaudiusSkillLayout = lib.hm.dag.entryBefore [ "linkGeneration" ] ''
        legacy_skill_root="$HOME/.config/claudius/skills"

        if [ -d "$legacy_skill_root" ]; then
          # Legacy skill layouts stored SKILL.md and templates at the skill root.
          # The current declarative tree uses skill.yaml/instructions.md plus assets/.
          find "$legacy_skill_root" -mindepth 2 -maxdepth 2 -type f \
            \( -name 'SKILL.md' -o -name '*.template' \) \
            -delete
        fi
      '';

      syncClaudiusManagedSkills = lib.hm.dag.entryAfter [ "linkGeneration" "ensureClaudiusStateDirs" ] ''
        # ~/.config/claudius/skills is the declarative source tree.
        # Agent-native skill directories remain generated artifacts.
        for relative_dir in ${lib.concatStringsSep " " (map lib.escapeShellArg managedSkillTargetRelativeDirs)}; do
          target_dir="$HOME/$relative_dir"
          if [ -d "$target_dir" ]; then
            find "$target_dir" -type f -exec chmod u+w {} +
          fi
        done

        for agent in ${lib.concatStringsSep " " (map lib.escapeShellArg managedSkillSyncAgents)}; do
          ${claudiusExe} skills sync --global --agent "$agent" --prune
        done
      '';

      retireLegacyAntigravitySkills = lib.hm.dag.entryAfter [ "syncClaudiusManagedSkills" ] ''
        run ${lib.getExe retireLegacyAntigravitySkills} \
          --legacy-dir "$HOME/.gemini/skills" \
          --current-dir "$HOME/.gemini/config/skills" \
          --archive-root "$HOME/.local/state/claudius/retired-antigravity-skills"
      '';

      syncClaudiusOpenCodeMcp = lib.hm.dag.entryAfter [ "syncClaudiusManagedSkills" ] ''
        run ${lib.getExe syncOpenCodeMcp} --global --sync-permissions
      '';
    };
  };
}
