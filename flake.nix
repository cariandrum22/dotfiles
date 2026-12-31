{
  description = "Personal dotfiles configuration";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-26.05";
    nixpkgs-unstable.url = "github:nixos/nixpkgs/nixos-unstable";

    home-manager = {
      url = "github:nix-community/home-manager/release-26.05";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    pre-commit-hooks = {
      url = "github:cachix/git-hooks.nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    claudius = {
      url = "github:cariandrum22/claudius/v0.4.1";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    nixos-vscode-server.url = "github:msteen/nixos-vscode-server";
  };

  outputs =
    {
      self,
      nixpkgs,
      nixpkgs-unstable,
      home-manager,
      pre-commit-hooks,
      claudius,
      nixos-vscode-server,
      ...
    }:
    let
      systems = [
        "x86_64-linux"
        "aarch64-darwin"
      ];
      forAllSystems = nixpkgs.lib.genAttrs systems;
      inherit (nixpkgs) lib;

      # Create pkgs with overlays for a specific system
      mkPkgs =
        system:
        import nixpkgs {
          inherit system;
          config.allowUnfree = true;
          overlays = [
            (_final: _prev: {
              unstable = import nixpkgs-unstable {
                inherit system;
                config.allowUnfree = true;
              };
              claudius = claudius.packages.${system}.default;
            })
            (import ./config/home-manager/overlays/darwin-workarounds.nix)
          ];
        };

      # XMonad package builder (Linux only)
      mkXMonad =
        pkgs:
        if pkgs.stdenv.isLinux then
          let
            inherit (pkgs) haskellPackages;
          in
          haskellPackages.mkDerivation {
            pname = "myxmonad";
            version = "0.1.0.0";
            src = ./xmonad;
            isLibrary = false;
            isExecutable = true;
            executableHaskellDepends = with haskellPackages; [
              base
              X11
              xmonad
              xmonad-contrib
              xmonad-extras
            ];
            license = pkgs.lib.licenses.mit;
          }
        else
          null;

      resolveEnv =
        name: fallback:
        let
          value = builtins.getEnv name;
        in
        if value != "" then value else fallback;

      isDarwinSystem = system: lib.hasSuffix "-darwin" system;
      isLinuxSystem = system: lib.hasSuffix "-linux" system;

      resolveUsername = username: if username != null then username else resolveEnv "USER" "user";

      resolveHomeDirectory =
        {
          system,
          username,
          homeDirectory ? null,
        }:
        if homeDirectory != null then
          homeDirectory
        else
          resolveEnv "HOME" (if isDarwinSystem system then "/Users/${username}" else "/home/${username}");

      baseHomeModules =
        {
          username,
          homeDirectory,
        }:
        [
          ./config/home-manager/home.nix
          {
            home = {
              inherit username homeDirectory;
            };
          }
        ];

      darwinHomeModules = [
        ./config/home-manager/darwin-specific.nix
        ./config/home-manager/home/packages/darwin.nix
      ];

      linuxDesktopHomeModules = [
        ./config/home-manager/xsession.nix
        ./config/home-manager/home/packages/linux.nix
        ./config/home-manager/home/packages/linux-desktop.nix
        ./config/home-manager/programs/rofi.nix
        ./config/home-manager/services/picom.nix
        ./config/home-manager/services/dunst.nix
        ./config/home-manager/services/keybase.nix
        ./config/home-manager/services/vscode-server.nix
        ./config/home-manager/services/gpg-agent.nix
      ];

      linuxHeadlessHomeModules = [
        ./config/home-manager/home/packages/linux.nix
        ./config/home-manager/home/packages/linux-headless.nix
        ./config/home-manager/services/keybase.nix
        ./config/home-manager/services/vscode-server.nix
        ./config/home-manager/services/gpg-agent.nix
      ];

      platformHomeModules =
        {
          system,
          headless ? false,
        }:
        lib.optionals (isDarwinSystem system) darwinHomeModules
        ++ lib.optionals (isLinuxSystem system && headless) linuxHeadlessHomeModules
        ++ lib.optionals (isLinuxSystem system && !headless) linuxDesktopHomeModules;

      # Function to create a home configuration for a specific system
      mkHomeConfiguration =
        {
          system,
          username ? null,
          homeDirectory ? null,
          headless ? false,
          extraModules ? [ ],
        }:
        let
          pkgs = mkPkgs system;
          actualUsername = resolveUsername username;
          actualHomeDirectory = resolveHomeDirectory {
            inherit system homeDirectory;
            username = actualUsername;
          };
        in
        home-manager.lib.homeManagerConfiguration {
          inherit pkgs;
          extraSpecialArgs = {
            inherit
              system
              home-manager
              nixos-vscode-server
              ;
          }
          // lib.optionalAttrs headless {
            isHeadless = true;
          };
          modules =
            baseHomeModules {
              username = actualUsername;
              homeDirectory = actualHomeDirectory;
            }
            ++ platformHomeModules {
              inherit system headless;
            }
            ++ extraModules;
        };

      mkFixedHomeConfiguration =
        {
          system,
          headless ? false,
        }:
        mkHomeConfiguration {
          inherit system headless;
          username = "user";
          homeDirectory = if isDarwinSystem system then "/Users/user" else "/home/user";
        };

      # Generate home configurations that auto-detect user
      mkAutoDetectConfigurations = builtins.listToAttrs (
        map (system: {
          name = system;
          value = mkHomeConfiguration { inherit system; };
        }) systems
      );
    in
    {
      # Home configurations for each system
      homeConfigurations = mkAutoDetectConfigurations // {
        # Profiles for the dedicated macOS -> chetter agent transport.
        "aarch64-darwin-agent-source" = mkHomeConfiguration {
          system = "aarch64-darwin";
          extraModules = [ ./config/home-manager/services/agent-forwarding-source.nix ];
        };
        "claude@chetter" = mkHomeConfiguration {
          system = "x86_64-linux";
          username = "claude";
          homeDirectory = "/home/claude";
          headless = true;
          extraModules = [ ./config/home-manager/services/agent-forwarding-receiver.nix ];
        };

        # Headless Linux configuration (no GUI)
        "x86_64-linux-headless" = mkHomeConfiguration {
          system = "x86_64-linux";
          headless = true;
        };

        # Also provide fixed configurations for CI/reproducibility
        "user@x86_64-linux" = mkFixedHomeConfiguration {
          system = "x86_64-linux";
        };
        "user@x86_64-linux-headless" = mkFixedHomeConfiguration {
          system = "x86_64-linux";
          headless = true;
        };
        "user@aarch64-darwin" = mkFixedHomeConfiguration {
          system = "aarch64-darwin";
        };
      };

      # Packages for each system
      packages = forAllSystems (
        system:
        let
          pkgs = mkPkgs system;
        in
        {
          default = self.homeConfigurations.${system}.activationPackage;
          home-manager = self.homeConfigurations.${system}.activationPackage;
        }
        // nixpkgs.lib.optionalAttrs pkgs.stdenv.isLinux {
          cursor = pkgs.callPackage ./config/home-manager/home/packages/cursor.nix { };
          even-terminal = pkgs.callPackage ./config/home-manager/home/packages/even-terminal { };
          myxmonad = mkXMonad pkgs;
          headless = self.homeConfigurations."${system}-headless".activationPackage;
        }
      );

      # Apps for easy activation
      apps = forAllSystems (
        system:
        let
          pkgs = mkPkgs system;
          defaultActivate = "${self.packages.${system}.default}/activate";
          # Keep the evaluated recipes, including flake input overrides. Build
          # only the generation chosen by the runtime host and user checks.
          profileDrv =
            name:
            builtins.unsafeDiscardOutputDependency self.homeConfigurations.${name}.activationPackage.drvPath;
          profiles = [
            system
          ]
          ++ (
            if pkgs.stdenv.isDarwin then
              [ "aarch64-darwin-agent-source" ]
            else
              [
                "${system}-headless"
                "claude@chetter"
              ]
          );
        in
        {
          default = {
            type = "app";
            program = defaultActivate;
          };

          switch = {
            type = "app";
            program = toString (
              pkgs.writeShellScript "switch" ''
                exec ${pkgs.bash}/bin/bash ${./scripts/switch-home.sh} ${system} \
                  ${lib.escapeShellArgs (map (name: "${name}=${profileDrv name}") profiles)}
              ''
            );
          };
        }
      );

      # Development shells
      devShells = forAllSystems (
        system:
        let
          pkgs = mkPkgs system;
          pythonLintPackages = ps: [
            ps.ruff
            ps.mypy
          ];
          commonDevShellPackages = with pkgs; [
            git
            gh
            commitlint
            gnumake
            gnupg
            nixfmt
            nix-output-monitor
            deadnix
            statix
            shfmt
            shellcheck
            nodejs
            biome
            stylelint
            python3
            prefetch-npm-deps
            (python3.withPackages pythonLintPackages)
            act
          ];
        in
        {
          default = pkgs.mkShell {
            inherit (self.checks.${system}.pre-commit-check) shellHook;
            packages = [
              pkgs.pre-commit
            ]
            ++ commonDevShellPackages
            ++ self.checks.${system}.pre-commit-check.enabledPackages;
          };

          # CI shell without shellHook to avoid pre-commit setup issues
          ci = pkgs.mkShell {
            packages = commonDevShellPackages ++ [
              pkgs.yamllint
              pkgs.actionlint
            ];
          };
        }
        // lib.optionalAttrs pkgs.stdenv.isLinux {
          xmonad = pkgs.haskellPackages.shellFor {
            packages = _ps: [ (mkXMonad pkgs) ];
            buildInputs = with pkgs.haskellPackages; [
              cabal-install
              ghc
              haskell-language-server
              ormolu
              hlint
            ];
          };
        }
      );

      # Pre-commit hooks configuration
      checks = forAllSystems (
        system:
        let
          pkgs = mkPkgs system;
          commitizenPackage = pkgs.commitizen.overridePythonAttrs (old: {
            # Python's argparse now quotes choices, but commitizen 4.13.9's
            # regression fixture still expects the old presentation.
            disabledTests = (old.disabledTests or [ ]) ++ [ "test_invalid_command" ];
          });
          markdownlintConfig = builtins.fromJSON (builtins.readFile ./.markdownlint.json);
          markdownAndDataTypes = [
            "markdown"
            "yaml"
            "json"
          ];
          sharedClaudiusSources = "^config/claudius/";
          # Every tool the skill tests run; a missing one fails a test.
          claudiusSkillTestTools = with pkgs; [
            actionlint
            bash
            coreutils
            diffutils
            findutils
            gawk
            git
            gnugrep
            gnused
            jq
            markdownlint-cli
            nodejs
            python315
            ruff
            shellcheck
            shfmt
            yq-go
          ];
          claudiusSkillTestPath = lib.makeBinPath claudiusSkillTestTools;
          claudiusSkillTestFiles = "^config/claudius/(skills|rules|docs/skills)/|^scripts/(test-claudius-skills\\.py|commitlint-pre-push\\.sh)$|^scripts/claudius-skill-tests/|^\\.ruff\\.toml$";
          mkSystemHook =
            {
              name,
              entry,
              stages ? [ "pre-commit" ],
              pass_filenames ? false,
            }:
            {
              enable = true;
              inherit
                name
                entry
                stages
                pass_filenames
                ;
              language = "system";
            };
          mkBashHook =
            {
              name,
              script,
              stages ? [ "pre-commit" ],
              pass_filenames ? false,
            }:
            mkSystemHook {
              inherit name stages pass_filenames;
              entry = "${pkgs.bash}/bin/bash -c '${script}'";
            };
          hygieneHooks = {
            check-case-conflicts.enable = true;
            check-executables-have-shebangs.enable = true;
            check-merge-conflicts.enable = true;
            check-shebang-scripts-are-executable = {
              enable = true;
              excludes = [ sharedClaudiusSources ];
            };
            check-symlinks.enable = true;
            check-vcs-permalinks.enable = true;
          };
          lintHooks = {
            actionlint.enable = true;
            agent-forwarding-regression = {
              enable = true;
              name = "agent-forwarding-regression";
              entry = "${pkgs.python3}/bin/python3 scripts/test-agent-forwarding.py";
              extraPackages = [
                pkgs.elvish
                pkgs.gnupg
              ];
              language = "system";
              pass_filenames = false;
              files = "^scripts/(agent_forwarding|test-agent-forwarding)\\.py$|^config/home-manager/services/agent-forwarding-|^config/gnupg/receiver-common\\.conf$|^config/elvish/lib/agent-forwarding\\.elv$";
            };
            claudius-mcp-regression = {
              enable = true;
              name = "claudius-mcp-regression";
              entry = "${pkgs.bash}/bin/bash -c 'CLAUDIUS_BIN=${lib.getExe' pkgs.claudius "claudius"} ${
                pkgs.python3.withPackages (ps: [ ps.tomli-w ])
              }/bin/python3 scripts/test-claudius-mcp.py'";
              extraPackages = [ pkgs.jq ];
              language = "system";
              pass_filenames = false;
              # The test copies every top-level JSON/TOML file and bin/.
              files = "^config/claudius/(bin/|codex-profiles/|[^/]+\\.(json|toml|rules)$)|^config/home-manager/programs/claudius\\.nix$|^scripts/test-claudius-mcp\\.py$";
            };
            claudius-context-regression = {
              enable = true;
              name = "claudius-context-regression";
              entry = "${pkgs.bash}/bin/bash -c 'CLAUDIUS_BIN=${lib.getExe' pkgs.claudius "claudius"} ${pkgs.python3}/bin/python3 scripts/test-claudius-context.py'";
              language = "system";
              pass_filenames = false;
              files = "^(flake\\.(nix|lock)|config/claudius/(rules/|bin/sync-global-context\\.py|global_context\\.toml)|config/home-manager/programs/claudius\\.nix|scripts/test-claudius-context\\.py)";
            };
            claudius-skill-guardrails = {
              enable = true;
              name = "claudius-skill-guardrails";
              entry = "${pkgs.bash}/bin/bash -c 'PATH=${claudiusSkillTestPath}:$PATH CLAUDIUS_BIN=${lib.getExe' pkgs.claudius "claudius"} ${pkgs.python315}/bin/python3 scripts/test-claudius-skills.py'";
              extraPackages = claudiusSkillTestTools;
              language = "system";
              pass_filenames = false;
              files = claudiusSkillTestFiles;
            };
            # Behavior and static tests of the skills' executable templates.
            claudius-skill-behavior = {
              enable = true;
              name = "claudius-skill-behavior";
              entry = "${pkgs.bash}/bin/bash -c 'PATH=${claudiusSkillTestPath}:$PATH ${pkgs.python315}/bin/python3 scripts/claudius-skill-tests/run.py'";
              extraPackages = claudiusSkillTestTools;
              language = "system";
              pass_filenames = false;
              files = claudiusSkillTestFiles;
            };
            codex-updater-regression = {
              enable = true;
              name = "codex-updater-regression";
              entry = "${pkgs.python3}/bin/python3 scripts/test-update-codex-cli.py";
              language = "system";
              pass_filenames = false;
              files = "^scripts/(update-codex-cli|test-update-codex-cli|update_lib)\\.py$";
            };
            ai-tools-transaction-regression = {
              enable = true;
              name = "ai-tools-transaction-regression";
              entry = "${pkgs.bash}/bin/bash scripts/test-update-ai-tools-all.sh";
              language = "system";
              pass_filenames = false;
              files = "^scripts/(build-ai-tools|update-ai-tools-all|test-update-ai-tools-all)\\.sh$|^\\.github/workflows/update-ai-tools\\.yml$";
            };
            commitlint-pre-push-regression = {
              enable = true;
              name = "commitlint-pre-push-regression";
              entry = "${pkgs.bash}/bin/bash -c 'COMMITLINT_BIN=${pkgs.commitlint}/bin/commitlint ${pkgs.bash}/bin/bash scripts/test-commitlint-pre-push.sh'";
              language = "system";
              pass_filenames = false;
              files = "^scripts/(commitlint-pre-push|test-commitlint-pre-push)\\.sh$|^commitlint\\.config\\.cjs$";
            };
            cursor-updater-regression = {
              enable = true;
              name = "cursor-updater-regression";
              entry = "${pkgs.python3}/bin/python3 scripts/test-update-cursor.py";
              language = "system";
              pass_filenames = false;
              files = "^scripts/(update-cursor|test-update-cursor)\\.py$";
            };
            # Strict defaults: the noLambdaArg, noLambdaPatternNames and noUnderscore
            # settings each turn a check off.
            deadnix.enable = true;
            editorconfig-checker = {
              enable = true;
              excludes = [
                # Emacs directories (managed by Emacs packages)
                "emacs.d/elpa/"
                "emacs.d/auto-save-list/"
                "emacs.d/backup/"
                "emacs.d/snippets/"
                "emacs.d/vendor/"
                # Version control
                "\\.git/"
                # Binary and generated files
                "\\.lock$"
                "\\.db$"
                "\\.ico$"
                "\\.png$"
                "\\.otf$"
                "\\.ttf$"
                "\\.pdf$"
                "\\.gif$"
                "\\.jpeg$"
                "\\.jpg$"
                "\\.gpg$"
                "\\.plist$"
                sharedClaudiusSources
                # Behavior tests embed shell, YAML, and Markdown fixtures with their own
                # indentation; ruff checks the Python itself.
                "^scripts/claudius-skill-tests/"
              ];
            };
            fish = {
              enable = true;
              # `fish --no-execute a b` parses only `a`, so check one file per run.
              entry = "${pkgs.bash}/bin/bash -c 'status=0; for file in \"$@\"; do ${pkgs.fish}/bin/fish --no-execute \"$file\" || status=1; done; exit $status' --";
              files = "\\.fish$";
            };
            markdownlint = {
              enable = true;
              excludes = [ sharedClaudiusSources ];
              settings.configuration = markdownlintConfig;
            };
            nixfmt = {
              enable = true;
              package = pkgs.nixfmt;
              args = [ "--check" ];
            };
            prettier = {
              enable = true;
              package = pkgs.callPackage ./config/home-manager/home/packages/prettier.nix { };
              types_or = markdownAndDataTypes;
              excludes = [
                "^.pre-commit-config\\.yaml$"
                sharedClaudiusSources
              ];
              settings.write = false;
            };
            ruff = {
              enable = true;
              # The built-in entry is `ruff check --fix`.
              args = [ "--no-fix" ];
              excludes = [
                "emacs\\.d/snippets/.*\\.py$"
              ];
            };
            shellcheck = {
              enable = true;
              # No `types_or`, for the same reason as shfmt below.
              # Files reach shellcheck in batches, so let it follow `source` into files
              # that are not in the same batch.
              args = [ "--external-sources" ];
              excludes = [ "\\.envrc" ];
            };
            shfmt = {
              enable = true;
              # No `types_or`: a `*.sh` file is tagged `shell` only, so narrowing to
              # `bash`/`sh` would skip it.
              entry = "${pkgs.shfmt}/bin/shfmt -i 2 -d";
              excludes = [ sharedClaudiusSources ];
            };
            statix = {
              enable = true;
              package = pkgs.statix;
              settings = {
                format = "stderr";
              };
            };
            taplo = {
              enable = true;
              args = [ "--check" ];
            };
            yamllint = {
              enable = true;
              excludes = [
                ".github/labeler.yml"
                "^\\.pre-commit-config\\.yaml$"
              ];
              settings = {
                preset = "default";
                configuration = ''
                  extends: default
                  rules:
                    line-length:
                      max: 120
                      level: warning
                    document-start:
                      present: false
                    truthy:
                      allowed-values: ["true", "false", "on", "off"]
                '';
              };
            };
          };
          commitHooks = {
            commitizen = {
              enable = true;
              package = commitizenPackage;
              stages = [ "commit-msg" ];
            };
            commitlint-pre-push =
              mkBashHook {
                name = "commitlint-pre-push";
                stages = [ "pre-push" ];
                script = "COMMITLINT_BIN=${pkgs.commitlint}/bin/commitlint ./scripts/commitlint-pre-push.sh";
              }
              // {
                # Commit messages are linted, not files: run even when the push changes none.
                always_run = true;
              };
          };
        in
        {
          pre-commit-check = pre-commit-hooks.lib.${system}.run {
            src = ./.;
            package = pkgs.pre-commit;
            hooks = hygieneHooks // lintHooks // commitHooks;
          };
        }
      );

      # Formatter for nix fmt command
      formatter = forAllSystems (
        system:
        let
          pkgs = mkPkgs system;
        in
        pkgs.nixfmt
      );
    };
}
