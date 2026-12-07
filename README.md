# dotfiles

[![CI](https://github.com/cariandrum22/dotfiles/actions/workflows/ci.yml/badge.svg)](https://github.com/cariandrum22/dotfiles/actions/workflows/ci.yml)

Personal system configuration using Nix and Home Manager.

## Features

- Declarative configuration management with Nix Flakes
- Cross-platform support for macOS (Apple Silicon) and Linux
- Automated setup for tools and applications
- Pre-configured shells, editors, and utilities

## Supported Platforms

- x86_64-linux
- aarch64-darwin (Apple Silicon Macs)

## Prerequisites

- [Nix](https://nixos.org/download.html) with flakes enabled
- Git

Note: Home Manager will be installed automatically during setup.

## Installation

```bash
# Clone the repository
git clone https://github.com/cariandrum22/dotfiles.git
cd dotfiles

# Run the setup script (installs Nix, Home Manager, and other dependencies)
bash setup.sh

# Apply Home Manager configuration from the repository root
nix run --impure .#switch
```

## Usage

### Update Configuration

```bash
# Update the flake from the repository root
nix flake update

# Apply changes from the repository root
nix run --impure .#switch
```

### Working with the Repository

```bash
# Enter shell with linting and formatting tools
nix develop
```

The pre-commit hooks only check. They never rewrite files, so apply fixes yourself inside the dev
shell:

```bash
nix fmt                                   # Nix
shfmt -i 2 -w <file>                      # shell
prettier --write <file>                   # Markdown, YAML, JSON
ruff check --fix <file>                   # Python
taplo fmt <file>                          # TOML
```

### SSH and GPG Agent Forwarding

`switch` selects the forwarding profiles for `takafumi.asano@heilwig` and `claude@chetter`. Follow
the [first migration steps](docs/agent-forwarding.md#first-migration) before switching these hosts
for the first time.

## Structure

### Core Configuration

- `flake.nix` - Top-level flake for development environment and pre-commit hooks
- `setup.sh` - Initial setup script for installing Nix, Home Manager, and dependencies

### Home Manager

- `config/home-manager/` - Main user environment configuration
  - `home.nix` - Base configuration entry point
  - `programs/` - Application-specific configurations (Git, Emacs, VS Code, etc.)
  - `services/` - System services (Dunst, GPG agent, Picom, etc.)
  - `home/packages/` - Package lists organized by platform

### Window Management

- `xmonad/` - XMonad window manager configuration (Linux only)
  - Configuration and source files for the custom XMonad build
- `config/polybar/` - Status bar configuration for Linux

### Shell and Terminal

- `config/fish/` - Fish shell configuration and plugins
- `emacs.d/` - GNU Emacs configuration files
- `Library/Preferences/` - iTerm2 settings (macOS)

### macOS Specific

- `Brewfile` - Homebrew package definitions for macOS applications

### Utilities

- `config/claudius/` - Shared agent configuration and [MCP setup](config/claudius/docs/mcp.md)
- `scripts/` - Python scripts for updating external dependencies (Cursor, VSCode Insiders,
  extensions)
- `function/` - Setup and installation helper functions

## Additional Notes

### iTerm2 Configuration (macOS)

The iTerm2 configuration file is included but not automatically deployed. To use it:

1. Open iTerm2 Preferences > General > Preferences
2. Enable "Load preferences from a custom folder or URL"
3. Select `Library/Preferences/com.googlecode.iterm2.plist` from this repository

## License

MIT License
