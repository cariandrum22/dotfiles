#!/usr/bin/env bash
set -euo pipefail

system=$1
shift
profile=$system
user=$(id -un)

case "$system" in
aarch64-darwin)
  # LocalHostName stays stable when a new network supplies a different DNS name.
  if [[ $user == takafumi.asano && $(/usr/sbin/scutil --get LocalHostName) == heilwig ]]; then
    profile=aarch64-darwin-agent-source
  fi
  ;;
x86_64-linux)
  case "${DOTFILES_HEADLESS:-auto}" in
  0 | false | no | off) ;;
  auto | 1 | true | yes | on)
    if [[ $user == claude && $(id -u) == 1001 && $(hostname -s) == chetter ]]; then
      profile=claude@chetter
    elif [[ ${DOTFILES_HEADLESS:-auto} != auto ]] ||
      [[ -z ${DISPLAY:-} && -z ${WAYLAND_DISPLAY:-} && ${XDG_SESSION_TYPE:-} != x11 && ${XDG_SESSION_TYPE:-} != wayland ]]; then
      profile=$system-headless
    fi
    ;;
  *)
    echo "Invalid DOTFILES_HEADLESS value: $DOTFILES_HEADLESS" >&2
    exit 1
    ;;
  esac
  ;;
esac

echo "Activating Home Manager configuration for $user ($profile)..."
for entry in "$@"; do
  if [[ ${entry%%=*} == "$profile" ]]; then
    generation=$(nix build --no-link --print-out-paths "${entry#*=}^out")
    exec "$generation/activate"
  fi
done
echo "Missing Home Manager configuration: $profile" >&2
exit 1
