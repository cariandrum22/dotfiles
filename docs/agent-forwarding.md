# SSH / GPG Agent forwarding

The profiles below keep one dedicated SSH transport from the Mac to `claude@chetter.stultitia.me`
(UID 1001). Normal terminal and VS Code connections do not own the forwarded agents. Other hosts and
the generic Home Manager profiles keep their existing behavior.

## Profiles and behavior

- Mac: `aarch64-darwin-agent-source` runs a user launchd job. It uses the 1Password SSH Agent and
  the standard local GPG Agent socket. The standard socket is intentional: the existing trusted-host
  setup permits remote card management.
- chetter: `claude@chetter` sets `no-autostart` in GnuPG's `common.conf` for all clients, masks the
  local GPG Agent's systemd service and sockets, and installs the receiver. It requires the existing
  OpenSSH Unix socket forwarding support and `/run/user/1001` owned by `claude`.
- Every connection forwards SSH and GPG to new socket names. Once both listeners exist, the receiver
  atomically switches `dotfiles-agents/current` to that pair. Applications use
  `/run/user/1001/dotfiles-agents/current/ssh` and the normal GPG Agent socket, which links through
  `current/gpg`.
- Elvish selects the stable SSH socket on startup and before each prompt. tmux no longer imports a
  per-connection `SSH_AUTH_SOCK` when attaching.
- SSH uses a 15-second keepalive interval and three missed responses. The application heartbeat also
  detects failures, and the receiver expires after 60 seconds without a heartbeat. launchd retries
  failed processes with a 15-second launch throttle. Recovery time also depends on DNS, routing, and
  authentication; captive portals, VPN access, and 1Password unlock may need user action.
- After each heartbeat the Mac requests the local Agent's PID with `gpg-connect-agent`. This starts
  a missing agent on the same socket while preserving a running agent and its PIN cache. If the
  agent cannot answer, launchd retries the connection. Card removal or a USB reset during sleep can
  still require the PIN again.

## First migration

Perform these steps once, in order. The commands below use Bash syntax and run from the repository
root unless stated otherwise. Building does not activate either profile.

### 1. Build the profiles

For the two-host test, use the same Git revision on both machines (`git rev-parse HEAD`). Build the
receiver on chetter and the source on the Mac:

```bash
# chetter
nix build --impure '.#homeConfigurations."claude@chetter".activationPackage' -o result-agent-receiver

# Mac
nix build --impure '.#homeConfigurations.aarch64-darwin-agent-source.activationPackage' -o result-agent-source
```

### 2. Update the normal SSH connection

Back up the Mac's unmanaged `~/.ssh/config`. Use `Host chetter.stultitia.me chetter` for the
existing block with `HostName chetter.stultitia.me` and `User claude`. Remove its old
`RemoteForward` line and set `ForwardAgent no`. Check `ssh -G chetter`: it should report the full
hostname, user `claude`, `forwardagent no`, and no `remoteforward` entries.

Do not use `ClearAllForwardings yes` in the normal host block: it also disables dynamic forwarding
used by VS Code. The dedicated transport uses a separate SSH configuration, so it does not inherit
any legacy forwards.

### 3. Close legacy forwarding connections

Close the old SSH and VS Code connections to chetter, leaving work in tmux. Reconnect using the
updated configuration. Existing connections retain their old forwards until they close, even after
editing `~/.ssh/config`.

### 4. Activate the receiver

On chetter, check for an existing unmanaged `~/.gnupg/common.conf` before activation. Preserve any
options you already use, including `use-keyboxd`, in the receiver configuration before replacing
that file. Apply the receiver and check the local GPG Agent units:

```bash
./result-agent-receiver/activate
units=(gpg-agent.service gpg-agent{,-extra,-browser,-ssh}.socket)
systemctl --user stop "${units[@]}"
systemctl --user is-enabled "${units[@]}"
ss -xlpn
```

The units should be masked. If `/run/user/1001/gnupg/S.gpg-agent` remains as a socket after **all
old forward owners and the local agent have stopped**, remove that stale socket once. The receiver
deliberately refuses to replace a foreign socket, reporting `finish migration` instead. Do not
remove a socket that still has a listener.

### 5. Activate the source

On the Mac, activate the source. The backup extension preserves the existing unmanaged
`gpg-agent.conf`; choose a fresh extension if this backup already exists. The new configuration
preserves `pinentry-timeout 300` and explicitly selects `pinentry-mac`.

```bash
HOME_MANAGER_BACKUP_EXT=before-agent-forwarding ./result-agent-source/activate
```

This starts the dedicated tunnel. No GPG Agent reload is requested, so a running agent retains its
current PIN cache and reads the new configuration on its next normal startup.

### 6. Update existing shells

On chetter, reload the tmux configuration once per running tmux server. This clears saved
`SSH_AUTH_SOCK` overrides in every session, so new panes and commands inherit the stable socket. For
shells already running in existing panes, use `exec elvish` to load the prompt hook or set
`SSH_AUTH_SOCK` to the stable path once.

```bash
tmux source-file ~/.config/tmux/tmux.conf
```

For subsequent updates, run `nix run --impure .#switch` on each host. On Apple Silicon, the local
hostname `heilwig` and user `takafumi.asano` select the source. On x86_64 Linux, `claude` (UID 1001)
on `chetter` selects the receiver, including from a graphical session. An explicit
`DOTFILES_HEADLESS=0` selects the generic Linux desktop profile. Other hosts use the usual desktop
or headless detection.

## Verification and diagnosis

On the Mac:

```bash
launchctl print "gui/$(id -u)/org.nix-community.home.agent-forwarding"
tail -n 30 ~/Library/Logs/dotfiles-agent-forwarding.log
```

On chetter:

```bash
readlink /run/user/1001/dotfiles-agents/current
gpg-connect-agent --no-autostart 'GETINFO version' 'GETINFO pid' /bye
ssh-add -l
```

Compare the reported PID with `gpg-connect-agent 'GETINFO pid' /bye` on the Mac. Keep the same
chetter tmux pane open while switching the Mac's network or putting the Mac to sleep and waking it.
After reconnection, check that the generation changed and retry an SSH operation that requires
authentication and a GPG signature with the card. Repeat from VS Code and a new tmux pane.

To test loss of the Mac agent alone, wait until no signing or decryption is in progress. Stopping
the agent clears its cache and may require entering the PIN again. Record the generation, run
`gpgconf --kill gpg-agent` **on the Mac**, then query the PID **from chetter** after the next
heartbeat. Expect a new agent PID and the same generation. Querying with an autostarting client on
the Mac first would start the agent before the service has a chance to recover it.

During an outage, agent operations can fail and need to be retried. This service does not replay Git
operations or reconnect interactive terminal/VS Code sessions.

For noninteractive commands, chetter's NixOS host configuration sets the variable when sshd creates
a session for `claude`. The shell and its child processes inherit the fixed socket even when the
shell skips its interactive startup file:

```sshconfig
Match User claude
  SetEnv SSH_AUTH_SOCK=/run/user/1001/dotfiles-agents/current/ssh
```

From the Mac, run `ssh chetter printenv SSH_AUTH_SOCK` to check the value and
`ssh chetter ssh-add -l` to check the forwarded agent.

## Rollback

Remove the above `SetEnv` rule from the chetter NixOS configuration and switch the system
configuration when retiring the receiver.

Stop the Mac job with `launchctl bootout "gui/$(id -u)/org.nix-community.home.agent-forwarding"`,
then activate the original generic Mac profile to remove the job. Restore the saved Mac
`gpg-agent.conf` if you used one. On chetter, after the receiver has exited, remove only the GPG
socket symlink pointing into `dotfiles-agents/current/gpg` and activate the original Linux profile.
This removes the masks and `no-autostart` settings and restores local-agent management. Restore the
original SSH host block only if per-connection forwarding is desired again.

## Tests

```bash
python3 scripts/test-agent-forwarding.py
```

Run the suite on either machine with Python 3 and GnuPG. It uses temporary sockets, receiver
processes and an isolated GnuPG home. It checks overlapping connections, stale cleanup, EOF,
heartbeat timeouts, conflict refusal, receiver autostart during an outage, and recovery from loss of
the source agent while the transport stays connected. When Elvish is available it also checks that
the receiver marker overrides stale SSH sockets without changing other profiles.
