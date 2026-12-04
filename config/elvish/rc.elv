# Elvish configuration - Mathematical symbol theme
# Managed by Home Manager

use path
use str
use nix-shell
use fzf
use rivendell/base b
use rivendell/fun f

# Setup fzf key bindings
fzf:setup

# Use GNU readline-style key bindings (like Bash)
# This provides Ctrl-A (line start), Ctrl-E (line end), Ctrl-B/F (move char),
# Alt-B/F (move word), and other familiar Emacs-style bindings
use readline-binding

fn _seg {|label val color|
  if (and (not-eq $val "") (not-eq $val $nil)) {
    put (styled $label dim)" "(styled "⟦" dim)(styled $val $color)(styled "⟧" dim)
  }
}

fn _git_branch {
  try {
    # Capture first: an unborn HEAD can produce output before Git fails.
    var branch = (git rev-parse --abbrev-ref HEAD 2>/dev/null)
    put $branch
  } catch {
    put ""
  }
}

fn _git_status_all {
  try {
    var s = (git status --porcelain 2>/dev/null)
    if (eq $s "") {
      put [&added=0 &modified=0 &untracked=0]
      return
    }
    # Functional approach: reduce over lines to accumulate status counts
    var lines = [(splits "\n" $s)]
    # Prepend initial state to lines for reduce (rivendell's reduce uses first element as initial)
    var with_initial = [[&added=0 &modified=0 &untracked=0] $@lines]
    var result = (f:reduce {|acc line|
      # Skip if line is the initial map (first iteration)
      if (eq (kind-of $line) map) {
        put $line
      } else {
        var a = $acc[added]
        var m = $acc[modified]
        var u = $acc[untracked]
        if (str:has-prefix $line "A ") { set a = (b:inc $a) }
        if (or (str:has-prefix $line " M") (str:has-prefix $line "M ")) { set m = (b:inc $m) }
        if (str:has-prefix $line "??") { set u = (b:inc $u) }
        put [&added=$a &modified=$m &untracked=$u]
      }
    } $with_initial)
    put $result
  } catch {
    put [&added=0 &modified=0 &untracked=0]
  }
}

fn _is_ssh {
  and (has-env SSH_TTY) (not-eq $E:SSH_TTY "")
}

fn _python_venv {
  if (eq $E:VIRTUAL_ENV "") {
    put ""
    return
  }

  # Respect names supplied by venv/virtualenv/uv, including older "(name) " prefixes.
  var name = (str:trim-space $E:VIRTUAL_ENV_PROMPT)
  if (and (str:has-prefix $name "(") (str:has-suffix $name ")")) {
    set name = (str:trim-space $name[1..-1])
  }

  var venv-path = (path:abs $E:VIRTUAL_ENV)
  if (eq $name "") {
    set name = (path:base $venv-path)
  }
  # Include the project for conventional directory names shared by many environments.
  if (or (eq $name .venv) (eq $name venv)) {
    set name = (path:base (path:dir $venv-path))"/"$name
  }
  put $name
}

# Generic version extractor using functional composition
fn _extract_version {|cmd|
  try {
    var ver = (e:$cmd --version 2>&1)
    var parts = [(echo $ver | awk '{print $2}' | str:split "." (all))]
    if (>= (count $parts) 2) {
      put (b:first $parts)"."(b:second $parts)
    } else {
      put ""
    }
  } catch {
    put ""
  }
}

# Create partially applied version checkers
var _get_python_ver = (f:partial $_extract_version~ python3)
var _get_rust_ver = (f:partial $_extract_version~ rustc)

fn _python_version {
  if (has-external python3) {
    $_get_python_ver
  } else {
    put ""
  }
}

fn _rust_version {
  if (and ?(test -f Cargo.toml) (has-external rustc)) {
    $_get_rust_ver
  } else {
    put ""
  }
}

fn _aws_info {
  # Functional approach: collect non-empty values and join
  var profile = ""
  var region = ""
  if (has-env AWS_PROFILE) { set profile = $E:AWS_PROFILE }
  if (has-env AWS_REGION) { set region = $E:AWS_REGION }

  var parts = [(each {|x| if (not-eq $x "") { put $x }} [$profile $region])]
  if (b:is-empty $parts) {
    put ""
  } else {
    put (str:join ":" $parts)
  }
}

fn _k8s_context {
  if (has-external kubectl) {
    try {
      var ctx = (kubectl config current-context 2>/dev/null)
      # Extract cluster name from ARN using functional approach
      if (str:contains $ctx "cluster/") {
        var parts = [(str:split "/" $ctx)]
        put (b:end $parts)  # Use rivendell's end function
      } else {
        put $ctx
      }
    } catch {
      put ""
    }
  } else {
    put ""
  }
}

fn _background_jobs {
  var count = 0
  try {
    set count = (jobs | count)
  } catch {
    set count = 0
  }
  if (> $count 0) {
    put (to-string $count)
  } else {
    put ""
  }
}

var -last-duration = 0

set edit:after-command = [
  $@edit:after-command
  {|m| set -last-duration = $m[duration] }
]

set edit:before-readline = [
  $@edit:before-readline
  { }
]

set edit:prompt = {
  # Line 1: Context (host, path, git, exit status)
  var cwd = (tilde-abbr $pwd)
  var br = (_git_branch)
  var st = (_git_status_all)
  var nix-info = (nix-shell:info)

  if (_is_ssh) {
    _seg "◉" (hostname) cyan
    styled " ⟂ " dim
  }

  if (not-eq $nix-info "") {
    _seg "❄" $nix-info bright-blue
    styled " ⟂ " dim
  }

  _seg "∈" $cwd bright-cyan

  if (not-eq $br "") {
    styled " ⟂ " dim
    _seg "⊂" $br bright-blue
  }

  # Δ (delta) = added, ∇ (nabla) = modified, ∃ (exists) = untracked
  if (> $st[added] 0) {
    styled " " dim
    _seg "Δ" "+"(to-string $st[added]) magenta
  }

  if (> $st[modified] 0) {
    styled " " dim
    _seg "∇" "~"(to-string $st[modified]) yellow
  }

  if (> $st[untracked] 0) {
    styled " " dim
    _seg "∃" "?"(to-string $st[untracked]) blue
  }

  put "\n"

  # Line 2: Environment info (venv, versions, AWS, K8s, jobs)
  # Functional approach: define info descriptors and filter/map over them
  var env_infos = [
    [&label="λ" &value=(_python_venv) &color=yellow]
    [&label="🐍" &value=(_python_version) &color=green]
    [&label="🦀" &value=(_rust_version) &color=red]
    [&label="☁" &value=(_aws_info) &color=yellow]
    [&label="⎈" &value=(_k8s_context) &color=blue]
    [&label="⚙" &value=(_background_jobs) &color=cyan]
  ]

  # Filter out empty values and render segments
  var active_infos = [(each {|info| if (not-eq $info[value] "") { put $info }} $env_infos)]

  if (not (b:is-empty $active_infos)) {
    var first = $true
    each {|info|
      if (not $first) {
        styled " · " dim
      } else {
        set first = $false
      }
      _seg $info[label] $info[value] $info[color]
    } $active_infos
    put "\n"
  }

  # Line 3: Input prompt
  styled "⊢ " bold
}

set edit:rprompt = {
  var ts = (date +%Y-%m-%dT%H:%M:%S)
  var dt-ms = (printf "%.0f" (* $-last-duration 1000))
  var dts = (printf "%03.0f" $dt-ms)
  styled "⧖ "$ts"  ─  Δt "$dts" ms" inverse
}

# Basic environment variables
set E:LANG = en_US.UTF-8

# ssh-add uses SSH_AUTH_SOCK rather than IdentityAgent from ~/.ssh/config.
# Use 1Password on local macOS shells and preserve forwarded agents over SSH.
if (and (eq (uname) Darwin) (eq $E:SSH_CONNECTION "") (eq $E:SSH_TTY "")) {
  var onepassword-agent = $E:HOME"/Library/Group Containers/2BUA8C4S2C.com.1password/t/agent.sock"
  if ?(test -S $onepassword-agent) {
    set E:SSH_AUTH_SOCK = $onepassword-agent
  }
}

use agent-forwarding
agent-forwarding:refresh
set edit:before-readline = [$@edit:before-readline { agent-forwarding:refresh }]

# Set EDITOR and VISUAL if available
if (has-external emacs) {
  set E:EDITOR = (which emacs)
}
if (has-external code-insiders) {
  set E:VISUAL = (which code-insiders)
}

# Add paths to PATH
set paths = [
  $E:HOME/.nix-profile/bin
  $E:HOME/.local/bin
  /usr/local/sbin
  $@paths
]

# Configure tmux
if (has-external tmux) {
  set E:TMUX_TMPDIR = "/run/user/"(id -u)
}

# Configure Nix
if (not (has-external nixos-version)) {
  set E:NIX_PATH = $E:HOME/.nix-defexpr/channels
}

# Configure Ruby GEM_PATH
if (has-external ruby) {
  var ruby-gem-path = $E:HOME/.nix-profile/lib/ruby/gems/3.3.0
  var system-ruby-path = (ruby -e "puts Gem.default_dir" 2>/dev/null | slurp)
  if (not-eq $system-ruby-path "") {
    set E:GEM_PATH = $ruby-gem-path":"(str:trim-space $system-ruby-path)
  } else {
    set E:GEM_PATH = $ruby-gem-path
  }
}

# Source Nix daemon profile
if ?(test -f /nix/var/nix/profiles/default/etc/profile.d/nix-daemon.sh) {
  # Add Nix paths
  set paths = [
    /nix/var/nix/profiles/default/bin
    $@paths
  ]
}

fn _import-hm-session-vars {
  if (not (has-external bash)) {
    return
  }

  var hm-session-vars = $E:HOME/.nix-profile/etc/profile.d/hm-session-vars.sh
  if (not ?(test -f $hm-session-vars)) {
    return
  }

  try {
    var exported = (bash -lc '
unset __HM_SESS_VARS_SOURCED
source "$1" >/dev/null 2>&1
printf "__HM_SESS_VARS_SOURCED=%s\n" "$__HM_SESS_VARS_SOURCED"
printf "CLAUDIUS_1PASSWORD_MODE=%s\n" "$CLAUDIUS_1PASSWORD_MODE"
printf "CLAUDIUS_1PASSWORD_SERVICE_ACCOUNT_TOKEN_PATH=%s\n" "$CLAUDIUS_1PASSWORD_SERVICE_ACCOUNT_TOKEN_PATH"
printf "CLAUDIUS_1PASSWORD_VAULT=%s\n" "$CLAUDIUS_1PASSWORD_VAULT"
' bash $hm-session-vars | slurp)

    fn import-line {|name value|
      if (eq $name "__HM_SESS_VARS_SOURCED") {
        set-env $name $value
        return
      }

      if (eq $name "CLAUDIUS_1PASSWORD_MODE") {
        if (or
          (not (eq $E:CLAUDIUS_1PASSWORD_MODE ""))
          (not (eq $E:CLAUDIUS_OP_MODE ""))
        ) {
          return
        }
      } elif (eq $name "CLAUDIUS_1PASSWORD_SERVICE_ACCOUNT_TOKEN_PATH") {
        if (or
          (not (eq $E:CLAUDIUS_1PASSWORD_SERVICE_ACCOUNT_TOKEN_PATH ""))
          (not (eq $E:CLAUDIUS_OP_SERVICE_ACCOUNT_TOKEN_PATH ""))
        ) {
          return
        }
      } elif (eq $name "CLAUDIUS_1PASSWORD_VAULT") {
        if (or
          (not (eq $E:CLAUDIUS_1PASSWORD_VAULT ""))
          (not (eq $E:CLAUDIUS_OP_VAULT ""))
        ) {
          return
        }
      }

      set-env $name $value
    }

    each {|line|
      if (not (eq $line "")) {
        var parts = [(str:split "=" $line)]
        if (>= (count $parts) 2) {
          import-line $parts[0] $parts[1]
        }
      }
    } [(str:split "\n" (str:trim-space $exported))]
  } catch {
  }
}

_import-hm-session-vars

# Configure XDG Base Directory
set E:XDG_CONFIG_HOME = $E:HOME/.config

# Configure Homebrew (macOS)
if ?(test -f /opt/homebrew/bin/brew) {
  set paths = [
    /opt/homebrew/bin
    /opt/homebrew/sbin
    $@paths
  ]
  set E:HOMEBREW_PREFIX = /opt/homebrew
  set E:HOMEBREW_CELLAR = /opt/homebrew/Cellar
  set E:HOMEBREW_REPOSITORY = /opt/homebrew
}

# Configure Docker Desktop CLI (macOS)
if (and (eq (uname) Darwin) ?(test -d $E:HOME/.docker/bin)) {
  if (not (has-value $paths $E:HOME/.docker/bin)) {
    set paths = [$E:HOME/.docker/bin $@paths]
  }
}

# Configure Go
if ?(test -d $E:HOME/Go) {
  set E:GOPATH = $E:HOME/Go
  set paths = [
    $E:GOPATH/bin
    $@paths
  ]
}

# Configure direnv (module is generated by home-manager)
if (has-external direnv) {
  use direnv
}

# Configure rustup
if (has-external rustup) {
  set paths = [
    $E:HOME/.cargo/bin
    $@paths
  ]
}

# Configure Java
if (has-external java) {
  try {
    # Prefer Nix-based Java
    set E:JAVA_HOME = (dirname (dirname (readlink -f (which java))))
  } catch e {
    # Fallback to system Java on macOS
    if (eq (uname) Darwin) {
      try {
        set E:JAVA_HOME = (/usr/libexec/java_home)
      } catch {
        # Ignore if Java setup is incomplete
      }
    } elif (has-external javac) {
      # Linux fallback
      try {
        set E:JAVA_HOME = (dirname (dirname (readlink -f (which javac))))
      } catch {
        # Ignore errors if Java setup is incomplete
      }
    }
  }
}

# Configure JavaScript/Node.js memory settings
if (has-external node) {
  var total-mem = 0
  try {
    if (eq (uname) Darwin) {
      set total-mem = (sysctl -n hw.memsize)
    } elif (eq (uname) Linux) {
      set total-mem = (* (head -1 /proc/meminfo | awk '{print $2}') 1024)
    }

    if (!= $total-mem 0) {
      set E:NODE_OPTIONS = "--max-old-space-size="(printf %.0f (/ $total-mem 4))
    }
  } catch {
    # Ignore errors in memory calculation
  }
}

# Configure Python
if (has-external python) {
  set E:PYTHONSTARTUP = $E:HOME/.pythonstartup
}

# Configure Texinfo (macOS)
if (and (eq (uname) Darwin) ?(test -d /usr/local/opt/texinfo/bin)) {
  set paths = [
    /usr/local/opt/texinfo/bin
    $@paths
  ]
}

# For WSL
if ?(test -f /proc/sys/fs/binfmt_misc/WSLInterop) {
  set paths = [
    "/mnt/c/Program Files/Microsoft VS Code/bin"
    $@paths
  ]
}

# For Terragrunt with OpenTofu
set E:TG_TF_PATH = $E:HOME/.local/bin/tofu

# Configure Krew
if (has-external krew) {
  set paths = [
    $E:HOME/.krew/bin
    $@paths
  ]
}

# Home Manager owns CLAUDIUS_1PASSWORD_* defaults.
# Legacy CLAUDIUS_OP_* names are accepted only as migration fallbacks.
if (eq $E:CLAUDIUS_1PASSWORD_SERVICE_ACCOUNT_TOKEN_PATH "") {
  if (not (eq $E:CLAUDIUS_OP_SERVICE_ACCOUNT_TOKEN_PATH "")) {
    set E:CLAUDIUS_1PASSWORD_SERVICE_ACCOUNT_TOKEN_PATH = $E:CLAUDIUS_OP_SERVICE_ACCOUNT_TOKEN_PATH
  }
}
if (has-env CLAUDIUS_OP_SERVICE_ACCOUNT_TOKEN_PATH) {
  unset-env CLAUDIUS_OP_SERVICE_ACCOUNT_TOKEN_PATH
}
if (eq $E:CLAUDIUS_1PASSWORD_MODE "") {
  if (not (eq $E:CLAUDIUS_OP_MODE "")) {
    set E:CLAUDIUS_1PASSWORD_MODE = $E:CLAUDIUS_OP_MODE
  }
}
if (has-env CLAUDIUS_OP_MODE) {
  unset-env CLAUDIUS_OP_MODE
}
if (eq $E:CLAUDIUS_1PASSWORD_VAULT "") {
  if (not (eq $E:CLAUDIUS_OP_VAULT "")) {
    set E:CLAUDIUS_1PASSWORD_VAULT = $E:CLAUDIUS_OP_VAULT
  }
}
if (has-env CLAUDIUS_OP_VAULT) {
  unset-env CLAUDIUS_OP_VAULT
}

# 1Password helpers
use onepassword
fn op-signin {|@args|
  if (not (has-external op)) {
    echo (styled "1Password CLI (op) not found in PATH" red) >&2
    return
  }
  onepassword:signin $@args
}

if (and (has-external op) (not (eq $E:CLAUDIUS_1PASSWORD_MODE ""))) {
  try {
    onepassword:apply-shell-mode $E:CLAUDIUS_1PASSWORD_MODE $E:CLAUDIUS_1PASSWORD_SERVICE_ACCOUNT_TOKEN_PATH
  } catch e {
    echo (styled "1Password auth initialization failed:" red) $e >&2
  }
}

fn op-sa {|@args|
  if (not (has-external op)) {
    echo (styled "1Password CLI (op) not found in PATH" red) >&2
    return
  }

  onepassword:use-service-account $E:CLAUDIUS_1PASSWORD_SERVICE_ACCOUNT_TOKEN_PATH
  e:op $@args
}

# Keep the default Claude Code command on subscription authentication, even
# when this shell was started by a session that previously enabled a gateway.
if (has-env ANTHROPIC_BASE_URL) { unset-env ANTHROPIC_BASE_URL }
if (has-env ANTHROPIC_API_KEY) { unset-env ANTHROPIC_API_KEY }
if (has-env ANTHROPIC_AUTH_TOKEN) { unset-env ANTHROPIC_AUTH_TOKEN }
if (has-env ANTHROPIC_CUSTOM_HEADERS) { unset-env ANTHROPIC_CUSTOM_HEADERS }
if (has-env CLAUDIUS_SECRET_ANTHROPIC_BASE_URL) { unset-env CLAUDIUS_SECRET_ANTHROPIC_BASE_URL }
if (has-env CLAUDIUS_SECRET_ANTHROPIC_API_KEY) { unset-env CLAUDIUS_SECRET_ANTHROPIC_API_KEY }
if (has-env CLAUDIUS_SECRET_ANTHROPIC_AUTH_TOKEN) { unset-env CLAUDIUS_SECRET_ANTHROPIC_AUTH_TOKEN }
if (has-env CLAUDIUS_SECRET_ANTHROPIC_CUSTOM_HEADERS) { unset-env CLAUDIUS_SECRET_ANTHROPIC_CUSTOM_HEADERS }

# Get secrets from 1Password for AI tools
if (and (has-external op) (has-external claudius)) {
  fn -current-op-vault {
    if (not (eq $E:CLAUDIUS_1PASSWORD_VAULT "")) {
      put $E:CLAUDIUS_1PASSWORD_VAULT
      return
    }

    put Automation
  }

  fn -configure-claudius-secrets {
    var ai-vault = [(-current-op-vault)][0]
    set E:CLAUDIUS_SECRET_CF_AIG_ACCOUNT_ID = "op://"$ai-vault"/CLOUDFLARE AI Gateway/Account ID"
    set E:CLAUDIUS_SECRET_CF_AIG_GATEWAY_ID = "op://"$ai-vault"/CLOUDFLARE AI Gateway/Gateway ID"
    set E:CLAUDIUS_SECRET_CF_AIG_TOKEN = "op://"$ai-vault"/CLOUDFLARE AI Gateway/credential"
    var key-ref-file = $E:XDG_CONFIG_HOME/claudius/credentials/codex-api/OPENAI_API_KEY
    if ?(test -r $key-ref-file) {
      set E:CLAUDIUS_SECRET_OPENAI_API_KEY = (str:trim-space (slurp < $key-ref-file))
    } elif (has-env CLAUDIUS_SECRET_OPENAI_API_KEY) {
      unset-env CLAUDIUS_SECRET_OPENAI_API_KEY
    }
  }

  # Base URLs for AI tools with wrapper functions
  # Note: Use edit:add-var to make functions override external commands
  # Note: Use string concatenation to expand variables inside {{}} for Claudius
  fn -claudius-tool-wrapper {|tool @args|
    -configure-claudius-secrets
    e:claudius secrets run -- $tool $@args
  }

  -configure-claudius-secrets

  # `claude` intentionally remains unwrapped so Claude Code uses the signed-in
  # subscription. Use this explicit opt-in only after configuring an Anthropic
  # provider key with the `default` alias in Cloudflare AI Gateway. This path is
  # billed as Anthropic API usage, not as Claude subscription usage.
  if (has-external claude) {
    fn claude-cloudflare {|@args|
      -configure-claudius-secrets
      set E:CLAUDIUS_SECRET_ANTHROPIC_BASE_URL = "https://gateway.ai.cloudflare.com/v1/{{"$E:CLAUDIUS_SECRET_CF_AIG_ACCOUNT_ID"}}/{{"$E:CLAUDIUS_SECRET_CF_AIG_GATEWAY_ID"}}/anthropic"
      set E:CLAUDIUS_SECRET_ANTHROPIC_API_KEY = cloudflare-byok-placeholder
      set E:CLAUDIUS_SECRET_ANTHROPIC_CUSTOM_HEADERS = "cf-aig-authorization: Bearer {{"$E:CLAUDIUS_SECRET_CF_AIG_TOKEN"}}"
      try {
        e:claudius secrets run -- claude $@args
      } finally {
        unset-env CLAUDIUS_SECRET_ANTHROPIC_BASE_URL
        unset-env CLAUDIUS_SECRET_ANTHROPIC_API_KEY
        unset-env CLAUDIUS_SECRET_ANTHROPIC_CUSTOM_HEADERS
      }
    }
  }
  if (has-external codex) {
    fn -codex-wrapper {|@args|
      -claudius-tool-wrapper codex $@args
    }
    edit:add-var codex~ $-codex-wrapper~
  }
}

# Aliases (using fn in Elvish)
fn where {|@args| which $@args }
fn j {|@args| jobs $@args }
fn ll {|@args| ls -lh $@args }
fn la {|@args| ls -lha $@args }
fn code {|@args| code-insiders $@args }

# Restore terminal modes that can be left enabled after interrupted nested SSH.
fn -restore-terminal-after-ssh {
  try {
    printf "\e[0m\e[?25h\e[?7h\e[?1l\e[?1000l\e[?1002l\e[?1003l\e[?1006l\e[?2004l\e[>4;0m\e[<1000u\e[=0;1u" >/dev/tty
  } catch {
  }
}

# Configure kitty ssh workaround
if (has-external kitty) {
  fn ssh {|@args|
    try {
      env TERM=xterm-256color ssh $@args
    } finally {
      -restore-terminal-after-ssh
    }
  }
}

# Configure Atuin integration (declaratively managed via Nix)
if (has-external atuin) {
  try {
    use atuin

    fn _atuin-apply-result {|res|
      if (or (eq $res $nil) (not (eq (kind-of $res) map))) {
        return
      }
      if (not (has-key $res status)) {
        return
      }
      var status = $res[status]
      if (or (eq $status $nil) (not (eq $status 0))) {
        return
      }
      if (not (has-key $res text)) {
        return
      }
      var text = $res[text]
      if (eq $text "") {
        return
      }

      # Replace input with selected command
      try {
        edit:replace-input $text
        # Redraw prompt without full refresh to avoid extra characters
        edit:redraw
      } catch e {
        echo $text
        return
      }

      # If execute flag is set, accept the line immediately
      if (and (has-key $res execute) $res[execute]) {
        try {
          edit:accept-line
        } catch e {
          # ignore
        }
      }
    }

    fn _atuin-search {|@flags|
      var query = ""
      try {
        set query = $edit:current-command
      } catch e {
        set query = ""
      }
      var res = (atuin:search $query $@flags)

      # Always redraw after atuin to restore terminal state
      try {
        print "\e[2J\e[H" >/dev/tty  # Clear screen and move to top
        edit:redraw &full=$true
      } catch e {
        # ignore
      }

      if (and (eq (kind-of $res) map) (has-key $res status)) {
        var status = $res[status]
        if (or (eq $status 1) (eq $status 130)) {
          # Cancelled or no match
          return
        }
        if (not (eq $status 0)) {
          try {
            fzf:history-search
          } catch e {
            # fallback unavailable
          }
          return
        }
      }
      _atuin-apply-result $res
    }

    fn _atuin-search-up {
      var line = ""
      try {
        set line = (str:trim-space $edit:current-command)
      } catch e {
        set line = ""
      }
      # Empty input: atuin will show chronological history (fish-like behavior)
      var res = (atuin:search-up $line)

      # Always redraw after atuin to restore terminal state
      try {
        print "\e[2J\e[H" >/dev/tty  # Clear screen and move to top
        edit:redraw &full=$true
      } catch e {
        # ignore
      }

      if (and (eq (kind-of $res) map) (has-key $res status)) {
        var status = $res[status]
        if (or (eq $status 1) (eq $status 130)) {
          # Cancelled or no match
          return
        }
        if (not (eq $status 0)) {
          return
        }
      }
      _atuin-apply-result $res
    }

    fn _atuin-accept-suggestion {
      # Only trigger if cursor is at end of line
      var current = $edit:current-command
      var dot-pos = $edit:-dot
      if (not-eq $dot-pos (count $current)) {
        # Cursor not at end, perform default right arrow (move cursor right)
        edit:move-dot-right
        return
      }

      # Get current command and search for matching history
      var prefix = (str:trim-space $current)
      if (eq $prefix "") {
        return
      }

      # Use atuin to search for commands starting with current input
      var result = ""
      try {
        set result = (atuin search --limit 1 --search-mode prefix --cmd-only $prefix 2>/dev/null | slurp)
      } catch e {
        # No match found, do nothing
        return
      }

      var cmd = (str:trim-space $result)
      if (and (not-eq $cmd "") (not-eq $cmd $prefix)) {
        edit:replace-input $cmd
        # Move cursor to end of line
        set edit:-dot = (count $cmd)
      }
    }

    set edit:after-readline = [$@edit:after-readline {|line| atuin:begin-record $line }]
    set edit:after-command = [$@edit:after-command {|m| atuin:finish-record $m }]

    set edit:insert:binding[Ctrl-R] = $_atuin-search~
    set edit:insert:binding[Up] = $_atuin-search-up~
    set edit:insert:binding[Right] = $_atuin-accept-suggestion~
  } catch e {
    echo "Warning: Failed to load atuin module, using fzf for history search" >&2
  }
}

# Configure zoxide (smarter cd command)
if (has-external zoxide) {
  eval (zoxide init elvish --hook prompt | slurp)
}

# Configure Carapace (multi-shell completion)
if (has-external carapace) {
  set-env CARAPACE_BRIDGES 'zsh,fish,bash,inshellisense'
  eval (carapace _carapace | slurp)
}

# Optional machine-local commands stay outside the managed configuration.
# The module exports a map from function variable names to closures.
if ?(test -f $E:XDG_CONFIG_HOME/elvish/lib/local.elv) {
  use local
  for name [(keys $local:commands)] {
    edit:add-var $name $local:commands[$name]
  }
}
