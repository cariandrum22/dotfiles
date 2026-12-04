# Only the forwarding receiver profile installs this marker. Keep the stable
# path even while disconnected so an old VS Code/SSH socket cannot take over.
use str

fn refresh {
  var config-home = $E:XDG_CONFIG_HOME
  if (eq $config-home "") {
    set config-home = $E:HOME/.config
  }
  var marker = $config-home/agent-forwarding/ssh-auth-sock
  if ?(test -f $marker) {
    var agent-socket = (str:trim-space (slurp < $marker))
    if (not-eq $agent-socket "") {
      set E:SSH_AUTH_SOCK = $agent-socket
    }
  }
}
