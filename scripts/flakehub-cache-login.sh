# shellcheck shell=bash
# state_dir and cache_config are supplied by Home Manager.
set +x
if [[ $# != 1 || $1 != op://* ]]; then
  echo "Usage: flakehub-cache-login op://vault/item/field" >&2
  exit 2
fi

umask 077
mkdir -p -- "${state_dir:?}"
chmod 700 -- "$state_dir"
if [[ ! -r ${cache_config:?} ]]; then
  echo "Apply Home Manager before enabling FlakeHub Cache." >&2
  exit 1
fi
if [[ -e "$state_dir/active.conf" || -L "$state_dir/active.conf" ]]; then
  if [[ ! -L "$state_dir/active.conf" || $(readlink "$state_dir/active.conf") != "$cache_config" ]]; then
    echo "Existing active.conf is not the managed FlakeHub cache link." >&2
    exit 1
  fi
fi

staged=$(mktemp "$state_dir/.netrc.XXXXXXXX")
trap 'rm -f -- "$staged"' EXIT
unset token
token=$(op read "$1")
if [[ -z $token || $token == *[!a-zA-Z0-9._-]* ]]; then
  echo "The 1Password field must contain a single FlakeHub token." >&2
  exit 1
fi
for host in flakehub.com api.flakehub.com cache.flakehub.com; do
  printf 'machine %s login flakehub password %s\n' "$host" "$token"
done >"$staged"
unset token

status=$(curl -q --netrc-file "$staged" --silent --show-error --max-time 30 \
  --output /dev/null --write-out '%{http_code}' https://cache.flakehub.com/nix-cache-info)
if [[ $status != 200 ]]; then
  echo "FlakeHub Cache returned HTTP $status. Check the token and its access to the cache." >&2
  exit 1
fi
mv -fT -- "$staged" "$state_dir/netrc"
if [[ ! -L "$state_dir/active.conf" ]]; then
  ln -s -- "$cache_config" "$state_dir/active.conf"
fi
echo "FlakeHub Cache credentials verified and installed."
