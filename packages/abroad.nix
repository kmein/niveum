# run a command, or firefox in a throwaway profile, so that its traffic leaves
# the internet in another country: through tor pinned to that country's exits,
# or (-o) through an open socks proxy from proxifly's scraped list
{
  writers,
  writeText,
  lib,
  coreutils,
  curl,
  findutils,
  firefox,
  gnugrep,
  gnused,
  jq,
  proxychains-ng,
  tor,
}:
let
  # tor's compiled-in geoip path points into $out, but nixpkgs ships the files
  # in the geoip output, and ExitNodes {cc} matches nothing without them
  torrc = writeText "abroad-torrc" ''
    GeoIPFile ${tor.geoip}/share/tor/geoip
    GeoIPv6File ${tor.geoip}/share/tor/geoip6
    StrictNodes 1
  '';
in
writers.writeBashBin "abroad" ''
  set -euo pipefail
  export PATH=${
    lib.makeBinPath [
      coreutils
      curl
      findutils
      firefox
      gnugrep
      gnused
      jq
      proxychains-ng
      tor
    ]
  }:$PATH

  usage() {
    echo "usage: abroad [-o] COUNTRY [COMMAND [ARG...]]" >&2
    exit 2
  }

  open_proxy=
  while getopts o opt; do
    case $opt in
      o) open_proxy=1 ;;
      *) usage ;;
    esac
  done
  shift $((OPTIND - 1))
  [[ $# -ge 1 && $1 =~ ^[A-Za-z]{2}$ ]] || usage
  cc=''${1,,}
  CC=''${1^^}
  shift

  run=$(mktemp -d -t abroad.XXXXXX)
  tor_pid=
  cleanup() {
    if [[ -n $tor_pid ]]; then
      kill "$tor_pid" 2>/dev/null || true
      wait "$tor_pid" 2>/dev/null || true
    fi
    rm -rf "$run"
  }
  trap cleanup EXIT
  trap 'exit 130' INT TERM HUP

  if [[ -n $open_proxy ]]; then
    echo "abroad: open proxies are strangers' machines; use only https and log into nothing that matters" >&2
    list=$(curl -sf --max-time 20 "https://raw.githubusercontent.com/proxifly/free-proxy-list/main/proxies/countries/$CC/data.json") || {
      echo "abroad: proxifly lists no proxies in $CC" >&2
      exit 1
    }
    # proxifly's geolocation is sometimes wrong, so ask the exit itself; every
    # proxy has its own address, so ifconfig.co's rate limit does not bite
    probe() {
      [[ $(curl -s --max-time 8 --proxy "socks5h://$1" https://ifconfig.co/country-iso) == "$CC" ]] && echo "$1"
    }
    export -f probe
    export CC
    mapfile -t candidates < <(jq -r '.[] | select(.protocol == "socks5") | "\(.ip):\(.port)"' <<<"$list" | shuf)
    proxy=
    # most listed proxies are dead, so probe in parallel waves
    for ((i = 0; i < ''${#candidates[@]}; i += 100)); do
      proxy=$(printf '%s\n' "''${candidates[@]:i:100}" | xargs -P 100 -I{} "$BASH" -c 'probe "$1"' _ {} | head -n 1) || true
      [[ -n $proxy ]] && break
    done
    if [[ -z $proxy ]]; then
      echo "abroad: no working open proxy in $CC" >&2
      exit 1
    fi
    host=''${proxy%:*}
    port=''${proxy##*:}
    echo "abroad: exit $host in $CC via open proxy" >&2
  else
    tor -f ${torrc} --DataDirectory "$run/tor" --SocksPort 127.0.0.1:auto \
      --ExitNodes "{$cc}" --Log "notice stdout" --__OwningControllerProcess $$ \
      >"$run/tor.log" 2>&1 &
    tor_pid=$!
    for _ in $(seq 90); do
      grep -q 'Bootstrapped 100%' "$run/tor.log" && break
      if ! kill -0 "$tor_pid" 2>/dev/null; then
        cat "$run/tor.log" >&2
        exit 1
      fi
      sleep 1
    done
    if ! grep -q 'Bootstrapped 100%' "$run/tor.log"; then
      echo "abroad: tor did not bootstrap within 90 s" >&2
      exit 1
    fi
    host=127.0.0.1
    port=$(sed -n 's/.*Socks listener listening on port \([0-9]*\)\..*/\1/p' "$run/tor.log")
    # cloudflare reports tor exits as country T1, so it only proves the circuit
    # works; the country is tor's to enforce (StrictNodes)
    ip=$(curl -s --max-time 30 --proxy "socks5h://$host:$port" https://www.cloudflare.com/cdn-cgi/trace | sed -n 's/^ip=//p') || true
    if [[ -z $ip ]]; then
      echo "abroad: no tor exit in $CC answers; try abroad -o $cc" >&2
      exit 1
    fi
    echo "abroad: exit $ip in $CC via tor" >&2
  fi

  if [[ $# -eq 0 || $1 == firefox ]]; then
    # a plain firefox would hand its arguments to the running instance, outside the proxy
    [[ $# -gt 0 ]] && shift
    mkdir "$run/profile"
    printf 'user_pref("%s", %s);\n' \
      network.proxy.type 1 \
      network.proxy.socks "\"$host\"" \
      network.proxy.socks_port "$port" \
      network.proxy.socks_version 5 \
      network.proxy.socks_remote_dns true \
      media.peerconnection.enabled false \
      browser.shell.checkDefaultBrowser false \
      browser.aboutwelcome.enabled false \
      datareporting.policy.firstRunURL '""' \
      browser.startup.homepage_override.mstone '"ignore"' \
      >"$run/profile/user.js"
    firefox --no-remote --profile "$run/profile" "$@"
  else
    # localnet keeps the program's own loopback connections off the exit
    printf '%s\n' strict_chain proxy_dns 'localnet 127.0.0.0/255.0.0.0' '[ProxyList]' "socks5 $host $port" \
      >"$run/proxychains.conf"
    proxychains4 -q -f "$run/proxychains.conf" "$@"
  fi
''
