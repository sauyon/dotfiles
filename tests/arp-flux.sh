#!/usr/bin/env bash
# Cases for IPv4 ARP flux mitigation:
#
#   system/etc/sysctl.d/90-arp-flux.conf
#     Sets arp_ignore=1 and arp_announce=2 on both `all` and `default` so a host
#     with Ethernet and Wi-Fi on the same LAN only answers ARP on the interface
#     that owns the IP, preventing the router from routing inbound Ethernet IPv4
#     traffic over Wi-Fi.
#
#   system/deploy
#     Applies /etc/sysctl.d/90-arp-flux.conf live via `sysctl -q -p` without
#     requiring a reboot.
#
# Nothing here writes to /etc or needs root.
#
#   ./tests/arp-flux.sh
set -u

cd "$(dirname "$0")/.." || exit 1

CONF=./system/etc/sysctl.d/90-arp-flux.conf
DEPLOY=./system/deploy
fails=0; n=0

report() { # report <name> <ok?> <detail>
  n=$((n + 1))
  if [ "$2" = ok ]; then
    printf 'ok %d - %s\n' "$n" "$1"
  else
    printf 'FAIL %d - %s\n      %s\n' "$n" "$1" "$3"
    fails=$((fails + 1))
  fi
}

if [ -r "$CONF" ]; then
  report "sysctl ARP flux drop-in exists" ok
else
  report "sysctl ARP flux drop-in exists" no "$CONF missing or unreadable"
fi

check_kv() {
  local key="$1" want="$2" got
  got=$(awk -v k="$key" '
    /^[[:space:]]*#/ || /^[[:space:]]*$/ { next }
    {
      split($0, a, "=")
      gsub(/^[[:space:]]+|[[:space:]]+$/, "", a[1])
      gsub(/^[[:space:]]+|[[:space:]]+$/, "", a[2])
      if (a[1] == k) val = a[2]
    }
    END { print val }
  ' "$CONF" 2>/dev/null)
  if [ "$got" = "$want" ]; then
    report "$key = $want" ok
  else
    report "$key = $want" no "got: ${got:-<missing>}"
  fi
}

check_kv "net.ipv4.conf.all.arp_ignore" "1"
check_kv "net.ipv4.conf.default.arp_ignore" "1"
check_kv "net.ipv4.conf.all.arp_announce" "2"
check_kv "net.ipv4.conf.default.arp_announce" "2"

# On Linux, confirm every key in the drop-in corresponds to a real /proc/sys
# node so a typo cannot fail silently at boot or deploy time.
if [ "$(uname -s)" = Linux ]; then
  bad=""
  while IFS= read -r key; do
    path="/proc/sys/${key//./\/}"
    [ -e "$path" ] || bad="${bad:+$bad, }$key"
  done < <(awk '
    /^[[:space:]]*#/ || /^[[:space:]]*$/ { next }
    { split($0, a, "="); gsub(/^[[:space:]]+|[[:space:]]+$/, "", a[1]); print a[1] }
  ' "$CONF")
  if [ -z "$bad" ]; then
    report "all sysctl keys exist under /proc/sys" ok
  else
    report "all sysctl keys exist under /proc/sys" no "missing: $bad"
  fi
else
  echo "skip - not on Linux; skipping /proc/sys key check"
fi

if grep -qF 'sysctl -q -p /etc/sysctl.d/90-arp-flux.conf' "$DEPLOY"; then
  report "system/deploy applies 90-arp-flux.conf live" ok
else
  report "system/deploy applies 90-arp-flux.conf live" no "missing sysctl -q -p in $DEPLOY"
fi

printf '\n%d case(s), %d failure(s)\n' "$n" "$fails"
[ "$fails" -eq 0 ]
