#!/usr/bin/env bash
# Cases for Wi-Fi reliability system config:
#
#   system/etc/NetworkManager/conf.d/10-wifi-powersave.conf
#     Disables 802.11 Wi-Fi power-saving by default (`wifi.powersave = 2`) for
#     profiles that leave powersave at 0 (default), preventing mt7925e from
#     spending ~84% of associated time in doze and provoking Broadcom AP
#     band-steering kicks.
#
#   system/deploy
#     Reloads NetworkManager.conf drop-ins (`nmcli general reload conf`) live
#     without restarting NetworkManager or dropping active connections.
#
#   system/packages
#     Includes `wireless-regdb` so cfg80211 can load regulatory.db at boot and
#     apply AP country IEs (JP/US) instead of staying on world regdomain 00.
#
# Nothing here writes to /etc or needs root.
#
#   ./tests/wifi-reliability.sh
set -u

cd "$(dirname "$0")/.." || exit 1

CONF=./system/etc/NetworkManager/conf.d/10-wifi-powersave.conf
DEPLOY=./system/deploy
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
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
  report "NetworkManager wifi powersave drop-in exists" ok
else
  report "NetworkManager wifi powersave drop-in exists" no "$CONF missing or unreadable"
fi

# Verify wifi.powersave = 2 lives inside a [connection] section (not [main] or
# [device], where NetworkManager ignores per-connection defaults).
sec=$(awk '
  /^[[:space:]]*#/ || /^[[:space:]]*$/ { next }
  /^\[.*\]$/ { section=$0; next }
  /^[[:space:]]*wifi\.powersave[[:space:]]*=[[:space:]]*2[[:space:]]*$/ { print section }
' "$CONF" 2>/dev/null)
if [ "$sec" = "[connection]" ]; then
  report "wifi.powersave = 2 is declared under [connection]" ok
else
  report "wifi.powersave = 2 is declared under [connection]" no "found under: ${sec:-<missing>}"
fi

# When NetworkManager is installed on this host, ask NM's own config parser to
# validate the drop-in inside an isolated config dir (never touching /etc).
if command -v NetworkManager >/dev/null 2>&1; then
  mkdir -p "$D/conf.d"
  : > "$D/NetworkManager.conf"
  cp "$CONF" "$D/conf.d/"
  printed=$(NetworkManager --config="$D/NetworkManager.conf" \
    --config-dir="$D/conf.d" --print-config 2>&1)
  if printf '%s\n' "$printed" | grep -qE '^wifi\.powersave=2$'; then
    report "NetworkManager --print-config accepts the drop-in" ok
  else
    report "NetworkManager --print-config accepts the drop-in" no "output: $printed"
  fi
else
  echo "skip - NetworkManager not installed; skipping parser check"
fi

# system/deploy must reload NM conf without restarting the daemon (restarting
# NetworkManager drops active remote sessions).
if grep -qF 'nmcli general reload conf' "$DEPLOY"; then
  report "system/deploy reloads NetworkManager conf live" ok
else
  report "system/deploy reloads NetworkManager conf live" no "missing 'nmcli general reload conf' in $DEPLOY"
fi

if ! grep -qE 'systemctl[[:space:]]+restart[[:space:]]+NetworkManager' "$DEPLOY"; then
  report "system/deploy does not restart NetworkManager" ok
else
  report "system/deploy does not restart NetworkManager" no "found NetworkManager restart in $DEPLOY"
fi

printf '\n%d case(s), %d failure(s)\n' "$n" "$fails"
[ "$fails" -eq 0 ]
