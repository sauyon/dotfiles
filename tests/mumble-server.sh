#!/usr/bin/env bash
# Cases confirming the local Mumble voice server (Murmur; pkgs.murmur) has been
# removed from fujiwara (where it crash-looped every 5s on wlp192s0) and does
# not leak onto any host in `homeConfigurations` (including Darwin `mari`):
#
#   * No host ships `murmur` in `home.packages`.
#   * No host manages `xdg.configFile."mumble-server/mumble-server.ini"`.
#   * No host defines `systemd.user.services.mumble-server`.
#
# Evaluation only (--max-jobs 0): this never builds a derivation.
#
#   ./tests/mumble-server.sh
#   ./tests/mumble-server.sh /path/to/flake
set -u
set -o pipefail

FLAKE="${1:-$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)}"
[ -f "$FLAKE/flake.nix" ] || { echo "no flake.nix in: $FLAKE" >&2; exit 1; }
echo "testing $FLAKE"

fails=0; n=0
ok()  { n=$((n+1)); printf 'ok %d - %s\n' "$n" "$1"; }
bad() { n=$((n+1)); fails=$((fails+1)); printf 'FAIL %d - %s\n' "$n" "$1"; }

hosts=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations" \
  --apply builtins.attrNames 2>/dev/null | jq -r '.[]') \
  || { echo "could not list homeConfigurations" >&2; exit 1; }
[ -n "$hosts" ] || { echo "this flake has no homeConfigurations" >&2; exit 1; }

seen_fujiwara=0
for h in $hosts; do
  [ "$h" = "fujiwara" ] && seen_fujiwara=1
  leak_json=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.$h.config" \
    --apply 'c: {
      hasPkg = builtins.any (p: (p.pname or "") == "murmur") c.home.packages;
      hasIni = (c.xdg.configFile ? "mumble-server/mumble-server.ini")
               && (c.xdg.configFile."mumble-server/mumble-server.ini".enable or false);
      hasSvc = (c.systemd.user.services or {}) ? "mumble-server";
    }' 2>/dev/null) \
    || { bad "$h: failed to evaluate mumble-server absence check"; continue; }

  leaks=$(jq -r '[
    (if .hasPkg then "package" else empty end),
    (if .hasIni then "ini" else empty end),
    (if .hasSvc then "service" else empty end)
  ] | join(", ")' <<<"$leak_json")
  if [ -z "$leaks" ]; then
    ok "$h has no murmur package, ini, or systemd service"
  else
    bad "$h leaked mumble-server artifacts: $leaks"
  fi
done

if [ "$seen_fujiwara" -eq 1 ]; then
  ok "verified fujiwara explicitly in homeConfigurations"
else
  bad "fujiwara missing from homeConfigurations"
fi

echo "$((n-fails))/$n passed"
[ "$fails" -eq 0 ]
