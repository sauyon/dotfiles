#!/usr/bin/env bash
# Cases for the wrapped Vesktop package (defined in home.nix):
#   * Every desktop Linux (Hyprland) host ships a nixGL-wrapped vesktop package.
#   * The built wrapper goes through nixGL (preventing Electron 45's
#     /run/opengl-driver/lib/gbm/dri_gbm.so EGL crash loop on Arch).
#   * The inner wrapper sets default NIXOS_SPEECH=False (preventing libspeechd's
#     fork_exec -> close() SIGTRAP coredump when speech-dispatcher is absent).
#   * share/applications/vesktop.desktop is preserved for launcher discovery.
#
#   ./tests/vesktop.sh                  # tests this checkout
#   ./tests/vesktop.sh /path/to/flake
set -u
set -o pipefail

FLAKE="${1:-$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)}"
[ -f "$FLAKE/flake.nix" ] || { echo "no flake.nix in: $FLAKE" >&2; exit 1; }
echo "testing $FLAKE"

fails=0; n=0
pass() { n=$((n+1)); echo "ok   $1"; }
fail() { n=$((n+1)); echo "FAIL $1: $2"; fails=$((fails+1)); }

wayland=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations" \
  --apply 'hs: builtins.mapAttrs (_: h: h.config.wayland.windowManager.hyprland.enable) hs' 2>/dev/null) \
  || { echo "could not list homeConfigurations" >&2; exit 1; }
hosts=$(jq -r 'to_entries[] | select(.value) | .key' <<<"$wayland")
[ -n "$hosts" ] || { echo "this flake has no hyprland hosts" >&2; exit 1; }

for h in $hosts; do
  name=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$h.config.home.packages" \
    --apply 'ps: let m = builtins.filter (p: (p.meta.mainProgram or "") == "vesktop") ps;
             in if m == [] then "" else (builtins.head m).name' 2>/dev/null) \
    || { fail "$h" "home.packages did not evaluate"; continue; }
  if [ -z "$name" ]; then
    fail "$h" "no package with meta.mainProgram == vesktop in home.packages"
  elif [[ "$name" == *vesktop*no-speech* ]]; then
    pass "$h: wrapped vesktop in home.packages ($name)"
  else
    fail "$h" "vesktop package does not look wrapped: $name"
  fi
done

host=$(cat /etc/hostname)
if ! grep -qx "$host" <<<"$hosts"; then
  host=$(head -n1 <<<"$hosts")
fi

drv=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$host.config.home.packages" \
  --apply 'ps: (builtins.head (builtins.filter (p: (p.meta.mainProgram or "") == "vesktop") ps)).drvPath') \
  || { echo "could not locate vesktop drvPath on $host" >&2; exit 1; }
out=$(nix build --no-link --print-out-paths "${drv}^out") \
  || { echo "could not build vesktop wrapper for $host" >&2; exit 1; }

if grep -q nixGL "$out/bin/vesktop"; then
  pass "$host: bin/vesktop goes through nixGL"
else
  fail "$host" "bin/vesktop does not exec nixGL"
fi

inner=$(grep -oE '/nix/store/[^[:space:]"]+vesktop[^[:space:]"]*/bin/vesktop' "$out/bin/vesktop" | head -n1 || true)
if [ -n "$inner" ] && [ -r "$inner" ] && grep -q 'NIXOS_SPEECH' "$inner"; then
  pass "$host: inner wrapper defaults NIXOS_SPEECH=False"
else
  fail "$host" "inner wrapper missing NIXOS_SPEECH=False (inner=${inner:-none})"
fi

if [ -r "$out/share/applications/vesktop.desktop" ]; then
  pass "$host: share/applications/vesktop.desktop preserved"
else
  fail "$host" "share/applications/vesktop.desktop missing in $out"
fi

echo "$((n-fails))/$n passed"
[ "$fails" -eq 0 ]
