#!/usr/bin/env bash
# Cases for the wrapped Discord Phoenix package (defined in discord-phoenix.nix
# and installed in home.nix):
#   * Every desktop Linux (Hyprland) host ships a nixGL-wrapped discord-phoenix.
#   * Non-desktop Linux and Darwin hosts omit discord-phoenix.
#   * The outer wrapper goes through nixGL (mesa EGL/GL/VAAPI on Arch).
#   * The inner wrapper supplies nixpkgs' mesa Vulkan ICD fallback when
#     /run/opengl-driver is absent (nixGLIntel does not export VK_DRIVER_FILES).
#   * share/applications/com.discord.libdiscord.desktop is preserved for
#     launcher discovery.
#
#   ./tests/discord-phoenix.sh                  # tests this checkout
#   ./tests/discord-phoenix.sh /path/to/flake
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
desktop_hosts=$(jq -r 'to_entries[] | select(.value) | .key' <<<"$wayland")
other_hosts=$(jq -r 'to_entries[] | select(.value | not) | .key' <<<"$wayland")
[ -n "$desktop_hosts" ] || { echo "this flake has no hyprland hosts" >&2; exit 1; }

for h in $desktop_hosts; do
  name=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$h.config.home.packages" \
    --apply 'ps: let m = builtins.filter (p: (p.meta.mainProgram or "") == "discord-phoenix") ps;
             in if m == [] then "" else (builtins.head m).name' 2>/dev/null) \
    || { fail "$h" "home.packages did not evaluate"; continue; }
  if [ -z "$name" ]; then
    fail "$h" "no package with meta.mainProgram == discord-phoenix in home.packages"
  elif [[ "$name" == *discord-phoenix* ]]; then
    pass "$h: discord-phoenix in home.packages ($name)"
  else
    fail "$h" "unexpected discord-phoenix package name: $name"
  fi
done

for h in $other_hosts; do
  name=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$h.config.home.packages" \
    --apply 'ps: let m = builtins.filter (p: (p.meta.mainProgram or "") == "discord-phoenix") ps;
             in if m == [] then "" else (builtins.head m).name' 2>/dev/null) \
    || { fail "$h" "home.packages did not evaluate"; continue; }
  if [ -z "$name" ]; then
    pass "$h: non-desktop/darwin host omits discord-phoenix"
  else
    fail "$h" "unexpected discord-phoenix on non-desktop/darwin host: $name"
  fi
done

host=$(cat /etc/hostname)
if ! grep -qx "$host" <<<"$desktop_hosts"; then
  host=$(head -n1 <<<"$desktop_hosts")
fi

drv=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$host.config.home.packages" \
  --apply 'ps: (builtins.head (builtins.filter (p: (p.meta.mainProgram or "") == "discord-phoenix") ps)).drvPath') \
  || { echo "could not locate discord-phoenix drvPath on $host" >&2; exit 1; }
out=$(nix build --no-link --print-out-paths "${drv}^out") \
  || { echo "could not build discord-phoenix wrapper for $host" >&2; exit 1; }

if grep -qa nixGL "$out/bin/discord-phoenix"; then
  pass "$host: bin/discord-phoenix goes through nixGL"
else
  fail "$host" "bin/discord-phoenix does not exec nixGL"
fi

inner=$(grep -aoE '/nix/store/[^[:space:]"'"'"']+discord-phoenix[^[:space:]"'"'"']*/bin/discord-phoenix' "$out/bin/discord-phoenix" | head -n1 || true)
if [ -n "$inner" ] && [ -r "$inner" ] && grep -q 'VK_DRIVER_FILES' "$inner"; then
  pass "$host: inner wrapper provides mesa VK_DRIVER_FILES fallback"
else
  fail "$host" "inner wrapper missing VK_DRIVER_FILES fallback (inner=${inner:-none})"
fi

if [ -r "$out/share/applications/com.discord.libdiscord.desktop" ]; then
  pass "$host: share/applications/com.discord.libdiscord.desktop preserved"
else
  fail "$host" "share/applications/com.discord.libdiscord.desktop missing in $out"
fi

echo "$((n-fails))/$n passed"
[ "$fails" -eq 0 ]
