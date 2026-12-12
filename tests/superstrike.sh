#!/usr/bin/env bash
# Cases for Linux Superstrike (`nix/superstrike.nix`, `home.nix`,
# `system/etc/udev/rules.d/70-logitech-superstrike.rules`, `system/deploy`):
#   * Every desktop Linux (Hyprland) host ships a nixGL-wrapped superstrike
#     package so WebKitGTK's WebGL 3D mouse viewer resolves host mesa drivers.
#   * Non-desktop Linux and Darwin hosts do not ship superstrike.
#   * The built wrapper goes through nixGL and preserves the desktop entry
#     and icon for launcher discovery.
#   * The Logitech 046d udev rule lives in system/etc/udev/rules.d/ numbered
#     below 73 (before systemd's 73-seat-late.rules), grants uaccess (plus
#     GROUP="input" fallback on hidraw), and system/deploy reloads udev live.
#
#   ./tests/superstrike.sh                  # tests this checkout
#   ./tests/superstrike.sh /path/to/flake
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
    --apply 'ps: let m = builtins.filter (p: (p.meta.mainProgram or "") == "superstrike") ps;
             in if m == [] then "" else (builtins.head m).name' 2>/dev/null) \
    || { fail "$h" "home.packages did not evaluate"; continue; }
  if [ -z "$name" ]; then
    fail "$h" "no package with meta.mainProgram == superstrike in home.packages"
  elif [[ "$name" == *superstrike* ]]; then
    pass "$h: superstrike in home.packages ($name)"
  else
    fail "$h" "unexpected superstrike package name: $name"
  fi
done

for h in $other_hosts; do
  name=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$h.config.home.packages" \
    --apply 'ps: let m = builtins.filter (p: (p.meta.mainProgram or "") == "superstrike") ps;
             in if m == [] then "" else (builtins.head m).name' 2>/dev/null) \
    || { fail "$h" "home.packages did not evaluate"; continue; }
  if [ -z "$name" ]; then
    pass "$h: non-desktop/darwin host omits superstrike"
  else
    fail "$h" "unexpected superstrike on non-desktop/darwin host: $name"
  fi
done

host=$(cat /etc/hostname)
if ! grep -qx "$host" <<<"$desktop_hosts"; then
  host=$(head -n1 <<<"$desktop_hosts")
fi

drv=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$host.config.home.packages" \
  --apply 'ps: (builtins.head (builtins.filter (p: (p.meta.mainProgram or "") == "superstrike") ps)).drvPath') \
  || { echo "could not locate superstrike drvPath on $host" >&2; exit 1; }
out=$(nix build --no-link --print-out-paths "${drv}^out") \
  || { echo "could not build superstrike wrapper for $host" >&2; exit 1; }

if grep -q nixGL "$out/bin/superstrike"; then
  pass "$host: bin/superstrike goes through nixGL"
else
  fail "$host" "bin/superstrike does not exec nixGL"
fi

if [ -r "$out/share/applications/superstrike.desktop" ]; then
  pass "$host: share/applications/superstrike.desktop preserved"
else
  fail "$host" "share/applications/superstrike.desktop missing in $out"
fi

if [ -s "$out/share/icons/hicolor/512x512/apps/superstrike.png" ]; then
  pass "$host: share/icons/hicolor/512x512/apps/superstrike.png preserved"
else
  fail "$host" "superstrike.png icon missing in $out"
fi

RULE="$FLAKE/system/etc/udev/rules.d/70-logitech-superstrike.rules"
DEPLOY="$FLAKE/system/deploy"

if [ -r "$RULE" ]; then
  pass "udev rule exists at system/etc/udev/rules.d/70-logitech-superstrike.rules"
else
  fail "udev rule" "missing $RULE"
fi

prefix=$(basename "$RULE" | sed -E 's/^([0-9]+)-.*/\1/')
if [ -n "$prefix" ] && [ "$prefix" -lt 73 ]; then
  pass "udev rule numeric prefix ($prefix) precedes 73-seat-late.rules"
else
  fail "udev rule prefix" "must be < 73 for uaccess ACLs (got: ${prefix:-none})"
fi

if grep -qE '^KERNEL=="hidraw\*".*ATTRS\{idVendor\}=="046d".*GROUP="input".*TAG\+="uaccess"' "$RULE"; then
  pass "udev rule grants hidraw 046d uaccess + input group fallback"
else
  fail "udev rule hidraw" "missing hidraw 046d GROUP=\"input\" + TAG+=\"uaccess\" line in $RULE"
fi

if grep -qE '^SUBSYSTEM=="usb".*ATTRS\{idVendor\}=="046d".*TAG\+="uaccess"' "$RULE"; then
  pass "udev rule grants usb 046d uaccess"
else
  fail "udev rule usb" "missing usb 046d TAG+=\"uaccess\" line in $RULE"
fi

if grep -qF 'udevadm control --reload-rules' "$DEPLOY"; then
  pass "system/deploy reloads udev rules live"
else
  fail "system/deploy" "missing 'udevadm control --reload-rules' in $DEPLOY"
fi

echo "$((n-fails))/$n passed"
[ "$fails" -eq 0 ]
