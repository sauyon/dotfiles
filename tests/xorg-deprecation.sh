#!/usr/bin/env bash
# Cases for the nixpkgs `pkgs.xorg` package-set deprecation.
#
# nixpkgs deprecated the monolithic `pkgs.xorg` attrset in favor of top-level
# packages (`xrdb`, `libx11`, `libxcb`, `libxshmfence`, ...). Two places in
# this repo tripped it on desktop Linux hosts:
#
#   1. hyprland.nix referenced `pkgs.xorg.xrdb` instead of `pkgs.xrdb`.
#   2. nix-community/nixGL main still takes `xorg` in nixGL.nix and reads
#      `xorg.{libX11,libxcb,libxshmfence}` in nixVulkanMesa (upstream PRs #223
#      and #226 fix it, but predate PR #227's pcre -> pcre2 switch). flake.nix
#      evaluates nixGL with a callPackage scope supplying those three attrs
#      from top-level pkgs, which silences the warning and survives eventual
#      removal of `pkgs.xorg`.
#
# What this test pins:
#   * No tracked .nix file reintroduces a `pkgs.xorg.*` or `xorg.*` reference.
#   * Evaluating every homeConfiguration emits zero `xorg` deprecation warnings
#     (checked with --max-jobs 0 --cores 1 so eval never starts a build).
#   * hyprland.nix's start hook still invokes `/bin/xrdb -merge` via `pkgs.xrdb`.
#
#   ./tests/xorg-deprecation.sh                # all hosts in flake.nix
#   ./tests/xorg-deprecation.sh utsuho shiori  # subset of hosts
set -u

REPO=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
fails=0; n=0

ok()  { n=$((n+1)); printf 'ok   %s\n' "$1"; }
bad() { n=$((n+1)); fails=$((fails+1)); printf 'FAIL %s\n     %s\n' "$1" "$2"; }

# 1. No tracked .nix file references `xorg.` in non-comment code (flake.nix
#    defines the three-key `xorg = { ... }` shim attrset for nixGL, never
#    `xorg.<attr>`).
hits=$(git -C "$REPO" grep -n 'xorg\.' -- '*.nix' | grep -vE '^[^:]+:[0-9]+:[[:space:]]*#' || true)
if [ -z "$hits" ]; then
  ok "no tracked .nix file references xorg.<attr>"
else
  bad "no tracked .nix file references xorg.<attr>" "$hits"
fi

# 2. Evaluate hosts and assert zero xorg deprecation warnings on stderr.
if [ "$#" -gt 0 ]; then
  hosts=("$@")
else
  mapfile -t hosts < <(
    nix eval --max-jobs 0 --cores 1 --json "$REPO#homeConfigurations" \
      --apply builtins.attrNames 2>"$D/hosts.err" | jq -r '.[]'
  )
  if [ "${#hosts[@]}" -eq 0 ]; then
    bad "list homeConfigurations" "$(cat "$D/hosts.err")"
    exit 1
  fi
fi

for h in "${hosts[@]}"; do
  if drv=$(nix eval --max-jobs 0 --cores 1 --raw \
        "$REPO#homeConfigurations.$h.activationPackage.drvPath" 2>"$D/$h.err"); then
    xorg_warns=$(grep -i 'xorg' "$D/$h.err" || true)
    if [ -z "$xorg_warns" ]; then
      ok "$h evaluates with zero xorg deprecation warnings ($drv)"
    else
      bad "$h evaluates with zero xorg deprecation warnings" "$xorg_warns"
    fi
  else
    bad "$h evaluates" "$(cat "$D/$h.err")"
  fi
done

# 3. hyprland.nix still wires `xrdb -merge` into the hyprland.start hook.
lua=$(nix eval --max-jobs 0 --cores 1 --raw \
  "$REPO#homeConfigurations.utsuho.config.xdg.configFile.\"hypr/hyprland.lua\".text" \
  2>"$D/hl.err" || true)
if grep -qE '/nix/store/[^/]+-xrdb-[^/]+/bin/xrdb -merge' <<<"$lua"; then
  ok "utsuho's hyprland config still invokes /bin/xrdb -merge"
else
  bad "utsuho's hyprland config still invokes /bin/xrdb -merge" \
    "not found (stderr: $(cat "$D/hl.err"))"
fi

echo
echo "$((n - fails))/$n passed"
[ "$fails" -eq 0 ]
