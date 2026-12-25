#!/usr/bin/env bash
# Cases for desktop/Wayland session variable scoping in env.nix and home.nix:
#   * Desktop Linux (Hyprland) hosts export Wayland toolkit variables
#     (QT_QPA_PLATFORM=wayland, QT_WAYLAND_DISABLE_WINDOWDECORATION=1,
#     MOZ_ENABLE_WAYLAND=1, MOZ_LEGACY_PROFILES=1, _JAVA_AWT_WM_NONREPARENTING=1)
#     in both home.sessionVariables and systemd.user.sessionVariables.
#   * Headless Linux hosts (such as fujiwara running orca-serve under Xvfb :99,
#     chiyari, and kyuusaku) omit all Wayland/desktop toolkit variables and
#     HiDPI overrides (QT_FONT_DPI, GDK_DPI_SCALE, BROWSER, GIO_EXTRA_MODULES)
#     from both home.sessionVariables and systemd.user.sessionVariables so Qt
#     clients are never forced off Xvfb onto a nonexistent Wayland compositor.
#   * Darwin hosts (mari) omit Linux Wayland variables from home.sessionVariables.
#
#   ./tests/headless-session-env.sh            # tests this checkout
#   ./tests/headless-session-env.sh /path/to/flake
set -u
set -o pipefail

FLAKE="${1:-$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)}"
[ -f "$FLAKE/flake.nix" ] || { echo "no flake.nix in: $FLAKE" >&2; exit 1; }
command -v jq >/dev/null 2>&1 || { echo "need jq on PATH" >&2; exit 1; }
echo "testing $FLAKE"

fails=0; n=0
pass() { n=$((n+1)); echo "ok   $1"; }
fail() { n=$((n+1)); echo "FAIL $1: $2"; fails=$((fails+1)); }

hosts=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations" \
  --apply builtins.attrNames 2>/dev/null | jq -r '.[]') \
  || { echo "could not list homeConfigurations" >&2; exit 1; }
[ -n "$hosts" ] || { echo "this flake has no homeConfigurations" >&2; exit 1; }

wayland_vars='[ "QT_QPA_PLATFORM" "QT_WAYLAND_DISABLE_WINDOWDECORATION" "MOZ_ENABLE_WAYLAND" "MOZ_LEGACY_PROFILES" "_JAVA_AWT_WM_NONREPARENTING" ]'
headless_forbidden='[ "QT_QPA_PLATFORM" "QT_WAYLAND_DISABLE_WINDOWDECORATION" "MOZ_ENABLE_WAYLAND" "MOZ_LEGACY_PROFILES" "_JAVA_AWT_WM_NONREPARENTING" "QT_FONT_DPI" "GDK_DPI_SCALE" "BROWSER" "GIO_EXTRA_MODULES" ]'

for h in $hosts; do
  info=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.$h" --apply "cfg: let
      c = cfg.config;
      isDarwin = cfg.pkgs.stdenv.hostPlatform.isDarwin;
      isLinuxDesktop = !isDarwin && c.wayland.windowManager.hyprland.enable;
      hv = c.home.sessionVariables;
      sv = c.systemd.user.sessionVariables;
      wvars = $wayland_vars;
      fvars = $headless_forbidden;
    in {
      inherit isDarwin isLinuxDesktop;
      qtPlatformHome = hv.QT_QPA_PLATFORM or null;
      qtPlatformSystemd = sv.QT_QPA_PLATFORM or null;
      missingWaylandHome = builtins.filter (k: !(hv ? \${k})) wvars;
      missingWaylandSystemd = builtins.filter (k: !(sv ? \${k})) wvars;
      leakedHome = builtins.filter (k: hv ? \${k}) fvars;
      leakedSystemd = builtins.filter (k: sv ? \${k}) fvars;
      leakedDarwinWayland = builtins.filter (k: hv ? \${k}) wvars;
    }" 2>/dev/null) || { fail "$h" "failed to evaluate sessionVariables"; continue; }

  is_darwin=$(jq -r '.isDarwin' <<<"$info")
  is_linux_desktop=$(jq -r '.isLinuxDesktop' <<<"$info")

  if [ "$is_darwin" = "true" ]; then
    leaked=$(jq -r '.leakedDarwinWayland | join(" ")' <<<"$info")
    if [ -z "$leaked" ]; then
      pass "$h (darwin): omits Linux Wayland sessionVariables"
    else
      fail "$h (darwin)" "unexpected Wayland vars in home.sessionVariables: $leaked"
    fi
  elif [ "$is_linux_desktop" = "true" ]; then
    miss_h=$(jq -r '.missingWaylandHome | join(" ")' <<<"$info")
    miss_s=$(jq -r '.missingWaylandSystemd | join(" ")' <<<"$info")
    qt_h=$(jq -r '.qtPlatformHome' <<<"$info")
    qt_s=$(jq -r '.qtPlatformSystemd' <<<"$info")
    if [ -z "$miss_h" ] && [ "$qt_h" = "wayland" ]; then
      pass "$h (desktop Linux): home.sessionVariables exports Wayland toolkit vars"
    else
      fail "$h (desktop Linux) home.sessionVariables" "missing=[$miss_h] QT_QPA_PLATFORM=$qt_h"
    fi
    if [ -z "$miss_s" ] && [ "$qt_s" = "wayland" ]; then
      pass "$h (desktop Linux): systemd.user.sessionVariables exports Wayland toolkit vars"
    else
      fail "$h (desktop Linux) systemd.user.sessionVariables" "missing=[$miss_s] QT_QPA_PLATFORM=$qt_s"
    fi
  else
    leaked_h=$(jq -r '.leakedHome | join(" ")' <<<"$info")
    leaked_s=$(jq -r '.leakedSystemd | join(" ")' <<<"$info")
    if [ -z "$leaked_h" ]; then
      pass "$h (headless Linux): home.sessionVariables omits Wayland/desktop/HiDPI vars"
    else
      fail "$h (headless Linux) home.sessionVariables" "leaked vars: $leaked_h"
    fi
    if [ -z "$leaked_s" ]; then
      pass "$h (headless Linux): systemd.user.sessionVariables omits Wayland/desktop/HiDPI vars"
    else
      fail "$h (headless Linux) systemd.user.sessionVariables" "leaked vars: $leaked_s"
    fi
  fi
done

echo "$((n-fails))/$n passed"
[ "$fails" -eq 0 ]
