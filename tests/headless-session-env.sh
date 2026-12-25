#!/usr/bin/env bash
# Cases for desktop/Wayland session variable scoping in env.nix, home.nix, and
# zsh.nix:
#   * Desktop Linux (Hyprland) hosts export Wayland toolkit variables
#     (QT_QPA_PLATFORM=wayland, QT_WAYLAND_DISABLE_WINDOWDECORATION=1,
#     MOZ_ENABLE_WAYLAND=1, MOZ_LEGACY_PROFILES=1, _JAVA_AWT_WM_NONREPARENTING=1)
#     in both home.sessionVariables and systemd.user.sessionVariables, and
#     export QT_STYLE_OVERRIDE=gtk and GTK_OVERLAY_SCROLLING=0 (without a
#     duplicate MOZ_ENABLE_WAYLAND) in programs.zsh.initContent.
#   * Headless Linux hosts (such as fujiwara running orca-serve under Xvfb :99,
#     chiyari, and kyuusaku) omit all Wayland/desktop toolkit variables and
#     HiDPI overrides (QT_FONT_DPI, GDK_DPI_SCALE, BROWSER, GIO_EXTRA_MODULES)
#     from home.sessionVariables, systemd.user.sessionVariables, and
#     programs.zsh.initContent so Qt/GTK clients are never forced off Xvfb onto
#     a nonexistent Wayland compositor.
#   * Darwin hosts (mari) omit Linux Wayland/Qt/GTK variables from
#     home.sessionVariables and programs.zsh.initContent.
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
zsh_desktop_vars='[ "QT_STYLE_OVERRIDE=gtk" "GTK_OVERLAY_SCROLLING=0" ]'
zsh_forbidden_non_desktop='[ "MOZ_ENABLE_WAYLAND" "QT_STYLE_OVERRIDE" "GTK_OVERLAY_SCROLLING" "QT_QPA_PLATFORM" "QT_WAYLAND_DISABLE_WINDOWDECORATION" "MOZ_LEGACY_PROFILES" "_JAVA_AWT_WM_NONREPARENTING" ]'

for h in $hosts; do
  info=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.$h" --apply "cfg: let
      c = cfg.config;
      isDarwin = cfg.pkgs.stdenv.hostPlatform.isDarwin;
      isLinuxDesktop = !isDarwin && c.wayland.windowManager.hyprland.enable;
      hv = c.home.sessionVariables;
      sv = c.systemd.user.sessionVariables;
      zi = c.programs.zsh.initContent;
      hasSubstr = s: needle: builtins.match (\".*\" + needle + \".*\") s != null;
      wvars = $wayland_vars;
      fvars = $headless_forbidden;
      zdvars = $zsh_desktop_vars;
      zfvars = $zsh_forbidden_non_desktop;
    in {
      inherit isDarwin isLinuxDesktop;
      qtPlatformHome = hv.QT_QPA_PLATFORM or null;
      qtPlatformSystemd = sv.QT_QPA_PLATFORM or null;
      missingWaylandHome = builtins.filter (k: !(hv ? \${k})) wvars;
      missingWaylandSystemd = builtins.filter (k: !(sv ? \${k})) wvars;
      leakedHome = builtins.filter (k: hv ? \${k}) fvars;
      leakedSystemd = builtins.filter (k: sv ? \${k}) fvars;
      leakedDarwinWayland = builtins.filter (k: hv ? \${k}) wvars;
      missingZshDesktop = builtins.filter (k: !(hasSubstr zi (\"export \" + k))) zdvars;
      zshHasDupMozWayland = hasSubstr zi \"MOZ_ENABLE_WAYLAND\";
      leakedZsh = builtins.filter (k: hasSubstr zi k) zfvars;
    }" 2>/dev/null) || { fail "$h" "failed to evaluate sessionVariables/zsh.initContent"; continue; }

  is_darwin=$(jq -r '.isDarwin' <<<"$info")
  is_linux_desktop=$(jq -r '.isLinuxDesktop' <<<"$info")

  if [ "$is_darwin" = "true" ]; then
    leaked=$(jq -r '.leakedDarwinWayland | join(" ")' <<<"$info")
    if [ -z "$leaked" ]; then
      pass "$h (darwin): omits Linux Wayland sessionVariables"
    else
      fail "$h (darwin)" "unexpected Wayland vars in home.sessionVariables: $leaked"
    fi
    leaked_z=$(jq -r '.leakedZsh | join(" ")' <<<"$info")
    if [ -z "$leaked_z" ]; then
      pass "$h (darwin): programs.zsh.initContent omits Linux Wayland/Qt/GTK exports"
    else
      fail "$h (darwin) programs.zsh.initContent" "leaked vars: $leaked_z"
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
    miss_z=$(jq -r '.missingZshDesktop | join(" ")' <<<"$info")
    dup_moz=$(jq -r '.zshHasDupMozWayland' <<<"$info")
    if [ -z "$miss_z" ] && [ "$dup_moz" = "false" ]; then
      pass "$h (desktop Linux): programs.zsh.initContent exports QT_STYLE_OVERRIDE/GTK_OVERLAY_SCROLLING without duplicate MOZ_ENABLE_WAYLAND"
    else
      fail "$h (desktop Linux) programs.zsh.initContent" "missing=[$miss_z] dupMozWayland=$dup_moz"
    fi
  else
    leaked_h=$(jq -r '.leakedHome | join(" ")' <<<"$info")
    leaked_s=$(jq -r '.leakedSystemd | join(" ")' <<<"$info")
    leaked_z=$(jq -r '.leakedZsh | join(" ")' <<<"$info")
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
    if [ -z "$leaked_z" ]; then
      pass "$h (headless Linux): programs.zsh.initContent omits Wayland/Qt/GTK desktop exports"
    else
      fail "$h (headless Linux) programs.zsh.initContent" "leaked vars: $leaked_z"
    fi
  fi
done

echo "$((n-fails))/$n passed"
[ "$fails" -eq 0 ]
