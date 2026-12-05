#!/usr/bin/env bash
# Cases for rex.nix:
#   * Every host enables `programs.rex` and installs `rex` in home.packages
#     along with the xterm-rex / rex terminfo entries under ~/.terminfo.
#   * Linux hosts enable `services.rex` (systemd user service) and `sshGuard`,
#     and wrap `rex` with host-libnss-systemd; Darwin (`mari`) disables both
#     `services.rex` and `sshGuard` and leaves the signed binary unwrapped.
#   * Every host installs the `rex` agent skill in .agents/skills,
#     .claude/skills, and .gemini/config/skills; .cursor/skills only on utsuho
#     (matching isCursorHost / tests/agent-clis.sh), plus zsh completion.
#   * Claude's SessionStart hooks include Rex's session-start hook.
#   * Building `rex` and `rex-assets` on this host produces a working `rex`
#     binary, a `rex-open` symlink whose argv[0] selects `rex open`, the
#     host-libnss-systemd wrapper, a valid SKILL.md, and zsh completion.
#
# Usage:
#   ./tests/rex.sh
set -u
set -o pipefail

repo="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
flake="${1:-$repo}"

fails=0; n=0
ok()  { n=$((n+1)); printf 'ok %d - %s\n' "$n" "$1"; }
bad() { n=$((n+1)); fails=$((fails+1)); printf 'FAIL %d - %s\n' "$n" "$1"; }

ev() { # ev <host> <attr-path> [apply]
  nix eval --max-jobs 0 --raw "$flake#homeConfigurations.$1.config.$2" ${3:+--apply "$3"}
}

hosts="utsuho fujiwara shiori chiyari kyuusaku mari"

for host in $hosts; do
  rex_enabled=$(ev "$host" programs.rex.enable 'b: if b then "yes" else "no"') \
    || { echo "could not evaluate $host programs.rex.enable" >&2; exit 1; }
  svc_enabled=$(ev "$host" services.rex.enable 'b: if b then "yes" else "no"') \
    || { echo "could not evaluate $host services.rex.enable" >&2; exit 1; }
  ssh_guard=$(ev "$host" programs.rex.sshGuard 'b: if b then "yes" else "no"') \
    || { echo "could not evaluate $host programs.rex.sshGuard" >&2; exit 1; }
  rex_name=$(ev "$host" programs.rex.package.name) \
    || { echo "could not evaluate $host programs.rex.package.name" >&2; exit 1; }
  files=$(ev "$host" home.file 'fs: builtins.concatStringsSep "\n" (map (f: f.target) (builtins.attrValues fs))') \
    || { echo "could not evaluate $host home.file" >&2; exit 1; }

  if [ "$rex_enabled" = yes ]; then
    ok "$host enables programs.rex"
  else
    bad "$host does not enable programs.rex"
  fi

  case "$host" in
    mari)
      if [ "$svc_enabled" = no ] && [ "$ssh_guard" = no ]; then
        ok "$host (darwin) disables services.rex and sshGuard"
      else
        bad "$host (darwin): services.rex=$svc_enabled sshGuard=$ssh_guard (want no/no)"
      fi
      case "$rex_name" in
        *-host-nss) bad "$host (darwin) wrapped rex with host-nss: $rex_name" ;;
        rex-*) ok "$host (darwin) leaves signed rex unwrapped ($rex_name)" ;;
        *) bad "$host (darwin) unexpected rex package name: $rex_name" ;;
      esac
      ;;
    *)
      if [ "$svc_enabled" = yes ] && [ "$ssh_guard" = yes ]; then
        ok "$host (linux) enables services.rex and sshGuard"
      else
        bad "$host (linux): services.rex=$svc_enabled sshGuard=$ssh_guard (want yes/yes)"
      fi
      case "$rex_name" in
        rex-*-host-nss) ok "$host (linux) wraps rex with host-nss ($rex_name)" ;;
        *) bad "$host (linux) rex is not wrapped with host-nss: $rex_name" ;;
      esac
      ;;
  esac

  for ti in .terminfo/x/xterm-rex .terminfo/78/xterm-rex .terminfo/r/rex .terminfo/72/rex; do
    if printf '%s\n' "$files" | grep -Fxq "$ti"; then
      ok "$host installs $ti"
    else
      bad "$host is missing $ti"
    fi
  done

  for dir in .agents/skills .claude/skills .gemini/config/skills; do
    if printf '%s\n' "$files" | grep -Fxq "$dir/rex"; then
      ok "$host installs $dir/rex"
    else
      bad "$host is missing $dir/rex"
    fi
  done

  has_cursor=no
  printf '%s\n' "$files" | grep -Fxq ".cursor/skills/rex" && has_cursor=yes
  want_cursor=no; [ "$host" = utsuho ] && want_cursor=yes
  if [ "$has_cursor" = "$want_cursor" ]; then
    ok "$host .cursor/skills/rex: $want_cursor"
  else
    bad "$host .cursor/skills/rex: want $want_cursor, got $has_cursor"
  fi

  if printf '%s\n' "$files" | grep -Fxq ".local/share/zsh/site-functions/_rex"; then
    ok "$host installs .local/share/zsh/site-functions/_rex"
  else
    bad "$host is missing .local/share/zsh/site-functions/_rex"
  fi

  claude_hooks=$(ev "$host" programs.claude-code.settings.hooks.SessionStart 'builtins.toJSON') \
    || { echo "could not evaluate $host claude SessionStart hooks" >&2; exit 1; }
  case "$claude_hooks" in
    *"rex __internal session-start"*) ok "$host wires Rex Claude SessionStart hook" ;;
    *) bad "$host is missing Rex Claude SessionStart hook" ;;
  esac
done

host=$(cat /etc/hostname 2>/dev/null); host=${host:-$(uname -n)}
drv=$(nix eval --raw "$flake#homeConfigurations.$host.config.programs.rex.package.drvPath") \
  || { echo "could not locate rex drvPath on $host" >&2; exit 1; }
want_version=$(nix eval --raw "$flake#homeConfigurations.$host.config.programs.rex.package.version") \
  || { echo "could not locate rex version on $host" >&2; exit 1; }
out=$(nix-store --realise "$drv" | tail -1) \
  || { echo "could not realise $drv" >&2; exit 1; }

T=$(mktemp -d); trap 'rm -rf "$T"' EXIT
got_version=$(HOME="$T" "$out/bin/rex" version 2>&1)
case "$got_version" in
  *"rex $want_version"*) ok "built rex runs and matches version $want_version" ;;
  *) bad "rex version: got '$got_version', want 'rex $want_version'" ;;
esac

rex_open_help=$(HOME="$T" "$out/bin/rex-open" --help 2>&1)
case "$rex_open_help" in
  *"Open URLs and files"*) ok "rex-open preserves argv[0] and dispatches to rex open" ;;
  *) bad "rex-open did not dispatch to rex open: $rex_open_help" ;;
esac

if grep -aq 'host-libnss-systemd/lib' "$out/bin/rex"; then
  ok "wrapped rex binary carries host-libnss-systemd LD_LIBRARY_PATH"
else
  bad "wrapped rex binary is missing host-libnss-systemd LD_LIBRARY_PATH"
fi

assets_drv=$(nix eval --raw "$flake#homeConfigurations.$host.config.xdg.dataFile.\"zsh/site-functions/_rex\".source" \
  --apply 's: builtins.head (builtins.attrNames (builtins.getContext (toString s)))') \
  || { echo "could not locate rex-assets drvPath on $host" >&2; exit 1; }
assets_out=$(nix-store --realise "$assets_drv" | tail -1) \
  || { echo "could not realise $assets_drv" >&2; exit 1; }

if [ -s "$assets_out/share/rex/skills/rex/SKILL.md" ] && grep -q '^name: rex$' "$assets_out/share/rex/skills/rex/SKILL.md"; then
  ok "rex-assets ships share/rex/skills/rex/SKILL.md"
else
  bad "rex SKILL.md missing or malformed in $assets_out"
fi

if [ -s "$assets_out/share/zsh/site-functions/_rex" ] && grep -q '^#compdef rex$' "$assets_out/share/zsh/site-functions/_rex"; then
  ok "rex-assets ships share/zsh/site-functions/_rex"
else
  bad "rex zsh completion missing or malformed in $assets_out"
fi

[ "$fails" -eq 0 ]
