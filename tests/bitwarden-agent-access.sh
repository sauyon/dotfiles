#!/usr/bin/env bash
# Cases for bitwarden-agent-access.nix:
#   * Every host gets `bitwarden-agent-access` (`aac`) and `bitwarden-cli`
#     (`bw`) in home.packages (`aac listen` shells out to `bw` and tells
#     unauthenticated users to run `bw login`).
#   * Every host installs the `agent-access` skill in .agents/skills,
#     .claude/skills, and .gemini/config/skills; .cursor/skills only on utsuho
#     (matching isCursorHost / tests/agent-clis.sh).
#   * Building `bitwarden-agent-access` for this host produces a working `aac`
#     wrapper whose `--version` matches the derivation, puts `bitwarden-cli`
#     and `which` on PATH, and ships a non-empty SKILL.md.
#
# Usage:
#   ./tests/bitwarden-agent-access.sh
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
  pkgs=$(ev "$host" home.packages 'ps: builtins.concatStringsSep " " (map (p: p.pname or p.name or "") ps)') \
    || { echo "could not evaluate $host home.packages" >&2; exit 1; }
  files=$(ev "$host" home.file 'fs: builtins.concatStringsSep "\n" (map (f: f.target) (builtins.attrValues fs))') \
    || { echo "could not evaluate $host home.file" >&2; exit 1; }

  case " $pkgs " in
    *" bitwarden-agent-access "*) ok "$host has bitwarden-agent-access" ;;
    *) bad "$host is missing bitwarden-agent-access" ;;
  esac
  case " $pkgs " in
    *" bitwarden-cli "*) ok "$host has bitwarden-cli" ;;
    *) bad "$host is missing bitwarden-cli" ;;
  esac

  for dir in .agents/skills .claude/skills .gemini/config/skills; do
    if printf '%s\n' "$files" | grep -Fxq "$dir/agent-access"; then
      ok "$host installs $dir/agent-access"
    else
      bad "$host is missing $dir/agent-access"
    fi
  done

  has_cursor=no
  printf '%s\n' "$files" | grep -Fxq ".cursor/skills/agent-access" && has_cursor=yes
  want_cursor=no; [ "$host" = utsuho ] && want_cursor=yes
  if [ "$has_cursor" = "$want_cursor" ]; then
    ok "$host .cursor/skills/agent-access: $want_cursor"
  else
    bad "$host .cursor/skills/agent-access: want $want_cursor, got $has_cursor"
  fi
done

host=$(cat /etc/hostname 2>/dev/null); host=${host:-$(uname -n)}
drv=$(nix eval --raw "$flake#homeConfigurations.$host.config.home.packages" \
  --apply 'ps: (builtins.head (builtins.filter (p: (p.pname or "") == "bitwarden-agent-access") ps)).drvPath') \
  || { echo "could not locate bitwarden-agent-access drvPath on $host" >&2; exit 1; }
want_version=$(nix eval --raw "$flake#homeConfigurations.$host.config.home.packages" \
  --apply 'ps: (builtins.head (builtins.filter (p: (p.pname or "") == "bitwarden-agent-access") ps)).version') \
  || { echo "could not locate bitwarden-agent-access version on $host" >&2; exit 1; }
out=$(nix-store --realise "$drv" | tail -1) \
  || { echo "could not realise $drv" >&2; exit 1; }

got_version=$("$out/bin/aac" --version 2>&1)
rc=$?
if [ "$rc" -eq 0 ] && case "$got_version" in *"aac $want_version"*|*"$want_version"*) true ;; *) false ;; esac; then
  ok "built aac runs and matches version $want_version ($got_version)"
else
  bad "aac version (rc=$rc): got '$got_version', want '$want_version'"
fi

if grep -q 'bitwarden-cli-[^/]*/bin' "$out/bin/aac" && grep -q 'which-[^/]*/bin' "$out/bin/aac"; then
  ok "aac wrapper puts bitwarden-cli and which on PATH"
else
  bad "aac wrapper is missing bitwarden-cli or which on PATH"
fi

skill="$out/share/bitwarden-agent-access/skills/agent-access/SKILL.md"
if [ -s "$skill" ] && grep -q '^name: agent-access$' "$skill"; then
  ok "bitwarden-agent-access ships share/bitwarden-agent-access/skills/agent-access/SKILL.md"
else
  bad "bitwarden-agent-access SKILL.md missing or malformed in $out"
fi

[ "$fails" -eq 0 ]
