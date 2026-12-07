#!/usr/bin/env bash
# Cases for which coding-agent CLIs land on which hosts:
#
#   * codex is on every host (programs.codex), with a writable config: codex
#     records project trust in ~/.codex/config.toml itself.
#   * agy is on every host (antigravity.nix, programs.antigravity-cli):
#     Orca's terminal tab launches it from PATH and its Antigravity chat reads
#     the settings.json the module seeds.
#   * cursor-agent (package, ~/.cursor/*, worker unit) is utsuho-only.
#
# Evaluation only (--max-jobs 0): this never builds a derivation. An optional
# first argument is the flake ref to test (default: this checkout), so the same
# cases can be run against an older commit:
#
#   ./tests/agent-clis.sh
#   ./tests/agent-clis.sh "git+file://$PWD?rev=$(git rev-parse HEAD~1)"
set -u

repo="$(cd "$(dirname "$0")/.." && pwd)"
flake="${1:-$repo}"

fails=0; n=0
ok()  { n=$((n+1)); printf 'ok %d - %s\n' "$n" "$1"; }
bad() { n=$((n+1)); fails=$((fails+1)); printf 'FAIL %d - %s\n' "$n" "$1"; }

ev() { # ev <host> <attr-path> [apply] -- raw eval under config.
  nix eval --max-jobs 0 --raw "$flake#homeConfigurations.$1.config.$2" ${3:+--apply "$3"}
}
names() { # names <host> -- space-separated pnames of home.packages
  ev "$1" home.packages 'ps: builtins.concatStringsSep " " (map (p: p.pname or p.name or "") ps)'
}
files() { # files <host> -- newline-separated home.file targets
  ev "$1" home.file 'fs: builtins.concatStringsSep "\n" (map (f: f.target) (builtins.attrValues fs))'
}

hosts="utsuho fujiwara shiori chiyari kyuusaku mari"

for host in $hosts; do
  have=$(names "$host") || { echo "could not evaluate $host" >&2; exit 1; }
  fl=$(files "$host") || { echo "could not evaluate $host home.file" >&2; exit 1; }

  case " $have " in *" codex "*) ok "$host has codex" ;; *) bad "$host is missing codex" ;; esac
  case " $have " in *" antigravity-cli "*)
    ok "$host has agy (antigravity-cli)" ;;
  *) bad "$host is missing agy (antigravity-cli)" ;; esac


  cursor_pkg=no; case " $have " in *" cursor-agent-cli "*) cursor_pkg=yes ;; esac
  cursor_files=no; printf '%s\n' "$fl" | grep -q '^\.cursor/' && cursor_files=yes
  cursor_unit=$(ev "$host" systemd.user.services 's: if s ? "cursor-agent-worker@" then "yes" else "no"')
  want=no; [ "$host" = utsuho ] && want=yes
  if [ "$cursor_pkg/$cursor_files/$cursor_unit" = "$want/$want/$want" ]; then
    ok "$host cursor-agent (package/~/.cursor/unit): $want"
  else
    bad "$host cursor-agent package/~/.cursor/unit: want $want/$want/$want, got $cursor_pkg/$cursor_files/$cursor_unit"
  fi
done

mut=$(ev shiori programs.codex.mutableSettings 'b: if b then "true" else "false"' 2>/dev/null)
if [ "$mut" = true ]; then ok "codex config is writable (mutableSettings)"
else bad "codex mutableSettings: want true, got ${mut:-<unset>}"; fi

[ "$fails" -eq 0 ]
