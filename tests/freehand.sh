#!/usr/bin/env bash
# Cases for freehand.nix:
#   * Every host gets `freehand-ai` in home.packages.
#   * Building `freehand-ai` on this host produces a working `freehand` binary
#     whose `--version` matches the derivation, passes `freehand doctor`, and
#     bundles `anthropic` <2 plus `google.auth` (Vertex extra).
#
# Usage:
#   ./tests/freehand.sh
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

  case " $pkgs " in
    *" freehand-ai "*) ok "$host has freehand-ai" ;;
    *) bad "$host is missing freehand-ai" ;;
  esac
done

host=$(cat /etc/hostname 2>/dev/null); host=${host:-$(uname -n)}
drv=$(nix eval --raw "$flake#homeConfigurations.$host.config.home.packages" \
  --apply 'ps: (builtins.head (builtins.filter (p: (p.pname or "") == "freehand-ai") ps)).drvPath') \
  || { echo "could not locate freehand-ai drvPath on $host" >&2; exit 1; }
want_version=$(nix eval --raw "$flake#homeConfigurations.$host.config.home.packages" \
  --apply 'ps: (builtins.head (builtins.filter (p: (p.pname or "") == "freehand-ai") ps)).version') \
  || { echo "could not locate freehand-ai version on $host" >&2; exit 1; }
# buildPythonApplication produces both `out` and `dist` outputs; select `out`.
out=$(nix-store --realise "$drv" | grep -v -- '-dist$' | head -n1) \
  || { echo "could not realise $drv" >&2; exit 1; }
[ -x "$out/bin/freehand" ] || { echo "missing executable $out/bin/freehand" >&2; exit 1; }

T=$(mktemp -d); trap 'rm -rf "$T"' EXIT
got_version=$(HOME="$T" FREEHAND_HOME="$T/.freehand" "$out/bin/freehand" --version 2>&1)
rc=$?
if [ "$rc" -eq 0 ] && case "$got_version" in *"freehand $want_version"*|*"$want_version"*) true ;; *) false ;; esac; then
  ok "built freehand runs and matches version $want_version ($got_version)"
else
  bad "freehand version (rc=$rc): got '$got_version', want '$want_version'"
fi

if HOME="$T" FREEHAND_HOME="$T/.freehand" OPENAI_API_KEY=test-placeholder "$out/bin/freehand" doctor >/dev/null 2>&1; then
  ok "freehand doctor passes"
else
  bad "freehand doctor failed"
fi

# Verify bundled Python dependencies inside freehand's wrapped entrypoint:
# anthropic <2 (upstream pin) and google.auth + requests (vertex extra).
wrapped="$out/bin/.freehand-wrapped"
py_check=$(
  python_bin=$(sed -n '1s|^#!||p' "$wrapped")
  "$python_bin" - "$wrapped" <<'PY' 2>&1
import ast, re, site, sys

src = open(sys.argv[1]).read()
m = re.search(r"site\.addsitedir\(p, k\), (\[.*?\]), site\._init_pathinfo", src)
assert m, "could not parse addsitedir list from wrapped entrypoint"
for p in ast.literal_eval(m.group(1)):
    site.addsitedir(p)

import anthropic, google.auth, requests
major = int(anthropic.__version__.split(".")[0])
assert major == 1, f"expected anthropic 1.x, got {anthropic.__version__}"
print(f"anthropic={anthropic.__version__}")
PY
)
if [ $? -eq 0 ]; then
  ok "freehand closure carries $py_check and google.auth/requests"
else
  bad "freehand dependency check failed: $py_check"
fi

[ "$fails" -eq 0 ]
