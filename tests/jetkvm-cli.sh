#!/usr/bin/env bash
# Cases for JetKVM CLI (`nix/jetkvm-cli.nix`, `flake.nix`, `home.nix`):
#   * Every host in `homeConfigurations` ships `jetkvm-cli` (`bin/jetkvm`) in
#     `home.packages`.
#   * `packages.x86_64-linux.jetkvm-cli` and `packages.aarch64-darwin.jetkvm-cli`
#     both evaluate with `meta.mainProgram == "jetkvm"`.
#   * Building `jetkvm-cli` for this host produces a working `bin/jetkvm` whose
#     `version --output=json` matches the derivation's version and carries
#     release commit metadata (not "dev"/"unknown").
#
#   ./tests/jetkvm-cli.sh                  # tests this checkout
#   ./tests/jetkvm-cli.sh /path/to/flake
set -u
set -o pipefail

FLAKE="${1:-$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)}"
[ -f "$FLAKE/flake.nix" ] || { echo "no flake.nix in: $FLAKE" >&2; exit 1; }
echo "testing $FLAKE"

fails=0; n=0
pass() { n=$((n+1)); echo "ok   $1"; }
fail() { n=$((n+1)); echo "FAIL $1: $2"; fails=$((fails+1)); }

hosts=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations" \
  --apply builtins.attrNames 2>/dev/null | jq -r '.[]') \
  || { echo "could not list homeConfigurations" >&2; exit 1; }
[ -n "$hosts" ] || { echo "this flake has no homeConfigurations" >&2; exit 1; }

for h in $hosts; do
  name=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$h.config.home.packages" \
    --apply 'ps: let m = builtins.filter (p: (p.meta.mainProgram or "") == "jetkvm") ps;
             in if m == [] then "" else (builtins.head m).name' 2>/dev/null) \
    || { fail "$h" "home.packages did not evaluate"; continue; }
  if [ -z "$name" ]; then
    fail "$h" "no package with meta.mainProgram == jetkvm in home.packages"
  elif [[ "$name" == jetkvm-cli-* ]]; then
    pass "$h: jetkvm-cli in home.packages ($name)"
  else
    fail "$h" "unexpected jetkvm package name: $name"
  fi
done

for sys in x86_64-linux aarch64-darwin; do
  prog=$(nix eval --max-jobs 0 --raw "$FLAKE#packages.$sys.jetkvm-cli.meta.mainProgram" 2>/dev/null) \
    || { fail "packages.$sys.jetkvm-cli" "did not evaluate"; continue; }
  if [ "$prog" = "jetkvm" ]; then
    pass "packages.$sys.jetkvm-cli exposes mainProgram=jetkvm"
  else
    fail "packages.$sys.jetkvm-cli" "want mainProgram=jetkvm, got ${prog:-<empty>}"
  fi
done

host=$(cat /etc/hostname 2>/dev/null || uname -n)
if ! grep -qx "$host" <<<"$hosts"; then
  host=$(head -n1 <<<"$hosts")
fi

drv=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$host.config.home.packages" \
  --apply 'ps: (builtins.head (builtins.filter (p: (p.meta.mainProgram or "") == "jetkvm") ps)).drvPath') \
  || { echo "could not locate jetkvm-cli drvPath on $host" >&2; exit 1; }
want_version=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$host.config.home.packages" \
  --apply 'ps: (builtins.head (builtins.filter (p: (p.meta.mainProgram or "") == "jetkvm") ps)).version') \
  || { echo "could not locate jetkvm-cli version on $host" >&2; exit 1; }
out=$(nix build --no-link --print-out-paths "${drv}^out") \
  || { echo "could not build jetkvm-cli for $host" >&2; exit 1; }

if [ -x "$out/bin/jetkvm" ]; then
  pass "$host: bin/jetkvm is executable"
else
  fail "$host" "bin/jetkvm missing or not executable in $out"
fi

T=$(mktemp -d); trap 'rm -rf "$T"' EXIT
ver_json=$(HOME="$T" "$out/bin/jetkvm" version --output=json 2>/dev/null) \
  || { fail "$host" "jetkvm version --output=json failed"; ver_json=""; }

got_version=$(jq -r '.data.version // ""' <<<"$ver_json" 2>/dev/null || true)
got_commit=$(jq -r '.data.commit // ""' <<<"$ver_json" 2>/dev/null || true)

if [ "$got_version" = "$want_version" ]; then
  pass "$host: jetkvm version matches derivation ($got_version)"
else
  fail "$host" "jetkvm version mismatch: want $want_version, got ${got_version:-<empty>}"
fi

if [ -n "$got_commit" ] && [ "$got_commit" != "unknown" ]; then
  pass "$host: jetkvm embeds release commit ($got_commit)"
else
  fail "$host" "jetkvm commit metadata missing (got ${got_commit:-<empty>})"
fi

echo "$((n-fails))/$n passed"
[ "$fails" -eq 0 ]
