#!/usr/bin/env bash
# Cases for ko-auth (`nix/ko-auth.nix`, `flake.nix`, `home.nix`):
#   * Every host in `homeConfigurations` ships `ko-auth` (`bin/ko-auth`) in
#     `home.packages`.
#   * `packages.x86_64-linux.ko-auth` and `packages.aarch64-darwin.ko-auth`
#     both evaluate with `meta.mainProgram == "ko-auth"`.
#   * `flake.lock` pins the `kube` input to a full 40-char commit rev and
#     `narHash`.
#   * Building `ko-auth` for this host produces a working, statically linked
#     `bin/ko-auth` whose `--help` exposes all subcommands (`request`,
#     `gcp-exec`, `kube-exec`, `mail-exec`, `token`, `status`, `revoke`), each
#     subcommand prints its flag usage (including mail scopes and
#     `-mail-send-file`), and CLI argv secret flags are rejected fail-closed.
#
#   ./tests/ko-auth.sh                  # tests this checkout
#   ./tests/ko-auth.sh /path/to/flake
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
    --apply 'ps: let m = builtins.filter (p: (p.meta.mainProgram or "") == "ko-auth") ps;
             in if m == [] then "" else (builtins.head m).name' 2>/dev/null) \
    || { fail "$h" "home.packages did not evaluate"; continue; }
  if [ -z "$name" ]; then
    fail "$h" "no package with meta.mainProgram == ko-auth in home.packages"
  elif [[ "$name" == ko-auth-* ]]; then
    pass "$h: ko-auth in home.packages ($name)"
  else
    fail "$h" "unexpected ko-auth package name: $name"
  fi
done

for sys in x86_64-linux aarch64-darwin; do
  prog=$(nix eval --max-jobs 0 --raw "$FLAKE#packages.$sys.ko-auth.meta.mainProgram" 2>/dev/null) \
    || { fail "packages.$sys.ko-auth" "did not evaluate"; continue; }
  if [ "$prog" = "ko-auth" ]; then
    pass "packages.$sys.ko-auth exposes mainProgram=ko-auth"
  else
    fail "packages.$sys.ko-auth" "want mainProgram=ko-auth, got ${prog:-<empty>}"
  fi
done

kube_rev=$(jq -r '.nodes.kube.locked.rev // ""' "$FLAKE/flake.lock" 2>/dev/null || true)
kube_hash=$(jq -r '.nodes.kube.locked.narHash // ""' "$FLAKE/flake.lock" 2>/dev/null || true)
if [[ "$kube_rev" =~ ^[0-9a-f]{40}$ ]] && [[ "$kube_hash" == sha256-* ]]; then
  pass "flake.lock pins kube ($kube_rev, $kube_hash)"
else
  fail "flake.lock" "kube pin incomplete (rev=${kube_rev:-<empty>}, narHash=${kube_hash:-<empty>})"
fi

host=$(cat /etc/hostname 2>/dev/null || uname -n)
if ! grep -qx "$host" <<<"$hosts"; then
  host=$(head -n1 <<<"$hosts")
fi

drv=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$host.config.home.packages" \
  --apply 'ps: (builtins.head (builtins.filter (p: (p.meta.mainProgram or "") == "ko-auth") ps)).drvPath') \
  || { echo "could not locate ko-auth drvPath on $host" >&2; exit 1; }
out=$(nix build --no-link --print-out-paths "${drv}^out") \
  || { echo "could not build ko-auth for $host" >&2; exit 1; }

bin="$out/bin/ko-auth"
if [ -x "$bin" ]; then
  pass "$host: bin/ko-auth is executable ($out)"
else
  fail "$host" "bin/ko-auth missing or not executable in $out"
fi

if [ "$(uname -s)" = "Linux" ] && command -v file >/dev/null 2>&1; then
  file_desc=$(file "$bin" 2>/dev/null || true)
  if [[ "$file_desc" == *"statically linked"* ]]; then
    pass "$host: bin/ko-auth is statically linked (CGO_ENABLED=0)"
  else
    fail "$host" "expected statically linked binary, got: $file_desc"
  fi
fi

T=$(mktemp -d); trap 'rm -rf "$T"' EXIT

help_out=$(HOME="$T" XDG_RUNTIME_DIR="$T" "$bin" --help 2>&1)
help_rc=$?
if [ "$help_rc" -eq 0 ]; then
  pass "$host: ko-auth --help exits 0"
else
  fail "$host" "ko-auth --help exited $help_rc"
fi

for sub in request gcp-exec kube-exec mail-exec token status revoke; do
  if grep -Fq "$sub" <<<"$help_out"; then
    pass "$host: --help documents subcommand $sub"
  else
    fail "$host" "--help missing subcommand $sub"
  fi

  sub_out=$(HOME="$T" XDG_RUNTIME_DIR="$T" "$bin" "$sub" --help 2>&1 || true)
  if grep -Fq "Usage of $sub:" <<<"$sub_out"; then
    pass "$host: ko-auth $sub --help prints usage"
  else
    fail "$host" "ko-auth $sub --help missing 'Usage of $sub:' (got: $sub_out)"
  fi
done

for sub in request mail-exec token; do
  sub_out=$(HOME="$T" XDG_RUNTIME_DIR="$T" "$bin" "$sub" --help 2>&1 || true)
  for tok in -mail-send-file mail:read mail:send; do
    if grep -Fq -- "$tok" <<<"$sub_out"; then
      pass "$host: ko-auth $sub --help documents $tok"
    else
      fail "$host" "ko-auth $sub --help missing '$tok'"
    fi
  done
done

secret_out=$(HOME="$T" XDG_RUNTIME_DIR="$T" "$bin" --secret=test 2>&1)
secret_rc=$?
if [ "$secret_rc" -eq 2 ] && grep -Fq "refusing secret on CLI argv" <<<"$secret_out"; then
  pass "$host: ko-auth rejects --secret on argv (exit 2)"
else
  fail "$host" "expected argv secret rejection exit 2, got rc=$secret_rc output=$secret_out"
fi

unknown_out=$(HOME="$T" XDG_RUNTIME_DIR="$T" "$bin" nonexistent-subcommand 2>&1)
unknown_rc=$?
if [ "$unknown_rc" -eq 2 ] && grep -Fq "unknown subcommand" <<<"$unknown_out"; then
  pass "$host: ko-auth rejects unknown subcommand (exit 2)"
else
  fail "$host" "expected unknown subcommand exit 2, got rc=$unknown_rc output=$unknown_out"
fi

echo "$((n-fails))/$n passed"
[ "$fails" -eq 0 ]
