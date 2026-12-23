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
#     `gcp-exec`, `gcp-config`, `device-jwks-changed`, `kube-exec`, `mail-exec`,
#     `token`, `status`, `revoke`), each subcommand prints its flag usage
#     (including GCP admin/KMS decrypt scopes, mail scopes, `-mail-send-file`,
#     `kube:secrets`, `kube:breakglass`, and `-namespace`), `gcp-config` emits
#     keyless external-account JSON without network access,
#     `kube:secrets` / `--namespace` / `kube:breakglass` validation holds,
#     `gcp-exec` / `kube-exec` fail closed without a cached session with an
#     actionable `ko-auth request ... --reason` error, explicit non-empty
#     `--reason` is enforced on `request` / `mail-exec` / `token`, and CLI
#     argv secret flags are rejected fail-closed.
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

for sub in request gcp-exec gcp-config device-jwks-changed kube-exec mail-exec token status revoke; do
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

gcp_exec_help=$(HOME="$T" XDG_RUNTIME_DIR="$T" "$bin" gcp-exec --help 2>&1 || true)
for tok in -scope gcp:admin kms:decrypt; do
  if grep -Fq -- "$tok" <<<"$gcp_exec_help"; then
    pass "$host: ko-auth gcp-exec --help documents $tok"
  else
    fail "$host" "ko-auth gcp-exec --help missing '$tok'"
  fi
done

gcp_config_help=$(HOME="$T" XDG_RUNTIME_DIR="$T" "$bin" gcp-config --help 2>&1 || true)
for tok in -scope -audience gcp:admin kms:decrypt; do
  if grep -Fq -- "$tok" <<<"$gcp_config_help"; then
    pass "$host: ko-auth gcp-config --help documents $tok"
  else
    fail "$host" "ko-auth gcp-config --help missing '$tok'"
  fi
done

device_jwks_help=$(HOME="$T" XDG_RUNTIME_DIR="$T" "$bin" device-jwks-changed --help 2>&1 || true)
for tok in -before-sha256 -before-kids -mode -reason; do
  if grep -Fq -- "$tok" <<<"$device_jwks_help"; then
    pass "$host: ko-auth device-jwks-changed --help documents $tok"
  else
    fail "$host" "ko-auth device-jwks-changed --help missing '$tok'"
  fi
done

for scope in gcp:admin kms:decrypt; do
  config_out=$(HOME="$T" XDG_RUNTIME_DIR="$T" "$bin" gcp-config --scope "$scope" \
    --audience //iam.googleapis.com/projects/123456789/locations/global/workloadIdentityPools/ko-auth/providers/secguard 2>&1)
  config_rc=$?
  if [ "$config_rc" -eq 0 ] \
    && grep -Fq 'external_account' <<<"$config_out" \
    && grep -Fq "ko-auth gcp-exec --scope $scope" <<<"$config_out" \
    && grep -Fq '/v1/gcp/token' <<<"$config_out"; then
    pass "$host: ko-auth gcp-config emits keyless $scope config offline"
  else
    fail "$host" "ko-auth gcp-config $scope failed (rc=$config_rc output=$config_out)"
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

for tok in kube:secrets kube:breakglass gcp:admin kms:decrypt --namespace --why-not-narrower; do
  if grep -Fq -- "$tok" <<<"$help_out"; then
    pass "$host: --help documents $tok"
  else
    fail "$host" "--help missing '$tok'"
  fi
done

for sub in request kube-exec token; do
  sub_out=$(HOME="$T" XDG_RUNTIME_DIR="$T" "$bin" "$sub" --help 2>&1 || true)
  for tok in -namespace kube:secrets kube:breakglass; do
    if grep -Fq -- "$tok" <<<"$sub_out"; then
      pass "$host: ko-auth $sub --help documents $tok"
    else
      fail "$host" "ko-auth $sub --help missing '$tok'"
    fi
  done
done

for sub in status revoke; do
  sub_out=$(HOME="$T" XDG_RUNTIME_DIR="$T" "$bin" "$sub" --help 2>&1 || true)
  for tok in -namespace kube:secrets; do
    if grep -Fq -- "$tok" <<<"$sub_out"; then
      pass "$host: ko-auth $sub --help documents $tok"
    else
      fail "$host" "ko-auth $sub --help missing '$tok'"
    fi
  done
done

printf 'test-dummy-secret\n' > "$T/secret"
chmod 0600 "$T/secret"

check_fail_contains() {
  local desc="$1"
  local want_rc="$2"
  local want_substr="$3"
  shift 3
  local cmd_out cmd_rc
  cmd_out=$(HOME="$T" XDG_RUNTIME_DIR="$T" KO_AUTH_CACHE_DIR="$T/cache" KO_AUTH_SECRET_FILE="$T/secret" KO_AUTH_URL=http://127.0.0.1:1 "$bin" "$@" 2>&1)
  cmd_rc=$?
  if [ "$cmd_rc" -eq "$want_rc" ] && grep -Fq -- "$want_substr" <<<"$cmd_out"; then
    pass "$host: $desc"
  else
    fail "$host" "$desc (want rc=$want_rc containing '$want_substr', got rc=$cmd_rc output=$cmd_out)"
  fi
}

# kube:secrets + --namespace & kube:breakglass validation
check_fail_contains "request kube:secrets requires --namespace" 1 \
  "--namespace is required for scope kube:secrets" \
  request --target kube --scope kube:secrets --reason "test secrets"
check_fail_contains "request kube:secrets rejects invalid --namespace" 1 \
  "invalid --namespace" \
  request --target kube --scope kube:secrets --namespace Bad_NS --reason "test secrets"
check_fail_contains "request kube:view rejects --namespace" 1 \
  "--namespace is only permitted for scope kube:secrets" \
  request --target kube --scope kube:view --namespace default --reason "test view"
check_fail_contains "request kube:breakglass rejects --namespace" 1 \
  "--namespace is only permitted for scope kube:secrets" \
  request --target kube --scope kube:breakglass --namespace default --reason "test breakglass"
check_fail_contains "kube-exec kube:secrets requires --namespace" 1 \
  "--namespace is required for scope kube:secrets" \
  kube-exec --scope kube:secrets
check_fail_contains "kube-exec kube:secrets rejects invalid --namespace" 1 \
  "invalid --namespace" \
  kube-exec --scope kube:secrets --namespace Bad_NS
check_fail_contains "kube-exec kube:view rejects --namespace" 1 \
  "--namespace is only permitted for scope kube:secrets" \
  kube-exec --scope kube:view --namespace default
check_fail_contains "kube-exec kube:breakglass rejects --namespace" 1 \
  "--namespace is only permitted for scope kube:secrets" \
  kube-exec --scope kube:breakglass --namespace default
check_fail_contains "status kube:view rejects --namespace" 1 \
  "--namespace is only permitted for scope kube:secrets" \
  status --scope kube:view --namespace default
check_fail_contains "revoke target gcp rejects --namespace" 1 \
  "--namespace is only permitted for target kube" \
  revoke --target gcp --namespace default

# fail-closed gcp-exec / kube-exec when no cached session exists
gcp_stdout=$(HOME="$T" XDG_RUNTIME_DIR="$T" KO_AUTH_CACHE_DIR="$T/cache" KO_AUTH_SECRET_FILE="$T/secret" \
  "$bin" gcp-exec --scope tf:plan 2>"$T/gcp.stderr")
gcp_rc=$?
gcp_stderr=$(cat "$T/gcp.stderr")
gcp_msg=$(jq -r '.message // ""' <<<"$gcp_stdout" 2>/dev/null || true)
gcp_ok=$(jq -r 'if .version == 1 and .success == false then "ok" else "bad" end' <<<"$gcp_stdout" 2>/dev/null || true)
if [ "$gcp_rc" -eq 1 ] && [ "$gcp_ok" = "ok" ] \
  && grep -Fq -- "ko-auth request --target gcp --scope tf:plan --reason" <<<"$gcp_msg" \
  && grep -Fq -- "ko-auth request --target gcp --scope tf:plan --reason" <<<"$gcp_stderr"; then
  pass "$host: gcp-exec fails closed without cached session (JSON + actionable request hint)"
else
  fail "$host" "gcp-exec fail-closed check failed (rc=$gcp_rc ok=$gcp_ok stdout=$gcp_stdout stderr=$gcp_stderr)"
fi

check_fail_contains "gcp-exec --no-prompt=false still fails closed without cached session" 1 \
  "ko-auth request --target gcp --scope tf:apply --reason" \
  gcp-exec --scope tf:apply --no-prompt=false
check_fail_contains "gcp-exec gcp:admin fails closed without cached session" 1 \
  "ko-auth request --target gcp --scope gcp:admin --reason" \
  gcp-exec --scope gcp:admin
check_fail_contains "gcp-exec kms:decrypt fails closed without cached session" 1 \
  "ko-auth request --target gcp --scope kms:decrypt --reason" \
  gcp-exec --scope kms:decrypt
check_fail_contains "device-jwks-changed requires a reason before network access" 1 \
  "--reason is required" \
  device-jwks-changed --before-sha256 deadbeef --mode gcp-admin
check_fail_contains "device-jwks-changed rejects invalid mode before network access" 1 \
  "invalid --mode" \
  device-jwks-changed --before-sha256 deadbeef --mode invalid --reason "test JWKS alert"

check_fail_contains "kube-exec kube:view fails closed without cached session" 1 \
  "ko-auth request --target kube --scope kube:view --reason" \
  kube-exec --scope kube:view
check_fail_contains "kube-exec kube:secrets fails closed with namespace request hint" 1 \
  "ko-auth request --target kube --scope kube:secrets --namespace default --reason" \
  kube-exec --scope kube:secrets --namespace default
check_fail_contains "kube-exec kube:breakglass --no-prompt=false fails closed" 1 \
  "ko-auth request --target kube --scope kube:breakglass --reason" \
  kube-exec --scope kube:breakglass --no-prompt=false

# explicit non-empty --reason enforcement on request / mail-exec / token
check_fail_contains "request rejects missing --reason" 1 \
  "--reason is required" \
  request --target kube --scope kube:view
check_fail_contains "request rejects whitespace-only --reason" 1 \
  "--reason is required" \
  request --target kube --scope kube:view --reason "   "
check_fail_contains "request kube:secrets rejects empty --reason" 1 \
  "--reason is required" \
  request --target kube --scope kube:secrets --namespace default --reason ""
for sub in request token; do
  sub_out=$(HOME="$T" XDG_RUNTIME_DIR="$T" "$bin" "$sub" --help 2>&1 || true)
  if grep -Fq -- "-why-not-narrower" <<<"$sub_out"; then
    pass "$host: ko-auth $sub --help documents -why-not-narrower"
  else
    fail "$host" "ko-auth $sub --help missing -why-not-narrower"
  fi

  # Keep approval checks offline even if a future CLI skips validation.
  args=("$sub" --target kube --scope kube:breakglass)
  check_fail_contains "$sub kube:breakglass rejects missing --reason" 1 \
    "requires a concrete --reason" "${args[@]}"
  check_fail_contains "$sub kube:breakglass rejects vague incidents" 1 \
    "requires a concrete --reason" "${args[@]}" --reason "emergency cluster admin" \
    --why-not-narrower "Argo cannot sync while admission is blocked"
  check_fail_contains "$sub kube:breakglass requires justification" 1 \
    "concrete --why-not-narrower" "${args[@]}" --reason "Restore failed apiserver webhook"
  check_fail_contains "$sub redirects app Secret operations" 1 \
    "--scope kube:secrets --namespace <ns>" "${args[@]}" --reason "Patch Secret in namespace bazarr" \
    --why-not-narrower "Argo cannot sync while admission is blocked"
done
check_fail_contains "mail-exec rejects missing --reason when prompting" 1 \
  "--reason is required" \
  mail-exec --scope mail:read
check_fail_contains "mail-exec rejects whitespace-only --reason when prompting" 1 \
  "--reason is required" \
  mail-exec --scope mail:read --reason "   "
check_fail_contains "mail-exec --no-prompt fails closed without cached session" 1 \
  "ko-auth request --target mail --scope mail:read --reason" \
  mail-exec --scope mail:read --no-prompt
check_fail_contains "token rejects missing --reason when prompting" 1 \
  "--reason is required" \
  token --target kube --scope kube:view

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
