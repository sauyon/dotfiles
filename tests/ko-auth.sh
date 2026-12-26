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
#     `--reason` is enforced on `request` / `mail-exec` / `token`, CLI argv
#     secret flags are rejected fail-closed, and against an isolated loopback
#     mock broker `request --target kube --scope kube:view` on `fujiwara`
#     attaches a valid domain-separated ML-DSA-65 host proof when the dummy
#     host seed is present (`0600`), cleanly degrades to phone approval when
#     the seed is absent or group/world-readable, domain-separates `kube:read`
#     from `kube:view`, and omits host proof on non-silent `kube:admin`.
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

T=""
CACHE_ROOT=""
cleanup() {
  if [ -n "$T" ] && [ -d "$T" ]; then
    rm -rf "$T"
  fi
  if [ -n "$CACHE_ROOT" ] && [ -d "$CACHE_ROOT" ]; then
    rm -rf "$CACHE_ROOT"
  fi
}
trap cleanup EXIT

T=$(mktemp -d) || { echo "could not create temp directory" >&2; exit 1; }
if [ -z "$T" ] || [ ! -d "$T" ]; then
  echo "temp directory missing: ${T:-<empty>}" >&2
  exit 1
fi
if [ -d /dev/shm ] && [ -w /dev/shm ]; then
  CACHE_ROOT=$(mktemp -d /dev/shm/ko-auth-test.XXXXXX) || { echo "could not create /dev/shm cache directory" >&2; exit 1; }
else
  CACHE_ROOT="$T/cache-root"
  mkdir -p "$CACHE_ROOT" || { echo "could not create fallback cache directory" >&2; exit 1; }
fi
if [ -z "$CACHE_ROOT" ] || [ ! -d "$CACHE_ROOT" ]; then
  echo "cache directory missing: ${CACHE_ROOT:-<empty>}" >&2
  exit 1
fi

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

for tok in "node-deploy request" "node-deploy dispatch" "node-deploy status"; do
  if grep -Fq -- "$tok" <<<"$help_out"; then
    pass "$host: --help documents $tok"
  else
    fail "$host" "--help missing '$tok'"
  fi
done

for nd_sub in request dispatch status; do
  nd_out=$(HOME="$T" XDG_RUNTIME_DIR="$T" "$bin" node-deploy "$nd_sub" --help 2>&1 || true)
  if grep -Fq "Usage of node-deploy $nd_sub:" <<<"$nd_out"; then
    pass "$host: ko-auth node-deploy $nd_sub --help prints usage"
  else
    fail "$host" "ko-auth node-deploy $nd_sub --help missing 'Usage of node-deploy $nd_sub:' (got: $nd_out)"
  fi
done

nd_req_help=$(HOME="$T" XDG_RUNTIME_DIR="$T" "$bin" node-deploy request --help 2>&1 || true)
for tok in -commit -nodes -action -allow-reboot -modifies-deploy-verifier -reason -ttl; do
  if grep -Fq -- "$tok" <<<"$nd_req_help"; then
    pass "$host: ko-auth node-deploy request --help documents $tok"
  else
    fail "$host" "ko-auth node-deploy request --help missing '$tok'"
  fi
done

nd_disp_help=$(HOME="$T" XDG_RUNTIME_DIR="$T" "$bin" node-deploy dispatch --help 2>&1 || true)
for tok in -rollout -node; do
  if grep -Fq -- "$tok" <<<"$nd_disp_help"; then
    pass "$host: ko-auth node-deploy dispatch --help documents $tok"
  else
    fail "$host" "ko-auth node-deploy dispatch --help missing '$tok'"
  fi
done

nd_stat_help=$(HOME="$T" XDG_RUNTIME_DIR="$T" "$bin" node-deploy status --help 2>&1 || true)
if grep -Fq -- "-rollout" <<<"$nd_stat_help"; then
  pass "$host: ko-auth node-deploy status --help documents -rollout"
else
  fail "$host" "ko-auth node-deploy status --help missing '-rollout'"
fi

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

for tok in kube:secrets kube:breakglass gcp:admin kms:decrypt --namespace --why-not-narrower "kube:read|kube:view auto-approve silently" "ML-DSA-65 host proof"; do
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

# node-deploy offline fail-closed validation
check_fail_contains "node-deploy requires subcommand" 1 \
  "subcommand required: request, dispatch, or status" \
  node-deploy
check_fail_contains "node-deploy request rejects unknown node before network access" 1 \
  "unknown cluster node" \
  node-deploy request --commit 0000000000000000000000000000000000000000 --nodes bogus-node --reason "test node-deploy"
check_fail_contains "node-deploy request rejects malformed commit SHA before network access" 1 \
  "40 lowercase hex characters" \
  node-deploy request --commit deadbeef --nodes keine --reason "test node-deploy"
check_fail_contains "node-deploy request requires reason before network access" 1 \
  "--reason is required" \
  node-deploy request --commit 0000000000000000000000000000000000000000 --nodes keine
check_fail_contains "node-deploy dispatch requires rollout and node" 1 \
  "--rollout and --node are required" \
  node-deploy dispatch
check_fail_contains "node-deploy dispatch rejects unknown node before network access" 1 \
  "unknown cluster node" \
  node-deploy dispatch --rollout roll_123 --node bogus-node
check_fail_contains "node-deploy status requires rollout" 1 \
  "--rollout is required" \
  node-deploy status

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

# Offline loopback verification of silent kube:view ML-DSA-65 host proof and
# absent-seed graceful degradation (isolated config, RAM-backed cache, dummy
# seed/secret, loopback 127.0.0.1 mock broker; never contacts live broker or
# reads real host secrets).
go_pkg=$(nix build --no-link --print-out-paths "$FLAKE#homeConfigurations.$host.pkgs.go" 2>/dev/null || true)
if [ -z "$go_pkg" ] || [ ! -x "$go_pkg/bin/go" ]; then
  fail "$host" "could not locate flake pinned Go toolchain for offline ML-DSA-65 host-proof verification"
else
  mkdir -p "$T/hostproof-verify" "$T/gocache" "$T/gopath"
  cat > "$T/hostproof-verify/go.mod" <<'GOMOD'
module hostproofverify

go 1.27
GOMOD
  cat > "$T/hostproof-verify/main.go" <<'GOEOF'
package main

import (
	"bytes"
	"context"
	"crypto/mldsa"
	"crypto/rand"
	"crypto/sha256"
	"encoding/base64"
	"encoding/hex"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"net"
	"net/http"
	"net/http/httptest"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"sync"
	"time"
)

const (
	wantIssuer  = "https://storage.googleapis.com/ko-keys-sauyon/hosts"
	wantSubject = "device:fujiwara"
	wantAlg     = "ML-DSA-65"
	dummySecret = "offline-loopback-dummy-agent-secret"
)

type capturedRequest struct {
	AuthHeader   string
	RawBody      map[string]json.RawMessage
	Requester    string
	Host         string
	Target       string
	Scope        string
	Reason       string
	TTLSeconds   int
	HasHostProof bool
	HostProof    *struct {
		Token string `json:"token"`
		Nonce string `json:"nonce"`
	}
}

func kubeHostAudience(domain, requester, host, reason string, ttl int, nonce string) string {
	canonical := fmt.Sprintf("%s\n%s\n%s\n%s\n%d\n%s", domain, requester, host, reason, ttl, nonce)
	sum := sha256.Sum256([]byte(canonical))
	return fmt.Sprintf("%s:%s:%s", domain, nonce, hex.EncodeToString(sum[:]))
}

func thumbprint(pubB64 string) string {
	canonical := fmt.Sprintf(`{"alg":%q,"kty":"AKP","pub":%q}`, wantAlg, pubB64)
	sum := sha256.Sum256([]byte(canonical))
	return base64.RawURLEncoding.EncodeToString(sum[:])
}

func weakSeed(seed []byte) bool {
	if len(seed) != 32 {
		return true
	}
	step := seed[1] - seed[0]
	for i := 2; i < len(seed); i++ {
		if seed[i]-seed[i-1] != step {
			return false
		}
	}
	return true
}

func generateDummySeed() ([]byte, *mldsa.PublicKey, string, error) {
	seed := make([]byte, 32)
	for range 16 {
		if _, err := rand.Read(seed); err != nil {
			return nil, nil, "", err
		}
		if weakSeed(seed) {
			continue
		}
		priv, err := mldsa.NewPrivateKey(mldsa.MLDSA65(), seed)
		if err != nil {
			return nil, nil, "", err
		}
		pub := priv.PublicKey()
		pubB64 := base64.RawURLEncoding.EncodeToString(pub.Bytes())
		return seed, pub, thumbprint(pubB64), nil
	}
	return nil, nil, "", errors.New("failed to generate non-weak ML-DSA-65 seed")
}

func verifyHostProof(req capturedRequest, pub *mldsa.PublicKey, wantKid, wantDomain, forbiddenDomain string) error {
	if !req.HasHostProof || req.HostProof == nil {
		return errors.New("missing host_proof in POST /v1/auth/request")
	}
	nonce := req.HostProof.Nonce
	if len(nonce) != 32 || strings.ToLower(nonce) != nonce {
		return fmt.Errorf("host_proof.nonce invalid: %q", nonce)
	}
	if _, err := hex.DecodeString(nonce); err != nil {
		return fmt.Errorf("host_proof.nonce is not hex: %w", err)
	}
	parts := strings.Split(req.HostProof.Token, ".")
	if len(parts) != 3 {
		return fmt.Errorf("host_proof.token has %d JWS segments, want 3", len(parts))
	}
	headerBytes, err := base64.RawURLEncoding.DecodeString(parts[0])
	if err != nil {
		return fmt.Errorf("decode JWS header: %w", err)
	}
	var headerMap map[string]json.RawMessage
	if err := json.Unmarshal(headerBytes, &headerMap); err != nil {
		return fmt.Errorf("unmarshal JWS header map: %w", err)
	}
	if len(headerMap) != 3 {
		return fmt.Errorf("unexpected JWS header field count %d: %s", len(headerMap), string(headerBytes))
	}
	var header struct {
		Alg string `json:"alg"`
		Typ string `json:"typ"`
		Kid string `json:"kid"`
	}
	if err := json.Unmarshal(headerBytes, &header); err != nil {
		return fmt.Errorf("unmarshal JWS header: %w", err)
	}
	if header.Alg != wantAlg || header.Typ != "JWT" || header.Kid != wantKid {
		return fmt.Errorf("unexpected JWS header alg=%q typ=%q kid=%q (want kid=%q)", header.Alg, header.Typ, header.Kid, wantKid)
	}
	if len(parts[2]) != 4412 {
		return fmt.Errorf("ML-DSA-65 signature base64url len=%d, want 4412", len(parts[2]))
	}
	sig, err := base64.RawURLEncoding.DecodeString(parts[2])
	if err != nil || len(sig) != 3309 {
		return fmt.Errorf("ML-DSA-65 signature bytes len=%d err=%v, want 3309", len(sig), err)
	}
	if err := mldsa.Verify(pub, []byte(parts[0]+"."+parts[1]), sig, nil); err != nil {
		return fmt.Errorf("ML-DSA-65 cryptographic verification failed: %w", err)
	}
	payloadBytes, err := base64.RawURLEncoding.DecodeString(parts[1])
	if err != nil {
		return fmt.Errorf("decode JWS payload: %w", err)
	}
	var claims struct {
		Iss string `json:"iss"`
		Sub string `json:"sub"`
		Aud string `json:"aud"`
		Iat int64  `json:"iat"`
		Nbf int64  `json:"nbf"`
		Exp int64  `json:"exp"`
	}
	if err := json.Unmarshal(payloadBytes, &claims); err != nil {
		return fmt.Errorf("unmarshal JWS claims: %w", err)
	}
	if claims.Iss != wantIssuer || claims.Sub != wantSubject {
		return fmt.Errorf("unexpected iss=%q sub=%q", claims.Iss, claims.Sub)
	}
	wantAud := kubeHostAudience(wantDomain, req.Requester, req.Host, req.Reason, req.TTLSeconds, nonce)
	forbiddenAud := kubeHostAudience(forbiddenDomain, req.Requester, req.Host, req.Reason, req.TTLSeconds, nonce)
	if claims.Aud != wantAud {
		return fmt.Errorf("aud=%q, want %q", claims.Aud, wantAud)
	}
	if claims.Aud == forbiddenAud || !strings.HasPrefix(claims.Aud, wantDomain+":") {
		return fmt.Errorf("aud %q is not domain-separated under %s", claims.Aud, wantDomain)
	}
	now := time.Now().UTC().Unix()
	if claims.Iat < now-60 || claims.Iat > now+60 {
		return fmt.Errorf("iat=%d out of range relative to now=%d", claims.Iat, now)
	}
	if claims.Nbf != claims.Iat || claims.Exp-claims.Iat != 300 {
		return fmt.Errorf("unexpected claim window iat=%d nbf=%d exp=%d", claims.Iat, claims.Nbf, claims.Exp)
	}
	return nil
}

type mockBroker struct {
	srv       *httptest.Server
	mu        sync.Mutex
	autoAppr  bool
	nextID    string
	postCount int
	captured  []capturedRequest
	otherReqs []string
}

func newMockBroker() (*mockBroker, error) {
	ln, err := net.Listen("tcp", "127.0.0.1:0")
	if err != nil {
		return nil, err
	}
	b := &mockBroker{}
	srv := httptest.NewUnstartedServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		b.mu.Lock()
		defer b.mu.Unlock()
		switch {
		case r.Method == http.MethodPost && r.URL.Path == "/v1/auth/request":
			// Count every incoming POST before reading/decoding so malformed or
			// failed-decode requests can never hide behind a later retry.
			b.postCount++
			body, err := io.ReadAll(io.LimitReader(r.Body, 1<<20))
			if err != nil {
				http.Error(w, err.Error(), http.StatusBadRequest)
				return
			}
			var raw map[string]json.RawMessage
			if err := json.Unmarshal(body, &raw); err != nil {
				http.Error(w, err.Error(), http.StatusBadRequest)
				return
			}
			var parsed struct {
				Requester  string `json:"requester"`
				Host       string `json:"host"`
				Target     string `json:"target"`
				Scope      string `json:"scope"`
				Reason     string `json:"reason"`
				TTLSeconds int    `json:"ttl_seconds"`
				HostProof  *struct {
					Token string `json:"token"`
					Nonce string `json:"nonce"`
				} `json:"host_proof"`
			}
			if err := json.Unmarshal(body, &parsed); err != nil {
				http.Error(w, err.Error(), http.StatusBadRequest)
				return
			}
			_, hasHP := raw["host_proof"]
			b.captured = append(b.captured, capturedRequest{
				AuthHeader:   r.Header.Get("Authorization"),
				RawBody:      raw,
				Requester:    parsed.Requester,
				Host:         parsed.Host,
				Target:       parsed.Target,
				Scope:        parsed.Scope,
				Reason:       parsed.Reason,
				TTLSeconds:   parsed.TTLSeconds,
				HasHostProof: hasHP,
				HostProof:    parsed.HostProof,
			})
			status := "pending"
			code := http.StatusAccepted
			if b.autoAppr {
				status = "approved"
				code = http.StatusOK
			}
			w.Header().Set("Content-Type", "application/json")
			w.WriteHeader(code)
			_ = json.NewEncoder(w).Encode(map[string]any{
				"id":                    b.nextID,
				"status":                status,
				"target":                parsed.Target,
				"scope":                 parsed.Scope,
				"claim_secret":          "dummy-claim-secret-" + b.nextID,
				"request_expires_at":    time.Now().UTC().Add(5 * time.Minute).Format(time.RFC3339),
				"requested_ttl_seconds": 3600,
			})
		case r.Method == http.MethodGet && strings.HasPrefix(r.URL.Path, "/v1/auth/status/"):
			if len(b.captured) == 0 {
				http.Error(w, "no request recorded", http.StatusNotFound)
				return
			}
			last := b.captured[len(b.captured)-1]
			exp := time.Now().UTC().Add(1 * time.Hour)
			w.Header().Set("Content-Type", "application/json")
			_ = json.NewEncoder(w).Encode(map[string]any{
				"id":                   b.nextID,
				"requester":            last.Requester,
				"host":                 last.Host,
				"target":               last.Target,
				"scope":                last.Scope,
				"reason":               last.Reason,
				"status":               "approved",
				"approved_ttl_seconds": 3600,
				"request_expires_at":   time.Now().UTC().Add(5 * time.Minute),
				"session_expires_at":   exp,
			})
		default:
			b.otherReqs = append(b.otherReqs, r.Method+" "+r.URL.Path)
			http.Error(w, "unexpected endpoint "+r.Method+" "+r.URL.Path, http.StatusNotFound)
		}
	}))
	srv.Listener = ln
	srv.Start()
	b.srv = srv
	return b, nil
}

func (b *mockBroker) reset(sessionID string, autoApprove bool) {
	b.mu.Lock()
	defer b.mu.Unlock()
	b.nextID = sessionID
	b.autoAppr = autoApprove
	b.postCount = 0
	b.captured = nil
	b.otherReqs = nil
}

func (b *mockBroker) takeCaptured() ([]capturedRequest, int, []string) {
	b.mu.Lock()
	defer b.mu.Unlock()
	reqs := make([]capturedRequest, len(b.captured))
	copy(reqs, b.captured)
	others := make([]string, len(b.otherReqs))
	copy(others, b.otherReqs)
	return reqs, b.postCount, others
}

func runCLI(bin, workDir, cacheDir, secretFile, brokerURL, hostKeyEnv string, args ...string) (string, string, error) {
	ctx, cancel := context.WithTimeout(context.Background(), 15*time.Second)
	defer cancel()
	homeDir := filepath.Join(workDir, "home")
	xdgConfig := filepath.Join(workDir, "xdg-config")
	xdgRuntime := filepath.Join(workDir, "xdg-runtime")
	for _, d := range []string{homeDir, xdgConfig, xdgRuntime, cacheDir} {
		if err := os.MkdirAll(d, 0o700); err != nil {
			return "", "", err
		}
	}
	cmd := exec.CommandContext(ctx, bin, args...)
	env := []string{
		"PATH=/usr/bin:/bin",
		"HOME=" + homeDir,
		"XDG_CONFIG_HOME=" + xdgConfig,
		"XDG_RUNTIME_DIR=" + xdgRuntime,
		"KO_AUTH_CACHE_DIR=" + cacheDir,
		"KO_AUTH_SECRET_FILE=" + secretFile,
		"KO_AUTH_URL=" + brokerURL,
		"KO_AUTH_HOST=fujiwara",
		"KO_AUTH_REQUESTER=offline-test",
	}
	if hostKeyEnv != "" {
		env = append(env, "KO_AUTH_KUBE_READ_HOST_KEY="+hostKeyEnv)
	}
	cmd.Env = env
	var stdout, stderr bytes.Buffer
	cmd.Stdout = &stdout
	cmd.Stderr = &stderr
	err := cmd.Run()
	return stdout.String(), stderr.String(), err
}

func checkExactKeys(raw map[string]json.RawMessage, allowed ...string) error {
	want := make(map[string]struct{}, len(allowed))
	for _, k := range allowed {
		want[k] = struct{}{}
	}
	for k := range raw {
		if _, ok := want[k]; !ok {
			return fmt.Errorf("unexpected JSON key %q (allowed: %v)", k, allowed)
		}
	}
	for _, k := range allowed {
		if _, ok := raw[k]; !ok {
			return fmt.Errorf("missing expected JSON key %q", k)
		}
	}
	return nil
}

func verifySingleWireRequest(reqs []capturedRequest, postCount int, otherReqs []string, wantScope, wantReason string, wantHostProof bool) (*capturedRequest, error) {
	if len(otherReqs) != 0 {
		return nil, fmt.Errorf("unexpected broker endpoints hit: %v", otherReqs)
	}
	if postCount != 1 || len(reqs) != 1 {
		return nil, fmt.Errorf("expected exactly 1 POST /v1/auth/request, got postCount=%d decoded=%d", postCount, len(reqs))
	}
	req := &reqs[0]
	if req.AuthHeader != "Bearer "+dummySecret {
		return nil, fmt.Errorf("bad Authorization header %q", req.AuthHeader)
	}
	if wantHostProof {
		if err := checkExactKeys(req.RawBody, "requester", "host", "target", "scope", "reason", "host_proof"); err != nil {
			return nil, fmt.Errorf("wire JSON key mismatch (with host_proof): %w", err)
		}
		var hpObj map[string]json.RawMessage
		if err := json.Unmarshal(req.RawBody["host_proof"], &hpObj); err != nil || hpObj == nil {
			return nil, fmt.Errorf("host_proof must be a non-null JSON object, got %s", string(req.RawBody["host_proof"]))
		}
		if err := checkExactKeys(hpObj, "token", "nonce"); err != nil {
			return nil, fmt.Errorf("host_proof JSON key mismatch: %w", err)
		}
	} else {
		if err := checkExactKeys(req.RawBody, "requester", "host", "target", "scope", "reason"); err != nil {
			return nil, fmt.Errorf("wire JSON key mismatch (without host_proof): %w", err)
		}
	}
	if req.Target != "kube" || req.Scope != wantScope || req.Host != "fujiwara" ||
		req.Requester != "offline-test" || req.Reason != wantReason {
		return nil, fmt.Errorf("unexpected wire request target=%q scope=%q host=%q requester=%q reason=%q (want scope=%q reason=%q)",
			req.Target, req.Scope, req.Host, req.Requester, req.Reason, wantScope, wantReason)
	}
	return req, nil
}

func hasLine(text, want string) bool {
	for _, line := range strings.Split(text, "\n") {
		if line == want {
			return true
		}
	}
	return false
}

func report(ok bool, name, detail string) int {
	if ok {
		fmt.Printf("PASS\t%s\n", name)
		return 0
	}
	clean := strings.ReplaceAll(strings.ReplaceAll(detail, "\n", " "), "\t", " ")
	fmt.Printf("FAIL\t%s\t%s\n", name, clean)
	return 1
}

func main() {
	if len(os.Args) != 4 {
		fmt.Fprintf(os.Stderr, "usage: %s <ko-auth-bin> <work-dir> <cache-root>\n", os.Args[0])
		os.Exit(2)
	}
	bin, workRoot, cacheRoot := os.Args[1], os.Args[2], os.Args[3]

	secretFile := filepath.Join(workRoot, "dummy-agent-secret")
	if err := os.WriteFile(secretFile, []byte(dummySecret+"\n"), 0o600); err != nil {
		fmt.Fprintf(os.Stderr, "write dummy secret: %v\n", err)
		os.Exit(1)
	}

	seed, pub, wantKid, err := generateDummySeed()
	if err != nil {
		fmt.Fprintf(os.Stderr, "generate dummy seed: %v\n", err)
		os.Exit(1)
	}
	seedText := []byte(base64.RawURLEncoding.EncodeToString(seed) + "\n")

	broker, err := newMockBroker()
	if err != nil {
		fmt.Fprintf(os.Stderr, "start loopback mock broker: %v\n", err)
		os.Exit(1)
	}
	defer broker.srv.Close()

	fails := 0

	// Case 1: kube:view with 0600 dummy seed at default XDG_CONFIG_HOME/ko/kube-read-host-mldsa65.seed
	{
		const name = "kube:view attaches verified domain-separated ML-DSA-65 host proof when seed is present"
		const reason = "offline kube:view host proof check"
		w := filepath.Join(workRoot, "case-view-seed")
		c := filepath.Join(cacheRoot, "case-view-seed")
		seedPath := filepath.Join(w, "xdg-config", "ko", "kube-read-host-mldsa65.seed")
		if err := os.MkdirAll(filepath.Dir(seedPath), 0o700); err != nil {
			fails += report(false, name, err.Error())
		} else if err := os.WriteFile(seedPath, seedText, 0o600); err != nil {
			fails += report(false, name, err.Error())
		} else {
			broker.reset("sess_view_proof", true)
			_, stderr, err := runCLI(bin, w, c, secretFile, broker.srv.URL, "",
				"request", "--target", "kube", "--scope", "kube:view", "--reason", reason)
			reqs, postCount, otherReqs := broker.takeCaptured()
			if err != nil {
				fails += report(false, name, fmt.Sprintf("exit err=%v stderr=%s", err, stderr))
			} else if req, werr := verifySingleWireRequest(reqs, postCount, otherReqs, "kube:view", reason, true); werr != nil {
				fails += report(false, name, werr.Error())
			} else if verr := verifyHostProof(*req, pub, wantKid, "ko-auth:kube:view:v1", "ko-auth:kube:read:v1"); verr != nil {
				fails += report(false, name, verr.Error())
			} else if !strings.Contains(stderr, "ko-auth: kube/kube:view auto-approved on fujiwara (session sess_view_proof)") ||
				strings.Contains(stderr, "tap Approve on your phone") ||
				strings.Contains(stderr, "enrolled host proof unavailable") {
				fails += report(false, name, fmt.Sprintf("unexpected stderr: %s", stderr))
			} else {
				fails += report(true, name, "")
			}
		}
	}

	// Case 2: kube:view with absent host seed cleanly degrades to phone approval without crashing
	{
		const name = "kube:view cleanly degrades to phone approval when host seed is absent"
		const reason = "offline absent seed degradation check"
		w := filepath.Join(workRoot, "case-view-absent")
		c := filepath.Join(cacheRoot, "case-view-absent")
		wantSeedPath := filepath.Join(w, "xdg-config", "ko", "kube-read-host-mldsa65.seed")
		wantMissingLine := fmt.Sprintf("ko-auth: enrolled host proof unavailable; requesting phone approval: open ML-DSA-65 host proof seed %q: open %s: no such file or directory", wantSeedPath, wantSeedPath)
		wantPromptLine := "ko-auth: approval requested for kube/kube:view on fujiwara (session sess_view_absent) — tap Approve on your phone..."
		broker.reset("sess_view_absent", false)
		_, stderr, err := runCLI(bin, w, c, secretFile, broker.srv.URL, "",
			"request", "--target", "kube", "--scope", "kube:view", "--reason", reason)
		reqs, postCount, otherReqs := broker.takeCaptured()
		if err != nil {
			fails += report(false, name, fmt.Sprintf("exit err=%v stderr=%s", err, stderr))
		} else if _, werr := verifySingleWireRequest(reqs, postCount, otherReqs, "kube:view", reason, false); werr != nil {
			fails += report(false, name, werr.Error())
		} else if !hasLine(stderr, wantMissingLine) ||
			!hasLine(stderr, wantPromptLine) ||
			strings.Contains(stderr, "auto-approved") {
			fails += report(false, name, fmt.Sprintf("unexpected stderr (want %q and %q): %s", wantMissingLine, wantPromptLine, stderr))
		} else {
			fails += report(true, name, "")
		}
	}

	// Case 3: kube:view with overly permissive (0644) seed refuses it with exact permission diagnostic and degrades cleanly
	{
		const name = "kube:view refuses permissive 0644 host seed and degrades cleanly"
		const reason = "offline permissive seed check"
		w := filepath.Join(workRoot, "case-view-perm")
		c := filepath.Join(cacheRoot, "case-view-perm")
		looseSeed := filepath.Join(w, "loose.seed")
		if err := os.MkdirAll(w, 0o700); err != nil {
			fails += report(false, name, err.Error())
		} else if err := os.WriteFile(looseSeed, seedText, 0o644); err != nil {
			fails += report(false, name, err.Error())
		} else if err := os.Chmod(looseSeed, 0o644); err != nil {
			fails += report(false, name, err.Error())
		} else {
			broker.reset("sess_view_perm", false)
			_, stderr, err := runCLI(bin, w, c, secretFile, broker.srv.URL, looseSeed,
				"request", "--target", "kube", "--scope", "kube:view", "--reason", reason)
			reqs, postCount, otherReqs := broker.takeCaptured()
			wantPermLine := fmt.Sprintf("ko-auth: enrolled host proof unavailable; requesting phone approval: ML-DSA-65 host proof seed %q has overly permissive mode 0644 (want 0600)", looseSeed)
			wantPromptLine := "ko-auth: approval requested for kube/kube:view on fujiwara (session sess_view_perm) — tap Approve on your phone..."
			if err != nil {
				fails += report(false, name, fmt.Sprintf("exit err=%v stderr=%s", err, stderr))
			} else if _, werr := verifySingleWireRequest(reqs, postCount, otherReqs, "kube:view", reason, false); werr != nil {
				fails += report(false, name, werr.Error())
			} else if !hasLine(stderr, wantPermLine) ||
				!hasLine(stderr, wantPromptLine) ||
				strings.Contains(stderr, "auto-approved") {
				fails += report(false, name, fmt.Sprintf("unexpected stderr (want %q and %q): %s", wantPermLine, wantPromptLine, stderr))
			} else {
				fails += report(true, name, "")
			}
		}
	}

	// Case 4: kube:read uses distinct ko-auth:kube:read:v1 domain via KO_AUTH_KUBE_READ_HOST_KEY
	{
		const name = "kube:read signs under ko-auth:kube:read:v1 domain distinct from kube:view"
		const reason = "offline kube:read domain check"
		w := filepath.Join(workRoot, "case-read-seed")
		c := filepath.Join(cacheRoot, "case-read-seed")
		seedPath := filepath.Join(w, "override.seed")
		if err := os.MkdirAll(w, 0o700); err != nil {
			fails += report(false, name, err.Error())
		} else if err := os.WriteFile(seedPath, seedText, 0o600); err != nil {
			fails += report(false, name, err.Error())
		} else {
			broker.reset("sess_read_proof", true)
			_, stderr, err := runCLI(bin, w, c, secretFile, broker.srv.URL, seedPath,
				"request", "--target", "kube", "--scope", "kube:read", "--reason", reason)
			reqs, postCount, otherReqs := broker.takeCaptured()
			if err != nil {
				fails += report(false, name, fmt.Sprintf("exit err=%v stderr=%s", err, stderr))
			} else if req, werr := verifySingleWireRequest(reqs, postCount, otherReqs, "kube:read", reason, true); werr != nil {
				fails += report(false, name, werr.Error())
			} else if verr := verifyHostProof(*req, pub, wantKid, "ko-auth:kube:read:v1", "ko-auth:kube:view:v1"); verr != nil {
				fails += report(false, name, verr.Error())
			} else if !strings.Contains(stderr, "ko-auth: kube/kube:read auto-approved on fujiwara (session sess_read_proof)") ||
				strings.Contains(stderr, "tap Approve on your phone") ||
				strings.Contains(stderr, "enrolled host proof unavailable") {
				fails += report(false, name, fmt.Sprintf("unexpected stderr: %s", stderr))
			} else {
				fails += report(true, name, "")
			}
		}
	}

	// Case 5: non-silent scope (kube:admin) omits host_proof even when dummy seed is present
	{
		const name = "kube:admin omits host_proof even when host seed is present"
		const reason = "offline non-silent scope check"
		w := filepath.Join(workRoot, "case-admin-seed")
		c := filepath.Join(cacheRoot, "case-admin-seed")
		seedPath := filepath.Join(w, "xdg-config", "ko", "kube-read-host-mldsa65.seed")
		if err := os.MkdirAll(filepath.Dir(seedPath), 0o700); err != nil {
			fails += report(false, name, err.Error())
		} else if err := os.WriteFile(seedPath, seedText, 0o600); err != nil {
			fails += report(false, name, err.Error())
		} else {
			broker.reset("sess_admin_phone", false)
			_, stderr, err := runCLI(bin, w, c, secretFile, broker.srv.URL, "",
				"request", "--target", "kube", "--scope", "kube:admin", "--reason", reason)
			reqs, postCount, otherReqs := broker.takeCaptured()
			if err != nil {
				fails += report(false, name, fmt.Sprintf("exit err=%v stderr=%s", err, stderr))
			} else if _, werr := verifySingleWireRequest(reqs, postCount, otherReqs, "kube:admin", reason, false); werr != nil {
				fails += report(false, name, werr.Error())
			} else if !strings.Contains(stderr, "tap Approve on your phone") ||
				strings.Contains(stderr, "auto-approved") ||
				strings.Contains(stderr, "enrolled host proof unavailable") {
				fails += report(false, name, fmt.Sprintf("unexpected stderr: %s", stderr))
			} else {
				fails += report(true, name, "")
			}
		}
	}

	if fails > 0 {
		os.Exit(1)
	}
}
GOEOF

  hp_work="$T/hostproof-work"
  mkdir -p "$hp_work" "$T/go-home" "$T/go-xdg-config" "$T/go-xdg-cache" "$T/go-tmp"
  go_env=(
    PATH="$go_pkg/bin:/usr/bin:/bin"
    HOME="$T/go-home"
    XDG_CONFIG_HOME="$T/go-xdg-config"
    XDG_CACHE_HOME="$T/go-xdg-cache"
    TMPDIR="$T/go-tmp"
    GOCACHE="$T/gocache"
    GOPATH="$T/gopath"
    CGO_ENABLED=0
    GOENV=off
    GOWORK=off
    GOPROXY=off
    GOSUMDB=off
    GOTELEMETRY=off
    GOTOOLCHAIN=local
    GOFLAGS=""
  )
  env -i "${go_env[@]}" "$go_pkg/bin/go" telemetry off >/dev/null 2>&1 || true
  go_telem=$(env -i "${go_env[@]}" "$go_pkg/bin/go" telemetry 2>&1 || true)
  if [ "$go_telem" != "off" ]; then
    fail "$host" "isolated Go telemetry did not disable cleanly (got: ${go_telem:-<empty>})"
  else
    pass "$host: isolated Go telemetry disabled before offline verification"
    hp_out=$(cd "$T/hostproof-verify" && \
      env -i "${go_env[@]}" "$go_pkg/bin/go" run . "$bin" "$hp_work" "$CACHE_ROOT" 2>&1)
    hp_rc=$?
    hp_seen=0
    while IFS=$'\t' read -r status desc detail; do
      case "$status" in
        PASS)
          hp_seen=$((hp_seen+1))
          pass "$host: $desc"
          ;;
        FAIL)
          hp_seen=$((hp_seen+1))
          fail "$host" "$desc (${detail:-failed})"
          ;;
      esac
    done <<<"$hp_out"
    if [ "$hp_seen" -ne 5 ]; then
      fail "$host" "offline ML-DSA-65 host-proof harness ran $hp_seen/5 cases (rc=$hp_rc output=$hp_out)"
    elif [ "$hp_rc" -ne 0 ]; then
      fail "$host" "offline ML-DSA-65 host-proof harness exited $hp_rc"
    fi
  fi
fi

echo "$((n-fails))/$n passed"
[ "$fails" -eq 0 ]
