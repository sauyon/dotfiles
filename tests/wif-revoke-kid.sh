#!/usr/bin/env bash
# Static contracts for install/wif/revoke-kid.sh -- the script that removes a kid
# from the published JWKS and times how long STS keeps honouring it.
#
# It cannot be exercised offline: it signs with a real device key, talks to STS,
# and writes the bucket through the admin host. So these are static checks on the
# properties that decide whether the number it prints is a measurement or a
# fabrication.
#
# The one that matters most: a revocation is only observed when STS refuses for
# an AUTHENTICATION reason -- 401, or 400 with error=invalid_grant ("Unable to
# verify the ID Token signature"). STS also answers 400 for a wrong audience
# (invalid_request / invalid_target) and for a subject the provider condition
# rejects (unauthorized_client). Counting those as the revocation landing prints
# "REJECTED between t+0s and t+10s" for what is actually a stale KO_WIF_AUDIENCE
# in someone's shell -- and that number goes into the report as the revocation
# latency of the trust root.
#
# This is not hypothetical. Review round 6 caught exactly that bug in
# tests/wif-tpm.sh check 8, and the commit that fixed it (eef94cb) asserted "this
# is the rule revoke-kid.sh's loop already had". It did not: its loop matched
# `400|401)` with no inspection of the error field, so the more dangerous of the
# two scripts kept the bug while the commit message recorded it as safe. Hence a
# check rather than a comment.
#
#   ./tests/wif-revoke-kid.sh
#
# No network.
set -u

repo="$(cd "$(dirname "$0")/.." && pwd)"
prog="$repo/install/wif/revoke-kid.sh"

fails=0; n=0
ok()  { n=$((n+1)); printf 'ok %d - %s\n' "$n" "$1"; }
bad() { n=$((n+1)); fails=$((fails+1)); printf 'FAIL %d - %s\n' "$n" "$1"; }

[ -f "$prog" ] || { echo "FAIL 0 - $prog missing"; echo; echo "0 checks, 1 failed"; exit 1; }
src=$(cat "$prog")

# --- the classification must be the shared, tested one -------------------------
if printf '%s' "$src" | grep -q 'sts-classify.py'; then
  ok "the timing loop classifies through sts-classify.py"
else
  bad "the timing loop classifies through sts-classify.py"$'\n'\
"      A second inline copy of this logic is how the two scripts drifted apart:"$'\n'\
"      wif-tpm.sh was fixed to require invalid_grant, revoke-kid.sh was not."
fi

# --- and must not carry the bare 400 branch it replaced ------------------------
if printf '%s' "$src" | grep -qE '^\s*400\|401\)'; then
  bad "no bare '400|401)' branch survives"$'\n'\
"      That treats ANY 400 as the revocation landing. A stale KO_WIF_AUDIENCE"$'\n'\
"      returns 400 invalid_request and would be reported as a measured"$'\n'\
"      revocation time."
else
  ok "no bare '400|401)' branch survives"
fi

# --- a non-verdict must not be counted as one ----------------------------------
# `void` is sts-classify's third verdict: not a fact about the key. In a timing
# loop it must retry, never terminate -- terminating on it prints a bracket that
# describes a network blip.
if printf '%s' "$src" | grep -q 'void'; then
  ok "the loop handles the 'void' verdict explicitly"
else
  bad "the loop handles the 'void' verdict explicitly"$'\n'\
"      Without it, a transport error or a 5xx falls into whichever branch is"$'\n'\
"      last and can end the measurement early."
fi

# --- the preflight must still prove the key works before anything is removed ---
# The experiment runs once: after the kid is gone it cannot be put back to try
# again, so a baseline that was never accepted makes the whole run worthless.
if printf '%s' "$src" | grep -q 'baseline'; then
  ok "a baseline exchange is required before the removal"
else
  bad "a baseline exchange is required before the removal"
fi

# --- the read and the write must be the same object ----------------------------
# Reading one JWKS and overwriting a different one revokes every kid the first
# lacks, and every downstream check still passes because the reduced document is
# valid on its own.
if printf '%s' "$src" | grep -q 'bucket_derived'; then
  ok "the bucket object is derived from the issuer, and a disagreement is refused"
else
  bad "the bucket object is derived from the issuer"
fi

# --- the bucket write is ko-admin through gcp:admin, never a personal login ---
# kube docs/gcp-admin.md: the admin host used to write with whatever gcloud
# login it had. Now it must be a phone-approved gcp:admin session, and gcloud
# must have no stored login to fall back to.
req_line=$(printf '%s\n' "$src" | grep -n 'ko-auth request --target gcp --scope gcp:admin' | head -1 | cut -d: -f1)
fetch_line=$(printf '%s\n' "$src" | grep -n 'before.json" \\$' | head -1 | cut -d: -f1)
cp_line=$(printf '%s\n' "$src" | grep -n 'gcloud storage cp' | head -1 | cut -d: -f1)
if [ -n "$req_line" ] && [ -n "$fetch_line" ] && [ -n "$cp_line" ] \
   && [ "$req_line" -lt "$fetch_line" ] && [ "$fetch_line" -lt "$cp_line" ]; then
  ok "a gcp:admin session is requested before the JWKS is read and written"
else
  bad "a gcp:admin session is requested before the JWKS is read and written"$'\n'\
"      (request at line ${req_line:-none}, JWKS fetch at ${fetch_line:-none}, upload at ${cp_line:-none})"
fi
cp_cmd=$(printf '%s\n' "$src" | grep -B3 'gcloud storage cp' | tr '\n' ' ')
if grep -q 'CLOUDSDK_AUTH_CREDENTIAL_FILE_OVERRIDE=' <<<"$cp_cmd" && grep -q 'CLOUDSDK_CONFIG=' <<<"$cp_cmd" \
   && grep -q 'GOOGLE_EXTERNAL_ACCOUNT_ALLOW_EXECUTABLES=1' <<<"$cp_cmd"; then
  ok "gcloud uploads with the gcp:admin credential file and a scratch CLOUDSDK_CONFIG"
else
  bad "gcloud uploads with the gcp:admin credential file and a scratch CLOUDSDK_CONFIG"
fi
# shellcheck disable=SC2016 # matching the script's literal conditional
if printf '%s' "$src" | grep -q 'gcloud auth login --no-launch-browser' \
   && printf '%s' "$src" | grep -q 'if \[ "$owner_login" -eq 1 \]'; then
  ok "a personal gcloud login exists only behind the explicit --owner-login branch"
else
  bad "owner login is not explicitly gated"
fi
if printf '%s' "$src" | grep -q 'ko-auth device-jwks-changed'; then
  ok "every write mode calls secguard's post-write JWKS alert"
else
  bad "every write mode calls secguard's post-write JWKS alert"
fi
if printf '%s' "$src" | grep -q 'ko-auth revoke --target gcp --scope gcp:admin'; then
  ok "the gcp:admin session is ended when the script is done with it"
else
  bad "the gcp:admin session is ended when the script is done with it"
fi
# shellcheck disable=SC2016 # matching the script's literal Bash quoting operator
if [ "$(printf '%s' "$src" | grep -Fc '${rd@Q}/jwks.json ${bucket@Q}')" = 2 ] \
   && ! printf '%s' "$src" | grep -Fq "'\$rd/jwks.json' '\$bucket'"; then
  ok "both upload modes shell-quote remote paths containing single quotes"
else
  bad "both upload modes shell-quote remote paths containing single quotes"
fi

# --- stubbed run: ssh, scp and curl are fakes; jwks-remove-kid.py is real ----
# Publish-only mode (no test key), so nothing signs and nothing reaches STS.
stub=$(mktemp -d); trap 'rm -rf "$stub"' EXIT
mkdir -p "$stub/bin" "$stub/repo/install"
cp -r "$repo/install/wif" "$stub/repo/install/wif"
rm -rf "$stub/repo/install/wif/out"
cat > "$stub/bin/ssh" <<'SSH'
#!/usr/bin/env bash
cmd="${*: -1}"
printf '%s\n--\n' "$cmd" >> "$STUB/ssh.log"
maybe_block() {
  local phase=$1
  if [ "${STUB_BLOCK_PHASE:-}" = "$phase" ] && [ ! -e "$STUB/$phase.blocked" ]; then
    : > "$STUB/$phase.blocked"
    : > "$STUB/$phase.entered"
    sleep 300
  fi
}
case "$cmd" in
  *'ko-auth request --target gcp --scope gcp:admin'*) exit "${STUB_REQUEST_RC:-0}" ;;
  *'gcloud auth login --no-launch-browser'*)
    mkdir -p "$STUB/remote/gcloud"
    chmod 700 "$STUB/remote" "$STUB/remote/gcloud"
    printf 'owner-refresh-token\n' > "$STUB/remote/gcloud/credentials.db"
    chmod 600 "$STUB/remote/gcloud/credentials.db"
    maybe_block login
    ;;
  *'gcloud storage cp'*) maybe_block upload ;;
  *'gcloud auth revoke --all'*)
    maybe_block revoke
    [ -f "$STUB/remote/gcloud/credentials.db" ] || exit 1
    attempt=0
    [ ! -f "$STUB/revoke-attempt" ] || attempt=$(cat "$STUB/revoke-attempt")
    attempt=$((attempt + 1))
    printf '%s\n' "$attempt" > "$STUB/revoke-attempt"
    if [ "${STUB_OWNER_REVOKE_RC:-0}" != 0 ]; then exit "$STUB_OWNER_REVOKE_RC"; fi
    if [ "${STUB_OWNER_REVOKE_FAIL_FIRST:-0}" = 1 ] && [ "$attempt" = 1 ]; then exit 1; fi
    printf 'revoked\n' > "$STUB/server-owner-grant"
    ;;
  *'-type f -exec shred -u -- {} +'*)
    [ "${STUB_SHRED_RC:-0}" = 0 ] || exit "$STUB_SHRED_RC"
    find "$STUB/remote" -type f -exec shred -u -- {} + || exit 1
    find "$STUB/remote" -depth -type d -exec rmdir -- {} + || exit 1
    ;;
  *'rm -rf '*'/gcloud'*) rm -rf "$STUB/remote/gcloud" ;;
  *'rm -rf '*) rm -rf "$STUB/remote" ;;
  *'mktemp -d'*) mkdir -p "$STUB/remote"; chmod 700 "$STUB/remote"; echo "$STUB/remote" ;;
esac
exit 0
SSH
cat > "$stub/bin/scp" <<'SCP'
#!/usr/bin/env bash
echo "scp $*" >> "$STUB/scp.log"
SCP
cat > "$stub/bin/curl" <<'CURL'
#!/usr/bin/env bash
doc='{"keys":[{"kty":"EC","crv":"P-256","kid":"kidA","x":"xa","y":"ya"},{"kty":"EC","crv":"P-256","kid":"kidB","x":"xb","y":"yb"}]}'
out=""
while [ $# -gt 0 ]; do [ "$1" = -o ] && { out=$2; shift; }; shift; done
if [ -n "$out" ]; then printf '%s' "$doc" > "$out"; else printf '%s' "$doc"; fi
CURL
chmod +x "$stub/bin/"*
run_stub() {
  local rc=$1 mode=${2:-normal}
  local flags=()
  [ "$mode" = owner ] && flags=(--owner-login)
  : > "$stub/ssh.log"; : > "$stub/scp.log"
  rm -f "$stub/revoke-attempt" "$stub/server-owner-grant" "$stub"/*.blocked "$stub"/*.entered
  env PATH="$stub/bin:$PATH" STUB="$stub" STUB_REQUEST_RC="$rc" \
    STUB_OWNER_REVOKE_RC="${STUB_OWNER_REVOKE_RC:-0}" \
    STUB_OWNER_REVOKE_FAIL_FIRST="${STUB_OWNER_REVOKE_FAIL_FIRST:-0}" \
    STUB_SHRED_RC="${STUB_SHRED_RC:-0}" \
    STUB_BLOCK_PHASE="${STUB_BLOCK_PHASE:-}" \
    KO_ADMIN_HOST=admin.invalid KO_WIF_AUDIENCE=aud.invalid KO_WIF_SUB=device:stub \
    bash "$stub/repo/install/wif/revoke-kid.sh" "${flags[@]}" kidA > "$stub/out" 2>&1
}

if run_stub 1; then
  bad "a denied gcp:admin request stops the script"
elif grep -q 'gcloud storage cp' "$stub/ssh.log" || [ -s "$stub/scp.log" ]; then
  bad "a denied gcp:admin request writes nothing"$'\n'"$(cat "$stub/ssh.log")"
else
  ok "a denied gcp:admin request stops the script before anything is copied or written"
fi

if ! run_stub 0; then
  bad "an approved run publishes"$'\n'"$(cat "$stub/out")"
else
  order=$(grep -oE 'ko-auth request --target gcp --scope gcp:admin|mktemp -d|gcloud storage cp|ko-auth device-jwks-changed|ko-auth revoke --target gcp --scope gcp:admin' "$stub/ssh.log" | tr '\n' '|')
  if [ "$order" = 'ko-auth request --target gcp --scope gcp:admin|mktemp -d|gcloud storage cp|ko-auth device-jwks-changed|ko-auth revoke --target gcp --scope gcp:admin|' ]; then
    ok "an approved run requests gcp:admin, uploads, alerts, then ends the session"
  else
    bad "an approved run requests gcp:admin, uploads, alerts, then ends the session (saw: $order)"
  fi
  upload=$(awk '/gcloud storage cp/' RS='\n--\n' "$stub/ssh.log")
  # shellcheck disable=SC2016  # matching the literal text sent to the admin host
  if grep -q "CLOUDSDK_CONFIG='$stub/remote'/gcloud" <<<"$upload" \
     && grep -qF 'CLOUDSDK_AUTH_CREDENTIAL_FILE_OVERRIDE="$HOME/.config/ko-auth/gcp-admin.json"' <<<"$upload" \
     && grep -q 'KO_AUTH_REQUESTER=revoke-kid.sh' <<<"$upload"; then
    ok "the upload runs with the gcp:admin file, a scratch gcloud config and the fixed requester"
  else
    bad "the upload runs with the gcp:admin file, a scratch gcloud config and the fixed requester"$'\n'"$upload"
  fi
  if grep -q 'kid kidA from the device JWKS' "$stub/ssh.log"; then
    ok "the phone prompt's reason names the kid"
  else
    bad "the phone prompt's reason names the kid"
  fi
  if grep -q 'gcloud auth login' "$stub/ssh.log"; then
    bad "the normal path never invokes a personal gcloud login"
  else
    ok "the normal path never invokes a personal gcloud login"
  fi
fi

STUB_SHRED_RC=1
export STUB_SHRED_RC
if run_stub 0; then
  bad "a normal-mode EXIT-trap shred failure overrides the prior exit 0"
elif grep -q 'could not shred/delete the remote publish scratch directory' "$stub/out"; then
  ok "a normal-mode EXIT-trap shred failure overrides the prior exit 0"
else
  bad "a normal-mode EXIT-trap shred failure overrides the prior exit 0"$'\n'"$(cat "$stub/out")"
fi
unset STUB_SHRED_RC

if ! run_stub 0 owner; then
  bad "the explicit owner-login fallback publishes and alerts"$'\n'"$(cat "$stub/out")"
else
  if grep -q 'ko-auth request --target gcp --scope gcp:admin' "$stub/ssh.log"; then
    bad "owner-login fallback requests gcp:admin"
  else
    ok "owner-login fallback does not request the panic-held gcp:admin scope"
  fi
  owner_order=$(grep -oE 'gcloud auth login --no-launch-browser|gcloud storage cp|ko-auth device-jwks-changed|gcloud auth revoke --all' "$stub/ssh.log" | tr '\n' '|')
  if [ "$owner_order" = 'gcloud auth login --no-launch-browser|gcloud storage cp|ko-auth device-jwks-changed|gcloud auth revoke --all|' ]; then
    ok "owner fallback logs in, uploads, alerts, then revokes owner OAuth before any timing loop"
  else
    bad "owner fallback login/upload/alert/revoke order is wrong (saw: $owner_order)"
  fi
  owner_upload=$(awk '/gcloud storage cp/' RS='\n--\n' "$stub/ssh.log")
  if grep -q "CLOUDSDK_CONFIG='$stub/remote'/gcloud" <<<"$owner_upload" \
     && grep -q 'unset CLOUDSDK_AUTH_CREDENTIAL_FILE_OVERRIDE' <<<"$owner_upload"; then
    ok "owner fallback unsets WIF overrides and keeps the owner login in scratch config"
  else
    bad "owner fallback does not isolate its login"$'\n'"$owner_upload"
  fi
fi

STUB_OWNER_REVOKE_RC=1
export STUB_OWNER_REVOKE_RC
if run_stub 0 owner; then
  bad "a failed owner OAuth revoke fails the script"
else
  if grep -q 'gcloud auth revoke --all' "$stub/ssh.log" \
     && grep -q 'could not revoke/delete' "$stub/out"; then
    ok "owner revoke failure is loud and retried on the EXIT path"
  else
    bad "owner revoke failure was not attempted and reported on every exit"$'\n'"$(cat "$stub/out")"
  fi
fi
if [ "$(cat "$stub/revoke-attempt" 2>/dev/null)" = 2 ] \
   && [ -f "$stub/remote/gcloud/credentials.db" ] \
   && [ "$(stat -c '%a' "$stub/remote/gcloud")" = 700 ] \
   && [ "$(stat -c '%a' "$stub/remote/gcloud/credentials.db")" = 600 ] \
   && [ "$(cat "$stub/remote/gcloud/credentials.db")" = owner-refresh-token ] \
   && [ ! -e "$stub/server-owner-grant" ] \
   && ! grep -q 'shred -u' "$stub/ssh.log" \
   && grep -q 'OWNER REVOCATION UNRESOLVED' "$stub/out"; then
  ok "permanent revoke failure retains the original 0600 credential, makes no shred attempt, and stays unresolved"
else
  bad "permanent revoke failure retains the original 0600 credential, makes no shred attempt, and stays unresolved"$'\n'"$(cat "$stub/out")"
fi
unset STUB_OWNER_REVOKE_RC

STUB_OWNER_REVOKE_FAIL_FIRST=1
export STUB_OWNER_REVOKE_FAIL_FIRST
if run_stub 0 owner; then
  bad "a transient first revoke failure still returns the original failing status"
elif [ "$(cat "$stub/revoke-attempt" 2>/dev/null)" = 2 ] \
     && [ "$(cat "$stub/server-owner-grant" 2>/dev/null)" = revoked ] \
     && [ ! -e "$stub/remote/gcloud/credentials.db" ] \
     && [ ! -d "$stub/remote" ] \
     && grep -q 'shred -u' "$stub/ssh.log"; then
  ok "transient revoke failure retries with the intact credential, revokes, then shreds and removes scratch"
else
  bad "transient revoke failure retries with the intact credential, revokes, then shreds and removes scratch"$'\n'"$(cat "$stub/out")"
fi
unset STUB_OWNER_REVOKE_FAIL_FIRST

revoke_line=$(grep -n 'gcloud auth revoke --all' "$stub/ssh.log" | tail -1 | cut -d: -f1)
shred_line=$(grep -n 'shred -u' "$stub/ssh.log" | head -1 | cut -d: -f1)
if [ -n "$revoke_line" ] && [ -n "$shred_line" ] && [ "$revoke_line" -lt "$shred_line" ] \
   && ! grep -q 'rm -rf.*gcloud\|rm -rf.*/remote' "$stub/ssh.log"; then
  ok "secret hygiene: remote regular files are shredded only after revocation and directories are never recursively rm'd"
else
  bad "secret hygiene: remote regular files are shredded only after revocation and directories are never recursively rm'd"
fi

run_signal_case() {
  local phase=$1
  : > "$stub/ssh.log"; : > "$stub/scp.log"
  rm -f "$stub/revoke-attempt" "$stub/server-owner-grant" "$stub"/*.blocked "$stub"/*.entered
  env PATH="$stub/bin:$PATH" STUB="$stub" STUB_REQUEST_RC=0 STUB_OWNER_REVOKE_RC=0 \
    STUB_OWNER_REVOKE_FAIL_FIRST=0 STUB_BLOCK_PHASE="$phase" \
    KO_ADMIN_HOST=admin.invalid KO_WIF_AUDIENCE=aud.invalid KO_WIF_SUB=device:stub \
    setsid bash "$stub/repo/install/wif/revoke-kid.sh" --owner-login kidA > "$stub/out" 2>&1 &
  local pid=$! waited=0
  while [ ! -e "$stub/$phase.entered" ] && [ "$waited" -lt 200 ]; do
    sleep 0.05
    waited=$((waited + 1))
  done
  if [ ! -e "$stub/$phase.entered" ]; then
    kill -KILL -- "-$pid" 2>/dev/null || true
    wait "$pid" 2>/dev/null || true
    return 125
  fi
  kill -TERM -- "-$pid"
  wait "$pid"
}

for signal_phase in login upload revoke; do
  signal_rc=0
  run_signal_case "$signal_phase" || signal_rc=$?
  if [ "$signal_rc" = 143 ] \
     && [ "$(cat "$stub/server-owner-grant" 2>/dev/null)" = revoked ] \
     && [ ! -e "$stub/remote/gcloud/credentials.db" ] \
     && grep -q 'shred -u' "$stub/ssh.log"; then
    ok "SIGTERM during $signal_phase retries owner revocation and securely cleans scratch"
  else
    bad "SIGTERM during $signal_phase retries owner revocation and securely cleans scratch (status=$signal_rc)"$'\n'"$(cat "$stub/out")"
  fi
done

echo
if [ "$fails" = 0 ]; then echo "$n checks, all good"; else echo "$n checks, $fails failed"; fi
[ "$fails" = 0 ]
