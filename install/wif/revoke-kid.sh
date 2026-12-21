#!/usr/bin/env bash
# Removes ONE kid from the published device JWKS and times how long Google STS
# keeps accepting a JWT signed by the key behind it (report A8, experiment
# 2a-removal).
#
#   ./install/wif/revoke-kid.sh [--owner-login] <kid> [key-to-test-with]
#
# --owner-login is the explicit incident-response fallback while gcp:admin is
# panic-held: it skips ko-auth and performs a fresh `gcloud auth login` as the
# owner in the same scratch CLOUDSDK_CONFIG, retained after failed revocation. Never use it for
# routine revocation. Both modes call secguard's post-write object check, which
# fetches the published JWKS and sends sec-critical before the script exits.
#
# Run it from the DEVICE holding the key you want to time -- that is where the
# private half is, and it is the only place that can sign. The bucket write is
# still done on the admin host over ssh (KO_ADMIN_HOST), because Google
# credentials deliberately do not exist on the device hosts. Without a key
# argument it only publishes, which is the right mode when the key is gone.
#
# The write is made as the keyless ko-admin ServiceAccount, through a ko-auth
# `gcp:admin` session on the admin host: one phone tap on auth-approve, at most
# 10 minutes, and every token minted for it is posted to sec-critical (kube
# repo, docs/gcp-admin.md). No personal gcloud login is involved: gcloud runs
# with a scratch CLOUDSDK_CONFIG, so it has nothing to fall back to, and the
# credential file (KO_ADMIN_GCP_CRED, default ~/.config/ko-auth/gcp-admin.json
# on the admin host) holds no secret, only the `ko-auth gcp-exec` command.
# The normal path uses no personal login. The explicit --owner-login fallback
# revokes its owner OAuth credentials immediately after the write attempt and
# retries on every exit path, before any timing loop. Only a successful server
# revocation permits secure scratch deletion; failure retains the mode-protected
# credential for a real retry and leaves the incident explicitly unresolved.
#
# This is the step that makes a key migration a migration. Publishing a new key
# ADDS an identity; nothing is taken away until its predecessor's kid leaves the
# JWKS, because the JWKS is where authority lives. A private key whose kid is
# gone is inert wherever it sits -- and, conversely, deleting the key file while
# its kid is still published removes nothing at all.
#
# It is also the most dangerous command in this kit: it is instant across the
# whole fleet, and an enrolled host cannot re-authorise itself (it holds no
# Google credential). The refusals live in jwks-remove-kid.py, with cases in
# tests/wif-jwks.sh. GCS object versioning on the bucket is the real rollback;
# the pre-change JWKS is also saved locally, below, so you do not have to reach
# for it from memory.
set -uo pipefail

owner_login=0
while [ $# -gt 0 ]; do
  case "$1" in
    --owner-login) owner_login=1; shift ;;
    --) shift; break ;;
    -*) echo "unknown flag: $1" >&2; exit 2 ;;
    *) break ;;
  esac
done
kid="${1:-}"
testkey="${2:-}"
writer_mode=gcp-admin
[ "$owner_login" -eq 0 ] || writer_mode=owner
admin="${KO_ADMIN_HOST:?set KO_ADMIN_HOST -- the ko.ag admin host. Its value is in the private dotfiles-private repo (README), not here: this script runs during bootstrap, before nix can fetch that input.}"
issuer="${KO_WIF_ISSUER:-https://storage.googleapis.com/ko-keys-sauyon/hosts}"
# The bucket object is DERIVED from the issuer, not configured beside it. This
# script reads the JWKS from $issuer, reduces it, and writes the result to
# $bucket -- so two independent knobs mean one command can read a staging JWKS
# and overwrite the production object with it, revoking every production kid that
# staging lacks. Nothing downstream can see that: the reduced staging document is
# valid on its own, so every refusal passes, and the post-upload check reads
# $issuer and reports a healthy staging key set while production is clobbered.
bucket_derived="gs://${issuer#https://storage.googleapis.com/}/.well-known/jwks.json"
bucket="${KO_JWKS_URI:-$bucket_derived}"
if [ "$bucket" != "$bucket_derived" ]; then
  echo "KO_JWKS_URI and KO_WIF_ISSUER disagree about which object to write:" >&2
  echo "  issuer implies: $bucket_derived" >&2
  echo "  KO_JWKS_URI:    $bucket" >&2
  echo "Reading one JWKS and overwriting a different one is how a whole environment" >&2
  echo "gets revoked in a single command. Set both consistently, or only the issuer." >&2
  exit 1
fi
audience="${KO_WIF_AUDIENCE:?set KO_WIF_AUDIENCE -- the workload-identity provider audience. Its value lives in the private dotfiles-private repo (README), not in this public one.}"
subject="${KO_WIF_SUB:-device:$(uname -n | cut -d. -f1)}"
here="$(cd "$(dirname "$0")" && pwd)"
repo="$(cd "$here/../.." && pwd)"
signer="$repo/home/scripts/ko-wif-token.py"
SSH=(ssh -o BatchMode=yes -o ConnectTimeout=10)
# Run on the admin host before every ko-auth/gcloud call. ko-auth comes from the
# home-manager profile, which a non-interactive ssh shell does not put on PATH;
# gcloud needs it there too, because it runs the credential file's
# `ko-auth gcp-exec` itself. A fixed requester keys ko-auth's session cache, so
# the request, gcloud's mint and the final revoke all use the same session.
# shellcheck disable=SC2016  # expands on the admin host, not here
admin_env='export PATH="$HOME/.nix-profile/bin:/etc/profiles/per-user/$USER/bin:$HOME/.local/bin:/nix/var/nix/profiles/default/bin:$PATH" KO_AUTH_REQUESTER=revoke-kid.sh'
if [ -n "${KO_ADMIN_GCP_CRED:-}" ]; then
  admin_cred=${KO_ADMIN_GCP_CRED@Q}   # absolute path on the admin host
else
  # shellcheck disable=SC2016  # expands on the admin host, not here
  admin_cred='"$HOME/.config/ko-auth/gcp-admin.json"'
fi

if [ -z "$kid" ]; then
  echo "usage: $0 [--owner-login] <kid> [key-to-test-with]" >&2
  echo "  removes <kid> from $bucket" >&2
  echo "  with a key, also times how long STS keeps accepting that key" >&2
  exit 1
fi

work=$(mktemp -d); rd=""; admin_session=""; trap 'rm -rf "$work"' EXIT
reason="revoke-kid.sh: remove kid $kid from the device JWKS"
# The same trap covers the session from the moment it may exist: an approved
# gcp:admin session should end when this script does, not 10 minutes later.
# shellcheck disable=SC2329  # invoked by the EXIT trap
end_admin_session() {
  [ -n "${admin_session:-}" ] && "${SSH[@]}" "$admin" "$admin_env
    ko-auth revoke --target gcp --scope gcp:admin" >/dev/null 2>&1
  return 0
}
trap 'end_admin_session; rm -rf "$work"' EXIT

mint() { # mint -> writes a fresh JWT to $work/tok.jwt, or fails with the reason
  local tok
  # stderr to a FILE, never merged into the token. ko-wif-token's sign() does not
  # silence openssl (pub_xy does), and the TSS stack writes WARNING:/ERROR: lines
  # at this layer -- one folded into the token makes a two-line "JWT" while the
  # exit status stays 0, STS answers 400, and that reads as a revocation.
  tok=$(python3 "$signer" --key "$1" --iss "$issuer" --sub "$subject" --aud "$audience" 2>"$work/signerr") \
    || { echo "could not sign with $1: $(tail -1 "$work/signerr" 2>/dev/null)" >&2; return 1; }
  # printf %s, not the signer's trailing newline: `--data-urlencode name@file`
  # sends the file RAW, so a newline goes on the wire as %0A and STS may reject
  # the token for that rather than for the revocation.
  (umask 077; printf '%s' "$tok" > "$work/tok.jwt")
}

sts() { # sts -> prints http code for $work/tok.jwt; body in $work/sts.json
  : > "$work/sts.json"   # never let a previous round's body be read as this one's
  curl -sS --max-time 20 -o "$work/sts.json" -w '%{http_code}' https://sts.googleapis.com/v1/token \
    --data-urlencode grant_type=urn:ietf:params:oauth:grant-type:token-exchange \
    --data-urlencode "audience=$audience" \
    --data-urlencode scope=https://www.googleapis.com/auth/cloud-platform \
    --data-urlencode requested_token_type=urn:ietf:params:oauth:token-type:access_token \
    --data-urlencode subject_token_type=urn:ietf:params:oauth:token-type:jwt \
    --data-urlencode "subject_token@$work/tok.jwt"
}

# Everything checkable is checked BEFORE the irreversible act. Discovering the
# key path was mistyped after the upload costs the experiment outright: the kid
# you needed to time is already gone and cannot be put back to try again.
if [ -n "$testkey" ]; then
  [ -r "$testkey" ] || { echo "cannot read the test key: $testkey" >&2; exit 1; }
  if ! python3 "$signer" --key "$testkey" --jwk >/dev/null 2>&1; then
    # No pipe: pipefail can turn grep's early exit into a 141 and downgrade this
    # to the generic message below.
    if grep -q 'TSS2 PRIVATE KEY' < <(head -1 "$testkey" 2>/dev/null); then
      echo "$testkey is a TPM key and this shell has no tpm2 provider environment." >&2
      echo "Set KO_OPENSSL, OPENSSL_MODULES and TPM2OPENSSL_TCTI (see install/wif/tpm-keygen.sh)" >&2
      echo "and re-run: nothing has been changed." >&2
    else
      echo "$testkey is not a key ko-wif-token can read; fix that before revoking anything" >&2
    fi
    exit 1
  fi
  # And prove STS accepts it RIGHT NOW. Without this a first-round 400 prints
  # "REJECTED after 0s" and that is indistinguishable from "this key was never
  # going to be accepted" -- a kid that was never published, a stale audience, a
  # subject the provider condition does not like. The experiment runs once and
  # cannot be repeated once the kid is gone, so the baseline is worth one call.
  mint "$testkey" || exit 1
  code=$(sts)
  case "$code" in
    200) : ;;
    000|5??)
      # Not a verdict about the key: nothing was reached. Sending the operator
      # after KO_WIF_SUB for a dropped link wastes the one calm minute they have.
      echo "could not reach STS (http $code); nothing has been changed, try again." >&2
      exit 1 ;;
  esac
  if [ "$code" != 200 ]; then
    echo "STS does not accept $testkey right now (http $code), so there is nothing to time." >&2
    python3 -c 'import json,sys
try:
    d = json.load(open(sys.argv[1])); print("  ", d.get("error"), "-", str(d.get("error_description"))[:160], file=sys.stderr)
except Exception: pass' "$work/sts.json" 2>/dev/null
    echo "Nothing has been changed. Check the kid is published, and KO_WIF_SUB/KO_WIF_AUDIENCE." >&2
    exit 1
  fi
  baseline_at=$(date +%s)
  echo "baseline: STS accepts $testkey (http 200) before the removal"
fi

# The admin session, before the JWKS is read, so the copy reduced below is the
# one that is current when it is written. A denial or a timeout here changes
# nothing. The phone shows this reason, so it names the kid.
if [ "$owner_login" -eq 0 ]; then
  echo "requesting a gcp:admin session on $admin (approve on the phone) ..."
  if ! "${SSH[@]}" "$admin" "$admin_env
    command -v ko-auth >/dev/null || { echo 'ko-auth is not on PATH on the admin host' >&2; exit 1; }
    test -r $admin_cred || { echo 'no gcp:admin credential file: write it with mise run tf:output -- -raw ko_auth_gcp_external_account_config_admin (kube docs/gcp-admin.md)' >&2; exit 1; }
    ko-auth request --target gcp --scope gcp:admin --reason ${reason@Q} >/dev/null"; then
    echo "no gcp:admin session (denied, timed out, held after a panic, or not set up); use --owner-login for owner incident response; the JWKS is unchanged" >&2
    exit 1
  fi
  admin_session=1
else
  echo "OWNER LOGIN requested: skipping gcp:admin; a fresh personal gcloud login will be required on $admin" >&2
fi

curl -fsS --max-time 20 "$issuer/.well-known/jwks.json" -o "$work/before.json" \
  || { echo "could not fetch the current JWKS from $issuer" >&2; exit 1; }
before_sha256=$(sha256sum "$work/before.json" | awk '{print $1}')
before_kids=$(python3 -c 'import json,sys; print(",".join(str(k["kid"]) for k in json.load(open(sys.argv[1]))["keys"]))' "$work/before.json") \
  || { echo "could not read kids from the current JWKS" >&2; exit 1; }

# Keep the pre-change JWKS where a rollback can find it. out/ is gitignored.
mkdir -p "$here/out"
saved="$here/out/jwks-before-$(date -u '+%Y%m%dT%H%M%SZ').json"
cp "$work/before.json" "$saved"

# The refusals -- empty result, duplicate kids, absent kid, malformed body --
# all live here, tested by tests/wif-jwks.sh against crafted input.
python3 "$here/jwks-remove-kid.py" "$kid" "$work/before.json" "$work/after.json" || exit 1

published() { # what the bucket actually serves right now, as a kid list
  # Cache-busted: the object is uploaded with `cache-control: public, max-age=60`
  # and this is called seconds after the upload. Reading the plain URL would very
  # likely be served the PRE-change copy -- and the path that matters most here is
  # "gcloud reported failure but the object landed", where a stale read tells the
  # operator nothing changed and they stop.
  curl -fsS --max-time 20 "$issuer/.well-known/jwks.json?_=$(date +%s%N)" 2>/dev/null \
    | python3 -c 'import json,sys
try: print(" ".join(str(k.get("kid")) for k in json.load(sys.stdin)["keys"]))
except Exception as e: print(f"(unreadable: {e})")' 2>/dev/null \
    || echo "(could not fetch)"
}

audit_jwks() {
  "${SSH[@]}" "$admin" "$admin_env
    ko-auth device-jwks-changed --before-sha256 ${before_sha256@Q} --before-kids ${before_kids@Q} --mode $writer_mode --reason ${reason@Q}"
}

echo "publishing the reduced JWKS via $admin ..."
rd=$("${SSH[@]}" "$admin" 'mktemp -d ~/.jwks-publish.XXXXXX') \
  || { echo "could not reach the admin host $admin" >&2; exit 1; }
# A function, not an interpolated trap string: a bash EXIT trap runs in this same
# shell, so $rd is still in scope and needs no quoting at all. The interpolated
# form had to %q the remote path into a double-quoted word inside a double-quoted
# trap -- and bash would then eat the escapes before ssh saw them, so a $ or a
# backtick in the admin's $HOME became remote shell injection.
owner_login_active=0
owner_revoked=0
owner_files_deleted=0
delete_remote_scratch() {
  [ -n "${rd:-}" ] && [ "$owner_files_deleted" -eq 0 ] || return 0
  if [ "$owner_login_active" -eq 1 ] && [ "$owner_revoked" -eq 0 ]; then
    echo "OWNER REVOCATION UNRESOLVED: retaining the mode-protected credential and scratch directory $rd on $admin for retry" >&2
    return 1
  fi
  if ! "${SSH[@]}" "$admin" "set -e
    if [ -d ${rd@Q} ]; then
      find ${rd@Q} -type f -exec shred -u -- {} +
      find ${rd@Q} -depth -type d -exec rmdir -- {} +
    fi" >/dev/null 2>&1; then
    echo "could not shred/delete the remote publish scratch directory on $admin" >&2
    return 1
  fi
  owner_files_deleted=1
  return 0
}
revoke_owner_login() {
  [ "$owner_login_active" -eq 1 ] && [ "$owner_revoked" -eq 0 ] || return 0
  if ! "${SSH[@]}" "$admin" "$admin_env
    export CLOUDSDK_CONFIG=${rd@Q}/gcloud
    unset CLOUDSDK_AUTH_CREDENTIAL_FILE_OVERRIDE GOOGLE_APPLICATION_CREDENTIALS GOOGLE_EXTERNAL_ACCOUNT_ALLOW_EXECUTABLES
    nix shell nixpkgs#google-cloud-sdk -c gcloud auth revoke --all" >/dev/null 2>&1; then
    echo "could not revoke/delete the owner's scratch gcloud credentials on $admin; OWNER REVOCATION UNRESOLVED, credential retained for retry" >&2
    return 1
  fi
  owner_revoked=1
  delete_remote_scratch
}
# shellcheck disable=SC2329  # invoked by the EXIT trap below
cleanup() {
  local status=$?
  end_admin_session
  revoke_owner_login || status=1
  if [ "$owner_login_active" -eq 0 ] || [ "$owner_revoked" -eq 1 ]; then
    delete_remote_scratch || status=1
  else
    status=1
  fi
  rm -rf "$work"
  exit "$status"
}
trap cleanup EXIT
scp -q -o BatchMode=yes -o ConnectTimeout=10 "$work/after.json" "$admin:$rd/jwks.json" \
  || { echo "scp to $admin failed; the JWKS is unchanged" >&2; exit 1; }
# CLOUDSDK_CONFIG always points at the scratch dir. Normal writes have no stored
# login and use only the gcp:admin override. --owner-login instead creates a
# fresh owner login in that same scratch dir, never the host's default config.
if [ "$owner_login" -eq 1 ]; then
  owner_login_active=1
  "${SSH[@]}" "$admin" "$admin_env
    export CLOUDSDK_CONFIG=${rd@Q}/gcloud
    unset CLOUDSDK_AUTH_CREDENTIAL_FILE_OVERRIDE GOOGLE_APPLICATION_CREDENTIALS GOOGLE_EXTERNAL_ACCOUNT_ALLOW_EXECUTABLES
    nix shell nixpkgs#google-cloud-sdk -c gcloud auth login --no-launch-browser" \
    || { echo "owner gcloud login failed; the JWKS is unchanged" >&2; exit 1; }
fi
upload_rc=0
if [ "$owner_login" -eq 1 ]; then
  "${SSH[@]}" "$admin" "$admin_env
    export CLOUDSDK_CONFIG=${rd@Q}/gcloud
    unset CLOUDSDK_AUTH_CREDENTIAL_FILE_OVERRIDE GOOGLE_APPLICATION_CREDENTIALS GOOGLE_EXTERNAL_ACCOUNT_ALLOW_EXECUTABLES
    nix shell nixpkgs#google-cloud-sdk -c gcloud storage cp --content-type=application/json \
      --cache-control='public, max-age=60' ${rd@Q}/jwks.json ${bucket@Q}" || upload_rc=$?
else
  "${SSH[@]}" "$admin" "$admin_env
    export GOOGLE_EXTERNAL_ACCOUNT_ALLOW_EXECUTABLES=1 CLOUDSDK_CONFIG=${rd@Q}/gcloud CLOUDSDK_AUTH_CREDENTIAL_FILE_OVERRIDE=$admin_cred
    nix shell nixpkgs#google-cloud-sdk -c gcloud storage cp --content-type=application/json \
      --cache-control='public, max-age=60' ${rd@Q}/jwks.json ${bucket@Q}" || upload_rc=$?
fi
# Run the independent fetch/alert even if gcloud reports failure after landing
# the object. An unchanged object makes this command fail with 409, which is
# preferable to silently treating an uncertain upload as an unalerted write.
audit_rc=0
audit_jwks || audit_rc=$?
# Owner OAuth must not remain usable during the timing loop or on any failure
# path. Revoke it now; the EXIT trap repeats this if the upload/audit failed.
revoke_owner_login || exit 1
if [ "$upload_rc" -ne 0 ]; then
  echo "the upload reported failure; post-write check/alert status=$audit_rc. What the bucket serves NOW:" >&2
  echo "  $(published)" >&2
  exit 1
fi
if [ "$audit_rc" -ne 0 ]; then
  echo "the upload ran but secguard's post-write check/sec-critical alert failed; inspect the object now" >&2
  exit 1
fi
start=$(date +%s)
# The write and its sec-critical alert are done; the admin session has nothing
# left to do. End it before a timing loop that can run for half an hour.
end_admin_session; admin_session=""
[ -n "${baseline_at:-}" ] && echo "(baseline was $(( start - baseline_at ))s before this removal)"
echo "removed $kid at $(date -u '+%H:%M:%SZ'); the bucket now serves:"
echo "  $(published)"
echo "(pre-change JWKS saved at $saved; the bucket is versioned as well)"

[ -n "$testkey" ] || { echo "no test key given, so nothing to time. Done."; exit 0; }

echo "timing how long STS keeps accepting a JWT signed by $testkey ..."
accepted_any=0
for _ in $(seq 1 180); do
  # A fresh token each round: a cached one expires on its own and would read as
  # a revocation that never happened.
  if ! mint "$testkey"; then
    echo "the removal itself succeeded; the timing is unknown, not zero." >&2
    exit 2
  fi
  code=$(sts)
  prev_t=${t:-0}
  t=$(( $(date +%s) - start ))
  # Classified by sts-classify.py, not inline. Only an AUTHENTICATION refusal is
  # the revocation landing -- 401, or 400 with error=invalid_grant. STS also
  # answers 400 for a wrong audience and for a subject the provider condition
  # rejects, and counting those here prints a measured revocation time for what
  # is actually a stale KO_WIF_AUDIENCE. This loop used to match `400|401)` with
  # no inspection of the error field; the commit that fixed the same bug in
  # tests/wif-tpm.sh asserted this loop "already had" the rule, which was not
  # true. tests/wif-revoke-kid.sh now checks it instead of trusting a comment.
  verdict=$(python3 "$here/sts-classify.py" "$code" "$work/sts.json")
  case "${verdict%% *}" in
    accepted) accepted_any=1; echo "  t+${t}s: still accepted" ;;
    rejected)
      # A bracket, not a point: the previous round was accepted at t=$prev_t and
      # this one was refused at t=$t, so the change landed somewhere between.
      echo "REJECTED between t+${prev_t}s and t+${t}s: ${verdict#rejected }"
      exit 0 ;;
    *)
      # void: not a fact about the key at all. Retry -- never terminate on it,
      # or the bracket printed describes a network blip.
      echo "  t+${t}s: ${verdict#void } -- not a verdict about the key; retrying" >&2 ;;
  esac
  sleep 10
done
t=$(( $(date +%s) - start ))
if [ "$accepted_any" = 1 ]; then
  echo "still accepted after ${t}s -- longer than this script waits." >&2
  exit 1
fi
# Every round took the retry branch. Nothing was ever accepted, so "still
# accepted" would be a fabricated result -- the same defect as the sign-failure
# path, just reached through the timeout instead of a break.
echo "no round was ever accepted in ${t}s (persistent non-200: pool disabled, proxy, sustained 5xx?)." >&2
echo "the removal itself succeeded; the timing is unknown, not zero." >&2
exit 2
