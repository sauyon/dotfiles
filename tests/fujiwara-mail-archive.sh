#!/usr/bin/env bash
# Cases for fujiwara's isolated mail-archive receipt gateway host setup:
#
#   system/hosts/fujiwara/etc/sysusers.d/ko-mail-archive.conf
#   system/hosts/fujiwara/etc/tmpfiles.d/ko-mail-archive.conf
#   system/hosts/fujiwara/etc/ko-mail-archive/config.json.example
#   system/hosts/fujiwara/usr/local/lib/systemd/system/ko-mail-archive-gateway.service
#   system/hosts/fujiwara/libexec/ko-mail-archive-gateway
#   system/deploy (fujiwara-only host-gate block; disabled by default)
#
# Nothing here touches /etc, /run, systemd, or needs root.
#
#   ./tests/fujiwara-mail-archive.sh
set -uo pipefail

cd "$(dirname "$0")/.." || { echo "FAIL: could not cd to repo root" >&2; exit 1; }

SYSUSERS=./system/hosts/fujiwara/etc/sysusers.d/ko-mail-archive.conf
TMPFILES=./system/hosts/fujiwara/etc/tmpfiles.d/ko-mail-archive.conf
EXAMPLE=./system/hosts/fujiwara/etc/ko-mail-archive/config.json.example
UNIT=./system/hosts/fujiwara/usr/local/lib/systemd/system/ko-mail-archive-gateway.service
LAUNCHER=./system/hosts/fujiwara/libexec/ko-mail-archive-gateway
DEPLOY=./system/deploy

fails=0
n=0

die() {
  printf 'FAIL setup - %s\n' "$1" >&2
  exit 1
}

tmp_dir=$(mktemp -d) || die "mktemp -d failed"
trap 'rm -rf "$tmp_dir"' EXIT

PYTHON3=$(command -v python3 2>/dev/null || true)
if [ -z "$PYTHON3" ] && command -v nix >/dev/null 2>&1; then
  py_out=$(nix build --no-link --print-out-paths .#homeConfigurations.fujiwara.pkgs.python3 2>/dev/null || true)
  [ -x "${py_out:-}/bin/python3" ] && PYTHON3="$py_out/bin/python3"
fi
[ -x "${PYTHON3:-}" ] || die "python3 not found"

report() { # report <name> <ok|no> [detail]
  n=$((n + 1))
  if [ "$2" = ok ]; then
    printf 'ok %d - %s\n' "$n" "$1"
  else
    printf 'FAIL %d - %s\n      %s\n' "$n" "$1" "${3:-failed}"
    fails=$((fails + 1))
  fi
}

# ── 1. File presence and strict fujiwara-only host scoping ───────────────────
for f in "$SYSUSERS" "$TMPFILES" "$EXAMPLE" "$UNIT" "$LAUNCHER"; do
  if [ -r "$f" ]; then
    report "host-scoped file exists: $f" ok
  else
    report "host-scoped file exists: $f" no "missing or unreadable"
  fi
done

if [ -x "$LAUNCHER" ]; then
  report "launcher script is executable" ok
else
  report "launcher script is executable" no "$LAUNCHER lacks +x"
fi

shared_leaks=""
for rel in \
  system/etc/sysusers.d/ko-mail-archive.conf \
  system/etc/tmpfiles.d/ko-mail-archive.conf \
  system/etc/ko-mail-archive/config.json.example \
  system/etc/systemd/system/ko-mail-archive-gateway.service; do
  [ -e "$rel" ] && shared_leaks="${shared_leaks:+$shared_leaks, }$rel"
done
if [ -z "$shared_leaks" ]; then
  report "mail-archive files do not leak into shared system/etc/" ok
else
  report "mail-archive files do not leak into shared system/etc/" no "found: $shared_leaks"
fi

# ── 2. Declarative sysusers, tmpfiles, example config, and systemd unit ──────
if grep -Fqx 'u! ko-mail-archive - "Isolated mail-archive receipt gateway user" /var/empty /usr/bin/nologin' "$SYSUSERS" \
  && ! grep -v '^[[:space:]]*#' "$SYSUSERS" | grep -Eq '^[[:space:]]*m[[:space:]]|\b(sauyon|wheel|kvm|disk|qemu)\b'; then
  report "sysusers creates locked nologin ko-mail-archive user with zero supplemental groups" ok
else
  report "sysusers creates locked nologin ko-mail-archive user with zero supplemental groups" no "unexpected content in $SYSUSERS"
fi

if grep -Fqx 'd /etc/ko-mail-archive 0750 root ko-mail-archive -' "$TMPFILES" \
  && grep -Fqx 'd /run/ko-mail-archive 0700 root root -' "$TMPFILES" \
  && grep -Fqx 'x /tmp/ko-mail-archive-locks-*' "$TMPFILES"; then
  report "tmpfiles isolates /etc/ko-mail-archive, /run/ko-mail-archive, and excludes /tmp/ko-mail-archive-locks-*" ok
else
  report "tmpfiles isolates /etc/ko-mail-archive, /run/ko-mail-archive, and excludes /tmp/ko-mail-archive-locks-*" no "unexpected content in $TMPFILES"
fi

if "$PYTHON3" -B - "$EXAMPLE" <<'PY'
import json, sys
doc = json.loads(open(sys.argv[1], "r", encoding="utf-8").read())
assert doc["enabled"] is False
assert doc["allow_receipt_reads"] is False
assert doc["listen"] == "127.0.0.1:19443"
st = doc["stalwart"]
assert st["imap_host"] == "mail-imap.ko.ag"
assert st["imap_port"] == 993
assert st["mailbox"] == "All Mail"
assert "@" not in json.dumps(doc)
PY
then
  report "config.json.example defaults disabled, metadata-only (allow_receipt_reads=false), loopback, mail-imap.ko.ag:993, zero emails" ok
else
  report "config.json.example defaults disabled, metadata-only (allow_receipt_reads=false), loopback, mail-imap.ko.ag:993, zero emails" no "invalid example config"
fi

missing_unit=""
for line in \
  "ConditionPathExists=/etc/ko-mail-archive/enabled" \
  "ConditionPathExists=/etc/ko-mail-archive/config.json" \
  "ConditionPathExists=/etc/ko-mail-archive/server.crt" \
  "ConditionPathExists=/etc/ko-mail-archive/server.key" \
  "ConditionPathExists=/etc/ko-mail-archive/peer-ca.pem" \
  "ConditionPathExists=/etc/ko-mail-archive/secguard-pq-jwks.json" \
  "ConditionPathExists=/etc/ko-mail-archive/konmori-approval-keys.json" \
  "ConditionPathExists=/etc/ko-mail-archive/verify-token" \
  "ConditionPathExists=/run/ko-mail-archive/stalwart-admin-password" \
  "ConditionPathExists=/run/ko-mail-archive/stalwart-owner-password" \
  "ConditionPathExists=/usr/local/libexec/ko-mail-archive/archive-receipt-gateway" \
  "ConditionPathExists=/usr/local/libexec/ko-mail-archive/archive_gateway_supervisor.py" \
  "ConditionPathExists=/usr/local/libexec/ko-mail-archive/keiki_principal.py" \
  "ConditionPathExists=!/run/ko-panic-host.lockdown" \
  "User=ko-mail-archive" \
  "Group=ko-mail-archive" \
  "SupplementaryGroups=" \
  "ExecStart=/usr/local/libexec/ko-mail-archive/ko-mail-archive-gateway" \
  "KillMode=mixed" \
  "KillSignal=SIGTERM" \
  "TimeoutStopSec=90" \
  "Restart=no" \
  "UMask=0077" \
  "LoadCredential=server_key:/etc/ko-mail-archive/server.key" \
  "LoadCredential=verify_token:/etc/ko-mail-archive/verify-token" \
  "LoadCredential=stalwart_admin_password:/run/ko-mail-archive/stalwart-admin-password" \
  "LoadCredential=stalwart_owner_password:/run/ko-mail-archive/stalwart-owner-password" \
  "NoNewPrivileges=yes" \
  "PrivateTmp=no" \
  "ProtectHome=yes" \
  "ProtectSystem=strict" \
  "ReadWritePaths=/tmp" \
  "ReadOnlyPaths=/etc/ko-mail-archive" \
  "PrivateDevices=yes" \
  "ProtectKernelModules=yes" \
  "ProtectKernelTunables=yes" \
  "ProtectKernelLogs=yes" \
  "ProtectControlGroups=yes" \
  "LockPersonality=yes" \
  "RestrictNamespaces=yes" \
  "RestrictRealtime=yes" \
  "RestrictSUIDSGID=yes" \
  "CapabilityBoundingSet=" \
  "AmbientCapabilities="; do
  grep -Fqx "$line" "$UNIT" || missing_unit="${missing_unit:+$missing_unit; }$line"
done
if [ -z "$missing_unit" ]; then
  report "ko-mail-archive-gateway.service enforces all isolation, LoadCredential, shared-lock PrivateTmp=no, and ConditionPathExists gates" ok
else
  report "ko-mail-archive-gateway.service enforces all isolation, LoadCredential, shared-lock PrivateTmp=no, and ConditionPathExists gates" no "missing: $missing_unit"
fi

if ! grep -hv '^[[:space:]]*#' "$UNIT" "$LAUNCHER" "$EXAMPLE" | grep -Eq '(/home/sauyon|\.nix-profile|@)'; then
  report "unit, launcher, and example config contain zero /home/sauyon, .nix-profile, or email literals" ok
else
  report "unit, launcher, and example config contain zero /home/sauyon, .nix-profile, or email literals" no "forbidden reference found"
fi

# ── 3. system/deploy fujiwara-only gate and never-auto-enable guard ──────────
if grep -Fq 'hosts/fujiwara/etc/sysusers.d/ko-mail-archive.conf' "$DEPLOY" \
  && grep -Fq 'hosts/fujiwara/etc/tmpfiles.d/ko-mail-archive.conf' "$DEPLOY" \
  && grep -Fq 'hosts/fujiwara/usr/local/lib/systemd/system/ko-mail-archive-gateway.service' "$DEPLOY" \
  && ! grep -E 'systemctl[[:space:]]+(enable|start|restart)[[:space:]].*ko-mail-archive-gateway' "$DEPLOY"; then
  report "system/deploy installs ko-mail-archive-gateway under fujiwara gate without enabling or starting it" ok
else
  report "system/deploy installs ko-mail-archive-gateway under fujiwara gate without enabling or starting it" no "deploy wiring check failed"
fi

# ── 4. Launcher fail-closed behavioral tests (offline, zero network) ─────────
cfg_dir="$tmp_dir/etc"
cred_dir="$tmp_dir/creds"
mkdir -p "$cfg_dir" "$cred_dir"
chmod 0750 "$cfg_dir"
chmod 0700 "$cred_dir"

printf '%s\n' '-----BEGIN CERTIFICATE-----' 'MIIB' '-----END CERTIFICATE-----' > "$cfg_dir/server.crt"
printf '%s\n' '-----BEGIN CERTIFICATE-----' 'MIIB' '-----END CERTIFICATE-----' > "$cfg_dir/peer-ca.pem"
printf '%s\n' '{"keys":[{"kty":"AKP","alg":"ML-DSA-65","use":"sig","kid":"test-kid","pub":"AAAA"}]}' > "$cfg_dir/secguard-pq-jwks.json"
cp ./system/ko-sudo/konmori-approval-keys.json "$cfg_dir/konmori-approval-keys.json"

printf '%s\n' '-----BEGIN PRIVATE KEY-----' 'MIIE' '-----END PRIVATE KEY-----' > "$cred_dir/server_key"
printf '%s\n' '0123456789abcdef0123456789abcdef01234567' > "$cred_dir/verify_token"
printf '%s\n' 'stub-admin-pw' > "$cred_dir/stalwart_admin_password"
printf '%s\n' 'stub-owner-pw' > "$cred_dir/stalwart_owner_password"
chmod 0600 "$cred_dir"/*

fake_gw="$tmp_dir/archive-receipt-gateway"
printf '#!/bin/sh\nexit 0\n' > "$fake_gw"
chmod 0755 "$fake_gw"

cap_file="$tmp_dir/captured.json"
fake_sup="$tmp_dir/fake_supervisor.py"
cat > "$fake_sup" <<'PY'
#!/usr/bin/python3 -B
import json, os, sys
assert "--enable" in sys.argv[1:]
for k in ("HTTP_PROXY", "HTTPS_PROXY", "ALL_PROXY", "http_proxy", "https_proxy"):
    assert k not in os.environ, f"proxy env leaked: {k}"
raw = sys.stdin.read()
doc = json.loads(raw)
out = os.environ["TEST_CAPTURE_FILE"]
with open(out, "w", encoding="utf-8") as fh:
    json.dump({"argv": sys.argv[1:], "doc": doc}, fh)
PY
chmod 0755 "$fake_sup"

run_launcher() {
  HTTP_PROXY="http://proxy.invalid:3128" \
  HTTPS_PROXY="http://proxy.invalid:3128" \
  TEST_CAPTURE_FILE="$cap_file" \
  "$PYTHON3" -B "$LAUNCHER" \
    --allow-root-test \
    --config-dir "$cfg_dir" \
    --credentials-dir "$cred_dir" \
    --supervisor "$fake_sup" \
    --gateway-bin "$fake_gw" 2>&1
}

# Case 4a: disabled by default -> rc=2
cp "$EXAMPLE" "$cfg_dir/config.json"
out=$(run_launcher); rc=$?
if [ "$rc" -eq 2 ] && grep -Fq "disabled" <<<"$out"; then
  report "launcher refuses disabled config.json with rc=2" ok
else
  report "launcher refuses disabled config.json with rc=2" no "rc=$rc out=$out"
fi

# Case 4b: non-boolean allow_receipt_reads refused -> rc=1
cat > "$cfg_dir/config.json" <<'JSON'
{
  "enabled": true,
  "allow_receipt_reads": "false",
  "listen": "127.0.0.1:19443",
  "stalwart": {
    "admin_url": "http://127.0.0.1:18080",
    "imap_host": "mail-imap.ko.ag",
    "imap_port": 993,
    "owner_principal": "archive-owner",
    "keiki_principal": "keiki-archive-reader",
    "domain": "ko.ag",
    "mailbox": "All Mail"
  }
}
JSON
out=$(run_launcher); rc=$?
if [ "$rc" -eq 1 ] && grep -Fq "strict JSON boolean" <<<"$out"; then
  report "launcher refuses non-boolean allow_receipt_reads" ok
else
  report "launcher refuses non-boolean allow_receipt_reads" no "rc=$rc out=$out"
fi

# Case 4c: secret key embedded in config.json refused -> rc=1
cat > "$cfg_dir/config.json" <<'JSON'
{
  "enabled": true,
  "verify_token": "must-not-live-in-config",
  "stalwart": {
    "admin_url": "http://127.0.0.1:18080",
    "imap_host": "mail-imap.ko.ag",
    "imap_port": 993,
    "owner_principal": "archive-owner",
    "keiki_principal": "keiki-archive-reader",
    "domain": "ko.ag",
    "mailbox": "All Mail"
  }
}
JSON
out=$(run_launcher); rc=$?
if [ "$rc" -eq 1 ] && grep -Fq "must not contain secret/runtime keys" <<<"$out"; then
  report "launcher refuses secrets embedded inside config.json" ok
else
  report "launcher refuses secrets embedded inside config.json" no "rc=$rc out=$out"
fi

# Case 4d: non-loopback listen refused -> rc=1
cat > "$cfg_dir/config.json" <<'JSON'
{
  "enabled": true,
  "listen": "0.0.0.0:19443",
  "stalwart": {
    "admin_url": "http://127.0.0.1:18080",
    "imap_host": "mail-imap.ko.ag",
    "imap_port": 993,
    "owner_principal": "archive-owner",
    "keiki_principal": "keiki-archive-reader",
    "domain": "ko.ag",
    "mailbox": "All Mail"
  }
}
JSON
out=$(run_launcher); rc=$?
if [ "$rc" -eq 1 ] && grep -Fq "strictly 127.0.0.1" <<<"$out"; then
  report "launcher refuses non-loopback listen address" ok
else
  report "launcher refuses non-loopback listen address" no "rc=$rc out=$out"
fi

# Case 4e: valid enabled config omits allow_receipt_reads -> defaults to false,
# scrubs proxy env, pipes stdin envelope + EOF directly to supervisor --enable
cat > "$cfg_dir/config.json" <<'JSON'
{
  "enabled": true,
  "listen": "127.0.0.1:19443",
  "stalwart": {
    "admin_url": "http://127.0.0.1:18080",
    "imap_host": "mail-imap.ko.ag",
    "imap_port": 993,
    "owner_principal": "archive-owner",
    "keiki_principal": "keiki-archive-reader",
    "domain": "ko.ag",
    "mailbox": "All Mail",
    "allow_loopback_plaintext": true,
    "credential_ttl_seconds": 600
  }
}
JSON
rm -f "$cap_file"
out=$(run_launcher); rc=$?
if [ "$rc" -eq 0 ] && "$PYTHON3" -B - "$cap_file" "$fake_gw" "$cfg_dir/konmori-approval-keys.json" <<'PY'
import json, sys
cap = json.loads(open(sys.argv[1], "r", encoding="utf-8").read())
doc = cap["doc"]
assert cap["argv"] == ["--enable"]
assert doc["enabled"] is True
assert doc["allow_receipt_reads"] is False
assert doc["listen"] == "127.0.0.1:19443"
assert doc["gateway_cmd"] == [sys.argv[2]]
assert doc["device_keys_path"] == sys.argv[3]
assert doc["stalwart"]["imap_host"] == "mail-imap.ko.ag"
assert doc["stalwart"]["imap_port"] == 993
assert doc["admin_password"] == "stub-admin-pw"
assert doc["owner_password"] == "stub-owner-pw"
assert len(doc["verify_token"]) >= 32
PY
then
  report "launcher pipes valid metadata-only (allow_receipt_reads=false) envelope over anonymous stdin pipe and scrubs proxies" ok
else
  report "launcher pipes valid metadata-only (allow_receipt_reads=false) envelope over anonymous stdin pipe and scrubs proxies" no "rc=$rc out=$out"
fi

echo
echo "$((n-fails))/$n passed"
[ "$fails" -eq 0 ]
