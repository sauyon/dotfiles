#!/usr/bin/env bash
# Phone-approved sudo on fujiwara: system/ko-sudo/, system/sudoers.sh,
# system/ko-sudo.sh and their wiring into system/deploy.
#
# Never touches /etc and never runs sudo. The install half runs against a fake
# root (KO_SUDO_ROOT) and wants to look like root to `install -o root` and to
# visudo's owner checks, so run it in the sandbox as uid 0 of a user namespace:
#
#   KO_SUDO_TEST_SANDBOX=1 bwrap --ro-bind / / --tmpfs /home --tmpfs /run \
#     --tmpfs /tmp --dev /dev --proc /proc --unshare-all --die-with-parent \
#     --uid 0 --gid 0 --bind "$PWD" "$PWD" --chdir "$PWD" \
#     --setenv KO_SUDO_TEST_SANDBOX 1 bash tests/ko-sudo.sh
#
# visudo will grumble that /etc/sudo.conf is not owned by uid 0 inside the
# namespace; that warning is expected and harmless.
#
# The helper itself (request, phone wait, ML-DSA-65 verification, replay and
# fail-closed cases) is tested in kube: images/secguard/cmd/ko-sudo-approve.
set -uo pipefail

if [ "${KO_SUDO_TEST_SANDBOX:-0}" != 1 ] || [ "$(id -u)" != 0 ] || [ -w /etc ]; then
  echo "SKIP/FAIL: tests/ko-sudo.sh must run in the bwrap sandbox as namespace uid 0 (see header)" >&2
  exit 1
fi

cd "$(dirname "$0")/.." || exit 1
ROOT=$PWD
SRC=$ROOT/system/ko-sudo
# shellcheck source=../system/sudoers.sh
. ./system/sudoers.sh
# shellcheck source=../system/ko-sudo.sh
. ./system/ko-sudo.sh

T=$(mktemp -d); trap 'rm -rf "$T"' EXIT
pass=0; fail=0
ok() { pass=$((pass + 1)); printf '  ok   %s\n' "$1"; }
no() { fail=$((fail + 1)); printf '  FAIL %s%s\n' "$1" "${2:+ -- $2}" >&2; }
check() { if eval "$2" >/dev/null 2>&1; then ok "$1"; else no "$1"; fi; }
refuses() { if eval "$2" >/dev/null 2>&1; then no "$1" "accepted"; else ok "$1"; fi; }

echo "== managed sudoers files parse (visudo -cf)"
for f in "$SRC"/sudoers.d/*; do
  rm -f "$T/v"; cp "$f" "$T/v"; chmod 0440 "$T/v"
  check "visudo accepts sudoers.d/${f##*/}" "visudo -cqf '$T/v'"
done
mkdir -p "$T/vd"; cp "$SRC"/sudoers.d/* "$T/vd/"; chmod 0440 "$T"/vd/*; chmod 0750 "$T/vd"
sed "s|^@includedir /etc/sudoers.d$|@includedir $T/vd|" "$SRC/sudoers" > "$T/vmain"; chmod 0440 "$T/vmain"
check "visudo accepts sudoers with the managed drop-ins included" "visudo -cqf '$T/vmain'"

echo "== policy content"
check "no NOPASSWD: ALL anywhere in the managed set" "sudoers_no_blanket '$SRC/sudoers' '$SRC'/sudoers.d/*"
check "30-ko-nopasswd passes the narrow-rule lint" "sudoers_narrow_ok '$SRC/sudoers.d/30-ko-nopasswd'"
check "wheel requires authentication and cannot set env (NOSETENV)" "grep -qx '%wheel ALL=(ALL:ALL) NOSETENV: ALL' '$SRC/sudoers.d/10-wheel'"
check "env_keep is replaced, not appended (TERM only)" "grep -qx 'Defaults env_keep = \"TERM\"' '$SRC/sudoers'"
check "config.json env_keep/secure_path match sudoers" "jq -e '.env_keep == [\"TERM\"] and .secure_path == \"/usr/local/sbin:/usr/local/bin:/usr/bin\"' '$SRC/config.json' && grep -qx 'Defaults secure_path=\"/usr/local/sbin:/usr/local/bin:/usr/bin\"' '$SRC/sudoers'"
check "no credential cache (one approval = one command)" "grep -qx 'Defaults timestamp_timeout=0' '$SRC/sudoers.d/20-ko-sudo'"
check "one auth attempt (a denial must not re-ring)" "grep -qx 'Defaults passwd_tries=1' '$SRC/sudoers.d/20-ko-sudo'"
check "sudo -n never reaches PAM (no phone spam from probes)" "grep -qx 'Defaults !noninteractive_auth' '$SRC/sudoers.d/20-ko-sudo'"
check "main file includes only sudoers.d" "[ \"\$(grep -cE '^[@#]include' '$SRC/sudoers')\" = 1 ]"

echo "== the deploy gate catches every spelling of 'no password'"
i=0
for bad in \
  '%wheel ALL=(ALL:ALL) NOPASSWD: ALL' \
  'sauyon ALL=(ALL) NOPASSWD:ALL' \
  '#1000 ALL=(ALL) NOPASSWD: ALL' \
  'sauyon ALL = (root) NOPASSWD : SETENV: ALL' \
  'sauyon ALL=(root) NOPASSWD: /usr/bin/true, (root) ALL' \
  $'sauyon ALL=(root) NOPASSWD: \\\n  ALL' \
  $'Cmnd_Alias EVERYTHING = ALL\nsauyon ALL=(root) NOPASSWD: EVERYTHING' \
  'Defaults:sauyon !authenticate' \
  'Defaults !authenticate'; do
  i=$((i + 1)); printf '%s\n' "$bad" > "$T/bad$i"
  refuses "gate refuses: ${bad//$'\n'/ \\n }" "sudoers_no_blanket '$T/bad$i'"
done
printf '%s\n' '## %wheel ALL=(ALL:ALL) NOPASSWD: ALL' '%wheel ALL=(ALL:ALL) ALL' 'u ALL=(root) NOPASSWD: /usr/bin/wg show wg0' > "$T/good"
check "gate ignores the commented-out stock line and narrow rules" "sudoers_no_blanket '$T/good'"

echo "== narrow-rule lint"
i=0
for bad in \
  'u ALL=(root) NOPASSWD: /usr/bin/wg' \
  'u ALL=(root) NOPASSWD: /usr/bin/journalctl -u *' \
  'u ALL=(root) NOPASSWD: /bin/sh -c true' \
  'u ALL=(root) NOPASSWD: /usr/bin/env FOO=1 /usr/bin/true' \
  'u ALL=(root) NOPASSWD: /usr/bin/tee /etc/hosts' \
  'u ALL=(root) NOPASSWD: /usr/bin/vim /etc/hosts' \
  'u ALL=(root) NOPASSWD: /usr/bin/systemctl restart rke2-agent' \
  'u ALL=(root) NOPASSWD: wg show' \
  'u ALL=(root) NOPASSWD: /usr/bin/python3 -c 1' \
  'u ALL=(root) /usr/bin/wg show wg0'; do
  i=$((i + 1)); printf '%s\n' "$bad" > "$T/narrow$i"
  refuses "lint refuses: $bad" "sudoers_narrow_ok '$T/narrow$i'"
done
printf '%s\n' 'u ALL=(root) NOPASSWD: /usr/bin/wg show wg0, /usr/bin/nft list ruleset' > "$T/narrowok"
check "lint accepts fixed path + fixed args" "sudoers_narrow_ok '$T/narrowok'"

echo "== PAM stack: phone first, break-glass second, nothing that skips both"
mapfile -t auth < <(grep -E '^[[:space:]]*-?auth' "$SRC/pam.d/sudo")
[[ "${auth[0]-}" =~ ^auth[[:space:]]+\[success=done\ default=ignore\][[:space:]]+pam_exec\.so[[:space:]].*seteuid[[:space:]]/usr/local/libexec/ko-sudo-approve$ ]] \
  && ok "auth 1 is the phone approval, sufficient alone (success=done)" || no "auth 1 is the phone approval" "${auth[0]-}"
[[ "${auth[1]-}" =~ ^auth[[:space:]]+requisite[[:space:]]+pam_exec\.so[[:space:]].*seteuid[[:space:]]/usr/local/libexec/ko-sudo-approve[[:space:]]fallback-gate$ ]] \
  && ok "auth 2 is the requisite fallback gate" || no "auth 2 is the fallback gate" "${auth[1]-}"
[[ "${auth[2]-}" =~ ^auth[[:space:]]+requisite[[:space:]]+pam_u2f\.so[[:space:]].*authfile=/etc/ko-sudo/u2f_keys ]] \
  && ok "auth 3 is a requisite hardware-key touch from a root-owned authfile" || no "auth 3 is pam_u2f requisite" "${auth[2]-}"
[[ "${auth[3]-}" =~ ^auth[[:space:]]+include[[:space:]]+system-auth$ ]] \
  && ok "auth 4 is the password (system-auth, with faillock)" || no "auth 4 is system-auth" "${auth[3]-}"
[ "${#auth[@]}" = 4 ] && ok "exactly four auth lines" || no "exactly four auth lines" "${#auth[@]}"
refuses "no sufficient/permit/optional auth line could bypass both" "grep -Eq '^[[:space:]]*-?auth[[:space:]]+(sufficient|optional|\[[^]]*success=(ok|done)[^]]*\][[:space:]]+pam_(permit|rootok|succeed_if))' '$SRC/pam.d/sudo'"
check "pam_exec never exposes the auth token to the helper" "! grep -q expose_authtok '$SRC/pam.d/sudo'"


echo "== PAM stack against real libpam (stub modules via pam_exec)"
# The managed file, with only the module *implementations* swapped for stubs:
# ko-sudo-approve -> a stub that plays one outcome (and, like the real helper,
# leaves a fallback marker only for "unreachable"), pam_u2f -> a stub that
# succeeds only if a touch happened, system-auth -> a stub password check.
# Control flags and line order are the real file's, evaluated by libpam.
if ! command -v gcc >/dev/null || [ ! -e /usr/include/security/pam_appl.h ]; then
  no "libpam harness" "gcc or pam headers missing"
else
  P=$T/pam; mkdir -p "$P/conf"
  cat > "$P/h.c" <<'C'
#include <security/pam_appl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
static int conv(int n, const struct pam_message **m, struct pam_response **r, void *d) {
  (void)d; *r = calloc(n, sizeof **r);
  for (int i = 0; i < n; i++) {
    if (m[i]->msg_style == PAM_TEXT_INFO || m[i]->msg_style == PAM_ERROR_MSG) continue;
    return PAM_CONV_ERR; /* no tty: nobody answers prompts */
  }
  return PAM_SUCCESS;
}
int main(int c, char **v) {
  struct pam_conv pc = {conv, NULL}; pam_handle_t *h;
  if (c != 2 || pam_start_confdir("sudo", "sauyon", &pc, v[1], &h) != PAM_SUCCESS) return 99;
  int rc = pam_authenticate(h, 0);
  printf("%d\n", rc); pam_end(h, rc); return 0;
}
C
  gcc -o "$P/h" "$P/h.c" -lpam 2>"$P/gcc.err" || no "harness compiles" "$(cat "$P/gcc.err")"
  cat > "$P/approve" <<SH
#!/bin/sh
if [ "\${1-}" = fallback-gate ]; then
  echo gate >> "$P/calls"
  [ -e "$P/marker" ] && rm -f "$P/marker" && exit 0
  exit 1
fi
echo approve >> "$P/calls"
rm -f "$P/marker"
case \$(cat "$P/scenario") in
  approve) exit 0 ;;
  deny|invalid|ratelimited|unanswered) exit 1 ;;
  unreachable) : > "$P/marker"; exit 2 ;;
esac
exit 1
SH
  printf '#!/bin/sh\necho u2f >> %s/calls\n[ -e %s/touch ]\n' "$P" "$P" > "$P/u2f"
  printf '#!/bin/sh\necho password >> %s/calls\n[ -e %s/password-ok ]\n' "$P" "$P" > "$P/password"
  chmod +x "$P/approve" "$P/u2f" "$P/password"
  sed -e "s|/usr/local/libexec/ko-sudo-approve|$P/approve|" \
      -e "s|pam_u2f.so .*|pam_exec.so quiet $P/u2f|" "$SRC/pam.d/sudo" > "$P/conf/sudo"
  printf 'auth required pam_exec.so quiet %s/password\naccount required pam_permit.so\nsession required pam_permit.so\n' "$P" > "$P/conf/system-auth"

  pamcase() { # pamcase NAME SCENARIO TOUCH(0/1) PASSWORD(0/1) WANT(ok/fail) WANT_CALLS
    rm -f "$P/calls" "$P/touch" "$P/password-ok" "$P/marker"
    printf '%s' "$2" > "$P/scenario"
    [ "$3" = 1 ] && : > "$P/touch"
    [ "$4" = 1 ] && : > "$P/password-ok"
    local rc calls
    rc=$("$P/h" "$P/conf"); calls=$(tr '\n' ' ' < "$P/calls" 2>/dev/null); calls=${calls% }
    if { [ "$5" = ok ] && [ "$rc" = 0 ]; } || { [ "$5" = fail ] && [ "$rc" != 0 ] && [ -n "$rc" ]; }; then
      [ "$calls" = "$6" ] && ok "$1" || no "$1" "modules run: '$calls', want '$6'"
    else
      no "$1" "pam_authenticate=$rc (want $5), modules run: '$calls'"
    fi
  }
  pamcase "approve: phone alone is enough, no key, no password" approve 0 0 ok "approve"
  pamcase "deny: fails outright, never offers the key or password" deny 1 1 fail "approve gate"
  pamcase "invalid token: fails outright, no fallback" invalid 1 1 fail "approve gate"
  pamcase "rate limited (agent spamming): no fallback" ratelimited 1 1 fail "approve gate"
  pamcase "unanswered prompt: no fallback" unanswered 1 1 fail "approve gate"
  pamcase "unreachable -> key touch -> password: succeeds" unreachable 1 1 ok "approve gate u2f password"
  pamcase "unreachable, no touch: fails before the password (no faillock)" unreachable 0 1 fail "approve gate u2f"
  pamcase "unreachable, touch, wrong password: fails" unreachable 1 0 fail "approve gate u2f password"
fi


# Real sudo against the managed policy (env_reset, env_keep, NOSETENV) needs
# /etc/sudoers bound over, which this sandbox cannot do from inside: see
# tests/ko-sudo-env.sh, which builds its own sandbox.

echo "== polkit: no admin but root, no NetworkManager control for sauyon"
if ! command -v node >/dev/null; then
  no "polkit rules evaluated" "node not on PATH"
else
  node - "$SRC/polkit/10-ko-admin-root-only.rules" "$SRC/polkit/11-ko-no-network-control.rules" "$SRC/polkit/12-ko-no-sysupdate.rules" <<'JS' && ok "polkit rules evaluated (admin=root only; NM and sysupdate writes denied)" || no "polkit rules evaluated"
const fs = require('fs'), vm = require('vm');
const rules = [], admin = [];
const polkit = { Result: { YES: 'yes', NO: 'no' }, addRule: f => rules.push(f), addAdminRule: f => admin.push(f) };
for (const p of process.argv.slice(2)) vm.runInNewContext(fs.readFileSync(p, 'utf8'), { polkit });
const decide = (id, user) => { for (const r of rules) { const v = r({ id }, { user }); if (v !== undefined) return v; } };
const eq = (a, b, m) => { if (JSON.stringify(a) !== JSON.stringify(b)) throw new Error(m + ': ' + JSON.stringify(a)); };
eq(admin.length, 1, 'one admin rule');
eq(admin[0]({ id: 'org.freedesktop.policykit.exec' }, { user: 'sauyon' }), ['unix-user:0'], 'pkexec admin');
eq(admin[0]({ id: 'org.freedesktop.systemd1.manage-units' }, { user: 'sauyon' }), ['unix-user:0'], 'systemctl admin');
for (const a of ['network-control', 'enable-disable-network', 'enable-disable-wifi', 'settings.modify.system', 'settings.modify.own'])
  eq(decide('org.freedesktop.NetworkManager.' + a, 'sauyon'), 'no', a);
eq(decide('org.freedesktop.NetworkManager.network-control', 'root'), undefined, 'root untouched');
for (const a of ['update', 'update-to-version', 'vacuum', 'manage-features'])
  eq(decide('org.freedesktop.sysupdate1.' + a, 'sauyon'), 'no', 'sysupdate ' + a);
eq(decide('org.freedesktop.sysupdate1.check', 'sauyon'), undefined, 'sysupdate read-only check untouched');
eq(decide('org.freedesktop.sysupdate1.update', 'root'), undefined, 'root sysupdate untouched');
eq(decide('org.freedesktop.login1.power-off', 'sauyon'), undefined, 'other actions untouched');
JS
fi
check "udev drops uaccess from /dev/rfkill" "grep -qx 'SUBSYSTEM==\"misc\", KERNEL==\"rfkill\", TAG-=\"uaccess\"' '$SRC/udev/71-ko-no-rfkill-uaccess.rules'"

echo "== host audit catches every other way to skip per-command auth"
i=0
for bad in \
  'Defaults exempt_group=wheel' \
  'Defaults timestamp_timeout=-1' \
  'Defaults:sauyon timestamp_timeout=5' \
  'Defaults setenv' \
  'sauyon ALL=(ALL) SETENV: /usr/bin/true ""' \
  '%wheel ALL=(ALL) NOPASSWD: /usr/bin/bash' \
  'sauyon ALL=(root) NOPASSWD: /usr/bin/env, /usr/bin/tee' \
  'sauyon ALL=(root) NOPASSWD: sudoedit /etc/sudoers.d/*' \
  '@include /etc/other-sudoers'; do
  i=$((i + 1)); printf '%s\n' "$bad" > "$T/hp$i"; printf '@includedir /etc/sudoers.d\n' > "$T/hpmain"
  refuses "host audit refuses: $bad" "sudoers_host_policy_ok '$T/hpmain' '$T/hp$i'"
done
check "host audit accepts the managed set" "sudoers_host_policy_ok '$SRC/sudoers' '$SRC'/sudoers.d/*"

echo "== config"
check "config.json is JSON" "jq -e . '$SRC/config.json'"
check "config.json pins https secguard" "jq -e '.secguard_url | startswith(\"https://\")' '$SRC/config.json'"
check "config.json key is a placeholder deploy must fill" "jq -e '.public_key == \"@HOST_SUDO_PUBLIC_KEY@\"' '$SRC/config.json'"
check "config.json is for fujiwara" "jq -e '.host == \"fujiwara\"' '$SRC/config.json'"
check "config.json enables and requires KonMori device approval" "jq -e '.konmori_approval_enabled == true and .konmori_approval_require == true and .konmori_approval_keys_file == \"/etc/ko-sudo/konmori-approval-keys.json\" and .konmori_approval_origin == \"https://secguard.up.railway.app\"' '$SRC/config.json'"
check "konmori-approval-keys.json passes strict schema check" "_ko_konmori_keys_json_ok '$SRC/konmori-approval-keys.json'"
check "konmori-approval-keys.json pins sm-f976u1 ecdsa-p256-sha256 public key" "jq -e '.keys | length == 1 and .[0].id == \"sm-f976u1\" and .[0].alg == \"ecdsa-p256-sha256\" and .[0].spki == \"MFkwEwYHKoZIzj0CAQYIKoZIzj0DAQcDQgAEphSWHViF3Z8ZfKqzBMJem3qulPF8v9ckf7ZYbzp3NcuXk+Z70R4GcXKSLjd0YDPW5hZqlPB+VH9HgqUM1NCoGg==\"' '$SRC/konmori-approval-keys.json'"
check "sm-f976u1 SPKI matches biometric fingerprint a2f05e761e62bd4d" "[ \"\$(jq -r '.keys[0].spki' '$SRC/konmori-approval-keys.json' | base64 -d | sha256sum | cut -c1-16)\" = 'a2f05e761e62bd4d' ]"

echo "== deploy wiring"
D=$ROOT/system/deploy
check "deploy asks for root exactly once" "[ \"\$(grep -c 'exec sudo -- ' '$D')\" = 1 ]"
check "the one sudo runs the fixed bootstrap with the commit on argv, not this checkout" "grep -q 'exec sudo -- /usr/bin/bash -c \"\$KO_DEPLOY_BOOT\" ko-deploy \"\$sha\" \"\$envfile\"' '$D'"
check "the request secret is not taken from sops" "! grep -q hostSudoRequestSecret '$D'"
check "root trusts the user-built helper only through the pin" "grep -q 'ko_sudo_pinned_copy ko-sudo' '$D'"
check "the switch waits for the online self-test" "grep -q 'ko_sudo_selftest ko-sudo' '$D'"
check "deploy root phase refuses a bare root run" "grep -q 'run as your user' '$D'"
check "deploy installs ko-sudo only on fujiwara" "awk '/^case \"\\\$host\" in\$/{c=1} c&&/^fujiwara\\)\$/{f=1} f&&/ko_sudo_preflight/{print; exit}' '$D' | grep -q ko_sudo_preflight"
check "deploy runs the NOPASSWD audit" "grep -q 'ko_sudo_audit_host \"\$deploy_user\" || ko_sudo_failed=1' '$D'"
check "a failed audit fails the deploy" "grep -q 'if \[ -n \"\$ko_sudo_failed\" \]; then' '$D'"
g=$(grep -n 'assert_no_raw_disk_access "${USER' "$D" | head -1 | cut -d: -f1)
e=$(grep -n 'exec sudo -- ' "$D" | head -1 | cut -d: -f1)
[ -n "$g" ] && [ -n "$e" ] && [ "$g" -lt "$e" ] && ok "the raw-disk guard runs before the one sudo" || no "the raw-disk guard runs before the one sudo" "guard=$g sudo=$e"
check "the root phase guards the deploying user, not root" "grep -q 'assert_no_raw_disk_access \"\$deploy_user\" /dev' '$D'"
check "sops/nix run as the user in the root phase" "grep -q 'SOPS=\"as_user sops\"' '$D' && grep -q 'NIX=\"as_user nix\"' '$D'"
check "pam-u2f is in fujiwara's package list" "grep -qx 'pam-u2f' '$ROOT/system/packages.fujiwara'"
check "deploy never builds, links, or runs a user-supplied tailscale-patched path" "! grep -Eq 'as_user nix build.*tailscale-patched|ln -sfn.*tailscale-patched' '$D' && ! grep -q '/nix/var/nix/gcroots/tailscale-patched' '$ROOT/system/etc/systemd/system/tailscaled.service' && grep -q '^ExecStart=/usr/bin/tailscaled ' '$ROOT/system/etc/systemd/system/tailscaled.service'"
check "runbook has no stale RKE2 side door for fujiwara" "! grep -q 'RKE2' '$ROOT/docs/phone-approved-sudo.md'"
check "runbook documents KonMori phone biometric full-prompt signing" "grep -q 'konmori-approval-keys.json' '$ROOT/docs/phone-approved-sudo.md' && grep -q 'complete rendered prompt' '$ROOT/docs/phone-approved-sudo.md'"

echo "== install against a fake root (fujiwara today: stock PAM, NOPASSWD: ALL)"
R=$T/root
mkroot() {
  rm -rf "$R"; mkdir -p "$R/etc/sudoers.d" "$R/etc/pam.d" "$R/etc/ko-sudo" "$R/etc/nix" "$R/usr/lib/security"
  printf 'root ALL=(ALL:ALL) ALL\n%%wheel ALL=(ALL:ALL) NOPASSWD: ALL\n@includedir %s/etc/sudoers.d\n' "$R" > "$R/etc/sudoers"
  chmod 0440 "$R/etc/sudoers"; chmod 0750 "$R/etc/sudoers.d"
  printf '#%%PAM-1.0\nauth include system-auth\n' > "$R/etc/pam.d/sudo"
  printf 'disk:x:993:\nwheel:x:998:sauyon\n' > "$R/etc/group"
  printf 'extra-substituters = x\n' > "$R/etc/nix/nix.custom.conf"
  printf 'root:!*:20000::::::\nsauyon:$6$x:20000::::::\n' > "$R/etc/shadow"
}
mkroot
cp -r "$SRC" "$T/src"
printf '#!/bin/sh\nexit 1\n' > "$T/helper"; chmod 0755 "$T/helper"
export KO_SUDO_ROOT=$R

refuses "preflight refuses with nothing in place" "ko_sudo_preflight '$T/src' '$T/helper' sauyon"
out=$(ko_sudo_preflight "$T/src" "$T/helper" sauyon 2>&1)
for want in host-sudo-pub.b64 request-secret pam_u2f.so "no hardware key"; do
  [[ "$out" == *"$want"* ]] && ok "preflight names: $want" || no "preflight names: $want" "$out"
done
check "audit flags today's NOPASSWD: ALL" "! ko_sudo_audit_host sauyon"

# Meet every requirement.
head -c 1952 /dev/urandom | base64 -w0 > "$T/src/host-sudo-pub.b64"
printf 'x%.0s' $(seq 64) > "$R/etc/ko-sudo/request-secret"; chmod 0600 "$R/etc/ko-sudo/request-secret"
printf 'sauyon:cred,pub,es256,+presence\n' > "$R/etc/ko-sudo/u2f_keys"
: > "$R/usr/lib/security/pam_u2f.so"
printf 'sauyon:hw\n' > "$R/etc/ko-sudo/u2f_keys"
refuses "preflight refuses a key enrolled for someone else" "ko_sudo_preflight '$T/src' '$T/helper' alice"
check "preflight passes once break-glass and phone path exist" "ko_sudo_preflight '$T/src' '$T/helper' sauyon"

# Preflight must refuse missing, symlinked, or invalid konmori-approval-keys.json
# and any config.json that disables or relaxes device-approval enforcement.
cp -r "$T/src" "$T/src-kcheck"
rm -f "$T/src-kcheck/konmori-approval-keys.json"
out=$(ko_sudo_preflight "$T/src-kcheck" "$T/helper" sauyon 2>&1)
refuses "preflight refuses missing konmori-approval-keys.json" "ko_sudo_preflight '$T/src-kcheck' '$T/helper' sauyon"
[[ "$out" == *"konmori-approval-keys.json"* ]] && ok "preflight names missing konmori-approval-keys.json" || no "preflight names missing konmori-approval-keys.json" "$out"
ln -s "$T/src/konmori-approval-keys.json" "$T/src-kcheck/konmori-approval-keys.json"
refuses "preflight refuses symlinked konmori-approval-keys.json" "ko_sudo_preflight '$T/src-kcheck' '$T/helper' sauyon"
rm -f "$T/src-kcheck/konmori-approval-keys.json"
printf '{"keys":[]}\n' > "$T/src-kcheck/konmori-approval-keys.json"
refuses "preflight refuses empty keys array" "ko_sudo_preflight '$T/src-kcheck' '$T/helper' sauyon"
printf '{"keys":[{"id":"x","alg":"quick","spki":"AAAA"}]}\n' > "$T/src-kcheck/konmori-approval-keys.json"
refuses "preflight refuses unsupported/quick key alg" "ko_sudo_preflight '$T/src-kcheck' '$T/helper' sauyon"
printf '{"keys":[{"id":"x","alg":"ecdsa-p256-sha256","spki":"AAAA","pq_spki":"BBBB"}]}\n' > "$T/src-kcheck/konmori-approval-keys.json"
refuses "preflight refuses pq_spki paired with ecdsa-p256-sha256" "ko_sudo_preflight '$T/src-kcheck' '$T/helper' sauyon"
printf '{"keys":[{"id":"x","alg":"ecdsa-p256-sha256","spki":"AAAA","extra":1}]}\n' > "$T/src-kcheck/konmori-approval-keys.json"
refuses "preflight refuses unknown field in konmori-approval-keys.json" "ko_sudo_preflight '$T/src-kcheck' '$T/helper' sauyon"
cp "$T/src/konmori-approval-keys.json" "$T/src-kcheck/konmori-approval-keys.json"
jq '.konmori_approval_require = false' "$T/src/config.json" > "$T/src-kcheck/config.json"
refuses "preflight refuses config.json with konmori_approval_require=false" "ko_sudo_preflight '$T/src-kcheck' '$T/helper' sauyon"
jq '.konmori_approval_enabled = false' "$T/src/config.json" > "$T/src-kcheck/config.json"
refuses "preflight refuses config.json with konmori_approval_enabled=false" "ko_sudo_preflight '$T/src-kcheck' '$T/helper' sauyon"
rm -rf "$T/src-kcheck"

# Loose /etc/ko-sudo permissions and pre-existing symlink at keys path must be
# tightened / atomically replaced without following the symlink.
chmod 0775 "$R/etc/ko-sudo"
printf 'decoy\n' > "$T/decoy-keys"
ln -s "$T/decoy-keys" "$R/etc/ko-sudo/konmori-approval-keys.json"
check "helper + config + konmori keys install" "ko_sudo_install_helper '$T/src' '$T/helper'"
check "install tightens /etc/ko-sudo to 0755 root:root" "[ -d '$R/etc/ko-sudo' ] && [ ! -L '$R/etc/ko-sudo' ] && [ \"\$(stat -c '%u:%g %a' '$R/etc/ko-sudo')\" = '0:0 755' ]"
check "konmori-approval-keys.json is installed as root:root mode 0400 regular file" "[ -f '$R/etc/ko-sudo/konmori-approval-keys.json' ] && [ ! -L '$R/etc/ko-sudo/konmori-approval-keys.json' ] && [ \"\$(stat -c '%u:%g %a' '$R/etc/ko-sudo/konmori-approval-keys.json')\" = '0:0 400' ] && cmp -s '$SRC/konmori-approval-keys.json' '$R/etc/ko-sudo/konmori-approval-keys.json'"
check "atomic keys install did not clobber symlink target" "[ \"\$(cat '$T/decoy-keys')\" = 'decoy' ]"
check "installed config pins the committed key" "jq -e --arg k \"\$(cat '$T/src/host-sudo-pub.b64')\" '.public_key == \$k' '$R/etc/ko-sudo/config.json'"
check "installed config enables and requires KonMori device approval" "_ko_konmori_config_ok '$R/etc/ko-sudo/config.json'"
check "helper is a root-owned 0755 copy, not a symlink" "[ -f '$R/usr/local/libexec/ko-sudo-approve' ] && [ ! -L '$R/usr/local/libexec/ko-sudo-approve' ] && [ \"\$(stat -c '%a %u' '$R/usr/local/libexec/ko-sudo-approve')\" = '755 0' ]"
check "PAM install" "ko_sudo_install_pam '$T/src'"
check "installed PAM file is the managed one" "cmp -s '$SRC/pam.d/sudo' '$R/etc/pam.d/sudo'"

# An unmanaged drop-in blocks the sudoers swap and is never deleted.
printf 'sauyon ALL=(ALL) NOPASSWD: ALL\n' > "$R/etc/sudoers.d/99-mystery"; chmod 0440 "$R/etc/sudoers.d/99-mystery"
before=$(sha256sum "$R/etc/sudoers")
refuses "sudoers install refuses an unmanaged drop-in" "ko_sudo_install_sudoers '$T/src'"
check "...and leaves both it and /etc/sudoers untouched" "[ -f '$R/etc/sudoers.d/99-mystery' ] && [ \"\$(sha256sum '$R/etc/sudoers')\" = '$before' ]"
rm -f "$R/etc/sudoers.d/99-mystery"

# A managed file that does not parse changes nothing.
cp -r "$T/src" "$T/srcbad"; printf 'this is not sudoers(\n' >> "$T/srcbad/sudoers.d/30-ko-nopasswd"
refuses "sudoers install refuses a file visudo rejects" "ko_sudo_install_sudoers '$T/srcbad'"
check "...and nothing moved" "[ \"\$(sha256sum '$R/etc/sudoers')\" = '$before' ] && [ -z \"\$(ls -A '$R/etc/sudoers.d')\" ]"

check "sudoers install (validated, swapped)" "ko_sudo_install_sudoers '$T/src'"
check "installed tree passes visudo -c" "visudo -cqf '$R/etc/sudoers'"
check "NOPASSWD: ALL is gone" "sudoers_no_blanket '$R/etc/sudoers' '$R'/etc/sudoers.d/*"
check "sudoers files are 0440 root" "[ \"\$(stat -c '%a %u' '$R/etc/sudoers' '$R/etc/sudoers.d/10-wheel' | sort -u)\" = '440 0' ]"
refuses "audit fails before the polkit lockdown is installed" "ko_sudo_audit_host sauyon"
check "polkit/udev lockdown install" "ko_sudo_install_lockdown '$T/src'"
check "audit passes on the converged host" "ko_sudo_audit_host sauyon"
check "re-running the install is a no-op success" "ko_sudo_install_sudoers '$T/src' && ko_sudo_audit_host sauyon"

echo "== the audit keeps it from coming back"
rm -f "$R/etc/sudoers.d/30-ko-nopasswd"
printf '%%wheel ALL=(ALL:ALL) NOPASSWD: ALL\n' > "$R/etc/sudoers.d/30-ko-nopasswd"
refuses "audit fails when NOPASSWD: ALL reappears in a managed file" "ko_sudo_audit_host sauyon"
check "...and the next install puts the managed file back" "ko_sudo_install_sudoers '$T/src' && ko_sudo_audit_host sauyon"
printf 'extra-trusted-users = sauyon\n' >> "$R/etc/nix/nix.custom.conf"
refuses "audit fails while the user is a nix trusted-user" "ko_sudo_audit_host sauyon"
printf 'extra-substituters = x\n' > "$R/etc/nix/nix.custom.conf"
printf 'root:$6$abc:20000::::::\n' > "$R/etc/shadow"
refuses "audit fails while root has a usable password (su)" "ko_sudo_audit_host sauyon"
printf 'root::20000::::::\n' > "$R/etc/shadow"
refuses "audit fails while root has an EMPTY password" "ko_sudo_audit_host sauyon"
printf 'root:!*:20000::::::\n' > "$R/etc/shadow"
rm -f "$R/etc/polkit-1/rules.d/10-ko-admin-root-only.rules"
refuses "audit fails without the polkit admin rule" "ko_sudo_audit_host sauyon"
ko_sudo_install_lockdown "$T/src"
rm -f "$R/etc/polkit-1/rules.d/12-ko-no-sysupdate.rules"
refuses "audit fails without the sysupdate write denial" "ko_sudo_audit_host sauyon"
ko_sudo_install_lockdown "$T/src"

echo "== konmori-approval-keys permissions, symlink, parent-dir, and config regressions"
chmod 0600 "$R/etc/ko-sudo/konmori-approval-keys.json"
check "audit accepts exact mode 0600 on konmori-approval-keys.json" "ko_sudo_audit_host sauyon"
chmod 0400 "$R/etc/ko-sudo/konmori-approval-keys.json"
check "audit accepts exact mode 0400 on konmori-approval-keys.json" "ko_sudo_audit_host sauyon"
for badmode in 0640 0644 0604 0440 0700 0500 4600 2600 1600 4400; do
  chmod "$badmode" "$R/etc/ko-sudo/konmori-approval-keys.json"
  refuses "audit refuses konmori-approval-keys.json mode $badmode" "ko_sudo_audit_host sauyon"
done
chmod 0400 "$R/etc/ko-sudo/konmori-approval-keys.json"

mv "$R/etc/ko-sudo/konmori-approval-keys.json" "$T/saved-keys.json"
refuses "audit fails when konmori-approval-keys.json is missing" "ko_sudo_audit_host sauyon"
ln -s "$T/saved-keys.json" "$R/etc/ko-sudo/konmori-approval-keys.json"
refuses "audit fails when konmori-approval-keys.json is a symlink" "ko_sudo_audit_host sauyon"
rm -f "$R/etc/ko-sudo/konmori-approval-keys.json"
mv "$T/saved-keys.json" "$R/etc/ko-sudo/konmori-approval-keys.json"
chmod 0400 "$R/etc/ko-sudo/konmori-approval-keys.json"

chmod 0775 "$R/etc/ko-sudo"
refuses "audit fails when /etc/ko-sudo is group-writable (0775)" "ko_sudo_audit_host sauyon"
chmod 0777 "$R/etc/ko-sudo"
refuses "audit fails when /etc/ko-sudo is world-writable (0777)" "ko_sudo_audit_host sauyon"
chmod 0755 "$R/etc/ko-sudo"

cp "$R/etc/ko-sudo/config.json" "$T/saved-cfg.json"
jq '.konmori_approval_require = false' "$T/saved-cfg.json" > "$R/etc/ko-sudo/config.json"
refuses "audit fails when installed config sets konmori_approval_require=false" "ko_sudo_audit_host sauyon"
jq '.konmori_approval_enabled = false' "$T/saved-cfg.json" > "$R/etc/ko-sudo/config.json"
refuses "audit fails when installed config sets konmori_approval_enabled=false" "ko_sudo_audit_host sauyon"
jq '.konmori_approval_origin = "https://secguard.up.railway.app/"' "$T/saved-cfg.json" > "$R/etc/ko-sudo/config.json"
refuses "audit fails when konmori_approval_origin has a trailing slash" "ko_sudo_audit_host sauyon"
mv "$T/saved-cfg.json" "$R/etc/ko-sudo/config.json"
chmod 0644 "$R/etc/ko-sudo/config.json"
check "audit passes again after restoring config and keys" "ko_sudo_audit_host sauyon"

echo "== request secret, helper pin, online self-test"
rm -f "$R/etc/ko-sudo/request-secret"
check "request secret is generated as root, 0600, 64 hex" "ko_sudo_ensure_request_secret 2>/dev/null && [ \"\$(stat -c %a '$R/etc/ko-sudo/request-secret')\" = 600 ] && grep -Eqx '[0-9a-f]{64}' '$R/etc/ko-sudo/request-secret'"
sec1=$(sha256sum < "$R/etc/ko-sudo/request-secret")
ko_sudo_ensure_request_secret
check "...and never regenerated" "[ \"\$(sha256sum < '$R/etc/ko-sudo/request-secret')\" = '$sec1' ]"
printf 'helper-v1\n' > "$T/hbin"; sha256sum < "$T/hbin" | cut -d' ' -f1 > "$T/src/ko-sudo-approve.sha256"
check "pinned helper is accepted (as a root-owned copy)" "p=\$(TMPDIR=$T ko_sudo_pinned_copy '$T/src' '$T/hbin') && cmp -s \"\$p\" '$T/hbin'"
printf 'helper-evil\n' > "$T/hbin2"
refuses "a helper that does not match the pin is refused" "TMPDIR=$T ko_sudo_pinned_copy '$T/src' '$T/hbin2'"
mkcurl() { # mkcurl HTTP_CODE: a curl stub that insists on the secret arriving via -H @file
  cat > "$T/curl" <<STUB
#!/bin/sh
for a; do case "\$a" in @*) grep -q '^Authorization: Bearer [0-9a-f]\{64\}\$' "\${a#@}" || exit 9 ;; esac; done
echo "$1"
STUB
  chmod +x "$T/curl"
}
mkcurl 404; check "self-test passes when secguard accepts the secret (404 for an unknown id)" "CURL='$T/curl' ko_sudo_selftest '$T/src'"
mkcurl 401; refuses "self-test fails when Railway has another secret (401)" "CURL='$T/curl' ko_sudo_selftest '$T/src'"
mkcurl 000; refuses "self-test fails when secguard is unreachable" "CURL='$T/curl' ko_sudo_selftest '$T/src'"

echo "== deploy bootstrap: root runs a fetched snapshot of the approved commit"
B=$T/boot; mkdir -p "$B/work"
git init -q --bare "$B/remote.git"
git -C "$B/work" init -q; mkdir -p "$B/work/system"
printf '#!/bin/bash\necho "SNAPSHOT-DEPLOY $*"; d=$(cd "$(dirname "$0")/.." && pwd); echo "owner=$(stat -c %%u "$d") mode=$(stat -c %%a "$d") git=$([ -e "$d/.git" ] && echo yes || echo no) marker=$(cat "$d/marker")"\n' > "$B/work/system/deploy"
echo committed > "$B/work/marker"
git -C "$B/work" add -A; git -C "$B/work" -c user.name=t -c user.email=t@t commit -qm snap
git -C "$B/work" push -q "$B/remote.git" HEAD:refs/heads/master
bsha=$(git -C "$B/work" rev-parse HEAD)
echo tampered-after-commit > "$B/work/marker"
boot=$(bash -c 'source <(sed -n "/^KO_DEPLOY_BOOT=/,/--root-phase \"\$envfile\" \"\$sha\"'"'"'\$/p" "$1"); printf %s "$KO_DEPLOY_BOOT"' _ "$D")
boot=${boot//https:\/\/forge.ko.ag\/sauyon\/dotfiles.git/file:\/\/$B\/remote.git}
[[ "$boot" == *"file://$B/remote.git"* ]] && ok "bootstrap extracted" || no "bootstrap extracted" "$boot"
out=$(TMPDIR=$T bash -c "${boot//\/var\/tmp\//$T/}" ko-deploy "$bsha" /envfile 2>&1)
[[ "$out" == *"SNAPSHOT-DEPLOY --root-phase /envfile $bsha"* ]] && ok "bootstrap runs the snapshot's deploy with the commit" || no "bootstrap runs the snapshot" "$out"
[[ "$out" == *"owner=0 mode=755 git=no marker=committed"* ]] && ok "snapshot is root-owned, 0755, no .git, and has the COMMITTED content (not the local edit)" || no "snapshot properties" "$out"
[ -z "$(ls -d "$T"/ko-deploy.* 2>/dev/null)" ] && ok "snapshot removed afterwards" || no "snapshot removed afterwards"
out=$(bash -c "${boot//\/var\/tmp\//$T/}" ko-deploy "not-a-sha" /envfile 2>&1; echo "rc=$?")
[[ "$out" == *"rc=2"* ]] && ok "bootstrap refuses a malformed commit" || no "bootstrap refuses a malformed commit" "$out"
out=$(bash -c "${boot//\/var\/tmp\//$T/}" ko-deploy "$(printf 'f%.0s' $(seq 40))" /envfile 2>&1; echo "rc=$?")
[[ "$out" != *"SNAPSHOT-DEPLOY"* && "$out" != *"rc=0"* ]] && ok "bootstrap refuses a commit the forge does not have" || no "bootstrap refuses an unknown commit" "$out"
mkdir -p "$T/fakeco/system" "$T/fakeco/.git"; cp "$D" "$T/fakeco/system/deploy"
out=$(SUDO_USER=sauyon bash "$T/fakeco/system/deploy" --root-phase /envfile "$bsha" 2>&1; echo "rc=$?")
[[ "$out" == *"root-owned snapshot"* && "$out" == *"rc=1"* ]] && ok "root phase refuses to run from a git checkout" || no "root phase refuses a checkout" "$out"

printf '\n=== ko-sudo tests: %d passed, %d failed ===\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
