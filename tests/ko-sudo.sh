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
check "wheel requires authentication" "grep -qx '%wheel ALL=(ALL:ALL) ALL' '$SRC/sudoers.d/10-wheel'"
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

echo "== config"
check "config.json is JSON" "jq -e . '$SRC/config.json'"
check "config.json pins https secguard" "jq -e '.secguard_url | startswith(\"https://\")' '$SRC/config.json'"
check "config.json key is a placeholder deploy must fill" "jq -e '.public_key == \"@HOST_SUDO_PUBLIC_KEY@\"' '$SRC/config.json'"
check "config.json is for fujiwara" "jq -e '.host == \"fujiwara\"' '$SRC/config.json'"

echo "== deploy wiring"
D=$ROOT/system/deploy
check "deploy asks for root exactly once" "[ \"\$(grep -c 'exec sudo -- ' '$D')\" = 1 ]"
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

echo "== install against a fake root (fujiwara today: stock PAM, NOPASSWD: ALL)"
R=$T/root
mkroot() {
  rm -rf "$R"; mkdir -p "$R/etc/sudoers.d" "$R/etc/pam.d" "$R/etc/ko-sudo" "$R/etc/nix" "$R/usr/lib/security"
  printf 'root ALL=(ALL:ALL) ALL\n%%wheel ALL=(ALL:ALL) NOPASSWD: ALL\n@includedir %s/etc/sudoers.d\n' "$R" > "$R/etc/sudoers"
  chmod 0440 "$R/etc/sudoers"; chmod 0750 "$R/etc/sudoers.d"
  printf '#%%PAM-1.0\nauth include system-auth\n' > "$R/etc/pam.d/sudo"
  printf 'disk:x:993:\nwheel:x:998:sauyon\n' > "$R/etc/group"
  printf 'extra-substituters = x\n' > "$R/etc/nix/nix.custom.conf"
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

check "helper + config install" "ko_sudo_install_helper '$T/src' '$T/helper'"
check "installed config pins the committed key" "jq -e --arg k \"\$(cat '$T/src/host-sudo-pub.b64')\" '.public_key == \$k' '$R/etc/ko-sudo/config.json'"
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
check "audit passes on the converged host" "ko_sudo_audit_host sauyon"
check "re-running the install is a no-op success" "ko_sudo_install_sudoers '$T/src' && ko_sudo_audit_host sauyon"

echo "== the audit keeps it from coming back"
rm -f "$R/etc/sudoers.d/30-ko-nopasswd"
printf '%%wheel ALL=(ALL:ALL) NOPASSWD: ALL\n' > "$R/etc/sudoers.d/30-ko-nopasswd"
refuses "audit fails when NOPASSWD: ALL reappears in a managed file" "ko_sudo_audit_host sauyon"
check "...and the next install puts the managed file back" "ko_sudo_install_sudoers '$T/src' && ko_sudo_audit_host sauyon"
printf 'extra-trusted-users = sauyon\n' >> "$R/etc/nix/nix.custom.conf"
refuses "audit fails while the user is a nix trusted-user" "ko_sudo_audit_host sauyon"

printf '\n=== ko-sudo tests: %d passed, %d failed ===\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
