#!/usr/bin/env bash
# Real sudo, managed policy: nothing from the caller's environment reaches the
# command, and the caller cannot add any (NOSETENV beats the SETENV that an
# ALL rule implies).
#
# Run from the host as yourself; it never touches /etc and never runs the
# host's sudo with the host's policy. It builds a policy from
# system/ko-sudo/ (the wheel rule applied to root, the only user in a user
# namespace), then runs sudo inside
#   bwrap --ro-bind / / --tmpfs /home --tmpfs /run --tmpfs /tmp --dev /dev
#         --proc /proc --unshare-all --die-with-parent --uid 0 --gid 0
# with that policy bound over /etc/sudoers and /etc/sudo.conf. Root never
# authenticates, so this exercises exactly the policy half. -P skips
# setgroups(), which a user namespace forbids.
#
#   ./tests/ko-sudo-env.sh
set -uo pipefail
cd "$(dirname "$0")/.." || exit 1
SRC=$PWD/system/ko-sudo
E=$(mktemp -d /var/tmp/ko-sudo-env.XXXXXX); trap 'rm -rf "$E"' EXIT
mkdir -p "$E/sd"
sed -e '/^root ALL=(ALL:ALL) ALL$/d' -e '/^@includedir/d' "$SRC/sudoers" > "$E/sudoers"
for f in "$SRC"/sudoers.d/*; do sed 's/^%wheel /root /' "$f" >> "$E/sudoers"; done
chmod 0400 "$E/sudoers"
printf 'Plugin sudoers_policy sudoers.so sudoers_mode=0400\nPlugin sudoers_io sudoers.so sudoers_mode=0400\nPlugin sudoers_audit sudoers.so sudoers_mode=0400\n' > "$E/sudo.conf"
# Inside a single-UID/GID user namespace (--uid 0 --gid 0), only gid 0 is
# mapped, so glibc grantpt() fails with EINVAL when /etc/group maps `tty` to
# gid 5 under `Defaults use_pty`. Map `tty` to gid 0 inside the test namespace.
printf 'root:x:0:\ntty:x:0:\n' > "$E/group"

pass=0; fail=0
ok() { pass=$((pass + 1)); printf '  ok   %s\n' "$1"; }
no() { fail=$((fail + 1)); printf '  FAIL %s%s\n' "$1" "${2:+ -- $2}" >&2; }
sb() {
  bwrap --ro-bind / / --tmpfs /home --tmpfs /run --tmpfs /tmp --dev /dev --proc /proc \
    --unshare-all --die-with-parent --uid 0 --gid 0 \
    --ro-bind "$E/sudoers" /etc/sudoers --ro-bind "$E/sd" /etc/sudoers.d --ro-bind "$E/sudo.conf" /etc/sudo.conf \
    --ro-bind "$E/group" /etc/group \
    --clearenv --setenv PATH /usr/bin "$@" 2>&1 | grep -v 'sudo.conf is owned'
}

out=$(sb /usr/bin/env LD_PRELOAD=/home/sauyon/x.so LD_LIBRARY_PATH=/home/sauyon/lib PYTHONPATH=/home/sauyon/py \
  PERL5LIB=/home/sauyon/pl BASH_ENV=/home/sauyon/b.sh ENV=/home/sauyon/e.sh 'PS1=$(id)' GCONV_PATH=/home/sauyon/g \
  LANG=/home/sauyon/evil-locale TZ=/home/sauyon/tz TERM=xterm-kosudo /usr/bin/sudo -P /usr/bin/env)
if [[ "$out" == *"SUDO_COMMAND=/usr/bin/env"* ]]; then
  ok "sudo ran the command under the managed policy"
  for v in LD_PRELOAD LD_LIBRARY_PATH PYTHONPATH PERL5LIB BASH_ENV ENV PS1 GCONV_PATH TZ; do
    if grep -q "^$v=" <<<"$out"; then no "caller's $v is dropped" "$(grep "^$v=" <<<"$out")"; else ok "caller's $v is dropped"; fi
  done
  if grep -q '^LANG=/home' <<<"$out"; then no "caller's LANG is dropped" "$(grep '^LANG=' <<<"$out")"; else ok "caller's LANG is dropped (env_check emptied)"; fi
  grep -qx 'TERM=xterm-kosudo' <<<"$out" && ok "TERM (env_keep) is kept" || no "TERM (env_keep) is kept"
  grep -qx 'PATH=/usr/local/sbin:/usr/local/bin:/usr/bin' <<<"$out" && ok "PATH is secure_path" || no "PATH is secure_path"
else
  no "sudo ran the command under the managed policy" "$out"
fi
for form in "LD_PRELOAD=/home/sauyon/x.so /usr/bin/true" "LD_LIBRARY_PATH=/x /usr/bin/true" "PYTHONPATH=/x /usr/bin/true" \
            "-E /usr/bin/true" "--preserve-env=LD_PRELOAD /usr/bin/true" "--preserve-env /usr/bin/true"; do
  # shellcheck disable=SC2086 # the form is word-split on purpose
  out=$(sb /usr/bin/env LD_PRELOAD=/home/sauyon/x.so /usr/bin/sudo -P $form; echo "rc=${PIPESTATUS[0]}")
  if [[ "$out" == *"not allowed"* ]]; then ok "sudo refuses: $form"; else no "sudo refuses: $form" "$out"; fi
done

# The tag is what binds: without NOSETENV the same policy lets LD_PRELOAD through.
sed -i 's/NOSETENV: //' "$E/sudoers"
out=$(sb /usr/bin/sudo -P LD_PRELOAD=/home/sauyon/x.so /usr/bin/env)
if grep -q '^LD_PRELOAD=' <<<"$out"; then ok "control: without NOSETENV the caller's LD_PRELOAD does get through"; else no "control: without NOSETENV LD_PRELOAD gets through" "$out"; fi

printf '\n=== ko-sudo env tests: %d passed, %d failed ===\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
