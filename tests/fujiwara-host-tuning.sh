#!/usr/bin/env bash
# Cases for fujiwara host tuning drop-ins and system/deploy wiring:
#
#   system/hosts/fujiwara/etc/sysctl.d/90-vm-tuning.conf
#     Sets vm.swappiness=100 and vm.min_free_kbytes=262144 for fujiwara's
#     125 GiB unified RAM + 62.5 GiB zram0 + 96 GiB AMDGPU GTT layout.
#
#   system/hosts/fujiwara/etc/tmpfiles.d/tmp.conf
#     Overrides /usr/lib/tmpfiles.d/tmp.conf with 1d cleanup on RAM-backed
#     /tmp while preserving 30d /var/tmp and excluding long-lived daemon,
#     agent, SSH, tmux, and browser runtime paths.
#
#   system/hosts/fujiwara/etc/tmpfiles.d/90-disable-zswap.conf
#     Disables zswap at boot and deploy time so zswap does not double-compress
#     ahead of zram0.
#
#   system/hosts/fujiwara/etc/cmdline.d/zswap.conf
#     Persists zswap.enabled=0 for future Arch UKI builds.
#
#   system/deploy
#     Installs these drop-ins strictly under a fujiwara host gate (never via
#     the shared system/etc/ copy), removes stale 70-zram-swappiness.conf and
#     60-workstation-reserve.conf, and applies VM sysctl + zswap-off live.
#
# Nothing here writes to /etc or needs root.
#
#   ./tests/fujiwara-host-tuning.sh
set -u

cd "$(dirname "$0")/.." || exit 1

SYSCTL=./system/hosts/fujiwara/etc/sysctl.d/90-vm-tuning.conf
TMPFILES=./system/hosts/fujiwara/etc/tmpfiles.d/tmp.conf
ZSWAP_TMPFILES=./system/hosts/fujiwara/etc/tmpfiles.d/90-disable-zswap.conf
ZSWAP_CMDLINE=./system/hosts/fujiwara/etc/cmdline.d/zswap.conf
DEPLOY=./system/deploy
fails=0; n=0

report() { # report <name> <ok?> <detail>
  n=$((n + 1))
  if [ "$2" = ok ]; then
    printf 'ok %d - %s\n' "$n" "$1"
  else
    printf 'FAIL %d - %s\n      %s\n' "$n" "$1" "$3"
    fails=$((fails + 1))
  fi
}

for f in "$SYSCTL" "$TMPFILES" "$ZSWAP_TMPFILES" "$ZSWAP_CMDLINE"; do
  if [ -r "$f" ]; then
    report "drop-in exists: $f" ok
  else
    report "drop-in exists: $f" no "missing or unreadable"
  fi
done

# Ensure none of the fujiwara-only drop-ins leaked into shared system/etc/.
shared_leaks=""
for rel in \
  system/etc/sysctl.d/90-vm-tuning.conf \
  system/etc/tmpfiles.d/tmp.conf \
  system/etc/tmpfiles.d/90-disable-zswap.conf \
  system/etc/cmdline.d/zswap.conf; do
  [ -e "$rel" ] && shared_leaks="${shared_leaks:+$shared_leaks, }$rel"
done
if [ -z "$shared_leaks" ]; then
  report "fujiwara-only tuning drop-ins are not in shared system/etc/" ok
else
  report "fujiwara-only tuning drop-ins are not in shared system/etc/" no "found in shared etc/: $shared_leaks"
fi

check_kv() {
  local key="$1" want="$2" got
  got=$(awk -v k="$key" '
    /^[[:space:]]*#/ || /^[[:space:]]*$/ { next }
    {
      split($0, a, "=")
      gsub(/^[[:space:]]+|[[:space:]]+$/, "", a[1])
      gsub(/^[[:space:]]+|[[:space:]]+$/, "", a[2])
      if (a[1] == k) val = a[2]
    }
    END { print val }
  ' "$SYSCTL" 2>/dev/null)
  if [ "$got" = "$want" ]; then
    report "$key = $want" ok
  else
    report "$key = $want" no "got: ${got:-<missing>}"
  fi
}

check_kv "vm.swappiness" "100"
check_kv "vm.min_free_kbytes" "262144"

if [ "$(uname -s)" = Linux ]; then
  bad=""
  while IFS= read -r key; do
    path="/proc/sys/${key//./\/}"
    [ -e "$path" ] || bad="${bad:+$bad, }$key"
  done < <(awk '
    /^[[:space:]]*#/ || /^[[:space:]]*$/ { next }
    { split($0, a, "="); gsub(/^[[:space:]]+|[[:space:]]+$/, "", a[1]); print a[1] }
  ' "$SYSCTL")
  if [ -z "$bad" ]; then
    report "all sysctl keys exist under /proc/sys" ok
  else
    report "all sysctl keys exist under /proc/sys" no "missing: $bad"
  fi
else
  echo "skip - not on Linux; skipping /proc/sys key check"
fi

if grep -Eq '^q[[:space:]]+/tmp[[:space:]]+1777[[:space:]]+root[[:space:]]+root[[:space:]]+1d$' "$TMPFILES" \
  && grep -Eq '^q[[:space:]]+/var/tmp[[:space:]]+1777[[:space:]]+root[[:space:]]+root[[:space:]]+30d$' "$TMPFILES"; then
  report "tmp.conf sets 1d /tmp and 30d /var/tmp aging" ok
else
  report "tmp.conf sets 1d /tmp and 30d /var/tmp aging" no "unexpected q rules in $TMPFILES"
fi

missing_excl=""
for excl in \
  "x /tmp/ssh-*" \
  "x /tmp/tmux-*" \
  "x /tmp/orca*" \
  "x /tmp/.orca-*" \
  "x /tmp/oacp-*" \
  "x /tmp/codex-*" \
  "x /tmp/scoped_dir*"; do
  grep -Fqx "$excl" "$TMPFILES" || missing_excl="${missing_excl:+$missing_excl, }$excl"
done
if [ -z "$missing_excl" ]; then
  report "tmp.conf excludes long-lived daemon/agent/session dirs" ok
else
  report "tmp.conf excludes long-lived daemon/agent/session dirs" no "missing: $missing_excl"
fi

if grep -Fqx 'w /sys/module/zswap/parameters/enabled - - - - 0' "$ZSWAP_TMPFILES"; then
  report "90-disable-zswap.conf disables zswap via sysfs" ok
else
  report "90-disable-zswap.conf disables zswap via sysfs" no "missing w rule in $ZSWAP_TMPFILES"
fi

if grep -Fqx 'zswap.enabled=0' "$ZSWAP_CMDLINE"; then
  report "cmdline.d/zswap.conf sets zswap.enabled=0" ok
else
  report "cmdline.d/zswap.conf sets zswap.enabled=0" no "missing zswap.enabled=0 in $ZSWAP_CMDLINE"
fi

# Extract the fujiwara host-tuning block from system/deploy and verify every
# install/removal/live-apply lives inside it.
block=$(awk '
  /^# ── fujiwara host tuning:/ { in_blk = 1 }
  in_blk { print }
  in_blk && /^esac$/ { exit }
' "$DEPLOY")

for needle in \
  'fujiwara)' \
  'hosts/fujiwara/etc/sysctl.d/90-vm-tuning.conf' \
  'rm -f /etc/sysctl.d/70-zram-swappiness.conf' \
  'sysctl -q -p /etc/sysctl.d/90-vm-tuning.conf' \
  'hosts/fujiwara/etc/tmpfiles.d/tmp.conf' \
  'hosts/fujiwara/etc/tmpfiles.d/90-disable-zswap.conf' \
  'systemd-tmpfiles --create /etc/tmpfiles.d/90-disable-zswap.conf' \
  'hosts/fujiwara/etc/cmdline.d/zswap.conf' \
  'rm -f /etc/systemd/system/user.slice.d/60-workstation-reserve.conf'; do
  if grep -Fq "$needle" <<<"$block"; then
    report "system/deploy fujiwara block contains: $needle" ok
  else
    report "system/deploy fujiwara block contains: $needle" no "missing from fujiwara host-tuning block in $DEPLOY"
  fi
done

if grep -Eq '^[[:space:]]*([^#]*\bmkinitcpio\b)' "$DEPLOY"; then
  report "system/deploy does not rebuild UKI via mkinitcpio" no "unexpected mkinitcpio invocation in $DEPLOY"
else
  report "system/deploy does not rebuild UKI via mkinitcpio" ok
fi

printf '\n%d case(s), %d failure(s)\n' "$n" "$fails"
[ "$fails" -eq 0 ]
