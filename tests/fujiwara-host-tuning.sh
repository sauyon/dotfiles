#!/usr/bin/env bash
# Cases for fujiwara host tuning drop-ins and system/deploy wiring:
#
#   system/hosts/fujiwara/etc/sysctl.d/90-vm-tuning.conf
#     Sets vm.swappiness=100 and vm.min_free_kbytes=262144 for fujiwara's
#     125 GiB unified RAM + 62.5 GiB zram0 + 96 GiB AMDGPU GTT layout.
#
#   system/hosts/fujiwara/etc/tmpfiles.d/tmp.conf
#     Sets 2d /tmp and 7d /var/tmp aging (strictly above 1d global /tmp),
#     excludes long-lived daemon/agent/SSH/tmux/browser runtime paths
#     (including claude-* and copilot-*), and restricts accelerated cleanup
#     strictly to exact literal dedicated cache/test directory paths via `e`
#     (zero *, ?, or [] globs on any `e` line).
#     Verified behaviorally with real `systemd-tmpfiles --root=... --clean`:
#       - past 1d / before 2d: exact 1d dedicated dirs (including /tmp/go-build)
#         are cleaned while /var/tmp/go-build (3d), similar/fnmatch-trap names
#         (`nix-build-my notes.drv-0`, `cargo-install2notes`, `rustc1notes`,
#         `rustcBackup`, `orca-gradle-home`, `go-build2-notes`,
#         `review2-notes.backup`, `pytest-of-sauyon-notes`, arbitrary `tmp.*`
#         mktemp dirs), PID/lock files, and fresh files inside dedicated dirs
#         are preserved;
#       - past the global /tmp and /var/tmp ages: unexcluded stale files are
#         cleaned while all `x`-excluded dirs (including claude-* and
#         copilot-*), a live listening Unix domain socket (verified via actual
#         connect probe), and an active `flock`-held lock file (verified via
#         exact `flock -n -E 42` contention exit code) survive.
#
#   system/hosts/fujiwara/etc/systemd/system/systemd-tmpfiles-clean.timer.d/10-fujiwara.conf
#     Overrides systemd-tmpfiles-clean.timer OnUnitActiveSec= to 6h.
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
#     Verified behaviorally by executing the extracted deploy block with a
#     clean isolated child PATH containing ONLY our sudo stub + bash/env
#     symlinks (never /usr/bin, so real sudo is unreachable).
#
# Nothing here writes to /etc or needs root.
#
#   ./tests/fujiwara-host-tuning.sh
set -uo pipefail

cd "$(dirname "$0")/.." || { echo "FAIL: could not cd to repo root" >&2; exit 1; }

SYSCTL=./system/hosts/fujiwara/etc/sysctl.d/90-vm-tuning.conf
TMPFILES=./system/hosts/fujiwara/etc/tmpfiles.d/tmp.conf
TIMER_DROPIN=./system/hosts/fujiwara/etc/systemd/system/systemd-tmpfiles-clean.timer.d/10-fujiwara.conf
ZSWAP_TMPFILES=./system/hosts/fujiwara/etc/tmpfiles.d/90-disable-zswap.conf
ZSWAP_CMDLINE=./system/hosts/fujiwara/etc/cmdline.d/zswap.conf
DEPLOY=./system/deploy
fails=0; n=0

die() {
  printf 'FAIL setup - %s\n' "$1" >&2
  exit 1
}

tmp_dir=$(mktemp -d) || die "mktemp -d failed"
bg_pids=()
cleanup() {
  local pid
  for pid in "${bg_pids[@]:-}"; do
    [ -n "$pid" ] && kill "$pid" 2>/dev/null || true
  done
  wait 2>/dev/null || true
  rm -rf "$tmp_dir"
}
trap cleanup EXIT

report() { # report <name> <ok?> <detail>
  n=$((n + 1))
  if [ "$2" = ok ]; then
    printf 'ok %d - %s\n' "$n" "$1"
  else
    printf 'FAIL %d - %s\n      %s\n' "$n" "$1" "$3"
    fails=$((fails + 1))
  fi
}

probe_unix_socket() {
  local sock_path="$1"
  python3 - "$sock_path" <<'PY'
import socket, sys
s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
s.settimeout(1.0)
try:
    s.connect(sys.argv[1])
finally:
    s.close()
PY
}

# ── 1. Drop-in presence and host-scoping layout ──────────────────────────────
for f in "$SYSCTL" "$TMPFILES" "$TIMER_DROPIN" "$ZSWAP_TMPFILES" "$ZSWAP_CMDLINE"; do
  if [ -r "$f" ]; then
    report "drop-in exists: $f" ok
  else
    report "drop-in exists: $f" no "missing or unreadable"
  fi
done

shared_leaks=""
for rel in \
  system/etc/sysctl.d/90-vm-tuning.conf \
  system/etc/tmpfiles.d/tmp.conf \
  system/etc/systemd/system/systemd-tmpfiles-clean.timer.d/10-fujiwara.conf \
  system/etc/tmpfiles.d/90-disable-zswap.conf \
  system/etc/cmdline.d/zswap.conf; do
  [ -e "$rel" ] && shared_leaks="${shared_leaks:+$shared_leaks, }$rel"
done
if [ -z "$shared_leaks" ]; then
  report "fujiwara-only tuning drop-ins are not in shared system/etc/" ok
else
  report "fujiwara-only tuning drop-ins are not in shared system/etc/" no "found in shared etc/: $shared_leaks"
fi

# ── 2. Sysctl, zswap, and cmdline drop-in contents ───────────────────────────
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

if awk '
  /^[[:space:]]*\[Timer\][[:space:]]*$/ { in_timer = 1; next }
  /^[[:space:]]*\[/ { in_timer = 0 }
  in_timer && /^OnUnitActiveSec=$/ { cleared = 1; next }
  in_timer && cleared && /^OnUnitActiveSec=6h$/ { ok = 1 }
  END { exit !ok }
' "$TIMER_DROPIN"; then
  report "systemd-tmpfiles-clean.timer.d/10-fujiwara.conf resets and sets OnUnitActiveSec=6h" ok
else
  report "systemd-tmpfiles-clean.timer.d/10-fujiwara.conf resets and sets OnUnitActiveSec=6h" no "unexpected content in $TIMER_DROPIN"
fi

# ── 3. tmpfiles.d/tmp.conf safe defaults & exact literal e rules ─────────────
if grep -Eq '^q[[:space:]]+/tmp[[:space:]]+1777[[:space:]]+root[[:space:]]+root[[:space:]]+2d$' "$TMPFILES" \
  && grep -Eq '^q[[:space:]]+/var/tmp[[:space:]]+1777[[:space:]]+root[[:space:]]+root[[:space:]]+7d$' "$TMPFILES"; then
  report "tmp.conf sets 2d /tmp and 7d /var/tmp global aging" ok
else
  report "tmp.conf sets 2d /tmp and 7d /var/tmp global aging" no "unexpected global q rules in $TMPFILES"
fi

if grep -Eq '^q[[:space:]]+/tmp[[:space:]]+.*[[:space:]]1d$' "$TMPFILES"; then
  report "tmp.conf does not shorten global /tmp cleanup to 1d" no "global /tmp shortened to 1d in $TMPFILES"
else
  report "tmp.conf does not shorten global /tmp cleanup to 1d" ok
fi

if grep -Eq '^[[:space:]]*[rR][[:space:]]+/tmp/' "$TMPFILES"; then
  report "tmp.conf avoids unconditional --remove r/R rules on /tmp" no "found r/R rule in $TMPFILES"
else
  report "tmp.conf avoids unconditional --remove r/R rules on /tmp" ok
fi

if grep -Eq '^[[:space:]]*e[[:space:]].*[\*\?\[\]]' "$TMPFILES"; then
  report "tmp.conf has zero glob characters (*, ?, [, ]) on any e line" no "found glob character on e line in $TMPFILES"
else
  report "tmp.conf has zero glob characters (*, ?, [, ]) on any e line" ok
fi

missing_excl=""
for excl in \
  "x /tmp/ssh-*" \
  "x /tmp/tmux-*" \
  "x /tmp/orca*" \
  "x /tmp/.orca-*" \
  "x /tmp/oacp-*" \
  "x /tmp/codex-*" \
  "x /tmp/claude-*" \
  "x /tmp/copilot-*" \
  "x /tmp/scoped_dir*"; do
  grep -Fqx "$excl" "$TMPFILES" || missing_excl="${missing_excl:+$missing_excl, }$excl"
done
if [ -z "$missing_excl" ]; then
  report "tmp.conf excludes long-lived daemon/agent/session dirs (including claude-* and copilot-*)" ok
else
  report "tmp.conf excludes long-lived daemon/agent/session dirs (including claude-* and copilot-*)" no "missing: $missing_excl"
fi

missing_rules=""
for rule in \
  "e /tmp/konmori-gradle-home - - - 1d" \
  "e /tmp/robolectric-nativeruntime-assets - - - 1d" \
  "e /tmp/pytest-of-sauyon - - - 1d" \
  "e /tmp/go-build - - - 1d" \
  "e /var/tmp/go-build - - - 3d"; do
  grep -Fqx "$rule" "$TMPFILES" || missing_rules="${missing_rules:+$missing_rules, }$rule"
done
if [ -z "$missing_rules" ]; then
  report "tmp.conf scopes accelerated cleanup strictly to exact literal dedicated paths" ok
else
  report "tmp.conf scopes accelerated cleanup strictly to exact literal dedicated paths" no "missing: $missing_rules"
fi

# ── 4. Behavioral isolated aged-file tests with real systemd-tmpfiles ────────
if [ "$(uname -s)" = Linux ] && command -v systemd-tmpfiles >/dev/null 2>&1; then
  # 4a. Parse & validate unmodified tmp.conf against an isolated root.
  raw_root="$tmp_dir/raw-root"
  mkdir -p "$raw_root/tmp/konmori-gradle-home" "$raw_root/var/tmp" || die "mkdir raw_root failed"
  if raw_out=$(SYSTEMD_LOG_LEVEL=debug systemd-tmpfiles --root="$raw_root" --clean "$TMPFILES" 2>&1); then
    report "unmodified tmp.conf executes cleanly under systemd-tmpfiles --clean" ok
  else
    report "unmodified tmp.conf executes cleanly under systemd-tmpfiles --clean" no "$raw_out"
  fi
  if grep -Fq "Duplicate line" <<<"$raw_out"; then
    report "unmodified tmp.conf emits no duplicate-line warnings" no "$raw_out"
  else
    report "unmodified tmp.conf emits no duplicate-line warnings" ok
  fi

  # 4b. Past-1d / before-2d behavioral test: scale ONLY duration tokens
  # (1d -> 1s, 2d -> 2m, 3d -> 3m, 7d -> 7m) so real atime/btime/ctime/mtime
  # aging proves exact 1d dedicated dirs (including /tmp/go-build) are cleaned
  # while /var/tmp/go-build (3d), fnmatch-trap names, overlapping-exclusion
  # dirs, arbitrary mktemp dirs, PID/lock files, and fresh files inside
  # dedicated dirs all survive.
  scaled_1d_conf="$tmp_dir/tmp-scaled-1d.conf"
  sed -E \
    -e 's/([[:space:]])1d$/\11s/' \
    -e 's/([[:space:]])2d$/\12m/' \
    -e 's/([[:space:]])3d$/\13m/' \
    -e 's/([[:space:]])7d$/\17m/' \
    "$TMPFILES" > "$scaled_1d_conf" || die "failed to write $scaled_1d_conf"

  age_root="$tmp_dir/age-root"
  mkdir -p \
    "$age_root/tmp/konmori-gradle-home/caches" \
    "$age_root/tmp/robolectric-nativeruntime-assets/icu" \
    "$age_root/tmp/pytest-of-sauyon/pytest-0" \
    "$age_root/tmp/go-build/00" \
    "$age_root/tmp/nix-build-my notes.drv-0" \
    "$age_root/tmp/cargo-install2notes" \
    "$age_root/tmp/rustc1notes" \
    "$age_root/tmp/rustcBackup" \
    "$age_root/tmp/orca-gradle-home/state" \
    "$age_root/tmp/go-build2-notes" \
    "$age_root/tmp/review2-notes.backup" \
    "$age_root/tmp/pytest-of-sauyon-notes" \
    "$age_root/tmp/rustc-notes" \
    "$age_root/tmp/cargo-install-notes" \
    "$age_root/tmp/review-notes" \
    "$age_root/tmp/tmp.AbCdEfGhIj/state" \
    "$age_root/tmp/tmp.123456" \
    "$age_root/tmp/app-runtime" \
    "$age_root/var/tmp/go-build/00" || die "mkdir age_root fixtures failed"

  for f in \
    "$age_root/tmp/konmori-gradle-home/caches/dep.jar" \
    "$age_root/tmp/robolectric-nativeruntime-assets/icu/data.dat" \
    "$age_root/tmp/pytest-of-sauyon/pytest-0/case.log" \
    "$age_root/tmp/go-build/00/obj.a" \
    "$age_root/var/tmp/go-build/00/keep.a" \
    "$age_root/tmp/nix-build-my notes.drv-0/keep.txt" \
    "$age_root/tmp/cargo-install2notes/keep.txt" \
    "$age_root/tmp/rustc1notes/keep.txt" \
    "$age_root/tmp/rustcBackup/keep.txt" \
    "$age_root/tmp/orca-gradle-home/state/keep" \
    "$age_root/tmp/go-build2-notes/plan.md" \
    "$age_root/tmp/review2-notes.backup/draft.md" \
    "$age_root/tmp/pytest-of-sauyon-notes/keep.txt" \
    "$age_root/tmp/rustc-notes/todo.md" \
    "$age_root/tmp/cargo-install-notes/readme.md" \
    "$age_root/tmp/review-notes/summary.md" \
    "$age_root/tmp/tmp.AbCdEfGhIj/state/daemon.pid" \
    "$age_root/tmp/tmp.123456/work.lock" \
    "$age_root/tmp/custom-daemon.pid" \
    "$age_root/tmp/custom-app.lock" \
    "$age_root/tmp/app-runtime/state"; do
    printf 'fixture\n' > "$f" || die "failed to write fixture $f"
  done

  # 4c. Past-global-age behavioral test (set up before the single sleep so both
  # subtests share one 2s aging window): scale 1d, 2d, 3d, and 7d all to 1s to
  # prove exclusions (including claude-*, copilot-*, and overlapping-name
  # orca-gradle-home), a real live listening Unix domain socket, and a real
  # flock-held lock file survive even when the global /tmp and /var/tmp sweeps
  # delete aged unexcluded files.
  scaled_global_conf="$tmp_dir/tmp-scaled-global.conf"
  sed -E \
    -e 's/([[:space:]])(1d|2d|3d|7d)$/\11s/' \
    "$TMPFILES" > "$scaled_global_conf" || die "failed to write $scaled_global_conf"

  global_root="$tmp_dir/global-root"
  mkdir -p \
    "$global_root/tmp/konmori-gradle-home/caches" \
    "$global_root/tmp/orca-session" \
    "$global_root/tmp/orca-gradle-home" \
    "$global_root/tmp/.orca-daemon-1000" \
    "$global_root/tmp/oacp-1000/run" \
    "$global_root/tmp/codex-daemon-1000" \
    "$global_root/tmp/claude-1000" \
    "$global_root/tmp/copilot-1000" \
    "$global_root/tmp/ssh-agent-1234" \
    "$global_root/tmp/tmux-1000" \
    "$global_root/tmp/scoped_dirAbC123" \
    "$global_root/var/tmp/go-build" || die "mkdir global_root fixtures failed"

  for f in \
    "$global_root/tmp/stale-unexcluded.txt" \
    "$global_root/tmp/konmori-gradle-home/caches/global.jar" \
    "$global_root/tmp/orca-session/state" \
    "$global_root/tmp/orca-gradle-home/state" \
    "$global_root/tmp/.orca-daemon-1000/meta" \
    "$global_root/tmp/oacp-1000/run/adb.log" \
    "$global_root/tmp/codex-daemon-1000/pid" \
    "$global_root/tmp/claude-1000/session" \
    "$global_root/tmp/copilot-1000/state" \
    "$global_root/tmp/ssh-agent-1234/info" \
    "$global_root/tmp/tmux-1000/default" \
    "$global_root/tmp/scoped_dirAbC123/cache" \
    "$global_root/var/tmp/stale-var.txt" \
    "$global_root/var/tmp/go-build/stale.a"; do
    printf 'fixture\n' > "$f" || die "failed to write fixture $f"
  done

  # Hold a real BSD flock on an unexcluded file in /tmp and distinguish exact
  # lock contention (exit 42 via `flock -n -E 42`) from unexpected errors.
  flock_file="$global_root/tmp/active-flock.lock"
  : > "$flock_file" || die "failed to create $flock_file"
  flock_ready=0
  flock_detail="flock binary unavailable"
  if command -v flock >/dev/null 2>&1; then
    flock "$flock_file" sleep 30 &
    bg_pids+=("$!")
    flock_err="$tmp_dir/flock.err"
    for _ in 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20; do
      flock -n -E 42 "$flock_file" true 2>"$flock_err"
      rc=$?
      if [ "$rc" -eq 42 ]; then
        flock_ready=1
        break
      elif [ "$rc" -ne 0 ]; then
        flock_detail="unexpected flock exit $rc: $(cat "$flock_err" 2>/dev/null || true)"
        break
      fi
      flock_detail="lock was not contended (flock -n -E 42 returned 0)"
      sleep 0.05
    done
  fi
  if [ "$flock_ready" -eq 1 ]; then
    report "test setup verified real BSD flock contention (exit 42)" ok
  else
    report "test setup verified real BSD flock contention (exit 42)" no "$flock_detail"
  fi

  # Bind a real listening Unix domain socket and verify readiness with an
  # actual connect probe (not merely `test -S`).
  live_sock="$global_root/tmp/live-service.sock"
  sock_err="$tmp_dir/sock.err"
  sock_ready=0
  sock_detail="python3 unavailable"
  if command -v python3 >/dev/null 2>&1; then
    python3 - "$live_sock" 2>"$sock_err" <<'PY' &
import socket, sys, time
path = sys.argv[1]
s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
s.bind(path)
s.listen(8)
s.settimeout(30.0)
deadline = time.monotonic() + 30.0
while time.monotonic() < deadline:
    try:
        conn, _ = s.accept()
        conn.close()
    except TimeoutError:
        break
PY
    bg_pids+=("$!")
    for _ in 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20; do
      if [ -S "$live_sock" ] && probe_unix_socket "$live_sock" 2>/dev/null; then
        sock_ready=1
        break
      fi
      sleep 0.05
    done
    [ "$sock_ready" -eq 1 ] || sock_detail="socket bind/connect probe failed: $(cat "$sock_err" 2>/dev/null || true)"
  fi
  if [ "$sock_ready" -eq 1 ]; then
    report "test setup bound and connect-probed live Unix domain socket" ok
  else
    report "test setup bound and connect-probed live Unix domain socket" no "$sock_detail"
  fi

  sleep 2

  # Create a fresh (<1s) file inside a 1d-cleaned dedicated dir after the sleep.
  printf 'fresh\n' > "$age_root/tmp/konmori-gradle-home/fresh.jar" || die "write fresh fixture failed"

  if clean_out=$(systemd-tmpfiles --root="$age_root" --clean "$scaled_1d_conf" 2>&1); then
    report "1d-vs-2d scaled tmp.conf runs cleanly under systemd-tmpfiles --clean" ok
  else
    report "1d-vs-2d scaled tmp.conf runs cleanly under systemd-tmpfiles --clean" no "$clean_out"
  fi

  stale_remaining=""
  for p in \
    "$age_root/tmp/konmori-gradle-home/caches/dep.jar" \
    "$age_root/tmp/robolectric-nativeruntime-assets/icu/data.dat" \
    "$age_root/tmp/pytest-of-sauyon/pytest-0/case.log" \
    "$age_root/tmp/go-build/00/obj.a"; do
    [ -e "$p" ] && stale_remaining="${stale_remaining:+$stale_remaining, }${p#"$age_root"}"
  done
  if [ -z "$stale_remaining" ]; then
    report "aged exact literal 1d dedicated dirs (konmori-gradle-home, robolectric, pytest-of-sauyon, /tmp/go-build) are cleaned at 1d" ok
  else
    report "aged exact literal 1d dedicated dirs (konmori-gradle-home, robolectric, pytest-of-sauyon, /tmp/go-build) are cleaned at 1d" no "still present: $stale_remaining"
  fi

  missing_preserved=""
  for p in \
    "$age_root/var/tmp/go-build/00/keep.a" \
    "$age_root/tmp/nix-build-my notes.drv-0/keep.txt" \
    "$age_root/tmp/cargo-install2notes/keep.txt" \
    "$age_root/tmp/rustc1notes/keep.txt" \
    "$age_root/tmp/rustcBackup/keep.txt" \
    "$age_root/tmp/orca-gradle-home/state/keep" \
    "$age_root/tmp/go-build2-notes/plan.md" \
    "$age_root/tmp/review2-notes.backup/draft.md" \
    "$age_root/tmp/pytest-of-sauyon-notes/keep.txt" \
    "$age_root/tmp/rustc-notes/todo.md" \
    "$age_root/tmp/cargo-install-notes/readme.md" \
    "$age_root/tmp/review-notes/summary.md" \
    "$age_root/tmp/tmp.AbCdEfGhIj/state/daemon.pid" \
    "$age_root/tmp/tmp.123456/work.lock" \
    "$age_root/tmp/custom-daemon.pid" \
    "$age_root/tmp/custom-app.lock" \
    "$age_root/tmp/app-runtime/state" \
    "$age_root/tmp/konmori-gradle-home/fresh.jar"; do
    [ -e "$p" ] || missing_preserved="${missing_preserved:+$missing_preserved, }${p#"$age_root"}"
  done
  if [ -z "$missing_preserved" ]; then
    report "aged /var/tmp/go-build (3d), fnmatch-trap dirs, near-misses, mktemp, PID/lock, and fresh files survive 1d" ok
  else
    report "aged /var/tmp/go-build (3d), fnmatch-trap dirs, near-misses, mktemp, PID/lock, and fresh files survive 1d" no "unexpectedly removed: $missing_preserved"
  fi

  if global_out=$(systemd-tmpfiles --root="$global_root" --clean "$scaled_global_conf" 2>&1); then
    report "past-global-age scaled tmp.conf runs cleanly under systemd-tmpfiles --clean" ok
  else
    report "past-global-age scaled tmp.conf runs cleanly under systemd-tmpfiles --clean" no "$global_out"
  fi

  if [ ! -e "$global_root/tmp/stale-unexcluded.txt" ] \
    && [ ! -e "$global_root/tmp/konmori-gradle-home/caches/global.jar" ] \
    && [ ! -e "$global_root/var/tmp/stale-var.txt" ] \
    && [ ! -e "$global_root/var/tmp/go-build/stale.a" ]; then
    report "past global /tmp and /var/tmp ages: unexcluded stale files and aged dedicated caches are removed" ok
  else
    report "past global /tmp and /var/tmp ages: unexcluded stale files and aged dedicated caches are removed" no "stale control files survived global clean"
  fi

  excl_missing=""
  for p in \
    "$global_root/tmp/orca-session/state" \
    "$global_root/tmp/orca-gradle-home/state" \
    "$global_root/tmp/.orca-daemon-1000/meta" \
    "$global_root/tmp/oacp-1000/run/adb.log" \
    "$global_root/tmp/codex-daemon-1000/pid" \
    "$global_root/tmp/claude-1000/session" \
    "$global_root/tmp/copilot-1000/state" \
    "$global_root/tmp/ssh-agent-1234/info" \
    "$global_root/tmp/tmux-1000/default" \
    "$global_root/tmp/scoped_dirAbC123/cache"; do
    [ -e "$p" ] || excl_missing="${excl_missing:+$excl_missing, }${p#"$global_root"}"
  done
  if [ -z "$excl_missing" ]; then
    report "past global /tmp age: all x-excluded dirs (including claude-*, copilot-*, orca-gradle-home) are preserved" ok
  else
    report "past global /tmp age: all x-excluded dirs (including claude-*, copilot-*, orca-gradle-home) are preserved" no "unexpectedly removed: $excl_missing"
  fi

  if [ "$sock_ready" -eq 1 ] && [ -S "$live_sock" ] && probe_unix_socket "$live_sock" 2>/dev/null; then
    report "past global /tmp age: live Unix domain socket survives and accepts connections" ok
  else
    report "past global /tmp age: live Unix domain socket survives and accepts connections" no "live Unix socket missing or connect probe failed"
  fi

  flock_post_rc=0
  if [ "$flock_ready" -eq 1 ] && [ -e "$flock_file" ]; then
    flock -n -E 42 "$flock_file" true 2>/dev/null
    flock_post_rc=$?
  fi
  if [ "$flock_ready" -eq 1 ] && [ -e "$flock_file" ] && [ "$flock_post_rc" -eq 42 ]; then
    report "past global /tmp age: active flock-held lock file survives with lock still contended (exit 42)" ok
  else
    report "past global /tmp age: active flock-held lock file survives with lock still contended (exit 42)" no "lock file missing or post-clean flock exit=$flock_post_rc"
  fi
else
  echo "skip - systemd-tmpfiles not available; skipping isolated aged-file tests"
fi

# ── 5. Behavioral host-gate tests on extracted system/deploy block ───────────
deploy_block="$tmp_dir/fujiwara-deploy-block.sh"
awk '
  /^# ── fujiwara host tuning:/ { in_blk = 1 }
  in_blk { print }
  in_blk && /^esac$/ { exit }
' "$DEPLOY" > "$deploy_block" || die "failed to extract fujiwara host-tuning block"

if [ -s "$deploy_block" ] && bash -n "$deploy_block" 2>/dev/null; then
  report "extracted fujiwara host-tuning block from system/deploy parses cleanly" ok
else
  report "extracted fujiwara host-tuning block from system/deploy parses cleanly" no "empty or invalid syntax"
fi

# Build a clean isolated child bin directory containing ONLY our sudo stub plus
# symlinks to required non-sudo utilities (bash, env) — NEVER /usr/bin or /bin —
# so real sudo is completely unreachable from the child PATH.
isolated_bin="$tmp_dir/isolated-bin"
mkdir -p "$isolated_bin" || die "failed to create $isolated_bin"
bash_real=$(command -v bash) || die "bash not found"
env_real=$(command -v env) || die "env not found"
ln -s "$bash_real" "$isolated_bin/bash" || die "failed to symlink bash"
ln -s "$env_real" "$isolated_bin/env" || die "failed to symlink env"
cat > "$isolated_bin/sudo" <<EOF || die "failed to write sudo stub"
#!${bash_real}
printf '%s\n' "\$*" >> "\$SUDO_LOG"
EOF
chmod +x "$isolated_bin/sudo" || die "failed to chmod +x sudo stub"

resolved_sudo=$(PATH="$isolated_bin" command -v sudo || true)
resolved_ls=$(PATH="$isolated_bin" command -v ls 2>/dev/null || true)
if [ "$resolved_sudo" = "$isolated_bin/sudo" ] && [ -x "$isolated_bin/sudo" ] && [ -z "$resolved_ls" ]; then
  report "isolated child PATH resolves sudo strictly to stub and excludes /usr/bin" ok
else
  die "isolated child PATH check failed (sudo=${resolved_sudo:-<none>}, ls=${resolved_ls:-<none>})"
fi

# 5a. Negative host-gate cases: non-fujiwara hosts must execute ZERO sudo ops.
for h in shiori utsuho chiyari kyuusaku mari; do
  sudo_log="$tmp_dir/sudo-${h}.log"
  : > "$sudo_log" || die "failed to initialize $sudo_log"
  if (
    cd system || exit 1
    PATH="$isolated_bin"
    [ "$(command -v sudo)" = "$isolated_bin/sudo" ] || exit 99
    "$isolated_bin/env" -i host="$h" SUDO_LOG="$sudo_log" PATH="$isolated_bin" \
      "$isolated_bin/bash" -euo pipefail "$deploy_block"
  ) && [ ! -s "$sudo_log" ]; then
    report "negative host-gate: $h executes zero fujiwara tuning sudo commands" ok
  else
    report "negative host-gate: $h executes zero fujiwara tuning sudo commands" no "logged: $(cat "$sudo_log" 2>/dev/null || true)"
  fi
done

# 5b. Positive host-gate case: fujiwara installs all 4 drop-ins, cleans up
# legacy files, and runs live apply steps.
sudo_log="$tmp_dir/sudo-fujiwara.log"
: > "$sudo_log" || die "failed to initialize $sudo_log"
if (
  cd system || exit 1
  PATH="$isolated_bin"
  [ "$(command -v sudo)" = "$isolated_bin/sudo" ] || exit 99
  "$isolated_bin/env" -i host="fujiwara" SUDO_LOG="$sudo_log" PATH="$isolated_bin" \
    "$isolated_bin/bash" -euo pipefail "$deploy_block"
); then
  report "positive host-gate: fujiwara deploy block exits 0" ok
else
  report "positive host-gate: fujiwara deploy block exits 0" no "non-zero exit"
fi

expected_sudo=(
  "install -Dvm644 hosts/fujiwara/etc/sysctl.d/90-vm-tuning.conf /etc/sysctl.d/90-vm-tuning.conf"
  "rm -f /etc/sysctl.d/70-zram-swappiness.conf"
  "install -Dvm644 hosts/fujiwara/etc/tmpfiles.d/tmp.conf /etc/tmpfiles.d/tmp.conf"
  "install -Dvm644 hosts/fujiwara/etc/systemd/system/systemd-tmpfiles-clean.timer.d/10-fujiwara.conf /etc/systemd/system/systemd-tmpfiles-clean.timer.d/10-fujiwara.conf"
  "install -Dvm644 hosts/fujiwara/etc/tmpfiles.d/90-disable-zswap.conf /etc/tmpfiles.d/90-disable-zswap.conf"
  "install -Dvm644 hosts/fujiwara/etc/cmdline.d/zswap.conf /etc/cmdline.d/zswap.conf"
  "rm -f /etc/systemd/system/user.slice.d/60-workstation-reserve.conf"
  "systemctl daemon-reload"
  "systemctl restart systemd-tmpfiles-clean.timer"
)
if [ -e /proc/sys/vm/swappiness ]; then
  expected_sudo+=("sysctl -q -p /etc/sysctl.d/90-vm-tuning.conf")
fi
if [ -e /sys/module/zswap/parameters/enabled ]; then
  expected_sudo+=("systemd-tmpfiles --create /etc/tmpfiles.d/90-disable-zswap.conf")
fi

missing_sudo=""
for cmd in "${expected_sudo[@]}"; do
  grep -Fqx "$cmd" "$sudo_log" || missing_sudo="${missing_sudo:+$missing_sudo; }$cmd"
done
if [ -z "$missing_sudo" ]; then
  report "positive host-gate: fujiwara executes all expected sudo installs/cleanups/live-applies" ok
else
  report "positive host-gate: fujiwara executes all expected sudo installs/cleanups/live-applies" no "missing: $missing_sudo"
fi

if grep -Eq '^[[:space:]]*([^#]*\bmkinitcpio\b)' "$DEPLOY"; then
  report "system/deploy does not rebuild UKI via mkinitcpio" no "unexpected mkinitcpio invocation in $DEPLOY"
else
  report "system/deploy does not rebuild UKI via mkinitcpio" ok
fi

printf '\n%d case(s), %d failure(s)\n' "$n" "$fails"
[ "$fails" -eq 0 ]
