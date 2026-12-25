#!/usr/bin/env bash
# Cases for fujiwara host tuning drop-ins and system/deploy wiring:
#
#   system/hosts/fujiwara/etc/sysctl.d/90-vm-tuning.conf
#     Sets vm.swappiness=100 and vm.min_free_kbytes=262144 for fujiwara's
#     125 GiB unified RAM + 62.5 GiB zram0 + 96 GiB AMDGPU GTT layout.
#
#   system/hosts/fujiwara/etc/tmpfiles.d/tmp.conf
#     Preserves vendor 10d /tmp and 30d /var/tmp defaults, excludes long-lived
#     daemon/agent/SSH/tmux/browser runtime paths, and restricts 1d cleanup
#     strictly to disposable build/cache/review subtrees via `e`.
#     Verified behaviorally with real `systemd-tmpfiles --root=... --clean`
#     against aged disposable trees vs aged arbitrary /tmp PID/lock/runtime
#     files and fresh disposable trees.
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
#     stubbed `sudo` for both `fujiwara` (positive) and non-fujiwara hosts
#     (negative: zero privileged operations).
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

tmp_dir=$(mktemp -d)
trap 'rm -rf "$tmp_dir"' EXIT

report() { # report <name> <ok?> <detail>
  n=$((n + 1))
  if [ "$2" = ok ]; then
    printf 'ok %d - %s\n' "$n" "$1"
  else
    printf 'FAIL %d - %s\n      %s\n' "$n" "$1" "$3"
    fails=$((fails + 1))
  fi
}

# ── 1. Drop-in presence and host-scoping layout ──────────────────────────────
for f in "$SYSCTL" "$TMPFILES" "$ZSWAP_TMPFILES" "$ZSWAP_CMDLINE"; do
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

# ── 3. tmpfiles.d/tmp.conf safe defaults & scoped disposable rules ───────────
if grep -Eq '^q[[:space:]]+/tmp[[:space:]]+1777[[:space:]]+root[[:space:]]+root[[:space:]]+10d$' "$TMPFILES" \
  && grep -Eq '^q[[:space:]]+/var/tmp[[:space:]]+1777[[:space:]]+root[[:space:]]+root[[:space:]]+30d$' "$TMPFILES"; then
  report "tmp.conf preserves vendor 10d /tmp and 30d /var/tmp defaults" ok
else
  report "tmp.conf preserves vendor 10d /tmp and 30d /var/tmp defaults" no "unexpected global q rules in $TMPFILES"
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

missing_rules=""
for rule in \
  "e /tmp/nix-build-* - - - 1d" \
  "e /tmp/tmp.?????????? - - - 1d" \
  "e /tmp/review-* - - - 1d" \
  "e /tmp/*-gradle-home - - - 1d" \
  "e /tmp/pytest-of-* - - - 1d" \
  "e /tmp/go-build* - - - 1d"; do
  grep -Fqx "$rule" "$TMPFILES" || missing_rules="${missing_rules:+$missing_rules, }$rule"
done
if [ -z "$missing_rules" ]; then
  report "tmp.conf scopes 1d cleanup to disposable build/review/cache subtrees" ok
else
  report "tmp.conf scopes 1d cleanup to disposable build/review/cache subtrees" no "missing: $missing_rules"
fi

# ── 4. Behavioral isolated aged-file test with real systemd-tmpfiles ─────────
if [ "$(uname -s)" = Linux ] && command -v systemd-tmpfiles >/dev/null 2>&1; then
  # 4a. Parse & validate unmodified tmp.conf against an isolated root.
  raw_root="$tmp_dir/raw-root"
  mkdir -p "$raw_root/tmp/nix-build-check.drv-0" "$raw_root/var/tmp"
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

  # 4b. Behavioral aging check: copy real tmp.conf and scale ONLY duration
  # tokens (1d -> 1s, 10d -> 10m, 30d -> 30m) so real atime/btime/ctime/mtime
  # aging runs end-to-end via systemd-tmpfiles --clean after a 2s wait.
  scaled_conf="$tmp_dir/tmp-scaled.conf"
  sed -E \
    -e 's/([[:space:]])1d$/\11s/' \
    -e 's/([[:space:]])10d$/\110m/' \
    -e 's/([[:space:]])30d$/\130m/' \
    "$TMPFILES" > "$scaled_conf"

  age_root="$tmp_dir/age-root"
  mkdir -p \
    "$age_root/tmp/nix-build-old.drv-0/sub" \
    "$age_root/tmp/tmp.AbCdEfGhIj/build" \
    "$age_root/tmp/konmori-gradle-home/caches" \
    "$age_root/tmp/review-1234.abcdef/repo" \
    "$age_root/tmp/pytest-of-sauyon/pytest-0" \
    "$age_root/tmp/app-runtime" \
    "$age_root/tmp/orca-session" \
    "$age_root/var/tmp"

  printf 'old\n' > "$age_root/tmp/nix-build-old.drv-0/sub/artifact"
  printf 'old\n' > "$age_root/tmp/tmp.AbCdEfGhIj/build/output"
  printf 'old\n' > "$age_root/tmp/konmori-gradle-home/caches/dep.jar"
  printf 'old\n' > "$age_root/tmp/review-1234.abcdef/repo/tree.tar"
  printf 'old\n' > "$age_root/tmp/pytest-of-sauyon/pytest-0/case.log"
  printf '12345\n' > "$age_root/tmp/custom-daemon.pid"
  printf 'lock\n' > "$age_root/tmp/custom-app.lock"
  printf 'state\n' > "$age_root/tmp/app-runtime/state"
  printf 'orca\n' > "$age_root/tmp/orca-session/state"
  printf 'notes\n' > "$age_root/tmp/review-notes.md"

  sleep 2

  # Create a fresh (<1s) disposable build artifact after the sleep window.
  mkdir -p "$age_root/tmp/nix-build-fresh.drv-0"
  printf 'fresh\n' > "$age_root/tmp/nix-build-fresh.drv-0/active"

  if clean_out=$(systemd-tmpfiles --root="$age_root" --clean "$scaled_conf" 2>&1); then
    report "scaled tmp.conf runs cleanly under systemd-tmpfiles --clean" ok
  else
    report "scaled tmp.conf runs cleanly under systemd-tmpfiles --clean" no "$clean_out"
  fi

  stale_remaining=""
  for p in \
    "$age_root/tmp/nix-build-old.drv-0/sub/artifact" \
    "$age_root/tmp/tmp.AbCdEfGhIj/build/output" \
    "$age_root/tmp/konmori-gradle-home/caches/dep.jar" \
    "$age_root/tmp/review-1234.abcdef/repo/tree.tar" \
    "$age_root/tmp/pytest-of-sauyon/pytest-0/case.log"; do
    [ -e "$p" ] && stale_remaining="${stale_remaining:+$stale_remaining, }${p#"$age_root"}"
  done
  if [ -z "$stale_remaining" ]; then
    report "aged disposable build/review/gradle/pytest trees are cleaned" ok
  else
    report "aged disposable build/review/gradle/pytest trees are cleaned" no "still present: $stale_remaining"
  fi

  missing_preserved=""
  for p in \
    "$age_root/tmp/custom-daemon.pid" \
    "$age_root/tmp/custom-app.lock" \
    "$age_root/tmp/app-runtime/state" \
    "$age_root/tmp/orca-session/state" \
    "$age_root/tmp/review-notes.md" \
    "$age_root/tmp/nix-build-fresh.drv-0/active"; do
    [ -e "$p" ] || missing_preserved="${missing_preserved:+$missing_preserved, }${p#"$age_root"}"
  done
  if [ -z "$missing_preserved" ]; then
    report "aged arbitrary /tmp PID/lock/runtime files, excluded dirs, and fresh builds are preserved" ok
  else
    report "aged arbitrary /tmp PID/lock/runtime files, excluded dirs, and fresh builds are preserved" no "unexpectedly removed: $missing_preserved"
  fi
else
  echo "skip - systemd-tmpfiles not available; skipping isolated aged-file test"
fi

# ── 5. Behavioral host-gate tests on extracted system/deploy block ───────────
deploy_block="$tmp_dir/fujiwara-deploy-block.sh"
awk '
  /^# ── fujiwara host tuning:/ { in_blk = 1 }
  in_blk { print }
  in_blk && /^esac$/ { exit }
' "$DEPLOY" > "$deploy_block"

if [ -s "$deploy_block" ] && bash -n "$deploy_block" 2>/dev/null; then
  report "extracted fujiwara host-tuning block from system/deploy parses cleanly" ok
else
  report "extracted fujiwara host-tuning block from system/deploy parses cleanly" no "empty or invalid syntax"
fi

stub_bin="$tmp_dir/bin"
mkdir -p "$stub_bin"
cat > "$stub_bin/sudo" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$*" >> "$SUDO_LOG"
EOF
chmod +x "$stub_bin/sudo"

# 5a. Negative host-gate cases: non-fujiwara hosts must execute ZERO sudo ops.
for h in shiori utsuho chiyari kyuusaku mari; do
  sudo_log="$tmp_dir/sudo-${h}.log"
  : > "$sudo_log"
  if (
    cd system || exit 1
    env host="$h" SUDO_LOG="$sudo_log" PATH="$stub_bin:/usr/bin:/bin" bash "$deploy_block"
  ) && [ ! -s "$sudo_log" ]; then
    report "negative host-gate: $h executes zero fujiwara tuning sudo commands" ok
  else
    report "negative host-gate: $h executes zero fujiwara tuning sudo commands" no "logged: $(cat "$sudo_log" 2>/dev/null || true)"
  fi
done

# 5b. Positive host-gate case: fujiwara installs all 4 drop-ins, cleans up
# legacy files, and runs live apply steps.
sudo_log="$tmp_dir/sudo-fujiwara.log"
: > "$sudo_log"
if (
  cd system || exit 1
  env host="fujiwara" SUDO_LOG="$sudo_log" PATH="$stub_bin:/usr/bin:/bin" bash "$deploy_block"
); then
  report "positive host-gate: fujiwara deploy block exits 0" ok
else
  report "positive host-gate: fujiwara deploy block exits 0" no "non-zero exit"
fi

expected_sudo=(
  "install -Dvm644 hosts/fujiwara/etc/sysctl.d/90-vm-tuning.conf /etc/sysctl.d/90-vm-tuning.conf"
  "rm -f /etc/sysctl.d/70-zram-swappiness.conf"
  "install -Dvm644 hosts/fujiwara/etc/tmpfiles.d/tmp.conf /etc/tmpfiles.d/tmp.conf"
  "install -Dvm644 hosts/fujiwara/etc/tmpfiles.d/90-disable-zswap.conf /etc/tmpfiles.d/90-disable-zswap.conf"
  "install -Dvm644 hosts/fujiwara/etc/cmdline.d/zswap.conf /etc/cmdline.d/zswap.conf"
  "rm -f /etc/systemd/system/user.slice.d/60-workstation-reserve.conf"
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
