#!/usr/bin/env bash
# Static unit/deploy contracts plus execution of the real polkit JavaScript.
# The caller must run this inside the panic-host bwrap sandbox.
# shellcheck disable=SC2016 # assertions intentionally contain literal shell syntax
set -Eeuo pipefail
trap 'printf "FAIL: unexpected error at line %s\n" "$LINENO" >&2' ERR

if [ "${PANIC_HOST_TEST_SANDBOX:-0}" != "1" ]; then
  printf 'FAIL: ko-panic-host tests require the bwrap sandbox\n' >&2
  exit 1
fi

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
MODULE="$ROOT/nix/ko-panic-host.nix"
DEPLOY="$ROOT/system/deploy"
TMP="$(mktemp -d -t ko-panic-polkit.XXXXXX)"
case "${TMP##*/}" in ko-panic-polkit.??????) ;; *) exit 1 ;; esac
cleanup() {
  if [ -n "${TMP:-}" ] && [ -d "$TMP" ] && [[ "${TMP##*/}" == ko-panic-polkit.?????? ]]; then
    rm -rf -- "$TMP"
  fi
}
trap cleanup EXIT

PASS=0
FAIL=0
ok() { PASS=$((PASS + 1)); printf '  ok   %s\n' "$1"; }
fail() { FAIL=$((FAIL + 1)); printf '  FAIL %s\n' "$1" >&2; }
assert_eq() {
  if [ "$2" = "$3" ]; then ok "$1"; else fail "$1 (got=$2 want=$3)"; fi
}
assert_contains() {
  if [[ "$2" == *"$3"* ]]; then ok "$1"; else fail "$1 (missing: $3)"; fi
}
assert_not_contains() {
  if [[ "$2" == *"$3"* ]]; then fail "$1 (unexpected: $3)"; else ok "$1"; fi
}

module_text="$(cat "$MODULE")"
rules_text="$(cat "$ROOT/nix/panic_host_lockdown.nft")"
deploy_text="$(cat "$DEPLOY")"
assert_contains 'both fixed unit names are present' "$module_text" 'ko-panic-host-nopoweroff.service'
assert_contains 'units are oneshot' "$module_text" 'Type=oneshot'
assert_contains 'units run as root' "$module_text" 'User=root'
assert_contains 'deadline units have a derived fixed timeout' "$module_text" 'TimeoutStartSec=${toString timeoutStartSec}'
default_timeout="$(nix eval --raw --impure --expr "
  let
    pkgs = {
      systemd = \"/s\"; nftables = \"/n\"; coreutils = \"/c\"; iproute2 = \"/i\";
      writeText = _: t: t; writeShellScript = _: t: t; linkFarm = _: _: null;
    };
  in toString (import $MODULE { inherit pkgs; }).timeoutStartSec
")"
assert_eq 'default TimeoutStartSec includes +15s explicit headroom above 120+1+14 (150s)' "$default_timeout" '150'
assert_contains 'poweroff bypasses logind inhibitors' "$module_text" '--job-mode=replace-irreversibly start poweroff.target'
assert_contains 'unit ExecStart uses the generated script' "$module_text" 'ExecStart=${script}'
assert_contains 'units prevent new privileges' "$module_text" 'NoNewPrivileges=true'
assert_contains 'units hide home contents' "$module_text" 'ProtectHome=tmpfs'
assert_contains 'units use private temporary storage' "$module_text" 'PrivateTmp=true'
assert_contains 'units restrict sockets to D-Bus and netlink' "$module_text" 'RestrictAddressFamilies=AF_UNIX AF_NETLINK'
assert_not_contains 'nft must not run in a private network namespace' "$module_text" 'PrivateNetwork=true'
assert_contains 'units protect the system' "$module_text" 'ProtectSystem=strict'
assert_contains 'units allow writing the runtime lockdown sentinel under /run' "$module_text" 'ReadWritePaths=/run'
assert_contains 'units bound capabilities to nft administration' "$module_text" 'CapabilityBoundingSet=CAP_NET_ADMIN'
assert_contains 'units protect kernel modules' "$module_text" 'ProtectKernelModules=true'
assert_contains 'units restrict system calls' "$module_text" 'SystemCallFilter=@system-service'
assert_not_contains 'root scripts never use failure-short-circuiting set -e' "$module_text" 'set -euo pipefail'
assert_contains 'root scripts return a captured final status' "$module_text" 'exit "$rc"'
assert_contains 'nft input uses the audited early priority' "$rules_text" 'type filter hook input priority -400; policy drop;'
assert_contains 'nft output uses the audited early priority' "$rules_text" 'type filter hook output priority -400; policy drop;'
assert_contains 'nft forwarding drops by default' "$rules_text" 'type filter hook forward priority -400; policy drop;'
assert_contains 'loopback input survives' "$rules_text" 'iifname "lo" accept'
assert_contains 'loopback output survives' "$rules_text" 'oifname "lo" accept'
assert_not_contains 'units are not enabled at boot' "$module_text" 'WantedBy='
assert_contains 'deploy gates installation to fujiwara' "$deploy_text" 'case "$host" in
fujiwara)'
assert_contains 'deploy installs each fixed unit by name' "$deploy_text" '"/etc/systemd/system/$unit"'
assert_contains 'deploy includes the no-poweroff unit in the install loop' "$deploy_text" 'ko-panic-host-nopoweroff.service'
assert_contains 'deploy installs both deadline units' "$deploy_text" 'ko-panic-host-deadline-nopoweroff.service'
assert_contains 'deploy pins an out-link atomically with the build' "$deploy_text" 'nix build --out-link "$panic_host_stage/result"'
assert_contains 'deploy builds panic-host and cleans staging via as_user' "$deploy_text" 'panic_host_stage=$(as_user mktemp -d -t ko-panic-host.XXXXXX)'
assert_contains 'deploy installs the polkit rule' "$deploy_text" '/etc/polkit-1/rules.d/50-ko-panic-host.rules'
assert_contains 'deploy pins the package as a root-owned GC root' "$deploy_text" 'sudo ln -sfn "$panic_host_out" /nix/var/nix/gcroots/ko-panic-host'
assert_contains 'deploy validates the exact Nix-store output path' "$deploy_text" '^/nix/store/[0123456789abcdfghijklmnpqrsvwxyz]{32}-ko-panic-host$'
assert_contains 'deploy requires a root-owned output directory before sudo' "$deploy_text" '"$(stat -c '\''%F %u'\'' -- "$panic_host_out")" != "directory 0"'
assert_not_contains 'deploy never resolves the mutable out-link into the privileged path' "$deploy_text" 'panic_host_out=$(readlink'
assert_not_contains 'deploy never starts the panic unit' "$deploy_text" 'systemctl start ko-panic-host'
if [ -z "${KUBE_PANIC_NFT:-}" ] || [ ! -r "${KUBE_PANIC_NFT:-}" ]; then
  printf 'FAIL: KUBE_PANIC_NFT must point at kube ops/panic/panic_host_lockdown.nft\n' >&2
  exit 1
fi
if cmp -s "$ROOT/nix/panic_host_lockdown.nft" "$KUBE_PANIC_NFT"; then
  ok 'kube and dotfiles nft copies are byte-identical'
else
  fail 'kube and dotfiles nft copies drifted'
fi

awk '
  /polkitRule = pkgs.writeText/ { capture=1; next }
  capture && /^  ..;$/ { exit }
  capture { sub(/^    /, ""); print }
' "$MODULE" > "$TMP/rules.js"
[ -s "$TMP/rules.js" ] || { printf 'FAIL: could not extract polkit rule\n' >&2; exit 1; }

node - "$TMP/rules.js" <<'JS'
const fs = require('fs');
const vm = require('vm');
const source = fs.readFileSync(process.argv[2], 'utf8');
let registered;
const sandbox = {
  polkit: {
    addRule(fn) { registered = fn; },
    Result: { YES: 'yes' },
  },
};
vm.runInNewContext(source, sandbox);
if (typeof registered !== 'function') throw new Error('polkit.addRule did not register a function');

const units = ['ko-panic-host.service', 'ko-panic-host-nopoweroff.service', 'ko-panic-host-deadline.service', 'ko-panic-host-deadline-nopoweroff.service'];
let checks = 0;
function decision({actionId = 'org.freedesktop.systemd1.manage-units', user = 'sauyon', verb = 'start', unit = units[0]} = {}) {
  const action = { id: actionId, lookup(key) { return {verb, unit}[key]; } };
  return registered(action, {user});
}
function expect(label, got, want) {
  checks++;
  if (got !== want) throw new Error(`${label}: got ${got}, want ${want}`);
  console.log(`  ok   polkit ${label}`);
}
for (const unit of units) expect(`allows sauyon start ${unit}`, decision({unit}), 'yes');
expect('falls through for another user', decision({user: 'root'}), undefined);
expect('falls through for another action', decision({actionId: 'org.freedesktop.login1.power-off'}), undefined);
expect('falls through for stop', decision({verb: 'stop'}), undefined);
expect('falls through for restart', decision({verb: 'restart'}), undefined);
expect('falls through for another unit', decision({unit: 'orca-serve.service'}), undefined);
expect('falls through for a prefixed unit', decision({unit: 'ko-panic-host.service.d'}), undefined);
console.log(`  ok   polkit logic executed ${checks} allow/fall-through cases`);
JS
PASS=$((PASS + 10))
PASS=$((PASS + 1))

printf '=== generated root scripts with absolute fail-closed stubs ===\n'
mkdir -p "$TMP/systemd/bin" "$TMP/nftables/bin" "$TMP/coreutils/bin" "$TMP/iproute2/bin"
cp "$ROOT/nix/panic_host_lockdown.nft" "$TMP/nftables/panic_host_lockdown.nft"
cat > "$TMP/generated-stub" <<'SH'
#!/bin/bash
set -euo pipefail
name="${0##*/}"
printf '%s %s\n' "$name" "$*" >> "$STUB_GENERATED_LOG"
[ "${STUB_GENERATED_ALLOW:-0}" = "1" ] || exit 1
[ "${STUB_GENERATED_FAIL_NAME:-}" != "$name" ] || exit 1
case "$name" in
  install)
    [ "$1" = '-m' ] && [ "$2" = '0600' ] && [ "$3" = '/dev/null' ] && [ "$#" -eq 4 ] || exit 1
    /usr/bin/install "$@"
    ;;
  mkdir)
    [ "$1" = '-p' ] && [ "$#" -eq 2 ] || exit 1
    /usr/bin/mkdir "$@"
    ;;
  ln)
    [ "$1" = '-sfn' ] && [ "$2" = '/dev/null' ] && [ "$#" -eq 3 ] || exit 1
    /usr/bin/ln "$@"
    ;;
  timeout)
    [ "$#" -ge 2 ] || exit 1
    exec /usr/bin/timeout "$@"
    ;;
  loginctl)
    [ "$*" = '--no-ask-password lock-sessions' ] || exit 1
    if [ "${STUB_STALL_ALL_SYSTEMD:-0}" = "1" ] || [ "${STUB_STALL_ALL_EXTERNAL:-0}" = "1" ]; then
      trap '' TERM
      /usr/bin/sleep 30
    fi
    ;;
  nft)
    [ "$1" = '-f' ] && [ -r "$2" ] && [ "$#" -eq 2 ] || exit 1
    if [ "${STUB_STALL_ALL_EXTERNAL:-0}" = "1" ]; then
      trap '' TERM
      /usr/bin/sleep 30
    fi
    ;;
  systemctl)
    case "$*" in
      '--no-ask-password mask --runtime ko-vm-keine.service')
        if [ "${STUB_STALL_ALL_SYSTEMD:-0}" = "1" ] || [ "${STUB_STALL_ALL_EXTERNAL:-0}" = "1" ]; then
          trap '' TERM
          /usr/bin/sleep 30
        elif [ -n "${STUB_MASK_SLEEP:-}" ]; then
          /usr/bin/sleep "$STUB_MASK_SLEEP"
        fi
        ;;
      '--no-ask-password is-enabled ko-vm-keine.service')
        if [ "${STUB_STALL_ALL_SYSTEMD:-0}" = "1" ] || [ "${STUB_STALL_ALL_EXTERNAL:-0}" = "1" ]; then
          trap '' TERM
          /usr/bin/sleep 30
        fi
        mstate="${STUB_MASK_STATE:-masked-runtime}"
        printf '%s\n' "$mstate"
        [ "$mstate" = 'enabled' ] || exit 1
        ;;
      '--no-ask-password --no-block --job-mode=replace-irreversibly stop ko-vm-keine.service')
        if [ "${STUB_STALL_ALL_SYSTEMD:-0}" = "1" ] || [ "${STUB_STALL_ALL_EXTERNAL:-0}" = "1" ]; then
          trap '' TERM
          /usr/bin/sleep 30
        fi
        ;;
      '--no-ask-password kill --kill-who=all --signal=SIGKILL ko-vm-keine.service')
        if [ "${STUB_STALL_ALL_SYSTEMD:-0}" = "1" ] || [ "${STUB_STALL_ALL_EXTERNAL:-0}" = "1" ]; then
          trap '' TERM
          /usr/bin/sleep 30
        fi
        if [ "${STUB_KILL_FAIL:-0}" = "1" ]; then
          echo "Failed to connect to bus" >&2
          exit 1
        fi
        if [ "${STUB_VM_STATE:-inactive}" != 'active' ]; then
          echo "Failed to kill unit ko-vm-keine.service: Unit ko-vm-keine.service is not active." >&2
          exit 1
        fi
        ;;
      '--no-ask-password --no-block --job-mode=replace-irreversibly start poweroff.target')
        if [ "${STUB_STALL_ALL_SYSTEMD:-0}" = "1" ] || [ "${STUB_STALL_ALL_EXTERNAL:-0}" = "1" ]; then
          trap '' TERM
          /usr/bin/sleep 30
        fi
        ;;
      '--no-ask-password --force --force poweroff') ;;
      *) exit 1 ;;
    esac
    ;;
  ip)
    if [ "${STUB_STALL_ALL_EXTERNAL:-0}" = "1" ]; then
      trap '' TERM
      /usr/bin/sleep 30
    fi
    case "$*" in
      'link show dev macvtap-keine')
        if [ "${STUB_IP_SHOW_ERR:-0}" = "1" ]; then
          echo "RTNETLINK answers: Operation not permitted" >&2
          exit 2
        fi
        if [ -n "${STUB_MACVTAP_FILE:-}" ] && [ -e "$STUB_MACVTAP_FILE" ]; then
          exit 0
        fi
        echo 'Device "macvtap-keine" does not exist.' >&2
        exit 1
        ;;
      'link del dev macvtap-keine')
        if [ "${STUB_IP_DEL_ERR:-0}" = "1" ]; then
          echo "RTNETLINK answers: Operation not permitted" >&2
          exit 2
        fi
        if [ "${STUB_MACVTAP_STICKY:-0}" = "1" ]; then
          exit 0
        fi
        if [ -n "${STUB_MACVTAP_FILE:-}" ] && [ -e "$STUB_MACVTAP_FILE" ]; then
          rm -f -- "$STUB_MACVTAP_FILE"
          exit 0
        fi
        echo 'Cannot find device "macvtap-keine"' >&2
        exit 1
        ;;
      *) exit 1 ;;
    esac
    ;;
  sleep) [ "$*" = '1' ] || exit 1; /usr/bin/sleep "$@" ;;
  *) exit 1 ;;
esac
SH
chmod +x "$TMP/generated-stub"
for cmd in loginctl systemctl; do ln -s "$TMP/generated-stub" "$TMP/systemd/bin/$cmd"; done
ln -s "$TMP/generated-stub" "$TMP/nftables/bin/nft"
for cmd in sleep install mkdir ln timeout; do ln -s "$TMP/generated-stub" "$TMP/coreutils/bin/$cmd"; done
ln -s "$TMP/generated-stub" "$TMP/iproute2/bin/ip"
export STUB_GENERATED_LOG="$TMP/generated-events.log"
: > "$STUB_GENERATED_LOG"
for cmd in "$TMP/systemd/bin/loginctl" "$TMP/nftables/bin/nft" "$TMP/systemd/bin/systemctl" "$TMP/coreutils/bin/sleep" "$TMP/coreutils/bin/install" "$TMP/coreutils/bin/mkdir" "$TMP/coreutils/bin/ln" "$TMP/coreutils/bin/timeout" "$TMP/iproute2/bin/ip"; do
  printf '  generated-script guard: %s\n' "$cmd"
  if "$cmd" >/dev/null 2>&1; then
    printf 'FAIL: generated-script stub %s succeeded by default\n' "$cmd" >&2
    exit 1
  fi
done

eval_script() {
  local attr="$1" deadline_s="${2:-1}" cmd_timeout_s="${3:-5}" cmd_kill_s="${4:-2}"
  nix eval --raw --impure --expr "
    let
      pkgs = {
        systemd = \"$TMP/systemd\";
        nftables = \"$TMP/nftables\";
        coreutils = \"$TMP/coreutils\";
        iproute2 = \"$TMP/iproute2\";
        writeText = name: text: if name == \"ko-panic-host.nft\" then \"$TMP/nftables/panic_host_lockdown.nft\" else text;
        writeShellScript = name: text: text;
        linkFarm = name: entries: null;
      };
      panic = import $MODULE {
        inherit pkgs;
        deadlineSeconds = ${deadline_s};
        cmdTimeoutSeconds = ${cmd_timeout_s};
        cmdKillAfterSeconds = ${cmd_kill_s};
        finishedFile = \"$TMP/ko-panic-host-finished\";
        lockdownFile = \"$TMP/ko-panic-host.lockdown\";
        runtimeSystemdDir = \"$TMP/run-systemd-system\";
      };
    in panic.$attr
  "
}
for attr in poweroffScriptText noPoweroffScriptText deadlineScriptText noPoweroffDeadlineScriptText; do
  printf '#!/usr/bin/env bash\n%s' "$(eval_script "$attr")" > "$TMP/$attr"
  chmod +x "$TMP/$attr"
done

STUB_GENERATED_ALLOW=1 "$TMP/poweroffScriptText"
events="$(cat "$STUB_GENERATED_LOG")"
assert_contains 'generated poweroff script calls loginctl' "$events" 'loginctl --no-ask-password lock-sessions'
assert_contains 'generated poweroff script calls nft' "$events" 'nft -f'
assert_contains 'generated poweroff script calls systemctl poweroff' "$events" 'systemctl --no-ask-password --no-block --job-mode=replace-irreversibly start poweroff.target'

: > "$STUB_GENERATED_LOG"
rc=0
STUB_GENERATED_ALLOW=1 STUB_GENERATED_FAIL_NAME=loginctl "$TMP/poweroffScriptText" || rc=$?
if [ "$rc" -eq 1 ]; then ok 'loginctl failure returns non-zero'; else fail 'loginctl failure returned wrong status'; fi
events="$(cat "$STUB_GENERATED_LOG")"
assert_contains 'loginctl failure still calls nft' "$events" 'nft -f'
assert_contains 'loginctl failure still calls poweroff' "$events" 'systemctl --no-ask-password --no-block --job-mode=replace-irreversibly start poweroff.target'

: > "$STUB_GENERATED_LOG"
rc=0
STUB_GENERATED_ALLOW=1 STUB_GENERATED_FAIL_NAME=nft "$TMP/poweroffScriptText" || rc=$?
if [ "$rc" -eq 1 ]; then ok 'nft failure returns non-zero'; else fail 'nft failure returned wrong status'; fi
assert_contains 'nft failure still calls poweroff' "$(cat "$STUB_GENERATED_LOG")" 'systemctl --no-ask-password --no-block --job-mode=replace-irreversibly start poweroff.target'

: > "$STUB_GENERATED_LOG"
STUB_GENERATED_ALLOW=1 "$TMP/noPoweroffScriptText"
assert_not_contains 'generated no-poweroff script never calls systemctl poweroff' "$(cat "$STUB_GENERATED_LOG")" 'poweroff.target'

# Verify lockdown sentinel creation, unconditional runtime mask + queued-start
# cancellation + SIGKILL, and macvtap-keine L2 teardown across ALL panic variants.
for attr in poweroffScriptText noPoweroffScriptText deadlineScriptText noPoweroffDeadlineScriptText; do
  : > "$STUB_GENERATED_LOG"
  rm -f -- "$TMP/ko-panic-host.lockdown"
  : > "$TMP/macvtap-present"
  STUB_GENERATED_ALLOW=1 STUB_VM_STATE=active STUB_MACVTAP_FILE="$TMP/macvtap-present" "$TMP/$attr"
  events="$(cat "$STUB_GENERATED_LOG")"
  if [ -f "$TMP/ko-panic-host.lockdown" ] && [ "$(stat -c '%a' -- "$TMP/ko-panic-host.lockdown")" = "600" ]; then
    ok "$attr created 0600 runtime lockdown sentinel"
  else
    fail "$attr did not create 0600 runtime lockdown sentinel"
  fi
  first_event="$(head -n1 "$STUB_GENERATED_LOG")"
  assert_contains "$attr creates lockdown sentinel first" "$first_event" "install -m 0600 /dev/null $TMP/ko-panic-host.lockdown"
  if [ -L "$TMP/run-systemd-system/ko-vm-keine.service" ] \
    && [ "$(readlink "$TMP/run-systemd-system/ko-vm-keine.service")" = "/dev/null" ]; then
    ok "$attr guarantees /run/systemd/system/ko-vm-keine.service -> /dev/null symlink directly"
  else
    fail "$attr did not create /run/systemd/system/ko-vm-keine.service -> /dev/null symlink"
  fi
  macvtap_del_line=$(grep -n '^ip link del dev macvtap-keine$' "$STUB_GENERATED_LOG" | head -n1 | cut -d: -f1)
  mask_line=$(grep -n 'systemctl --no-ask-password mask --runtime ko-vm-keine.service' "$STUB_GENERATED_LOG" | head -n1 | cut -d: -f1)
  if [ -n "$macvtap_del_line" ] && [ -n "$mask_line" ] && [ "$macvtap_del_line" -lt "$mask_line" ]; then
    ok "$attr cuts macvtap-keine before calling systemctl"
  else
    fail "$attr did not cut macvtap-keine before systemctl (del=$macvtap_del_line mask=$mask_line)"
  fi
  assert_contains "$attr runtime-masks ko-vm-keine.service" "$events" 'systemctl --no-ask-password mask --runtime ko-vm-keine.service'
  assert_contains "$attr verifies effective mask state of ko-vm-keine.service" "$events" 'systemctl --no-ask-password is-enabled ko-vm-keine.service'
  assert_contains "$attr cancels queued start jobs for ko-vm-keine.service" "$events" 'systemctl --no-ask-password --no-block --job-mode=replace-irreversibly stop ko-vm-keine.service'
  assert_contains "$attr SIGKILLs all ko-vm-keine.service processes" "$events" 'systemctl --no-ask-password kill --kill-who=all --signal=SIGKILL ko-vm-keine.service'
  assert_contains "$attr deletes macvtap-keine" "$events" 'ip link del dev macvtap-keine'
  if [ ! -e "$TMP/macvtap-present" ]; then
    ok "$attr removed macvtap-keine"
  else
    fail "$attr left macvtap-keine behind"
  fi
done

# Queued start / inactive VM: still masks + cancels queued jobs cleanly (rc=0)
# and tolerates genuine macvtap absence without calling ip link del.
: > "$STUB_GENERATED_LOG"
STUB_GENERATED_ALLOW=1 STUB_VM_STATE=inactive "$TMP/noPoweroffScriptText"
events="$(cat "$STUB_GENERATED_LOG")"
assert_contains 'inactive/queued VM still gets runtime-masked' "$events" 'systemctl --no-ask-password mask --runtime ko-vm-keine.service'
assert_contains 'inactive/queued VM still has queued start jobs cancelled' "$events" 'systemctl --no-ask-password --no-block --job-mode=replace-irreversibly stop ko-vm-keine.service'
assert_not_contains 'absent macvtap-keine does not call ip link del' "$events" 'ip link del dev macvtap-keine'

# Fail-closed checks for ip link query errors, deletion errors, persistent
# macvtap-keine after delete, and unexpected systemctl kill bus errors.
: > "$STUB_GENERATED_LOG"
rc=0
STUB_GENERATED_ALLOW=1 STUB_VM_STATE=inactive STUB_IP_SHOW_ERR=1 "$TMP/noPoweroffScriptText" || rc=$?
assert_eq 'ip link show non-absence error fails closed (rc=1)' "$rc" '1'

: > "$STUB_GENERATED_LOG"
: > "$TMP/macvtap-del-err"
rc=0
STUB_GENERATED_ALLOW=1 STUB_VM_STATE=inactive STUB_MACVTAP_FILE="$TMP/macvtap-del-err" STUB_IP_DEL_ERR=1 "$TMP/noPoweroffScriptText" || rc=$?
rm -f -- "$TMP/macvtap-del-err"
assert_eq 'ip link del error fails closed (rc=1)' "$rc" '1'

: > "$STUB_GENERATED_LOG"
: > "$TMP/macvtap-sticky"
rc=0
STUB_GENERATED_ALLOW=1 STUB_VM_STATE=inactive STUB_MACVTAP_FILE="$TMP/macvtap-sticky" STUB_MACVTAP_STICKY=1 "$TMP/noPoweroffScriptText" || rc=$?
rm -f -- "$TMP/macvtap-sticky"
assert_eq 'persistent macvtap-keine after delete fails closed (rc=1)' "$rc" '1'

: > "$STUB_GENERATED_LOG"
rc=0
STUB_GENERATED_ALLOW=1 STUB_VM_STATE=inactive STUB_KILL_FAIL=1 "$TMP/noPoweroffScriptText" || rc=$?
assert_eq 'unexpected systemctl kill error fails closed (rc=1)' "$rc" '1'

: > "$STUB_GENERATED_LOG"
rc=0
STUB_GENERATED_ALLOW=1 STUB_VM_STATE=inactive STUB_MASK_STATE=disabled "$TMP/noPoweroffScriptText" || rc=$?
assert_eq 'shadowed/ineffective runtime mask fails closed (rc=1)' "$rc" '1'

# Real systemd unit precedence check: /usr/local/lib/systemd/system allows
# `systemctl mask --runtime` to take effect (`masked-runtime`), whereas a
# regular unit in /etc/systemd/system shadows /run/systemd/system.
if command -v systemctl >/dev/null 2>&1; then
  sd_root="$TMP/sd-precedence"
  mkdir -p "$sd_root/usr/local/lib/systemd/system" "$sd_root/run/systemd/system" "$sd_root/etc/systemd/system"
  cp "$ROOT/system/hosts/fujiwara/usr/local/lib/systemd/system/ko-vm-keine.service" \
    "$sd_root/usr/local/lib/systemd/system/ko-vm-keine.service"
  systemctl --root="$sd_root" mask --runtime ko-vm-keine.service >/dev/null 2>&1 || true
  got_masked="$(systemctl --root="$sd_root" is-enabled ko-vm-keine.service 2>/dev/null || true)"
  assert_eq 'real systemctl --root yields masked-runtime when unit is in /usr/local/lib/systemd/system' "$got_masked" 'masked-runtime'
  cp "$ROOT/system/hosts/fujiwara/usr/local/lib/systemd/system/ko-vm-keine.service" \
    "$sd_root/etc/systemd/system/ko-vm-keine.service"
  got_shadowed="$(systemctl --root="$sd_root" is-enabled ko-vm-keine.service 2>/dev/null || true)"
  if [ "$got_shadowed" != 'masked-runtime' ] && [ "$got_shadowed" != 'masked' ]; then
    ok "real systemctl --root confirms /etc/systemd/system shadows runtime mask ($got_shadowed)"
  else
    fail "expected /etc/systemd/system to shadow runtime mask, got $got_shadowed"
  fi
fi

: > "$STUB_GENERATED_LOG"
start=$SECONDS
STUB_GENERATED_ALLOW=1 "$TMP/deadlineScriptText"
assert_contains 'stalled/missing user service still reaches poweroff.target at the deadline' "$(cat "$STUB_GENERATED_LOG")" 'start poweroff.target'
elapsed=$((SECONDS - start))
if [ "$elapsed" -ge 1 ]; then ok 'missing completion marker cannot stall the fixed deadline'; else fail 'deadline fired before its fixed delay'; fi

# Delayed-setup deadline anchoring test: with deadlineSeconds=3 and a 2s delay
# in `systemctl mask`, the deadline MUST remain anchored at script start
# (measured with monotonic clock: strictly >= 3.0s and <= 4.0s, never 2+3=5s).
printf '#!/usr/bin/env bash\n%s' "$(eval_script deadlineScriptText 3 5)" > "$TMP/deadline3ScriptText"
chmod +x "$TMP/deadline3ScriptText"
: > "$STUB_GENERATED_LOG"
elapsed_ms="$(/usr/bin/python3 -I -c '
import os, subprocess, sys, time
env = os.environ.copy()
env["STUB_GENERATED_ALLOW"] = "1"
env["STUB_MASK_SLEEP"] = "2"
t0 = time.monotonic()
r = subprocess.run([sys.argv[1]], env=env)
dt = int((time.monotonic() - t0) * 1000)
print(f"{r.returncode} {dt}")
' "$TMP/deadline3ScriptText")"
read -r delay_rc delay_ms <<<"$elapsed_ms"
assert_eq 'delayed setup exits 0' "$delay_rc" '0'
assert_contains 'delayed setup still reaches poweroff.target' "$(cat "$STUB_GENERATED_LOG")" 'start poweroff.target'
if [ "$delay_ms" -ge 2000 ] && [ "$delay_ms" -le 4000 ]; then
  ok "delayed setup stays anchored to script-start deadline (elapsed=${delay_ms}ms in [2000,4000])"
else
  fail "delayed setup drifted outside strict anchored deadline bounds (elapsed=${delay_ms}ms, want [2000,4000])"
fi

# Fully wedged systemd manager test: EVERY systemctl manager call (mask,
# is-enabled, stop, kill, AND final start poweroff.target) plus loginctl hangs
# for 30s while IGNORING SIGTERM. `timeout -k` MUST SIGKILL each call, keep
# the direct /run/systemd/system mask symlink intact, fall back to
# `systemctl --no-ask-password --force --force poweroff`, and finish strictly
# within the scaled budget: deadline (4.0s) + max 1.0s poll + 1*(0.3+0.2)s
# poweroff timeout = 5.5s (zero extra loose second!).
printf '#!/usr/bin/env bash\n%s' "$(eval_script deadlineScriptText 4 0.3 0.2)" > "$TMP/deadlineWedgedScriptText"
chmod +x "$TMP/deadlineWedgedScriptText"
: > "$STUB_GENERATED_LOG"
rm -f -- "$TMP/run-systemd-system/ko-vm-keine.service"
: > "$TMP/macvtap-wedged"
wedged_res="$(/usr/bin/python3 -I -c '
import os, subprocess, sys, time
env = os.environ.copy()
env["STUB_GENERATED_ALLOW"] = "1"
env["STUB_STALL_ALL_SYSTEMD"] = "1"
env["STUB_MACVTAP_FILE"] = sys.argv[2]
t0 = time.monotonic()
r = subprocess.run([sys.argv[1]], env=env)
dt = int((time.monotonic() - t0) * 1000)
print(f"{r.returncode} {dt}")
' "$TMP/deadlineWedgedScriptText" "$TMP/macvtap-wedged")"
read -r rc wedged_ms <<<"$wedged_res"
events="$(cat "$STUB_GENERATED_LOG")"
assert_eq 'fully wedged systemd manager fails closed with rc=1' "$rc" '1'
assert_contains 'fully wedged manager still attempts poweroff.target first' "$events" 'systemctl --no-ask-password --no-block --job-mode=replace-irreversibly start poweroff.target'
assert_contains 'fully wedged manager triggers bounded --force --force poweroff fallback' "$events" 'systemctl --no-ask-password --force --force poweroff'
assert_contains 'timeout uses -k hard-kill escalation' "$events" 'timeout -k '
if [ ! -e "$TMP/macvtap-wedged" ]; then
  ok 'fully wedged manager still removed macvtap-keine immediately'
else
  fail 'fully wedged manager left macvtap-keine behind'
fi
if [ -L "$TMP/run-systemd-system/ko-vm-keine.service" ] \
  && [ "$(readlink "$TMP/run-systemd-system/ko-vm-keine.service")" = "/dev/null" ]; then
  ok 'fully wedged manager still leaves direct /run/systemd/system/ko-vm-keine.service -> /dev/null mask'
else
  fail 'fully wedged manager lost runtime mask symlink'
fi
if [ "$wedged_ms" -ge 3500 ] && [ "$wedged_ms" -le 5500 ]; then
  ok "fully wedged SIGTERM-ignoring manager stays within strict scaled budget (elapsed=${wedged_ms}ms in [3500,5500])"
else
  fail "fully wedged SIGTERM-ignoring manager exceeded strict scaled budget (elapsed=${wedged_ms}ms, want [3500,5500])"
fi

# Stalled nft + ip + systemctl + loginctl test: EVERY external setup/control
# command (nft, ip link, systemctl mask/is-enabled/stop/kill/start-poweroff,
# and loginctl) stalls for 30s while ignoring SIGTERM. With deadlineSeconds=4,
# cmdTimeoutSeconds=0.2, cmdKillAfterSeconds=0.1 (0.3s per bounded call),
# exact derived budget = max(4+1, 15*0.3=4.5) + 1*0.3 = 5.3s.
printf '#!/usr/bin/env bash\n%s' "$(eval_script deadlineScriptText 4 0.2 0.1)" > "$TMP/deadlineAllStalledScriptText"
chmod +x "$TMP/deadlineAllStalledScriptText"
: > "$STUB_GENERATED_LOG"
rm -f -- "$TMP/run-systemd-system/ko-vm-keine.service" "$TMP/ko-panic-host.lockdown"
stalled_res="$(/usr/bin/python3 -I -c '
import os, subprocess, sys, time
env = os.environ.copy()
env["STUB_GENERATED_ALLOW"] = "1"
env["STUB_STALL_ALL_EXTERNAL"] = "1"
t0 = time.monotonic()
r = subprocess.run([sys.argv[1]], env=env)
dt = int((time.monotonic() - t0) * 1000)
print(f"{r.returncode} {dt}")
' "$TMP/deadlineAllStalledScriptText")"
read -r all_rc all_ms <<<"$stalled_res"
events="$(cat "$STUB_GENERATED_LOG")"
assert_eq 'stalled nft+ip+systemctl fails closed with rc=1' "$all_rc" '1'
assert_contains 'stalled nft+ip+systemctl still triggers --force --force poweroff fallback' "$events" 'systemctl --no-ask-password --force --force poweroff'
if [ -f "$TMP/ko-panic-host.lockdown" ] && [ -L "$TMP/run-systemd-system/ko-vm-keine.service" ]; then
  ok 'stalled nft+ip+systemctl still creates lockdown sentinel and runtime mask symlink'
else
  fail 'stalled nft+ip+systemctl lost sentinel or runtime mask symlink'
fi
if [ "$all_ms" -ge 3300 ] && [ "$all_ms" -le 5300 ]; then
  ok "stalled nft+ip+systemctl stays within strict derived budget (elapsed=${all_ms}ms in [3300,5300])"
else
  fail "stalled nft+ip+systemctl exceeded strict derived budget (elapsed=${all_ms}ms, want [3300,5300])"
fi

: > "$STUB_GENERATED_LOG"
PATH="" STUB_GENERATED_ALLOW=1 /bin/bash "$TMP/deadlineScriptText" > "$TMP/empty-path.out" 2>&1
assert_eq 'deadline script runs without PATH lookup errors' "$(cat "$TMP/empty-path.out")" ''
assert_contains 'empty PATH still uses the hermetic sleep' "$(cat "$STUB_GENERATED_LOG")" 'sleep 1'

: > "$STUB_GENERATED_LOG"
mkdir -- "$TMP/ko-panic-host-finished"
STUB_GENERATED_ALLOW=1 "$TMP/deadlineScriptText"
assert_contains 'completed user side powers off before the deadline' "$(cat "$STUB_GENERATED_LOG")" 'start poweroff.target'
assert_contains 'early completion still attempts loginctl before poweroff' "$(cat "$STUB_GENERATED_LOG")" 'loginctl --no-ask-password lock-sessions'
assert_contains 'early completion still attempts nft before poweroff' "$(cat "$STUB_GENERATED_LOG")" 'nft -f'

rmdir -- "$TMP/ko-panic-host-finished"
mkdir -- "$TMP/real-finished-marker"
ln -s "$TMP/real-finished-marker" "$TMP/ko-panic-host-finished"
: > "$STUB_GENERATED_LOG"
start=$SECONDS
STUB_GENERATED_ALLOW=1 "$TMP/deadlineScriptText"
elapsed=$((SECONDS - start))
if [ "$elapsed" -ge 1 ]; then
  ok 'deadline does not accept a symlink to a completion-marker directory'
else
  fail 'deadline followed a completion-marker symlink'
fi
assert_contains 'symlink completion forgery still reaches poweroff.target' "$(cat "$STUB_GENERATED_LOG")" 'start poweroff.target'
unlink -- "$TMP/ko-panic-host-finished"
rmdir -- "$TMP/real-finished-marker"

: > "$STUB_GENERATED_LOG"
STUB_GENERATED_ALLOW=1 "$TMP/noPoweroffDeadlineScriptText"
assert_not_contains 'deadline no-poweroff variant never starts poweroff.target' "$(cat "$STUB_GENERATED_LOG")" 'poweroff.target'

printf '\n=== same-UID deploy out-link replacement ===\n'
RACE="$TMP/deploy-race"
export RACE
RACE_STORE='/nix/store/00000000000000000000000000000000-ko-panic-host'
mkdir -p "$RACE/bin" "$RACE/good" "$RACE/attacker"
for unit in ko-panic-host.service ko-panic-host-nopoweroff.service ko-panic-host-deadline.service ko-panic-host-deadline-nopoweroff.service; do
  printf '[Service]\nExecStart=/nix/store/good\n' > "$RACE/good/$unit"
  printf '[Service]\nExecStart=/tmp/attacker/root-code\n' > "$RACE/attacker/$unit"
done
printf 'good rule\n' > "$RACE/good/50-ko-panic-host.rules"
printf 'attacker rule\n' > "$RACE/attacker/50-ko-panic-host.rules"
awk '
  /^  panic_host_stage=\$\(as_user mktemp/ { capture=1 }
  capture && /^  ;;$/ { exit }
  capture { print }
' "$DEPLOY" > "$RACE/deploy-block.sh"
cat > "$RACE/bin/as_user" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
exec "$@"
SH
cat > "$RACE/bin/mktemp" <<SH
#!/usr/bin/env bash
set -euo pipefail
out=\$(/usr/bin/mktemp "\$@")
printf '%s\n' "\$out" > "$RACE/stage-path"
printf '%s\n' "\$out"
SH
cat > "$RACE/bin/nix" <<SH
#!/usr/bin/env bash
set -euo pipefail
outlink=''
while [ "\$#" -gt 0 ]; do
  if [ "\$1" = '--out-link' ]; then outlink=\$2; shift 2; else shift; fi
done
[ -n "\$outlink" ]
ln -s "$RACE/good" "\$outlink"
touch "$RACE/outlink-ready"
while [ ! -e "$RACE/outlink-swapped" ]; do sleep 0.01; done
printf '%s\n' '$RACE_STORE'
SH
cat > "$RACE/bin/stat" <<SH
#!/usr/bin/env bash
set -euo pipefail
[ "\$*" = '-c %F %u -- $RACE_STORE' ] || exit 1
printf 'directory 0\n'
SH
cat > "$RACE/bin/sudo" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
{
  printf 'sudo'
  for arg in "$@"; do printf ' %q' "$arg"; done
  printf '\n'
} >> "$RACE/sudo.log"
if [ "$1" = 'install' ]; then
  args=("$@")
  count=${#args[@]}
  src=${args[$((count - 2))]}
  case "$src" in
    /nix/store/*-ko-panic-host/*) content="$RACE/good/${src##*/}" ;;
    *) content="$RACE/attacker/${src##*/}" ;;
  esac
  cat "$content" >> "$RACE/installed-content.log"
fi
SH
chmod +x "$RACE/bin/"*
(
  while [ ! -s "$RACE/stage-path" ]; do sleep 0.01; done
  stage=$(cat "$RACE/stage-path")
  while [ ! -e "$RACE/outlink-ready" ]; do sleep 0.01; done
  ln -sfn "$RACE/attacker" "$stage/result"
  touch "$stage/extra"
  touch "$RACE/outlink-swapped"
) &
racer_pid=$!
export host=fujiwara
export PATH="$RACE/bin:/usr/bin:/bin"
# shellcheck disable=SC1091 # the test extracts this block from system/deploy above
source "$RACE/deploy-block.sh"
wait "$racer_pid"
PATH="/usr/bin:/bin"
# shellcheck disable=SC2154 # assigned by the sourced deploy block
assert_eq 'deploy retains the store path printed by nix build' "$panic_host_out" "$RACE_STORE"
assert_contains 'root GC pin uses the trusted printed store path' "$(cat "$RACE/sudo.log")" "sudo ln -sfn $RACE_STORE /nix/var/nix/gcroots/ko-panic-host"
assert_not_contains 'out-link replacement cannot redirect any privileged operation' "$(cat "$RACE/sudo.log")" "$RACE/attacker"
assert_contains 'privileged installs read the trusted unit content' "$(cat "$RACE/installed-content.log")" 'ExecStart=/nix/store/good'
assert_not_contains 'privileged installs never read replaced unit content' "$(cat "$RACE/installed-content.log")" 'ExecStart=/tmp/attacker/root-code'
assert_contains 'privileged polkit install reads the trusted rule' "$(cat "$RACE/installed-content.log")" 'good rule'
assert_not_contains 'privileged polkit install never reads the replaced rule' "$(cat "$RACE/installed-content.log")" 'attacker rule'
# shellcheck disable=SC2154 # assigned by the sourced deploy block
if [ ! -e "$panic_host_stage/result" ] && [ ! -L "$panic_host_stage/result" ] && [ -f "$panic_host_stage/extra" ]; then
  ok 'extra staging content cannot abort installs and the out-link is removed afterward'
else
  fail 'staging cleanup did not tolerate extra content or left the out-link behind'
fi

printf '\n=== same-UID deploy out-link replaced by a directory ===\n'
rm -f -- "$RACE/stage-path" "$RACE/outlink-ready" "$RACE/outlink-swapped" "$RACE/post-block"
: > "$RACE/sudo.log"
: > "$RACE/installed-content.log"
(
  while [ ! -s "$RACE/stage-path" ]; do sleep 0.01; done
  stage=$(cat "$RACE/stage-path")
  while [ ! -e "$RACE/outlink-ready" ]; do sleep 0.01; done
  unlink -- "$stage/result"
  mkdir -- "$stage/result"
  touch "$RACE/outlink-swapped"
) &
racer_pid=$!
cat > "$RACE/deploy-directory.sh" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
# shellcheck disable=SC1091 # the test extracts this block from system/deploy above
source "$RACE/deploy-block.sh"
printf 'post-block\n' > "$RACE/post-block"
SH
chmod +x "$RACE/deploy-directory.sh"
rc=0
host=fujiwara PATH="$RACE/bin:/usr/bin:/bin" "$RACE/deploy-directory.sh" || rc=$?
wait "$racer_pid"
assert_eq 'directory out-link replacement cannot abort deploy cleanup' "$rc" '0'
assert_eq 'deploy reaches the post-block step after directory out-link replacement' "$(cat "$RACE/post-block")" 'post-block'

printf '\n=== ko-panic-host unit/polkit/script tests: %d passed, %d failed ===\n' "$PASS" "$FAIL"
[ "$FAIL" -eq 0 ]
