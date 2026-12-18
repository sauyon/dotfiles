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
assert_contains 'unit ExecStart uses the generated script' "$module_text" 'ExecStart=${script}'
assert_contains 'units prevent new privileges' "$module_text" 'NoNewPrivileges=true'
assert_contains 'units hide home contents' "$module_text" 'ProtectHome=tmpfs'
assert_contains 'units use private temporary storage' "$module_text" 'PrivateTmp=true'
assert_contains 'units restrict sockets to D-Bus and netlink' "$module_text" 'RestrictAddressFamilies=AF_UNIX AF_NETLINK'
assert_not_contains 'nft must not run in a private network namespace' "$module_text" 'PrivateNetwork=true'
assert_contains 'units protect the system' "$module_text" 'ProtectSystem=strict'
assert_contains 'nft input uses the audited early priority' "$rules_text" 'type filter hook input priority -400; policy drop;'
assert_contains 'nft output uses the audited early priority' "$rules_text" 'type filter hook output priority -400; policy drop;'
assert_contains 'nft forwarding drops by default' "$rules_text" 'type filter hook forward priority -400; policy drop;'
assert_contains 'loopback input survives' "$rules_text" 'iifname "lo" accept'
assert_contains 'loopback output survives' "$rules_text" 'oifname "lo" accept'
assert_not_contains 'units are not enabled at boot' "$module_text" 'WantedBy='
assert_contains 'deploy gates installation to fujiwara' "$deploy_text" 'case "$host" in
fujiwara)'
assert_contains 'deploy installs the poweroff unit' "$deploy_text" '/etc/systemd/system/ko-panic-host.service'
assert_contains 'deploy installs the no-poweroff unit' "$deploy_text" '/etc/systemd/system/ko-panic-host-nopoweroff.service'
assert_contains 'deploy installs the polkit rule' "$deploy_text" '/etc/polkit-1/rules.d/50-ko-panic-host.rules'
assert_not_contains 'deploy never starts the panic unit' "$deploy_text" 'systemctl start ko-panic-host'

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

const units = ['ko-panic-host.service', 'ko-panic-host-nopoweroff.service'];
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
PASS=$((PASS + 8))
PASS=$((PASS + 1))

printf '\n=== ko-panic-host unit/polkit tests: %d passed, %d failed ===\n' "$PASS" "$FAIL"
[ "$FAIL" -eq 0 ]
