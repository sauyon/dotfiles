#!/usr/bin/env bash
# The PAM helper root installs must be byte-identical to what this commit
# pins (system/ko-sudo/ko-sudo-approve.sha256): system/deploy refuses any other
# binary, since the build output reaches root from the user side. Run after
# bumping the kube input or nix/ko-sudo-approve.nix, and update the pin:
#
#   ./tests/ko-sudo-pin.sh            # check
#   ./tests/ko-sudo-pin.sh --update   # rewrite the pin
#
# Needs nix and the private kube input, so it is not a sandbox test.
set -euo pipefail
cd "$(dirname "$0")/.."
out=$(nix build --no-link --print-out-paths .#ko-sudo-approve)
got=$(sha256sum < "$out/bin/ko-sudo-approve" | cut -d' ' -f1)
pin=system/ko-sudo/ko-sudo-approve.sha256
if [ "${1-}" = --update ]; then
  printf '%s\n' "$got" > "$pin"
  echo "pinned $got"
  exit 0
fi
want=$(tr -d ' \n' < "$pin")
if [ "$got" = "$want" ]; then
  echo "ok   helper matches the pin ($got)"
else
  echo "FAIL helper $got != pin $want (run with --update after reviewing the kube diff)" >&2
  exit 1
fi
