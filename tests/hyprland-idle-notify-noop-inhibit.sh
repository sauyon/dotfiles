#!/usr/bin/env bash
# Guards patches/hyprland-idle-notify-noop-inhibit.patch, which prevents
# redundant CIdleNotifyProtocol::setInhibit(bool) calls (e.g. false -> false on
# background window map/unmap such as Steam notification toasts) from calling
# n->update() and emitting spurious ext_idle_notification_v1::resumed events.
#
# Like tests/hyprlock-pending-race.sh, case 1 inspects the pinned upstream
# Hyprland source and fails once upstream adds the no-op guard itself — that
# failure is the signal to drop the patch, its entry in home.nix, and this test.
#
#   ./tests/hyprland-idle-notify-noop-inhibit.sh
#   HOST=utsuho ./tests/hyprland-idle-notify-noop-inhibit.sh
set -u

HOST="${HOST:-$(cat /etc/hostname)}"
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
PATCHFILE="$ROOT/patches/hyprland-idle-notify-noop-inhibit.patch"
REL="src/protocols/IdleNotify.cpp"

D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
fails=0; n=0

ok()   { n=$((n+1)); printf 'ok   %s\n' "$1"; }
bad()  { n=$((n+1)); fails=$((fails+1)); printf 'FAIL %s\n     %s\n' "$1" "$2"; }

set_inhibit_body() { # $1 = source tree
  sed -n '/^void CIdleNotifyProtocol::setInhibit(bool/,/^}/p' "$1/$REL"
}

echo "resolving hyprland source for $HOST..."
drv=$(nix eval --raw ".#homeConfigurations.$HOST.pkgs.hyprland.src.drvPath" 2>/dev/null) \
  || { echo "could not evaluate hyprland.src for $HOST" >&2; exit 1; }
SRC=$(nix-store --realise "$drv" 2>/dev/null | tail -1) \
  || { echo "could not realise $drv" >&2; exit 1; }
[ -r "$SRC/$REL" ] || { echo "no $REL in $SRC -- did upstream move the file?" >&2; exit 1; }
echo "testing against $SRC"

cp -r --no-preserve=mode,ownership "$SRC" "$D/src"

# 1. Is the patch still needed? Upstream unconditionally sets isInhibited and
#    calls n->update() without checking whether the state changed.
set_inhibit_body "$D/src" > "$D/before"
if ! grep -qF "isInhibited = inhibited;" "$D/before"; then
  bad "upstream still has the bug" \
      "isInhibited assignment missing from CIdleNotifyProtocol::setInhibit -- upstream restructured it, re-read the patch by hand"
elif grep -qE 'if\s*\(\s*(isInhibited\s*==\s*inhibited|inhibited\s*==\s*isInhibited)\s*\)' "$D/before"; then
  bad "upstream still has the bug" \
      "upstream now guards unchanged isInhibited -- DROP $PATCHFILE, its entry in home.nix, and this test"
else
  ok "upstream still has the bug (no early-return guard in setInhibit)"
fi

# 2. The patch applies cleanly via patch -p1 (same tool nixpkgs patchPhase uses).
if [ ! -r "$PATCHFILE" ]; then
  bad "patch applies cleanly" "no such file: $PATCHFILE"
elif out=$(cd "$D/src" && patch -p1 --dry-run --force < "$PATCHFILE" 2>&1); then
  ok "patch applies cleanly"
  (cd "$D/src" && patch -p1 --force --silent < "$PATCHFILE" >/dev/null 2>&1)
else
  bad "patch applies cleanly" "$out"
fi

# 3. After patching, the early-return guard appears before isInhibited = inhibited.
set_inhibit_body "$D/src" > "$D/after"
g=$(grep -nE 'if\s*\(\s*isInhibited\s*==\s*inhibited\s*\)' "$D/after" | head -1 | cut -d: -f1)
a=$(grep -nF 'isInhibited = inhibited;' "$D/after" | head -1 | cut -d: -f1)
if [ -z "$g" ] || [ -z "$a" ]; then
  bad "patched setInhibit guards before updating state" "guard (${g:-missing}) or assignment (${a:-missing}) missing"
elif [ "$g" -lt "$a" ]; then
  ok "patched setInhibit guards unchanged state before updating (guard at $g, assign at $a)"
else
  bad "patched setInhibit guards before updating state" "guard at $g is not before assignment at $a"
fi

# 4. The patch is wired into pkgs.hyprland for this host.
if wired=$(nix eval --json ".#homeConfigurations.$HOST.pkgs.hyprland.patches" 2>/dev/null); then
  case "$wired" in
    *hyprland-idle-notify-noop-inhibit.patch*) ok "patch is wired into pkgs.hyprland for $HOST" ;;
    *) bad "patch is wired into pkgs.hyprland for $HOST" "patches = $wired" ;;
  esac
else
  bad "patch is wired into pkgs.hyprland for $HOST" "could not evaluate pkgs.hyprland.patches"
fi

echo
echo "$((n - fails))/$n passed"
[ "$fails" = 0 ]
