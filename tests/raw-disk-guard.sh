#!/usr/bin/env bash
# Cases for system/raw-disk.sh, the "login must not be able to write raw block
# devices" guard at the top of system/deploy, plus the static half of the same
# promise: the nix daemon trusts root alone, so nothing this repo installs on a
# Linux host may name a nix trusted-user.
#
# Stubs `id` and `stat` on PATH and points the guard at a fake /dev of plain
# files, so no case needs mknod, root, or a real disk, and none reads this
# machine's group database.
#
#   ./tests/raw-disk-guard.sh
set -u

cd "$(dirname "$0")/.." || exit 1
# shellcheck source=../system/raw-disk.sh
. ./system/raw-disk.sh || { echo "could not source system/raw-disk.sh" >&2; exit 1; }

D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
fails=0; n=0

mkdir -p "$D/bin" "$D/dev"

# id: answers `id -nG -- <user>` from STUB_GROUPS; STUB_ID_RC fails it.
cat > "$D/bin/id" <<'EOF'
#!/usr/bin/env bash
[ "${STUB_ID_RC:-0}" = 0 ] || exit "$STUB_ID_RC"
echo "$STUB_GROUPS"
EOF

# stat: answers `stat -c '%G %a %F' -- <path>` from $D/meta/<basename>, a file
# holding "<group> <octal> <type...>". A device with no meta file is a regular
# file owned by root, i.e. something the guard must skip.
cat > "$D/bin/stat" <<EOF
#!/usr/bin/env bash
f=\${!#}
m="$D/meta/\$(basename "\$f")"
if [ -r "\$m" ]; then cat "\$m"; else echo "root 644 regular file"; fi
EOF
chmod +x "$D/bin/id" "$D/bin/stat"
export PATH="$D/bin:$PATH"

# fake_dev <name> <group> <octal> [type]
fake_dev() {
  mkdir -p "$D/meta"
  : > "$D/dev/$1"
  echo "$2 $3 ${4:-block special file}" > "$D/meta/$1"
}
reset_dev() { rm -rf "${D:?}/dev" "${D:?}/meta"; mkdir -p "$D/dev" "$D/meta"; }

# check <name> <want-rc> <want-substring-or-empty> -- runs the loud half.
check() {
  local name=$1 want_rc=$2 want=$3 out rc=0
  n=$((n + 1))
  out=$(assert_no_raw_disk_access sauyon "$D/dev" 2>&1) || rc=$?
  if [ "$rc" != "$want_rc" ]; then
    echo "FAIL: $name: rc=$rc want $want_rc"; printf '%s\n' "$out" | sed 's/^/    /'
    fails=$((fails + 1)); return
  fi
  if [ -n "$want" ] && ! grep -qF -- "$want" <<<"$out"; then
    echo "FAIL: $name: output lacks '$want'"; printf '%s\n' "$out" | sed 's/^/    /'
    fails=$((fails + 1)); return
  fi
  echo "ok: $name"
}

# 1. The host as it should be: wheel/video/input/tss, disk nodes root:disk 660.
reset_dev
fake_dev nvme0n1 disk 660; fake_dev nvme0n1p1 disk 660; fake_dev nvme0 root 600 "character special file"
export STUB_GROUPS="sauyon wheel video input tss"
check "clean groups, disk-owned nodes -> passes" 0 ""

# 2. The fujiwara state this guard was written for: disk via homed memberOf.
export STUB_GROUPS="sauyon network tss video disk wheel"
check "member of disk -> refuses" 1 "disk (group)"
check "refusal names the device" 1 "disk $D/dev/nvme0n1"
check "refusal says REFUSING" 1 "REFUSING"
check "refusal gives the homectl fix" 1 "homectl update sauyon --member-of="

# 3. disk with no disk nodes at all (e.g. a VM with vd* on another group) still refuses.
reset_dev
check "member of disk, no devices -> still refuses" 1 "disk (group)"

# 4. A udev rule handed a node to some other group with group-write.
reset_dev
fake_dev sda storage 660; fake_dev nvme1n1 disk 660
export STUB_GROUPS="sauyon wheel storage"
check "group-writable sd* owned by a member group -> refuses" 1 "storage $D/dev/sda"

# 5. Same group, but only group-READ: not a write path, passes.
reset_dev
fake_dev sda storage 640
check "group-read-only node -> passes" 0 ""

# 6. Each covered glob is actually scanned.
for d in nvme2n1 sdb vda mmcblk0 dm-3; do
  reset_dev; fake_dev "$d" storage 660
  check "glob covers $d" 1 "storage $D/dev/$d"
done

# 7. A non-block node (nvme controller char dev) owned by a member group is not this guard's business.
reset_dev
fake_dev nvme0 storage 660 "character special file"
check "char device ignored" 0 ""

# 8. Whole-word group match: 'disks' or 'nodisk' is not 'disk'.
reset_dev
export STUB_GROUPS="sauyon disks nodisk"
check "disk substring does not match" 0 ""

# 9. Unreadable groups fail closed, not open.
export STUB_ID_RC=1
check "id fails -> refuses" 1 "could not read the groups"
unset STUB_ID_RC

# 10. deploy runs the guard before its first sudo.
n=$((n + 1))
guard=$(grep -n 'assert_no_raw_disk_access' system/deploy | head -1 | cut -d: -f1)
first_sudo=$(grep -nE '^[^#]*\bsudo\b' system/deploy | head -1 | cut -d: -f1)
if [ -n "$guard" ] && [ -n "$first_sudo" ] && [ "$guard" -lt "$first_sudo" ]; then
  echo "ok: deploy calls the guard (line $guard) before its first sudo (line $first_sudo)"
else
  echo "FAIL: deploy guard at line '${guard}', first sudo at '${first_sudo}'"; fails=$((fails + 1))
fi

# 11. Static: nothing Linux-side names a nix trusted-user. (`trusted-public-keys`
# and `trusted-substituters` are different settings and are fine.) flake.nix's
# darwin host keeps its own list for the mari remote builder; that is not this
# path and is deliberately not checked here.
n=$((n + 1))
hits=$(grep -rnE '^[[:space:]]*(extra-)?trusted-users[[:space:]]*=' system/ 2>/dev/null)
if [ -z "$hits" ]; then
  echo "ok: no trusted-users line under system/"
else
  echo "FAIL: trusted-users granted under system/:"; printf '%s\n' "$hits" | sed 's/^/    /'
  fails=$((fails + 1))
fi

echo "$((n - fails))/$n passed"
[ "$fails" = 0 ]
