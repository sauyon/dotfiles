#!/usr/bin/env bash
# Raw-block-device guard for ./deploy. Sourced, never executed: sourcing is what
# lets ../tests/raw-disk-guard.sh drive it with stub `id`/`stat` and a fake /dev.
# Nothing here has an effect at source time, and every path is an argument.
#
# Why: membership in a group that can WRITE a whole-disk node is root by another
# name -- open /dev/nvme0n1 O_RDWR, rewrite the root filesystem's blocks under
# the kernel, done. No sudo prompt, no log line. The `disk` group is the usual
# carrier (udev's default for every block node), but a udev rule can hand a
# node to any group, so the check asks the devices, not just the group name.
#
# Membership is read with `id -nG <user>`, NOT /etc/group: these hosts' login
# account is a systemd-homed user, whose groups live in its homed record
# (memberOf) and reach NSS through nss-systemd. `getent group disk` lists no
# members on such a host while `id` says disk. The fix there is
# `homectl update <user> --member-of=<list without disk>`, not gpasswd.

# raw_disk_groups <user> <devdir>
# Prints, one per line, each group <user> belongs to that can write a block
# device under <devdir> (nvme*, sd*, vd*, mmcblk*, dm-*), as "<group> <device>".
# `disk` is always reported if the user is in it, devices or not.
# Returns 0 when there is nothing to print, 1 when there is, 2 when the
# user's groups cannot be read.
raw_disk_groups() {
  local user=$1 devdir=$2 groups g dev owner mode ftype found=0
  groups=$(id -nG -- "$user" 2>/dev/null) || return 2
  [ -n "$groups" ] || return 2
  # Padded so a whole-word match is a plain substring test.
  groups=" $groups "

  case "$groups" in
  *" disk "*) echo "disk (group)"; found=1 ;;
  esac

  local nullglob_was=0
  shopt -q nullglob && nullglob_was=1
  shopt -s nullglob
  for dev in "$devdir"/nvme* "$devdir"/sd* "$devdir"/vd* "$devdir"/mmcblk* "$devdir"/dm-*; do
    # The block-ness comes from stat too, not `[ -b ]`, so the test can stub
    # one command instead of needing mknod (and root) to fake a device node.
    read -r owner mode ftype < <(stat -c '%G %a %F' -- "$dev") || continue
    [ "$ftype" = "block special file" ] || continue
    [ -n "$owner" ] && [ -n "$mode" ] || continue
    # Group-write bit of the octal mode (middle digit of the last three).
    g=${mode: -2:1}
    case "$g" in 2 | 3 | 6 | 7) ;; *) continue ;; esac
    case "$groups" in
    *" $owner "*) echo "$owner $dev"; found=1 ;;
    esac
  done
  [ "$nullglob_was" = 1 ] || shopt -u nullglob

  [ "$found" = 0 ]
}

# assert_no_raw_disk_access <user> <devdir>
# The loud half: on any hit, explain and return 1. ./deploy exits on that.
assert_no_raw_disk_access() {
  local user=$1 devdir=$2 out rc=0
  out=$(raw_disk_groups "$user" "$devdir") || rc=$?
  case "$rc" in
  0) return 0 ;;
  2)
    echo "system/deploy: could not read the groups of '$user' -- refusing to guess." >&2
    return 1
    ;;
  esac
  {
    echo "system/deploy: REFUSING: '$user' can write raw block devices, which is root:"
    printf '  %s\n' "$out"
    echo "  Remove the membership, then re-run. For a systemd-homed account:"
    echo "    homectl inspect $user            # see memberOf"
    echo "    homectl update $user --member-of=<groups without the ones above>"
    echo "  For a classic account: sudo gpasswd -d $user <group>"
    echo "  Takes effect at next login; the check reads the account, not this session."
  } >&2
  return 1
}
