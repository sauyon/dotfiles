# shellcheck shell=bash
# Phone-approved sudo on fujiwara: the install half of ./deploy. Sourced for its
# functions; does nothing on its own. Runbook: ../docs/phone-approved-sudo.md.
#
# Seams, for ../tests/ko-sudo.sh (which never runs as root and never touches
# /etc): every path is under KO_SUDO_ROOT (empty = the real /), and visudo,
# install and the helper binary are ${VISUDO-visudo}, ${INSTALL-install} and an
# argument. ./deploy runs these in its root phase, so there is no sudo in here.
#
# Order is the lockout argument, so it is spelled out:
#   1. ko_sudo_preflight   refuses to change anything unless the break-glass
#                          (pam_u2f module + an enrolled key in a root-owned
#                          authfile) and the phone path (request secret,
#                          pinned public key) are both in place.
#   2. ko_sudo_install_helper + `ko-sudo-approve check`.
#   3. ko_sudo_install_pam  -- while the old NOPASSWD line still exists, so a
#                          broken PAM file cannot lock anyone out yet.
#   4. ko_sudo_install_sudoers -- each file `visudo -cf`'d before it moves,
#                          the whole tree `visudo -c`'d after, rolled back on
#                          failure.
#   5. ko_sudo_audit_host  fails deploy if any NOPASSWD: ALL (or equivalent)
#                          is still readable by sudo, or the nix trusted-user
#                          grant is back.

KO_SUDO_MANAGED_D="10-wheel 20-ko-sudo 30-ko-nopasswd"

_ko_root() { printf '%s' "${KO_SUDO_ROOT-}"; }

# ko_sudo_preflight <srcdir> <helper-binary> <user>: 0 if phone mode may be
# switched on. Prints every unmet requirement, not just the first.
ko_sudo_preflight() {
  local src=$1 bin=$2 user=$3 R ok=0
  R=$(_ko_root)
  if [ ! -s "$src/host-sudo-pub.b64" ]; then
    echo "ko-sudo: no $src/host-sudo-pub.b64 -- run 'ko-sudo-approve keygen' (runbook step 2) and commit the public key." >&2
    ok=1
  fi
  if [ ! -x "$bin" ]; then
    echo "ko-sudo: helper binary $bin is missing" >&2
    ok=1
  fi
  if [ ! -s "$R/etc/ko-sudo/request-secret" ]; then
    echo "ko-sudo: $R/etc/ko-sudo/request-secret missing -- add hostSudoRequestSecret to secrets.yaml (runbook step 3)." >&2
    ok=1
  fi
  local u2f
  for u2f in "$R/usr/lib/security/pam_u2f.so" "$R/usr/lib64/security/pam_u2f.so"; do
    [ -e "$u2f" ] && break
  done
  if [ ! -e "$u2f" ]; then
    echo "ko-sudo: pam_u2f.so is not installed (pacman package pam-u2f, in packages.fujiwara) -- the break-glass would not load." >&2
    ok=1
  fi
  local keys="$R/etc/ko-sudo/u2f_keys"
  if [ ! -s "$keys" ] || ! grep -q "^$user:" "$keys"; then
    echo "ko-sudo: no hardware key enrolled for $user in $keys -- enrol at the console first (runbook step 4)." >&2
    ok=1
  elif [ -z "$R" ] && { [ "$(stat -c %u "$keys")" != 0 ] || [ $(( 0$(stat -c %a "$keys") & 022 )) -ne 0 ]; }; then
    echo "ko-sudo: $keys must be root-owned and not group/other writable" >&2
    ok=1
  fi
  return "$ok"
}

# ko_sudo_render_config <srcdir>: config.json with the pinned key spliced in.
ko_sudo_render_config() {
  local src=$1 pub
  pub=$(tr -d ' \n\r\t' < "$src/host-sudo-pub.b64")
  case $pub in
    '' | *[!A-Za-z0-9+/=_-]*) echo "ko-sudo: host-sudo-pub.b64 is not base64" >&2; return 1 ;;
  esac
  local out
  out=$(sed "s|@HOST_SUDO_PUBLIC_KEY@|$pub|" "$src/config.json")
  case $out in
    *@HOST_SUDO_PUBLIC_KEY@*) echo "ko-sudo: config.json placeholder not replaced" >&2; return 1 ;;
  esac
  printf '%s\n' "$out"
}

# ko_sudo_install_helper <srcdir> <binary>: binary, config, dirs.
ko_sudo_install_helper() {
  local src=$1 bin=$2 R
  R=$(_ko_root)
  ${INSTALL-install} -d -m 0755 -o root -g root "$R/etc/ko-sudo" "$R/usr/local/libexec"
  ko_sudo_render_config "$src" > "$R/etc/ko-sudo/config.json.ko-new" || return 1
  ${INSTALL-install} -m 0644 -o root -g root "$R/etc/ko-sudo/config.json.ko-new" "$R/etc/ko-sudo/config.json"
  rm -f "$R/etc/ko-sudo/config.json.ko-new"
  # Copy, not symlink: PAM must not depend on a store path staying alive.
  ${INSTALL-install} -m 0755 -o root -g root "$bin" "$R/usr/local/libexec/ko-sudo-approve.ko-new"
  mv -f "$R/usr/local/libexec/ko-sudo-approve.ko-new" "$R/usr/local/libexec/ko-sudo-approve"
}

# ko_sudo_install_pam <srcdir>: atomic replace of /etc/pam.d/sudo.
ko_sudo_install_pam() {
  local src=$1 R
  R=$(_ko_root)
  ${INSTALL-install} -m 0644 -o root -g root "$src/pam.d/sudo" "$R/etc/pam.d/sudo.ko-new"
  mv -f "$R/etc/pam.d/sudo.ko-new" "$R/etc/pam.d/sudo"
}

# _ko_render_sudoers <src>: under a test root, point @includedir at it.
_ko_render_sudoers() {
  local R
  R=$(_ko_root)
  if [ -n "$R" ]; then
    sed "s|^@includedir /etc/sudoers.d$|@includedir $R/etc/sudoers.d|" "$1"
  else
    cat "$1"
  fi
}

# ko_sudo_install_sudoers <srcdir>: refuse unmanaged drop-ins (never delete
# what we did not write -- name them and stop), validate every file, swap,
# validate the whole, roll back on failure.
ko_sudo_install_sudoers() {
  local src=$1 R f name unmanaged=() staged=()
  R=$(_ko_root)
  if [ -d "$R/etc/sudoers.d" ]; then
    for f in "$R/etc/sudoers.d"/* "$R/etc/sudoers.d"/.[!.]*; do
      [ -e "$f" ] || continue
      name=${f##*/}
      case " $KO_SUDO_MANAGED_D " in
        *" $name "*) ;;
        *) unmanaged+=("$f") ;;
      esac
    done
  fi
  if [ ${#unmanaged[@]} -gt 0 ]; then
    echo "ko-sudo: unmanaged files in $R/etc/sudoers.d -- review and remove them by hand, then re-run:" >&2
    printf '  %s\n' "${unmanaged[@]}" >&2
    return 1
  fi

  ${INSTALL-install} -d -m 0750 -o root -g root "$R/etc/sudoers.d"
  for name in $KO_SUDO_MANAGED_D; do
    ${INSTALL-install} -m 0440 -o root -g root "$src/sudoers.d/$name" "$R/etc/sudoers.d/.$name.ko-new"
    staged+=("$R/etc/sudoers.d/.$name.ko-new")
  done
  _ko_render_sudoers "$src/sudoers" > "$R/etc/.sudoers.ko-new.tmp"
  ${INSTALL-install} -m 0440 -o root -g root "$R/etc/.sudoers.ko-new.tmp" "$R/etc/.sudoers.ko-new"
  rm -f "$R/etc/.sudoers.ko-new.tmp"
  staged+=("$R/etc/.sudoers.ko-new")

  for f in "${staged[@]}"; do
    if ! ${VISUDO-visudo} -cqf "$f" >/dev/null; then
      echo "ko-sudo: $f does not parse; nothing installed" >&2
      ${VISUDO-visudo} -cf "$f" >&2 || true
      rm -f "${staged[@]}"
      return 1
    fi
  done

  # Swap: back up, move drop-ins first, the main file last.
  local bak
  bak=$(mktemp -d "$R/etc/.sudoers-ko-bak.XXXXXX")
  cp -a "$R/etc/sudoers" "$bak/sudoers" 2>/dev/null || true
  for name in $KO_SUDO_MANAGED_D; do
    cp -a "$R/etc/sudoers.d/$name" "$bak/$name" 2>/dev/null || true
    mv -f "$R/etc/sudoers.d/.$name.ko-new" "$R/etc/sudoers.d/$name"
  done
  mv -f "$R/etc/.sudoers.ko-new" "$R/etc/sudoers"

  if ! ${VISUDO-visudo} -cqf "$R/etc/sudoers" >/dev/null; then
    echo "ko-sudo: installed tree fails visudo -c; restoring the previous files" >&2
    [ -e "$bak/sudoers" ] && cp -a "$bak/sudoers" "$R/etc/sudoers"
    for name in $KO_SUDO_MANAGED_D; do
      if [ -e "$bak/$name" ]; then cp -a "$bak/$name" "$R/etc/sudoers.d/$name"; else rm -f "$R/etc/sudoers.d/$name"; fi
    done
    rm -rf "$bak"
    return 1
  fi
  rm -rf "$bak"
}

# ko_sudo_audit_host <user>: the standing deploy check. Fails if sudo would
# grant root without authentication anywhere, or if <user> is a nix
# trusted-user again (root over the store; the grant was removed from
# nix-conf/ for every host). Raw-disk group membership is ./raw-disk.sh's job,
# which ./deploy runs before it ever asks for root.
ko_sudo_audit_host() {
  local user=$1 R bad=0 files=()
  R=$(_ko_root)
  files=("$R/etc/sudoers")
  local f
  for f in "$R/etc/sudoers.d"/*; do [ -f "$f" ] && files+=("$f"); done
  if ! sudoers_no_blanket "${files[@]}"; then
    echo "ko-sudo: AUDIT FAILED: a sudoers file grants root without authentication (above)." >&2
    bad=1
  fi
  if grep -Eq '^[[:space:]]*(extra-)?trusted-users[[:space:]]*=.*([[:space:]]|=)('"$user"'|@wheel|\*)([[:space:]]|$)' \
       "$R/etc/nix/nix.custom.conf" "$R/etc/nix/nix.conf" 2>/dev/null; then
    echo "ko-sudo: AUDIT FAILED: $user is a nix trusted-user (root-equivalent via the daemon)." >&2
    bad=1
  fi
  return "$bad"
}
