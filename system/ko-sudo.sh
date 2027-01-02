# shellcheck shell=bash
# Phone-approved sudo on fujiwara: the install half of ./deploy. Sourced for its
# functions; does nothing on its own. Runbook: ../docs/phone-approved-sudo.md.
#
# Seams, for ../tests/ko-sudo.sh (which never runs as root and never touches
# /etc): every path is under KO_SUDO_ROOT (empty = the real /), and visudo,
# install and the helper binary are ${VISUDO-visudo}, ${INSTALL-install} and an
# argument. ./deploy runs these in its root phase, so there is no sudo in here.
#
# Order is the lockout argument, so it is spelled out (./deploy, fujiwara):
#   0. ko_sudo_ensure_request_secret  generated as root on the host; never in
#                          sops (agents can decrypt sops).
#   1. ko_sudo_pinned_copy the user-built helper is used only if its sha256
#                          matches the pin in the root-fetched snapshot.
#   2. ko_sudo_preflight + ko_sudo_selftest  refuse to change anything unless
#                          the password fallback (local account and PAM modules) and
#                          the phone path (secret accepted by secguard, pinned
#                          public key, KonMori device-approval keys) are in place.
#   3. ko_sudo_install_helper + `ko-sudo-approve check`.
#   4. ko_sudo_install_pam  -- while the old NOPASSWD line still exists.
#   5. ko_sudo_install_sudoers -- each file `visudo -cf`'d before it moves,
#                          the whole tree `visudo -c`'d after, rolled back on
#                          failure.
#   6. ko_sudo_install_lockdown  polkit (root-only admin, no NetworkManager
#                          for sauyon) and the rfkill udev rule.
#   7. ko_sudo_audit_host  fails deploy on any NOPASSWD/SETENV/exempt/timestamp
#                          regression, a nix trusted-user, a missing polkit
#                          rule, a usable root password, or weak/missing
#                          konmori-approval-keys permissions/config.

KO_SUDO_MANAGED_D="10-wheel 20-ko-sudo 30-ko-nopasswd"

_ko_root() { printf '%s' "${KO_SUDO_ROOT-}"; }

# _ko_konmori_keys_json_ok <file>: strict schema check matching kube
# hostsudo.ParseDeviceApprovalPolicy / konmoriapprove.ParseKeys.
_ko_konmori_keys_json_ok() {
  local f=$1
  [ -s "$f" ] || return 1
  ${JQ-jq} -e '
    type == "object" and (keys == ["keys"]) and
    (.keys | type == "array" and length > 0) and
    (([.keys[].id] | length) == ([.keys[].id] | unique | length)) and
    (.keys | all(
      type == "object" and
      ((keys - ["id", "alg", "spki", "pq_spki"]) | length == 0) and
      (.id | type == "string" and length > 0) and
      (.spki | type == "string" and length > 0) and
      (
        ((.alg == "ecdsa-p256-sha256" or .alg == "ml-dsa-65") and (has("pq_spki") | not)) or
        (.alg == "ecdsa-p256-sha256+ml-dsa-65" and (.pq_spki | type == "string" and length > 0))
      )
    ))
  ' "$f" >/dev/null 2>&1
}

# _ko_konmori_config_ok <config.json>: verify device-approval enforcement is
# enabled, required, and pinned to the root-only keys path and https origin.
_ko_konmori_config_ok() {
  local f=$1
  [ -s "$f" ] || return 1
  ${JQ-jq} -e '
    type == "object" and
    .konmori_approval_enabled == true and
    .konmori_approval_require == true and
    .konmori_approval_keys_file == "/etc/ko-sudo/konmori-approval-keys.json" and
    (.konmori_approval_origin | type == "string" and startswith("https://") and (endswith("/") | not) and length > 8)
  ' "$f" >/dev/null 2>&1
}

# ko_sudo_preflight <srcdir> <helper-binary> <user>: 0 if phone mode may be
# switched on. Prints every unmet requirement, not just the first.
ko_sudo_preflight() {
  local src=$1 bin=$2 user=$3 R ok=0
  R=$(_ko_root)
  if [ ! -s "$src/host-sudo-pub.b64" ]; then
    echo "ko-sudo: no $src/host-sudo-pub.b64 -- run 'ko-sudo-approve keygen' (runbook step 1) and commit the public key." >&2
    ok=1
  fi
  if [ ! -s "$src/konmori-approval-keys.json" ] || [ -L "$src/konmori-approval-keys.json" ]; then
    echo "ko-sudo: no $src/konmori-approval-keys.json -- commit the enrolled phone biometric public key(s) before enabling device approval." >&2
    ok=1
  elif ! _ko_konmori_keys_json_ok "$src/konmori-approval-keys.json"; then
    echo "ko-sudo: $src/konmori-approval-keys.json failed schema validation (expected {\"keys\": [{\"id\",\"alg\",\"spki\"}]})." >&2
    ok=1
  fi
  if ! _ko_konmori_config_ok "$src/config.json"; then
    echo "ko-sudo: $src/config.json must enable and require KonMori device approval pinned to /etc/ko-sudo/konmori-approval-keys.json." >&2
    ok=1
  fi
  if [ ! -x "$bin" ]; then
    echo "ko-sudo: helper binary $bin is missing" >&2
    ok=1
  fi
  if [ ! -s "$R/etc/ko-sudo/request-secret" ]; then
    echo "ko-sudo: $R/etc/ko-sudo/request-secret missing (deploy generates it; see runbook step 5)." >&2
    ok=1
  fi
  local module
  for module in pam_unix.so pam_faillock.so; do
    if [ ! -f "$R/usr/lib/security/$module" ] && [ ! -f "$R/usr/lib64/security/$module" ]; then
      echo "ko-sudo: missing $module for password fallback" >&2
      ok=1
    fi
  done
  if ! awk -F: -v user="$user" '$1 == user && $2 ~ /^[^!*]/ { found=1 } END { exit !found }' "$R/etc/shadow"; then
    echo "ko-sudo: $user needs a nonempty, unlocked local password for outage fallback" >&2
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

# ko_sudo_install_helper <srcdir> <binary>: binary, config, device-approval keys, dirs.
ko_sudo_install_helper() {
  local src=$1 bin=$2 R
  R=$(_ko_root)
  if [ -L "$R/etc/ko-sudo" ] || [ -L "$R/usr/local/libexec" ]; then
    echo "ko-sudo: $R/etc/ko-sudo and $R/usr/local/libexec must not be symlinks" >&2
    return 1
  fi
  if [ -L "$src/konmori-approval-keys.json" ] || ! _ko_konmori_keys_json_ok "$src/konmori-approval-keys.json"; then
    echo "ko-sudo: invalid or symlinked $src/konmori-approval-keys.json" >&2
    return 1
  fi
  ${INSTALL-install} -d -m 0755 -o root -g root "$R/etc/ko-sudo" "$R/usr/local/libexec"
  # Tighten an existing /etc/ko-sudo directory: ko-sudo-approve ownerOK refuses
  # any group/other write bits on the parent of config.json and keys.
  chown root:root "$R/etc/ko-sudo" && chmod 0755 "$R/etc/ko-sudo"
  # Stage the pinned KonMori phone approval keys atomically as a root-only
  # regular file (exact mode 0400, root:root) before config.json points at it.
  ${INSTALL-install} -m 0400 -o root -g root "$src/konmori-approval-keys.json" \
    "$R/etc/ko-sudo/konmori-approval-keys.json.ko-new" || return 1
  mv -f "$R/etc/ko-sudo/konmori-approval-keys.json.ko-new" \
    "$R/etc/ko-sudo/konmori-approval-keys.json" || return 1
  ko_sudo_render_config "$src" > "$R/etc/ko-sudo/config.json.ko-new.tmp" || return 1
  ${INSTALL-install} -m 0644 -o root -g root "$R/etc/ko-sudo/config.json.ko-new.tmp" \
    "$R/etc/ko-sudo/config.json.ko-new" || { rm -f "$R/etc/ko-sudo/config.json.ko-new.tmp"; return 1; }
  rm -f "$R/etc/ko-sudo/config.json.ko-new.tmp"
  mv -f "$R/etc/ko-sudo/config.json.ko-new" "$R/etc/ko-sudo/config.json" || return 1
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
  # Run inside a subshell so an isolated EXIT/signal trap cleans up $bak even
  # on early abort or SIGINT without touching the caller's EXIT trap.
  (
    bak=$(mktemp -d "$R/etc/.sudoers-ko-bak.XXXXXX") || exit 1
    trap 'rm -rf -- "$bak"' EXIT
    trap 'exit 130' INT
    trap 'exit 143' TERM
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
      exit 1
    fi
  ) || return 1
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
  if ! SUDOERS_INCLUDEDIR="$R/etc/sudoers.d" sudoers_host_policy_ok "${files[@]}"; then
    echo "ko-sudo: AUDIT FAILED: sudoers grants root (or env injection) without a per-command authentication (above)." >&2
    bad=1
  fi
  if grep -Eq '^[[:space:]]*(extra-)?trusted-users[[:space:]]*=.*([[:space:]]|=)('"$user"'|@wheel|\*)([[:space:]]|$)' \
       "$R/etc/nix/nix.custom.conf" "$R/etc/nix/nix.conf" 2>/dev/null; then
    echo "ko-sudo: AUDIT FAILED: $user is a nix trusted-user (root-equivalent via the daemon)." >&2
    bad=1
  fi
  # polkit: root is the only admin, and root's password is unusable, so
  # pkexec/run0/systemd-run/systemctl cannot be answered with sauyon's
  # password or fingerprint. Also covers `su`.
  local rule
  for rule in 10-ko-admin-root-only.rules 11-ko-no-network-control.rules 12-ko-no-sysupdate.rules; do
    if [ ! -f "$R/etc/polkit-1/rules.d/$rule" ]; then
      echo "ko-sudo: AUDIT FAILED: /etc/polkit-1/rules.d/$rule missing (polkit admin / network / sysupdate control still open to $user)." >&2
      bad=1
    fi
  done
  local rootpw
  rootpw=$(awk -F: '$1 == "root" { print $2 }' "$R/etc/shadow" 2>/dev/null)
  case $rootpw in
    '!'* | '*'*) ;;
    *) echo "ko-sudo: AUDIT FAILED: root has a usable (or empty) password; lock it: passwd -l root" >&2; bad=1 ;;
  esac
  # KonMori device-approval verification: /etc/ko-sudo must be root:root and
  # non-group/world-writable; config.json must enable & require device approval;
  # konmori-approval-keys.json must be a regular root:root file with EXACT mode
  # 0400 or 0600 (zero execute/group/other/special bits) and valid key schema.
  local kdir="$R/etc/ko-sudo" kcfg="$R/etc/ko-sudo/config.json" kkeys="$R/etc/ko-sudo/konmori-approval-keys.json"
  if [ ! -d "$kdir" ] || [ -L "$kdir" ]; then
    echo "ko-sudo: AUDIT FAILED: $kdir must be a real directory (not a symlink)." >&2
    bad=1
  else
    local dir_ug dir_mode
    dir_ug=$(stat -c '%u:%g' -- "$kdir" 2>/dev/null)
    dir_mode=$(stat -c '%a' -- "$kdir" 2>/dev/null)
    if [ "$dir_ug" != "0:0" ] || [ $(( 0$dir_mode & 0022 )) -ne 0 ]; then
      echo "ko-sudo: AUDIT FAILED: $kdir must be root:root and not group/world writable (got $dir_ug mode $dir_mode)." >&2
      bad=1
    fi
  fi
  if [ ! -f "$kcfg" ] || [ -L "$kcfg" ]; then
    echo "ko-sudo: AUDIT FAILED: $kcfg missing or is a symlink." >&2
    bad=1
  else
    local cfg_ug cfg_mode
    cfg_ug=$(stat -c '%u:%g' -- "$kcfg" 2>/dev/null)
    cfg_mode=$(stat -c '%a' -- "$kcfg" 2>/dev/null)
    if [ "$cfg_ug" != "0:0" ] || [ $(( 0$cfg_mode & 0022 )) -ne 0 ]; then
      echo "ko-sudo: AUDIT FAILED: $kcfg must be root:root and not group/world writable (got $cfg_ug mode $cfg_mode)." >&2
      bad=1
    elif ! _ko_konmori_config_ok "$kcfg"; then
      echo "ko-sudo: AUDIT FAILED: $kcfg does not enable and require KonMori device approval." >&2
      bad=1
    fi
  fi
  if [ ! -f "$kkeys" ] || [ -L "$kkeys" ]; then
    echo "ko-sudo: AUDIT FAILED: $kkeys missing or is a symlink." >&2
    bad=1
  else
    local key_ug key_mode
    key_ug=$(stat -c '%u:%g' -- "$kkeys" 2>/dev/null)
    key_mode=$(stat -c '%a' -- "$kkeys" 2>/dev/null)
    case "$key_ug $key_mode" in
      '0:0 400' | '0:0 600')
        if ! _ko_konmori_keys_json_ok "$kkeys"; then
          echo "ko-sudo: AUDIT FAILED: $kkeys failed schema validation." >&2
          bad=1
        fi
        ;;
      *)
        echo "ko-sudo: AUDIT FAILED: $kkeys must be root:root with exact mode 0400 or 0600 (got $key_ug mode $key_mode)." >&2
        bad=1
        ;;
    esac
  fi
  return "$bad"
}

# ko_sudo_ensure_request_secret: generate /etc/ko-sudo/request-secret as root
# if absent. Never printed; the runbook copies it to Railway over SSH.
ko_sudo_ensure_request_secret() {
  local R f
  R=$(_ko_root)
  f="$R/etc/ko-sudo/request-secret"
  [ -s "$f" ] && return 0
  ( umask 077; od -An -tx1 -N32 /dev/urandom | tr -d ' \n' > "$f.ko-new" ) || return 1
  chmod 0600 "$f.ko-new"
  mv -f "$f.ko-new" "$f"
  echo "ko-sudo: generated $f; copy it to Railway (runbook step 2) before phone sudo can work." >&2
}

# ko_sudo_pinned_copy <srcdir> <binary>: copy the user-built helper into a
# root-owned temp file and print its path, only if its sha256 equals
# <srcdir>/ko-sudo-approve.sha256 (from the root-fetched snapshot).
ko_sudo_pinned_copy() {
  local src=$1 bin=$2 want
  want=$(tr -d ' \n' < "$src/ko-sudo-approve.sha256" 2>/dev/null)
  case $want in
    [0-9a-f]*) [ ${#want} = 64 ] || { echo "ko-sudo: bad pin in $src/ko-sudo-approve.sha256" >&2; return 1; } ;;
    *) echo "ko-sudo: no pin in $src/ko-sudo-approve.sha256" >&2; return 1 ;;
  esac
  (
    tmp=$(mktemp "${TMPDIR:-/tmp}/ko-sudo-approve.XXXXXX") || exit 1
    keep=0
    cleanup_pinned() { [ "$keep" = 1 ] || rm -f -- "$tmp"; }
    trap cleanup_pinned EXIT
    trap 'exit 130' INT
    trap 'exit 143' TERM
    cp -- "$bin" "$tmp" || exit 1
    got=$(sha256sum < "$tmp" | cut -d' ' -f1)
    if [ "$got" != "$want" ]; then
      echo "ko-sudo: helper binary sha256 $got does not match the pin $want; refusing it." >&2
      exit 1
    fi
    chmod 0755 "$tmp" || exit 1
    keep=1
    printf '%s\n' "$tmp"
  )
}

# ko_sudo_selftest <srcdir>: one authenticated call to secguard with the
# request secret before anything is switched. 404 for an unknown session id
# means the secret is accepted; 401 means Railway has a different (or no)
# secret, which would make every sudo fail outright. ${CURL-curl} seam; the
# secret goes in a header file, never on argv.
ko_sudo_selftest() {
  local src=$1 R url
  R=$(_ko_root)
  url=$(sed -n 's/^ *"secguard_url": *"\([^"]*\)".*/\1/p' "$src/config.json")
  (
    hdr=$(mktemp) || exit 1
    trap 'rm -f -- "$hdr"' EXIT
    trap 'exit 130' INT
    trap 'exit 143' TERM
    ( umask 077; printf 'Authorization: Bearer %s\n' "$(cat "$R/etc/ko-sudo/request-secret")" > "$hdr" ) || exit 1
    code=$(${CURL-curl} -sS -o /dev/null -w '%{http_code}' --max-time 15 -H @"$hdr" \
      "$url/v1/auth/status/auth_000000000000000000000000" 2>/dev/null) || code=000
    case $code in
      404) exit 0 ;;
      401) echo "ko-sudo: secguard rejects /etc/ko-sudo/request-secret (401): copy it to Railway first (runbook step 2)." >&2 ;;
      *) echo "ko-sudo: secguard self-test failed (HTTP $code); not switching sudo while it cannot be reached." >&2 ;;
    esac
    exit 1
  )
}

# ko_sudo_install_lockdown <srcdir>: polkit rules (root-only admin, no
# NetworkManager control for agents) and the rfkill udev rule.
ko_sudo_install_lockdown() {
  local src=$1 R f
  R=$(_ko_root)
  # Create only if missing: Arch ships rules.d as root:polkitd 0750, and
  # polkitd must keep reading it.
  [ -d "$R/etc/polkit-1/rules.d" ] || ${INSTALL-install} -d -m 0750 -o root -g root "$R/etc/polkit-1/rules.d"
  [ -d "$R/etc/udev/rules.d" ] || ${INSTALL-install} -d -m 0755 -o root -g root "$R/etc/udev/rules.d"
  for f in "$src"/polkit/*.rules; do
    ${INSTALL-install} -m 0644 -o root -g root "$f" "$R/etc/polkit-1/rules.d/${f##*/}"
  done
  for f in "$src"/udev/*.rules; do
    ${INSTALL-install} -m 0644 -o root -g root "$f" "$R/etc/udev/rules.d/${f##*/}"
  done
}
