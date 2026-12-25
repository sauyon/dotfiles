#!/usr/bin/env bash
# Cases for fujiwara's dedicated Clearlake NixOS worker VM (`keine`) host setup:
#
#   system/hosts/fujiwara/etc/sysusers.d/ko-vm-qemu.conf
#   system/hosts/fujiwara/etc/tmpfiles.d/ko-vm-keine.conf
#   system/hosts/fujiwara/etc/modules-load.d/ko-vm-keine.conf
#   system/hosts/fujiwara/usr/local/lib/systemd/system/ko-vm-keine.service
#   system/hosts/fujiwara/libexec/ko-vm-keine
#   system/deploy (fujiwara-only host-gate block)
#
# Nothing here touches /etc, /var/lib/machines, systemd, or needs root.
#
#   ./tests/fujiwara-vm-keine.sh
set -uo pipefail

cd "$(dirname "$0")/.." || { echo "FAIL: could not cd to repo root" >&2; exit 1; }

SYSUSERS=./system/hosts/fujiwara/etc/sysusers.d/ko-vm-qemu.conf
TMPFILES=./system/hosts/fujiwara/etc/tmpfiles.d/ko-vm-keine.conf
MODULES=./system/hosts/fujiwara/etc/modules-load.d/ko-vm-keine.conf
UNIT=./system/hosts/fujiwara/usr/local/lib/systemd/system/ko-vm-keine.service
LAUNCHER=./system/hosts/fujiwara/libexec/ko-vm-keine
DEPLOY=./system/deploy

fails=0
n=0

die() {
  printf 'FAIL setup - %s\n' "$1" >&2
  exit 1
}

tmp_dir=$(mktemp -d) || die "mktemp -d failed"
trap 'rm -rf "$tmp_dir"' EXIT

report() { # report <name> <ok|no> [detail]
  n=$((n + 1))
  if [ "$2" = ok ]; then
    printf 'ok %d - %s\n' "$n" "$1"
  else
    printf 'FAIL %d - %s\n      %s\n' "$n" "$1" "${3:-failed}"
    fails=$((fails + 1))
  fi
}

# ── 1. File presence and strict fujiwara-only host-scoping ───────────────────
for f in "$SYSUSERS" "$TMPFILES" "$MODULES" "$UNIT" "$LAUNCHER"; do
  if [ -r "$f" ]; then
    report "host-scoped file exists: $f" ok
  else
    report "host-scoped file exists: $f" no "missing or unreadable"
  fi
done

if [ -x "$LAUNCHER" ]; then
  report "launcher script is executable" ok
else
  report "launcher script is executable" no "$LAUNCHER lacks +x"
fi

shared_leaks=""
for rel in \
  system/etc/sysusers.d/ko-vm-qemu.conf \
  system/etc/tmpfiles.d/ko-vm-keine.conf \
  system/etc/modules-load.d/ko-vm-keine.conf \
  system/etc/systemd/system/ko-vm-keine.service; do
  [ -e "$rel" ] && shared_leaks="${shared_leaks:+$shared_leaks, }$rel"
done
if [ -z "$shared_leaks" ]; then
  report "keine VM files do not leak into shared system/etc/" ok
else
  report "keine VM files do not leak into shared system/etc/" no "found: $shared_leaks"
fi

# ── 2. Declarative sysusers, tmpfiles, modules-load, and systemd unit checks ─
if grep -Fqx 'u! qemu - "QEMU unprivileged VM user" /var/empty /usr/bin/nologin' "$SYSUSERS" \
  && grep -Fqx 'm qemu kvm' "$SYSUSERS" \
  && ! grep -v '^[[:space:]]*#' "$SYSUSERS" | grep -Eq '\b(sauyon|libvirt|wheel|disk)\b'; then
  report "sysusers creates locked nologin qemu user with kvm supplemental group ONLY" ok
else
  report "sysusers creates locked nologin qemu user with kvm supplemental group ONLY" no "unexpected content in $SYSUSERS"
fi

if grep -Fqx 'd /var/lib/machines/keine 0700 root root -' "$TMPFILES" \
  && grep -Fqx 'h /var/lib/machines/keine - - - - +C' "$TMPFILES"; then
  report "tmpfiles creates 0700 root:root /var/lib/machines/keine with Btrfs NOCOW (+C)" ok
else
  report "tmpfiles creates 0700 root:root /var/lib/machines/keine with Btrfs NOCOW (+C)" no "unexpected content in $TMPFILES"
fi

if grep -Fqx 'macvtap' "$MODULES"; then
  report "modules-load.d pre-loads macvtap" ok
else
  report "modules-load.d pre-loads macvtap" no "missing macvtap in $MODULES"
fi

missing_unit=""
for line in \
  "ConditionPathExists=/var/lib/machines/keine/keine.qcow2" \
  "ConditionPathExists=!/run/ko-panic-host.lockdown" \
  "ExecStart=/usr/local/libexec/ko-vm-keine start" \
  "ExecStop=/usr/local/libexec/ko-vm-keine shutdown" \
  "ExecStopPost=/usr/local/libexec/ko-vm-keine stop" \
  "KillMode=mixed" \
  "KillSignal=SIGTERM" \
  "TimeoutStopSec=30" \
  "Restart=no" \
  "UMask=0077" \
  "NoNewPrivileges=yes" \
  "PrivateTmp=yes" \
  "ProtectHome=yes" \
  "ProtectSystem=strict" \
  "ReadWritePaths=/var/lib/machines/keine" \
  "ProtectKernelModules=yes" \
  "ProtectKernelTunables=yes" \
  "ProtectKernelLogs=yes" \
  "ProtectControlGroups=yes" \
  "LockPersonality=yes" \
  "RestrictNamespaces=yes" \
  "RestrictSUIDSGID=yes" \
  "CapabilityBoundingSet=CAP_NET_ADMIN CAP_SETUID CAP_SETGID CAP_SETPCAP" \
  "RestrictAddressFamilies=AF_UNIX AF_NETLINK" \
  "DevicePolicy=closed" \
  "DeviceAllow=/dev/kvm rw" \
  "DeviceAllow=char-macvtap rw"; do
  grep -Fqx "$line" "$UNIT" || missing_unit="${missing_unit:+$missing_unit; }$line"
done
if [ -z "$missing_unit" ]; then
  report "ko-vm-keine.service enforces all required lifecycle and systemd hardening directives" ok
else
  report "ko-vm-keine.service enforces all required lifecycle and systemd hardening directives" no "missing: $missing_unit"
fi

if ! grep -hv '^[[:space:]]*#' "$UNIT" "$LAUNCHER" | grep -Eq '(/home/sauyon|\.nix-profile|wlp192s0)'; then
  report "unit and launcher never reference /home/sauyon, .nix-profile, or wlp192s0" ok
else
  report "unit and launcher never reference /home/sauyon, .nix-profile, or wlp192s0" no "forbidden path/interface reference found"
fi

if [ "$(uname -s)" = Linux ] && command -v systemd-tmpfiles >/dev/null 2>&1; then
  tf_root="$tmp_dir/tf-root"
  mkdir -p "$tf_root/var/lib/machines" || die "mkdir tf_root failed"
  # Validate config syntax and directory creation; strip owner/group (`root root` -> `- -`)
  # because unprivileged tests cannot chown to root.
  tf_conf="$tmp_dir/ko-vm-keine-test.conf"
  sed 's/0700 root root/0700 - -/' "$TMPFILES" > "$tf_conf" || die "sed tmpfiles failed"
  if tf_out=$(systemd-tmpfiles --root="$tf_root" --create "$tf_conf" 2>&1) \
    && [ -d "$tf_root/var/lib/machines/keine" ] \
    && [ "$(stat -c '%a' -- "$tf_root/var/lib/machines/keine")" = "700" ]; then
    report "systemd-tmpfiles creates /var/lib/machines/keine with mode 0700" ok
  else
    report "systemd-tmpfiles creates /var/lib/machines/keine with mode 0700" no "${tf_out:-mode mismatch}"
  fi
fi

if [ "$(uname -s)" = Linux ] && command -v systemctl >/dev/null 2>&1; then
  sd_root="$tmp_dir/sd-root"
  mkdir -p "$sd_root/usr/local/lib/systemd/system" "$sd_root/run/systemd/system" "$sd_root/etc/systemd/system" || die "mkdir sd_root failed"
  cp "$UNIT" "$sd_root/usr/local/lib/systemd/system/ko-vm-keine.service" || die "cp unit failed"
  systemctl --root="$sd_root" mask --runtime ko-vm-keine.service >/dev/null 2>&1 || true
  sd_state=$(systemctl --root="$sd_root" is-enabled ko-vm-keine.service 2>/dev/null || true)
  if [ "$sd_state" = "masked-runtime" ]; then
    report "real systemctl --root confirms /usr/local/lib/systemd/system/ko-vm-keine.service masks to masked-runtime" ok
  else
    report "real systemctl --root confirms /usr/local/lib/systemd/system/ko-vm-keine.service masks to masked-runtime" no "got: ${sd_state:-<empty>}"
  fi
  cp "$UNIT" "$sd_root/etc/systemd/system/ko-vm-keine.service" || die "cp shadow unit failed"
  sd_shadow=$(systemctl --root="$sd_root" is-enabled ko-vm-keine.service 2>/dev/null || true)
  if [ "$sd_shadow" != "masked-runtime" ] && [ "$sd_shadow" != "masked" ]; then
    report "real systemctl --root confirms /etc/systemd/system would shadow runtime mask ($sd_shadow)" ok
  else
    report "real systemctl --root confirms /etc/systemd/system would shadow runtime mask ($sd_shadow)" no "unexpectedly still masked"
  fi
fi

# ── 3. Behavioral host-gate tests on extracted system/deploy block ───────────
deploy_block="$tmp_dir/fujiwara-vm-deploy-block.sh"
awk '
  /^# ── fujiwara Clearlake worker VM \(keine\):/ { in_blk = 1 }
  in_blk { print }
  in_blk && /^esac$/ { exit }
' "$DEPLOY" > "$deploy_block" || die "failed to extract fujiwara VM deploy block"

if [ -s "$deploy_block" ] && bash -n "$deploy_block" 2>/dev/null; then
  report "extracted fujiwara VM block from system/deploy parses cleanly" ok
else
  report "extracted fujiwara VM block from system/deploy parses cleanly" no "empty or invalid syntax"
fi

vm_line=$(grep -n '^# ── fujiwara Clearlake worker VM (keine):' "$DEPLOY" | head -n1 | cut -d: -f1)
reload_line=$(grep -n '^sudo systemctl daemon-reload$' "$DEPLOY" | head -n1 | cut -d: -f1)
if [ -n "$vm_line" ] && [ -n "$reload_line" ] && [ "$vm_line" -lt "$reload_line" ]; then
  report "system/deploy installs ko-vm-keine.service before systemctl daemon-reload" ok
else
  report "system/deploy installs ko-vm-keine.service before systemctl daemon-reload" no "vm_line=${vm_line:-none}, reload_line=${reload_line:-none}"
fi

if grep -Eq 'systemctl[[:space:]]+(enable|start|restart)[[:space:]].*ko-vm-keine' "$DEPLOY"; then
  report "system/deploy never enables or starts ko-vm-keine.service" no "found enable/start in $DEPLOY"
else
  report "system/deploy never enables or starts ko-vm-keine.service" ok
fi

if grep -Eq 'gpasswd[[:space:]]+-a.*\b(qemu|kvm|libvirt)\b' "$DEPLOY"; then
  report "system/deploy never adds any user to qemu, kvm, or libvirt" no "found forbidden gpasswd in $DEPLOY"
else
  report "system/deploy never adds any user to qemu, kvm, or libvirt" ok
fi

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
  die "isolated child PATH check failed"
fi

for h in shiori utsuho chiyari kyuusaku mari; do
  sudo_log="$tmp_dir/sudo-${h}.log"
  : > "$sudo_log" || die "failed to init $sudo_log"
  if (
    cd system || exit 1
    [ "$(PATH="$isolated_bin" command -v sudo)" = "$isolated_bin/sudo" ] || exit 99
    "$isolated_bin/env" -i host="$h" SUDO_LOG="$sudo_log" PATH="$isolated_bin" \
      "$isolated_bin/bash" -euo pipefail "$deploy_block"
  ) && [ ! -s "$sudo_log" ]; then
    report "negative host-gate: $h executes zero keine VM sudo commands" ok
  else
    report "negative host-gate: $h executes zero keine VM sudo commands" no "logged: $(cat "$sudo_log" 2>/dev/null || true)"
  fi
done

sudo_log="$tmp_dir/sudo-fujiwara.log"
: > "$sudo_log" || die "failed to init $sudo_log"
if (
  cd system || exit 1
  [ "$(PATH="$isolated_bin" command -v sudo)" = "$isolated_bin/sudo" ] || exit 99
  "$isolated_bin/env" -i host="fujiwara" SUDO_LOG="$sudo_log" PATH="$isolated_bin" \
    "$isolated_bin/bash" -euo pipefail "$deploy_block"
); then
  report "positive host-gate: fujiwara VM deploy block exits 0" ok
else
  report "positive host-gate: fujiwara VM deploy block exits 0" no "non-zero exit"
fi

expected_sudo=(
  "install -Dvm644 hosts/fujiwara/etc/sysusers.d/ko-vm-qemu.conf /etc/sysusers.d/ko-vm-qemu.conf"
  "systemd-sysusers /etc/sysusers.d/ko-vm-qemu.conf"
  "install -Dvm644 hosts/fujiwara/etc/tmpfiles.d/ko-vm-keine.conf /etc/tmpfiles.d/ko-vm-keine.conf"
  "systemd-tmpfiles --create /etc/tmpfiles.d/ko-vm-keine.conf"
  "install -Dvm644 hosts/fujiwara/etc/modules-load.d/ko-vm-keine.conf /etc/modules-load.d/ko-vm-keine.conf"
  "install -Dvm755 -o root -g root hosts/fujiwara/libexec/ko-vm-keine /usr/local/libexec/ko-vm-keine"
  "install -d -m 0755 -o root -g root /usr/local/lib/systemd/system"
  "install -Dvm644 -o root -g root hosts/fujiwara/usr/local/lib/systemd/system/ko-vm-keine.service /usr/local/lib/systemd/system/ko-vm-keine.service"
)
if [ ! -d /sys/module/macvtap ]; then
  expected_sudo+=("modprobe macvtap")
fi
missing_sudo=""
for cmd in "${expected_sudo[@]}"; do
  grep -Fqx "$cmd" "$sudo_log" || missing_sudo="${missing_sudo:+$missing_sudo; }$cmd"
done
if [ -z "$missing_sudo" ]; then
  report "positive host-gate: fujiwara executes all expected VM installs and setup steps" ok
else
  report "positive host-gate: fujiwara executes all expected VM installs and setup steps" no "missing: $missing_sudo"
fi

# Verify deploy migration guard removes legacy regular /etc/systemd/system unit
# without ever removing a /dev/null mask symlink.
if grep -Fq 'if [ -f /etc/systemd/system/ko-vm-keine.service ] && [ ! -L /etc/systemd/system/ko-vm-keine.service ]; then' "$deploy_block" \
  && grep -Fq 'sudo rm -f /etc/systemd/system/ko-vm-keine.service' "$deploy_block"; then
  report "system/deploy migrates legacy regular /etc/systemd/system unit while preserving mask symlinks" ok
else
  report "system/deploy migrates legacy regular /etc/systemd/system unit while preserving mask symlinks" no "missing migration guard"
fi

# ── 4. Source ko-vm-keine for behavioral unit tests ──────────────────────────
# shellcheck source=../system/hosts/fujiwara/libexec/ko-vm-keine
. "$LAUNCHER" || die "could not source $LAUNCHER"

# ── 5. Away-from-home & wired-LAN guard (ko_vm_check_network) ────────────────
stub_bin="$tmp_dir/stub-bin"
mkdir -p "$stub_bin" || die "mkdir stub_bin failed"

cat > "$stub_bin/ip" <<'EOF' || die "write stub ip failed"
#!/usr/bin/env bash
if [ -n "${STUB_IP_LOG:-}" ]; then
  printf '%s\n' "$*" >> "$STUB_IP_LOG"
fi
case "$*" in
  "-4 -o addr show dev "*" scope global")
    printf '%s\n' "${STUB_IP_ADDR:-}"
    exit "${STUB_IP_ADDR_RC:-0}"
    ;;
  "-4 route show default")
    printf '%s\n' "${STUB_IP_ROUTE:-}"
    exit "${STUB_IP_ROUTE_RC:-0}"
    ;;
  "link show dev "*)
    dev=${*: -1}
    if [ "${STUB_IP_SHOW_ERR:-0}" = "1" ]; then
      echo "RTNETLINK answers: Operation not permitted" >&2
      exit 2
    fi
    if [ -e "$STUB_LINK_DIR/$dev" ]; then
      exit 0
    fi
    printf 'Device "%s" does not exist.\n' "$dev" >&2
    exit 1
    ;;
  "link add link "*)
    # link add link <parent> name <name> address <mac> type macvtap mode bridge
    name=$6
    : > "$STUB_LINK_DIR/$name"
    mkdir -p "$STUB_SYSFS_NET/$name"
    printf '%s\n' "${STUB_IFINDEX:-42}" > "$STUB_SYSFS_NET/$name/ifindex"
    : > "$STUB_DEV_DIR/tap${STUB_IFINDEX:-42}"
    exit 0
    ;;
  "link set dev "*" up")
    exit 0
    ;;
  "link del dev "*)
    dev=${*: -1}
    if [ "${STUB_IP_DEL_ERR:-0}" = "1" ]; then
      echo "RTNETLINK answers: Operation not permitted" >&2
      exit 2
    fi
    if [ "${STUB_MACVTAP_STICKY:-0}" = "1" ]; then
      exit 0
    fi
    if [ -e "$STUB_LINK_DIR/$dev" ]; then
      rm -f "$STUB_LINK_DIR/$dev"
      exit 0
    fi
    printf 'Cannot find device "%s"\n' "$dev" >&2
    exit 1
    ;;
  *)
    echo "unexpected ip invocation: $*" >&2
    exit 2
    ;;
esac
EOF
chmod +x "$stub_bin/ip" || die "chmod stub ip failed"

reset_net_fixture() {
  rm -rf "$tmp_dir/sysfs-net"
  mkdir -p "$tmp_dir/sysfs-net/enp191s0"
  printf '1\n' > "$tmp_dir/sysfs-net/enp191s0/carrier"
  printf 'up\n' > "$tmp_dir/sysfs-net/enp191s0/operstate"
  export STUB_IP_ADDR="2: enp191s0    inet 10.0.7.50/16 brd 10.0.255.255 scope global dynamic noprefixroute enp191s0"
  export STUB_IP_ROUTE="default via 10.0.0.1 dev enp191s0 proto dhcp src 10.0.7.50 metric 100"
  export STUB_IP_ADDR_RC=0
  export STUB_IP_ROUTE_RC=0
}

reset_net_fixture
if ko_vm_check_network "$tmp_dir/sysfs-net" enp191s0 10.0.0.1 "$stub_bin/ip" 2>/dev/null; then
  report "network guard positive: wired enp191s0 on home LAN 10.0.0.0/16 via 10.0.0.1 passes" ok
else
  report "network guard positive: wired enp191s0 on home LAN 10.0.0.0/16 via 10.0.0.1 passes" no "unexpectedly refused"
fi

reset_net_fixture
if ! ko_vm_check_network "$tmp_dir/sysfs-net" wlp192s0 10.0.0.1 "$stub_bin/ip" 2>/dev/null; then
  report "network guard negative: refuses wlp192s0 interface" ok
else
  report "network guard negative: refuses wlp192s0 interface" no "accepted wlp192s0"
fi

reset_net_fixture
rm -rf "$tmp_dir/sysfs-net/enp191s0"
if ! ko_vm_check_network "$tmp_dir/sysfs-net" enp191s0 10.0.0.1 "$stub_bin/ip" 2>/dev/null; then
  report "network guard negative: refuses missing enp191s0" ok
else
  report "network guard negative: refuses missing enp191s0" no "accepted missing enp191s0"
fi

reset_net_fixture
mkdir -p "$tmp_dir/sysfs-net/enp191s0/wireless"
if ! ko_vm_check_network "$tmp_dir/sysfs-net" enp191s0 10.0.0.1 "$stub_bin/ip" 2>/dev/null; then
  report "network guard negative: refuses NIC with wireless sysfs dir" ok
else
  report "network guard negative: refuses NIC with wireless sysfs dir" no "accepted wireless NIC"
fi

reset_net_fixture
mkdir -p "$tmp_dir/sysfs-net/enp191s0/phy80211"
if ! ko_vm_check_network "$tmp_dir/sysfs-net" enp191s0 10.0.0.1 "$stub_bin/ip" 2>/dev/null; then
  report "network guard negative: refuses NIC with phy80211 sysfs dir" ok
else
  report "network guard negative: refuses NIC with phy80211 sysfs dir" no "accepted phy80211 NIC"
fi

reset_net_fixture
printf '0\n' > "$tmp_dir/sysfs-net/enp191s0/carrier"
if ! ko_vm_check_network "$tmp_dir/sysfs-net" enp191s0 10.0.0.1 "$stub_bin/ip" 2>/dev/null; then
  report "network guard negative: refuses carrier down (carrier=0)" ok
else
  report "network guard negative: refuses carrier down (carrier=0)" no "accepted carrier=0"
fi

reset_net_fixture
printf 'down\n' > "$tmp_dir/sysfs-net/enp191s0/operstate"
if ! ko_vm_check_network "$tmp_dir/sysfs-net" enp191s0 10.0.0.1 "$stub_bin/ip" 2>/dev/null; then
  report "network guard negative: refuses operstate=down" ok
else
  report "network guard negative: refuses operstate=down" no "accepted operstate=down"
fi

for bad_cidr in "192.168.1.50/24" "10.1.7.50/16" "10.0.7.50/24" "10.0.999.1/16"; do
  reset_net_fixture
  export STUB_IP_ADDR="2: enp191s0    inet $bad_cidr brd 192.168.1.255 scope global enp191s0"
  if ! ko_vm_check_network "$tmp_dir/sysfs-net" enp191s0 10.0.0.1 "$stub_bin/ip" 2>/dev/null; then
    report "network guard negative: refuses wrong subnet ($bad_cidr)" ok
  else
    report "network guard negative: refuses wrong subnet ($bad_cidr)" no "accepted $bad_cidr"
  fi
done

reset_net_fixture
export STUB_IP_ROUTE="default via 192.168.1.1 dev enp191s0 proto dhcp metric 100"
if ! ko_vm_check_network "$tmp_dir/sysfs-net" enp191s0 10.0.0.1 "$stub_bin/ip" 2>/dev/null; then
  report "network guard negative: refuses non-home default gateway" ok
else
  report "network guard negative: refuses non-home default gateway" no "accepted 192.168.1.1"
fi

reset_net_fixture
export STUB_IP_ROUTE="default via 10.0.0.1 dev wlp192s0 proto dhcp metric 600"
if ! ko_vm_check_network "$tmp_dir/sysfs-net" enp191s0 10.0.0.1 "$stub_bin/ip" 2>/dev/null; then
  report "network guard negative: refuses home gateway on wlp192s0 instead of enp191s0" ok
else
  report "network guard negative: refuses home gateway on wlp192s0 instead of enp191s0" no "accepted wlp192s0 route"
fi

# ── 6. Unprivileged user guard (ko_vm_check_user) ────────────────────────────
cat > "$stub_bin/id" <<'EOF' || die "write stub id failed"
#!/usr/bin/env bash
case "$1" in
  -u)
    [ "${STUB_ID_RC:-0}" = 0 ] || exit "$STUB_ID_RC"
    printf '%s\n' "${STUB_UID:-980}"
    ;;
  -nG)
    [ "${STUB_ID_RC:-0}" = 0 ] || exit "$STUB_ID_RC"
    printf '%s\n' "${STUB_GROUPS:-qemu kvm}"
    ;;
esac
EOF
chmod +x "$stub_bin/id" || die "chmod stub id failed"

STUB_ID_RC=0 STUB_UID=980 STUB_GROUPS="qemu kvm"
export STUB_ID_RC STUB_UID STUB_GROUPS
if ko_vm_check_user qemu kvm "$stub_bin/id" 2>/dev/null; then
  report "user guard positive: non-root qemu in kvm group only passes" ok
else
  report "user guard positive: non-root qemu in kvm group only passes" no "unexpectedly refused"
fi

STUB_UID=0
if ! ko_vm_check_user qemu kvm "$stub_bin/id" 2>/dev/null; then
  report "user guard negative: refuses uid 0" ok
else
  report "user guard negative: refuses uid 0" no "accepted uid 0"
fi

STUB_UID=980 STUB_GROUPS="qemu"
if ! ko_vm_check_user qemu kvm "$stub_bin/id" 2>/dev/null; then
  report "user guard negative: refuses qemu missing kvm group" ok
else
  report "user guard negative: refuses qemu missing kvm group" no "accepted missing kvm"
fi

STUB_GROUPS="qemu kvm wheel"
if ! ko_vm_check_user qemu kvm "$stub_bin/id" 2>/dev/null; then
  report "user guard negative: refuses qemu with extra privileged group (wheel)" ok
else
  report "user guard negative: refuses qemu with extra privileged group (wheel)" no "accepted wheel"
fi

# ── 7. Storage, permissions, NOCOW, and OVMF_VARS init (ko_vm_check_storage) ─
my_uid=$(id -u)
my_gid=$(id -g)
ovmf_dir="$tmp_dir/edk2"
mkdir -p "$ovmf_dir" || die "mkdir ovmf_dir failed"
printf 'OVMF_CODE_FIXTURE\n' > "$ovmf_dir/OVMF_CODE.4m.fd"
printf 'OVMF_VARS_TEMPLATE_FIXTURE\n' > "$ovmf_dir/OVMF_VARS.4m.fd"

stat_real=$(command -v stat) || die "stat not found"
install_real=$(command -v install) || die "install not found"

cat > "$stub_bin/stat-btrfs" <<EOF || die "write stat-btrfs stub failed"
#!${bash_real}
if [ "\${1-}" = "-f" ]; then
  printf 'btrfs\n'
  exit 0
fi
exec "$stat_real" "\$@"
EOF
chmod +x "$stub_bin/stat-btrfs" || die "chmod stat-btrfs failed"

cat > "$stub_bin/lsattr-stub" <<EOF || die "write lsattr stub failed"
#!${bash_real}
printf '%s %s\n' "\${STUB_LSATTR:-}" "\${!#}"
EOF
chmod +x "$stub_bin/lsattr-stub" || die "chmod lsattr-stub failed"

# Write a valid minimal QCOW2 v3 header (magic QFI\xfb, version 3, zero
# backing file, zero external data file feature bit, 104-byte header).
write_qcow2_fixture() { # write_qcow2_fixture <path> [version] [backing_off] [backing_sz] [incompat_bits]
  /usr/bin/python3 -I -c '
import struct, sys
path = sys.argv[1]
ver = int(sys.argv[2])
boff = int(sys.argv[3])
bsz = int(sys.argv[4])
incompat = int(sys.argv[5])
hdr = bytearray(104)
hdr[0:4] = b"QFI\xfb"
struct.pack_into(">IQI", hdr, 4, ver, boff, bsz)
struct.pack_into(">I", hdr, 20, 16)  # cluster_bits=16 (64 KiB)
struct.pack_into(">Q", hdr, 24, 65536)  # size
if ver >= 3:
    struct.pack_into(">Q", hdr, 72, incompat)
    struct.pack_into(">I", hdr, 96, 4)  # refcount_order
    struct.pack_into(">I", hdr, 100, 104)  # header_length
with open(path, "wb") as f:
    f.write(hdr)
' "$1" "${2:-3}" "${3:-0}" "${4:-0}" "${5:-0}"
}

reset_storage_fixture() {
  rm -rf "$tmp_dir/machines"
  mkdir -p "$tmp_dir/machines/keine"
  chmod 0700 "$tmp_dir/machines/keine"
  write_qcow2_fixture "$tmp_dir/machines/keine/keine.qcow2"
  chmod 0600 "$tmp_dir/machines/keine/keine.qcow2"
}

reset_storage_fixture
if STUB_LSATTR="---------------C------" ko_vm_check_storage \
  "$tmp_dir/machines/keine" \
  "$tmp_dir/machines/keine/keine.qcow2" \
  "$ovmf_dir/OVMF_CODE.4m.fd" \
  "$ovmf_dir/OVMF_VARS.4m.fd" \
  "$tmp_dir/machines/keine/OVMF_VARS.fd" \
  "$stub_bin/stat-btrfs" "$stub_bin/lsattr-stub" "$install_real" \
  "$my_uid" "$my_gid" 2>/dev/null \
  && [ -f "$tmp_dir/machines/keine/OVMF_VARS.fd" ] \
  && [ "$(stat -c '%a' -- "$tmp_dir/machines/keine/OVMF_VARS.fd")" = "600" ] \
  && cmp -s "$ovmf_dir/OVMF_VARS.4m.fd" "$tmp_dir/machines/keine/OVMF_VARS.fd"; then
  report "storage guard positive: 0700 NOCOW dir + 0600 disk initializes 0600 OVMF_VARS.fd" ok
else
  report "storage guard positive: 0700 NOCOW dir + 0600 disk initializes 0600 OVMF_VARS.fd" no "failed positive storage check"
fi

reset_storage_fixture
if ! STUB_LSATTR="----------------------" ko_vm_check_storage \
  "$tmp_dir/machines/keine" \
  "$tmp_dir/machines/keine/keine.qcow2" \
  "$ovmf_dir/OVMF_CODE.4m.fd" \
  "$ovmf_dir/OVMF_VARS.4m.fd" \
  "$tmp_dir/machines/keine/OVMF_VARS.fd" \
  "$stub_bin/stat-btrfs" "$stub_bin/lsattr-stub" "$install_real" \
  "$my_uid" "$my_gid" 2>/dev/null; then
  report "storage guard negative: refuses Btrfs VM dir without NOCOW (+C)" ok
else
  report "storage guard negative: refuses Btrfs VM dir without NOCOW (+C)" no "accepted non-NOCOW Btrfs dir"
fi

reset_storage_fixture
rm -f "$tmp_dir/machines/keine/keine.qcow2"
if ! STUB_LSATTR="---------------C------" ko_vm_check_storage \
  "$tmp_dir/machines/keine" \
  "$tmp_dir/machines/keine/keine.qcow2" \
  "$ovmf_dir/OVMF_CODE.4m.fd" \
  "$ovmf_dir/OVMF_VARS.4m.fd" \
  "$tmp_dir/machines/keine/OVMF_VARS.fd" \
  "$stub_bin/stat-btrfs" "$stub_bin/lsattr-stub" "$install_real" \
  "$my_uid" "$my_gid" 2>/dev/null; then
  report "storage guard negative: refuses missing keine.qcow2" ok
else
  report "storage guard negative: refuses missing keine.qcow2" no "accepted missing image"
fi

for bad_mode in 0644 0640 0660 0604; do
  reset_storage_fixture
  chmod "$bad_mode" "$tmp_dir/machines/keine/keine.qcow2"
  if ! STUB_LSATTR="---------------C------" ko_vm_check_storage \
    "$tmp_dir/machines/keine" \
    "$tmp_dir/machines/keine/keine.qcow2" \
    "$ovmf_dir/OVMF_CODE.4m.fd" \
    "$ovmf_dir/OVMF_VARS.4m.fd" \
    "$tmp_dir/machines/keine/OVMF_VARS.fd" \
    "$stub_bin/stat-btrfs" "$stub_bin/lsattr-stub" "$install_real" \
    "$my_uid" "$my_gid" 2>/dev/null; then
    report "storage guard negative: refuses loose keine.qcow2 mode ($bad_mode)" ok
  else
    report "storage guard negative: refuses loose keine.qcow2 mode ($bad_mode)" no "accepted mode $bad_mode"
  fi
done

reset_storage_fixture
chmod 0755 "$tmp_dir/machines/keine"
if ! STUB_LSATTR="---------------C------" ko_vm_check_storage \
  "$tmp_dir/machines/keine" \
  "$tmp_dir/machines/keine/keine.qcow2" \
  "$ovmf_dir/OVMF_CODE.4m.fd" \
  "$ovmf_dir/OVMF_VARS.4m.fd" \
  "$tmp_dir/machines/keine/OVMF_VARS.fd" \
  "$stub_bin/stat-btrfs" "$stub_bin/lsattr-stub" "$install_real" \
  "$my_uid" "$my_gid" 2>/dev/null; then
  report "storage guard negative: refuses loose VM dir mode (0755)" ok
else
  report "storage guard negative: refuses loose VM dir mode (0755)" no "accepted mode 0755"
fi

reset_storage_fixture
printf 'OTHER\n' > "$tmp_dir/other.qcow2"
chmod 0600 "$tmp_dir/other.qcow2"
rm -f "$tmp_dir/machines/keine/keine.qcow2"
ln -s "$tmp_dir/other.qcow2" "$tmp_dir/machines/keine/keine.qcow2"
if ! STUB_LSATTR="---------------C------" ko_vm_check_storage \
  "$tmp_dir/machines/keine" \
  "$tmp_dir/machines/keine/keine.qcow2" \
  "$ovmf_dir/OVMF_CODE.4m.fd" \
  "$ovmf_dir/OVMF_VARS.4m.fd" \
  "$tmp_dir/machines/keine/OVMF_VARS.fd" \
  "$stub_bin/stat-btrfs" "$stub_bin/lsattr-stub" "$install_real" \
  "$my_uid" "$my_gid" 2>/dev/null; then
  report "storage guard negative: refuses symlinked keine.qcow2" ok
else
  report "storage guard negative: refuses symlinked keine.qcow2" no "accepted symlink"
fi

# ── 8. macvtap setup & ExecStopPost cleanup ──────────────────────────────────
export STUB_LINK_DIR="$tmp_dir/links"
export STUB_SYSFS_NET="$tmp_dir/sysfs-net-tap"
export STUB_DEV_DIR="$tmp_dir/dev-tap"
export STUB_IP_LOG="$tmp_dir/ip-tap.log"
export STUB_IFINDEX=42
mkdir -p "$STUB_LINK_DIR" "$STUB_SYSFS_NET" "$STUB_DEV_DIR"
: > "$STUB_LINK_DIR/macvtap-keine"
: > "$STUB_IP_LOG"

tap_path=$(ko_vm_setup_macvtap enp191s0 macvtap-keine 52:54:00:07:01:12 "$STUB_SYSFS_NET" "$STUB_DEV_DIR" "$stub_bin/ip" 2>/dev/null)
if [ "$tap_path" = "$STUB_DEV_DIR/tap42" ] \
  && grep -Fqx "link del dev macvtap-keine" "$STUB_IP_LOG" \
  && grep -Fqx "link add link enp191s0 name macvtap-keine address 52:54:00:07:01:12 type macvtap mode bridge" "$STUB_IP_LOG" \
  && grep -Fqx "link set dev macvtap-keine up" "$STUB_IP_LOG"; then
  report "macvtap setup idempotently recreates bridge-mode macvtap-keine on enp191s0 with pinned MAC" ok
else
  report "macvtap setup idempotently recreates bridge-mode macvtap-keine on enp191s0 with pinned MAC" no "tap=$tap_path log=$(cat "$STUB_IP_LOG")"
fi

if ! ko_vm_setup_macvtap wlp192s0 macvtap-keine 52:54:00:07:01:12 "$STUB_SYSFS_NET" "$STUB_DEV_DIR" "$stub_bin/ip" 2>/dev/null; then
  report "macvtap setup negative: refuses wlp192s0" ok
else
  report "macvtap setup negative: refuses wlp192s0" no "accepted wlp192s0"
fi

# Create real Unix sockets to verify ko_vm_cleanup unlinks both + deletes macvtap.
test_sock="$tmp_dir/test-console.sock"
test_qmp_sock="$tmp_dir/test-qmp.sock"
/usr/bin/python3 -I -c '
import socket, sys
for p in sys.argv[1:]:
    s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    s.bind(p)
    s.close()
' "$test_sock" "$test_qmp_sock" || die "failed to bind test sockets"
: > "$STUB_IP_LOG"
ko_vm_cleanup macvtap-keine "$test_sock" "$test_qmp_sock" "$stub_bin/ip"
if [ ! -e "$STUB_LINK_DIR/macvtap-keine" ] && [ ! -e "$test_sock" ] && [ ! -e "$test_qmp_sock" ] \
  && grep -Fqx "link del dev macvtap-keine" "$STUB_IP_LOG"; then
  report "ExecStopPost cleanup removes macvtap-keine, console.sock, and qmp.sock" ok
else
  report "ExecStopPost cleanup removes macvtap-keine, console.sock, and qmp.sock" no "cleanup left link or socket behind"
fi

# Idempotent second cleanup when link and sockets are already absent.
: > "$STUB_IP_LOG"
if ko_vm_cleanup macvtap-keine "$test_sock" "$test_qmp_sock" "$stub_bin/ip" \
  && ! grep -Fqx "link del dev macvtap-keine" "$STUB_IP_LOG"; then
  report "ExecStopPost cleanup is idempotent when macvtap and sockets are already gone" ok
else
  report "ExecStopPost cleanup is idempotent when macvtap and sockets are already gone" no "non-idempotent cleanup"
fi

# Negative cleanup checks: query error, deletion error, and persistent link MUST fail closed!
if ! STUB_IP_SHOW_ERR=1 ko_vm_cleanup macvtap-keine "$test_sock" "$test_qmp_sock" "$stub_bin/ip" 2>/dev/null; then
  report "ExecStopPost cleanup negative: fails closed on ip link show error" ok
else
  report "ExecStopPost cleanup negative: fails closed on ip link show error" no "ignored ip link show error"
fi

: > "$STUB_LINK_DIR/macvtap-keine"
if ! STUB_IP_DEL_ERR=1 ko_vm_cleanup macvtap-keine "$test_sock" "$test_qmp_sock" "$stub_bin/ip" 2>/dev/null; then
  report "ExecStopPost cleanup negative: fails closed on ip link del error" ok
else
  report "ExecStopPost cleanup negative: fails closed on ip link del error" no "ignored ip link del error"
fi

if ! STUB_MACVTAP_STICKY=1 ko_vm_cleanup macvtap-keine "$test_sock" "$test_qmp_sock" "$stub_bin/ip" 2>/dev/null; then
  report "ExecStopPost cleanup negative: fails closed if macvtap-keine persists after delete" ok
else
  report "ExecStopPost cleanup negative: fails closed if macvtap-keine persists after delete" no "ignored surviving macvtap-keine"
fi
rm -f "$STUB_LINK_DIR/macvtap-keine"

# Panic lockdown sentinel guard tests (ko_vm_check_lockdown):
lockdown_path="$tmp_dir/ko-panic-host.lockdown"
rm -f "$lockdown_path"
if ko_vm_check_lockdown "$lockdown_path" 2>/dev/null; then
  report "lockdown sentinel guard positive: passes when sentinel is absent" ok
else
  report "lockdown sentinel guard positive: passes when sentinel is absent" no "unexpectedly refused"
fi
: > "$lockdown_path"
if ! ko_vm_check_lockdown "$lockdown_path" 2>/dev/null; then
  report "lockdown sentinel guard negative: refuses start when lockdown sentinel exists" ok
else
  report "lockdown sentinel guard negative: refuses start when lockdown sentinel exists" no "accepted start during lockdown"
fi
rm -f "$lockdown_path"

# ── 9. QEMU argv security assertions ─────────────────────────────────────────
ko_vm_build_qemu_argv /usr/bin/qemu-system-x86_64 /usr/share/edk2/x64/OVMF_CODE.4m.fd 52:54:00:07:01:12 10 32G
argv_joined=$(printf '%s\n' "${KO_VM_QEMU_ARGV[@]}")

missing_argv=""
for req in \
  "/usr/bin/qemu-system-x86_64" \
  "-no-user-config" \
  "-nodefaults" \
  "-display" \
  "none" \
  "-vga" \
  "-enable-kvm" \
  "q35,accel=kvm,pflash0=ovmf-code,pflash1=ovmf-vars" \
  "-cpu" \
  "host" \
  "-smp" \
  "10" \
  "-m" \
  "32G" \
  "-sandbox" \
  "on,obsolete=deny,elevateprivileges=deny,spawn=deny,resourcecontrol=deny" \
  "driver=file,node-name=ovmf-code-file,filename=/usr/share/edk2/x64/OVMF_CODE.4m.fd,read-only=on" \
  "set=1,fd=4" \
  "driver=file,node-name=disk-file,filename=/dev/fdset/1,auto-read-only=off,read-only=off,cache.direct=off" \
  '{"driver":"qcow2","node-name":"disk0","file":"disk-file","backing":null}' \
  "virtio-blk-pci,drive=disk0,bootindex=1" \
  "set=2,fd=5" \
  "driver=file,node-name=ovmf-vars-file,filename=/dev/fdset/2,auto-read-only=off,read-only=off,cache.direct=off" \
  "tap,id=net0,fd=3" \
  "virtio-net-pci,netdev=net0,mac=52:54:00:07:01:12" \
  "socket,id=charserial0,fd=6,server=on,wait=off" \
  "chardev:charserial0" \
  "socket,id=charqmp0,fd=7,server=on,wait=off" \
  "monitor-qmp,id=qmp0,chardev=charqmp0"; do
  grep -Fqx -- "$req" <<<"$argv_joined" || missing_argv="${missing_argv:+$missing_argv; }$req"
done
if [ -z "$missing_argv" ]; then
  report "QEMU argv contains all required KVM/Q35/OVMF/backing=null/sandbox/macvtap/serial/local-QMP flags" ok
else
  report "QEMU argv contains all required KVM/Q35/OVMF/backing=null/sandbox/macvtap/serial/local-QMP flags" no "missing: $missing_argv"
fi

forbidden_hits=""
for bad in \
  virtiofs 9p usb tpm vfio qga virtio-serial guest-agent \
  vnc spice slirp ",user" "user," "netdev user" "tcp:" "host=" "port=" "path=" \
  token secret rke2 /home/sauyon .nix-profile wlp192s0 -runas -run-with; do
  if grep -Fiq -- "$bad" <<<"$argv_joined"; then
    forbidden_hits="${forbidden_hits:+$forbidden_hits, }$bad"
  fi
done
if [ -z "$forbidden_hits" ]; then
  report "QEMU argv contains zero forbidden devices, network listeners, paths, or secrets" ok
else
  report "QEMU argv contains zero forbidden devices, network listeners, paths, or secrets" no "found: $forbidden_hits"
fi

# ── 10. Behavioral FD-staging, qcow2 header guard & setpriv drop ─────────────
reset_storage_fixture
install -m 0600 "$ovmf_dir/OVMF_VARS.4m.fd" "$tmp_dir/machines/keine/OVMF_VARS.fd"
printf 'TAP_FIXTURE\n' > "$tmp_dir/fake-tap"
chmod 0600 "$tmp_dir/fake-tap"
launch_sock="$tmp_dir/machines/keine/console.sock"
launch_qmp="$tmp_dir/machines/keine/qmp.sock"

cat > "$stub_bin/setpriv" <<'EOF' || die "write stub setpriv failed"
#!/usr/bin/python3 -I
import os, socket, stat, sys

report_path = os.environ["STUB_SETPRIV_REPORT"]
sock_path = os.environ["STUB_CONSOLE_SOCK"]
qmp_path = os.environ["STUB_QMP_SOCK"]

# Verify FDs 3..7 are open and inheritable, FD 6 + FD 7 accept live clients,
# and NO unrelated inherited FDs >= 8 (e.g. FD 9) survived across exec!
fd_results = []
for fd in (3, 4, 5, 6, 7):
    st = os.fstat(fd)
    fd_results.append(f"fd{fd}:ok:mode={stat.S_IFMT(st.st_mode)}")

fd9_state = "open"
try:
    os.fstat(9)
except OSError:
    fd9_state = "closed"

extra_fds = sorted(
    int(x) for x in os.listdir("/proc/self/fd") if int(x) >= 8
)
# Exclude any transient fd from os.listdir (already closed after return).
leaked = []
for x in extra_fds:
    try:
        os.fstat(x)
        leaked.append(str(x))
    except OSError:
        pass

def probe_sock(fd, path, payload):
    sst = os.lstat(path)
    mode = f"{stat.S_IMODE(sst.st_mode):04o}"
    srv = socket.fromfd(fd, socket.AF_UNIX, socket.SOCK_STREAM)
    srv.settimeout(2.0)
    cli = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    cli.settimeout(2.0)
    cli.connect(path)
    conn, _ = srv.accept()
    cli.sendall(payload)
    got = conn.recv(16)
    conn.close()
    cli.close()
    srv.close()
    return mode, got.decode()

console_mode, console_echo = probe_sock(6, sock_path, b"ping")
qmp_mode, qmp_echo = probe_sock(7, qmp_path, b"qmp")

with open(report_path, "w") as f:
    f.write("ARGV:\n" + "\n".join(sys.argv[1:]) + "\n")
    f.write("FDS:" + ",".join(fd_results) + "\n")
    f.write(f"FD9:{fd9_state}\n")
    f.write("EXTRA_FDS:" + (",".join(leaked) if leaked else "none") + "\n")
    f.write(f"SOCK_MODE:{console_mode}\n")
    f.write(f"SOCK_ECHO:{console_echo}\n")
    f.write(f"QMP_MODE:{qmp_mode}\n")
    f.write(f"QMP_ECHO:{qmp_echo}\n")
EOF
chmod +x "$stub_bin/setpriv" || die "chmod stub setpriv failed"

leaked_fd_file="$tmp_dir/leaked-secret.txt"
printf 'DO_NOT_LEAK\n' > "$leaked_fd_file"
setpriv_report="$tmp_dir/setpriv.report"
if (
  exec 9<"$leaked_fd_file"
  STUB_SETPRIV_REPORT="$setpriv_report" STUB_CONSOLE_SOCK="$launch_sock" STUB_QMP_SOCK="$launch_qmp" \
  ko_vm_launch_with_fds \
    /usr/bin/python3 "$stub_bin/setpriv" \
    "$tmp_dir/fake-tap" \
    "$tmp_dir/machines/keine/keine.qcow2" \
    "$tmp_dir/machines/keine/OVMF_VARS.fd" \
    "$launch_sock" "$launch_qmp" "$lockdown_path" /proc/self/fd \
    qemu qemu kvm "$my_uid" "$my_gid" 0 -- "${KO_VM_QEMU_ARGV[@]}"
) && grep -Fqx -- "--reuid=qemu" "$setpriv_report" \
  && grep -Fqx -- "--regid=qemu" "$setpriv_report" \
  && grep -Fqx -- "--groups=kvm" "$setpriv_report" \
  && grep -Fqx -- "--inh-caps=-all" "$setpriv_report" \
  && grep -Fqx -- "--ambient-caps=-all" "$setpriv_report" \
  && grep -Fqx -- "--bounding-set=-all" "$setpriv_report" \
  && grep -Fqx -- "--no-new-privs" "$setpriv_report" \
  && grep -Fq -- "fd3:ok" "$setpriv_report" \
  && grep -Fq -- "fd4:ok" "$setpriv_report" \
  && grep -Fq -- "fd5:ok" "$setpriv_report" \
  && grep -Fq -- "fd6:ok" "$setpriv_report" \
  && grep -Fq -- "fd7:ok" "$setpriv_report" \
  && grep -Fqx -- "FD9:closed" "$setpriv_report" \
  && grep -Fqx -- "EXTRA_FDS:none" "$setpriv_report" \
  && grep -Fqx -- "SOCK_MODE:0600" "$setpriv_report" \
  && grep -Fqx -- "SOCK_ECHO:ping" "$setpriv_report" \
  && grep -Fqx -- "QMP_MODE:0600" "$setpriv_report" \
  && grep -Fqx -- "QMP_ECHO:qmp" "$setpriv_report"; then
  report "FD-staging launcher passes verified FDs 3..7, closes inherited FD 9 (zero FDs >= 8), 0600 sockets, and drops via setpriv" ok
else
  report "FD-staging launcher passes verified FDs 3..7, closes inherited FD 9 (zero FDs >= 8), 0600 sockets, and drops via setpriv" no "$(cat "$setpriv_report" 2>/dev/null || echo 'no report')"
fi

# Negative FD-enumeration fail-closed tests: missing /proc/self/fd dir and
# unclosable FD entry MUST fail closed (never fall back to soft RLIMIT_NOFILE).
rm -f "$setpriv_report"
if ! (
  STUB_SETPRIV_REPORT="$setpriv_report" STUB_CONSOLE_SOCK="$launch_sock" STUB_QMP_SOCK="$launch_qmp" \
  ko_vm_launch_with_fds \
    /usr/bin/python3 "$stub_bin/setpriv" \
    "$tmp_dir/fake-tap" \
    "$tmp_dir/machines/keine/keine.qcow2" \
    "$tmp_dir/machines/keine/OVMF_VARS.fd" \
    "$launch_sock" "$launch_qmp" "$lockdown_path" "$tmp_dir/no-such-proc-fd" \
    qemu qemu kvm "$my_uid" "$my_gid" 0 -- "${KO_VM_QEMU_ARGV[@]}"
) 2>/dev/null && [ ! -e "$setpriv_report" ]; then
  report "FD-staging launcher negative: fails closed when /proc/self/fd cannot be read" ok
else
  report "FD-staging launcher negative: fails closed when /proc/self/fd cannot be read" no "did not fail closed on missing fd dir"
fi

mkdir -p "$tmp_dir/bad-proc-fd"
: > "$tmp_dir/bad-proc-fd/not-a-fd"
rm -f "$setpriv_report"
if ! (
  STUB_SETPRIV_REPORT="$setpriv_report" STUB_CONSOLE_SOCK="$launch_sock" STUB_QMP_SOCK="$launch_qmp" \
  ko_vm_launch_with_fds \
    /usr/bin/python3 "$stub_bin/setpriv" \
    "$tmp_dir/fake-tap" \
    "$tmp_dir/machines/keine/keine.qcow2" \
    "$tmp_dir/machines/keine/OVMF_VARS.fd" \
    "$launch_sock" "$launch_qmp" "$lockdown_path" "$tmp_dir/bad-proc-fd" \
    qemu qemu kvm "$my_uid" "$my_gid" 0 -- "${KO_VM_QEMU_ARGV[@]}"
) 2>/dev/null && [ ! -e "$setpriv_report" ]; then
  report "FD-staging launcher negative: fails closed on corrupt /proc/self/fd enumeration entry" ok
else
  report "FD-staging launcher negative: fails closed on corrupt /proc/self/fd enumeration entry" no "did not fail closed on corrupt fd entry"
fi

# Negative pre-exec lockdown sentinel test: if sentinel appears before execv,
# launcher MUST refuse to exec setpriv/QEMU!
: > "$lockdown_path"
rm -f "$setpriv_report"
if ! (
  STUB_SETPRIV_REPORT="$setpriv_report" STUB_CONSOLE_SOCK="$launch_sock" STUB_QMP_SOCK="$launch_qmp" \
  ko_vm_launch_with_fds \
    /usr/bin/python3 "$stub_bin/setpriv" \
    "$tmp_dir/fake-tap" \
    "$tmp_dir/machines/keine/keine.qcow2" \
    "$tmp_dir/machines/keine/OVMF_VARS.fd" \
    "$launch_sock" "$launch_qmp" "$lockdown_path" /proc/self/fd \
    qemu qemu kvm "$my_uid" "$my_gid" 0 -- "${KO_VM_QEMU_ARGV[@]}"
) 2>/dev/null && [ ! -e "$setpriv_report" ]; then
  report "FD-staging launcher negative: refuses exec when panic lockdown sentinel exists" ok
else
  report "FD-staging launcher negative: refuses exec when panic lockdown sentinel exists" no "executed setpriv despite lockdown sentinel"
fi
rm -f "$lockdown_path"

# Negative qcow2 header validation tests (all verified on the already-opened O_NOFOLLOW FD):
# 1. Backing file offset/size present -> MUST refuse
write_qcow2_fixture "$tmp_dir/machines/keine/keine.qcow2" 3 104 16 0
chmod 0600 "$tmp_dir/machines/keine/keine.qcow2"
if ! (
  STUB_SETPRIV_REPORT="$setpriv_report" STUB_CONSOLE_SOCK="$launch_sock" STUB_QMP_SOCK="$launch_qmp" \
  ko_vm_launch_with_fds \
    /usr/bin/python3 "$stub_bin/setpriv" \
    "$tmp_dir/fake-tap" \
    "$tmp_dir/machines/keine/keine.qcow2" \
    "$tmp_dir/machines/keine/OVMF_VARS.fd" \
    "$launch_sock" "$launch_qmp" "$lockdown_path" /proc/self/fd \
    qemu qemu kvm "$my_uid" "$my_gid" 0 -- "${KO_VM_QEMU_ARGV[@]}"
) 2>/dev/null; then
  report "qcow2 header guard negative: refuses image with backing file" ok
else
  report "qcow2 header guard negative: refuses image with backing file" no "accepted qcow2 with backing file"
fi

# 2. External data file feature bit (incompatible_features bit 2 = 0x4) -> MUST refuse
write_qcow2_fixture "$tmp_dir/machines/keine/keine.qcow2" 3 0 0 4
chmod 0600 "$tmp_dir/machines/keine/keine.qcow2"
if ! (
  STUB_SETPRIV_REPORT="$setpriv_report" STUB_CONSOLE_SOCK="$launch_sock" STUB_QMP_SOCK="$launch_qmp" \
  ko_vm_launch_with_fds \
    /usr/bin/python3 "$stub_bin/setpriv" \
    "$tmp_dir/fake-tap" \
    "$tmp_dir/machines/keine/keine.qcow2" \
    "$tmp_dir/machines/keine/OVMF_VARS.fd" \
    "$launch_sock" "$launch_qmp" "$lockdown_path" /proc/self/fd \
    qemu qemu kvm "$my_uid" "$my_gid" 0 -- "${KO_VM_QEMU_ARGV[@]}"
) 2>/dev/null; then
  report "qcow2 header guard negative: refuses image with external data file feature bit" ok
else
  report "qcow2 header guard negative: refuses image with external data file feature bit" no "accepted qcow2 with external data file bit"
fi

# 3. Non-qcow2 magic -> MUST refuse
printf 'NOT_A_QCOW2_IMAGE_HEADER_DATA_PADDING_TO_OVER_104_BYTES_0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ\n' \
  > "$tmp_dir/machines/keine/keine.qcow2"
chmod 0600 "$tmp_dir/machines/keine/keine.qcow2"
if ! (
  STUB_SETPRIV_REPORT="$setpriv_report" STUB_CONSOLE_SOCK="$launch_sock" STUB_QMP_SOCK="$launch_qmp" \
  ko_vm_launch_with_fds \
    /usr/bin/python3 "$stub_bin/setpriv" \
    "$tmp_dir/fake-tap" \
    "$tmp_dir/machines/keine/keine.qcow2" \
    "$tmp_dir/machines/keine/OVMF_VARS.fd" \
    "$launch_sock" "$launch_qmp" "$lockdown_path" /proc/self/fd \
    qemu qemu kvm "$my_uid" "$my_gid" 0 -- "${KO_VM_QEMU_ARGV[@]}"
) 2>/dev/null; then
  report "qcow2 header guard negative: refuses non-qcow2 header magic" ok
else
  report "qcow2 header guard negative: refuses non-qcow2 header magic" no "accepted non-qcow2 image"
fi

# 4. Unsupported qcow2 v1 -> MUST refuse
write_qcow2_fixture "$tmp_dir/machines/keine/keine.qcow2" 1 0 0 0
chmod 0600 "$tmp_dir/machines/keine/keine.qcow2"
if ! (
  STUB_SETPRIV_REPORT="$setpriv_report" STUB_CONSOLE_SOCK="$launch_sock" STUB_QMP_SOCK="$launch_qmp" \
  ko_vm_launch_with_fds \
    /usr/bin/python3 "$stub_bin/setpriv" \
    "$tmp_dir/fake-tap" \
    "$tmp_dir/machines/keine/keine.qcow2" \
    "$tmp_dir/machines/keine/OVMF_VARS.fd" \
    "$launch_sock" "$launch_qmp" "$lockdown_path" /proc/self/fd \
    qemu qemu kvm "$my_uid" "$my_gid" 0 -- "${KO_VM_QEMU_ARGV[@]}"
) 2>/dev/null; then
  report "qcow2 header guard negative: refuses qcow2 version 1" ok
else
  report "qcow2 header guard negative: refuses qcow2 version 1" no "accepted qcow2 v1"
fi

# Negative launch checks: loose mode fstat rejection and refusal to unlink non-socket.
write_qcow2_fixture "$tmp_dir/machines/keine/keine.qcow2"
chmod 0644 "$tmp_dir/machines/keine/keine.qcow2"
if ! (
  STUB_SETPRIV_REPORT="$setpriv_report" STUB_CONSOLE_SOCK="$launch_sock" STUB_QMP_SOCK="$launch_qmp" \
  ko_vm_launch_with_fds \
    /usr/bin/python3 "$stub_bin/setpriv" \
    "$tmp_dir/fake-tap" \
    "$tmp_dir/machines/keine/keine.qcow2" \
    "$tmp_dir/machines/keine/OVMF_VARS.fd" \
    "$launch_sock" "$launch_qmp" "$lockdown_path" /proc/self/fd \
    qemu qemu kvm "$my_uid" "$my_gid" 0 -- "${KO_VM_QEMU_ARGV[@]}"
) 2>/dev/null; then
  report "FD-staging launcher negative: fstat rejects 0644 disk image" ok
else
  report "FD-staging launcher negative: fstat rejects 0644 disk image" no "accepted 0644 disk image"
fi

chmod 0600 "$tmp_dir/machines/keine/keine.qcow2"
rm -f "$launch_sock"
printf 'NOT_A_SOCKET\n' > "$launch_sock"
if ! (
  STUB_SETPRIV_REPORT="$setpriv_report" STUB_CONSOLE_SOCK="$launch_sock" STUB_QMP_SOCK="$launch_qmp" \
  ko_vm_launch_with_fds \
    /usr/bin/python3 "$stub_bin/setpriv" \
    "$tmp_dir/fake-tap" \
    "$tmp_dir/machines/keine/keine.qcow2" \
    "$tmp_dir/machines/keine/OVMF_VARS.fd" \
    "$launch_sock" "$launch_qmp" "$lockdown_path" /proc/self/fd \
    qemu qemu kvm "$my_uid" "$my_gid" 0 -- "${KO_VM_QEMU_ARGV[@]}"
) 2>/dev/null && [ -f "$launch_sock" ]; then
  report "FD-staging launcher negative: refuses to unlink non-socket regular file at console.sock" ok
else
  report "FD-staging launcher negative: refuses to unlink non-socket regular file at console.sock" no "unlinked or accepted regular file"
fi

# ── 11. Behavioral QMP graceful shutdown (ko_vm_graceful_shutdown) ───────────
rm -f "$launch_sock" "$launch_qmp"
qmp_log="$tmp_dir/qmp-cmds.log"
: > "$qmp_log"
/usr/bin/python3 -I -c '
import json, os, socket, sys
path, log_path = sys.argv[1:3]
os.umask(0o077)
srv = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
srv.bind(path)
os.chmod(path, 0o600)
srv.listen(1)
srv.settimeout(5.0)
conn, _ = srv.accept()
conn.settimeout(5.0)
conn.sendall(b"{\"QMP\":{\"version\":{\"qemu\":{\"major\":11,\"minor\":1,\"micro\":3}},\"capabilities\":[]}}\r\n")
buf = b""
cmds = []
for _ in range(2):
    while b"\n" not in buf:
        buf += conn.recv(4096)
    line, buf = buf.split(b"\n", 1)
    msg = json.loads(line.decode())
    cmds.append(msg.get("execute", ""))
    if msg.get("execute") == "system_powerdown":
        conn.sendall(b"{\"timestamp\":{\"seconds\":1,\"microseconds\":0},\"event\":\"POWERDOWN\"}\r\n")
    conn.sendall(b"{\"return\":{}}\r\n")
with open(log_path, "w") as f:
    f.write("\n".join(cmds) + "\n")
conn.close()
srv.close()
' "$launch_qmp" "$qmp_log" &
qmp_srv_pid=$!
for _ in 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20; do
  [ -S "$launch_qmp" ] && break
  sleep 0.05
done
if ko_vm_graceful_shutdown /usr/bin/python3 "$launch_qmp" 5 "$my_uid" "$my_gid" \
  && wait "$qmp_srv_pid" \
  && [ "$(cat "$qmp_log")" = $'qmp_capabilities\nsystem_powerdown' ]; then
  report "ExecStop QMP shutdown negotiates qmp_capabilities, sends system_powerdown, and waits for clean EOF" ok
else
  kill "$qmp_srv_pid" 2>/dev/null || true
  wait "$qmp_srv_pid" 2>/dev/null || true
  report "ExecStop QMP shutdown negotiates qmp_capabilities, sends system_powerdown, and waits for clean EOF" no "cmds=$(cat "$qmp_log" 2>/dev/null || true)"
fi

printf '\n%d case(s), %d failure(s)\n' "$n" "$fails"
[ "$fails" -eq 0 ]
