# fujiwara Clearlake Worker VM (`keine`)

Declarative host-side QEMU/KVM runtime on `fujiwara` for the dedicated Clearlake
NixOS RKE2 worker VM `keine` (Kon Item 208). Strictly host-scoped to `fujiwara`
(`system/hosts/fujiwara/` + `system/packages.fujiwara`).

## Pinned Contract

| Parameter | Value |
| --- | --- |
| VM / systemd unit | `keine` / `ko-vm-keine.service` |
| Resources | 10 vCPU (`-cpu host`), 32 GiB RAM (`-m 32G`), Q35 + KVM + OVMF UEFI |
| Disk image | `/var/lib/machines/keine/keine.qcow2` (`virtio-blk-pci`, `root:root 0600` in `0700` NOCOW dir) |
| UEFI firmware / NVRAM | `/usr/share/edk2/x64/OVMF_CODE.4m.fd` (RO) + `/var/lib/machines/keine/OVMF_VARS.fd` (`root:root 0600`, copied from `OVMF_VARS.4m.fd` on first start) |
| Serial console | `/var/lib/machines/keine/console.sock` (local Unix socket, `root:root 0600`, guest `ttyS0`) |
| Networking | `macvtap-keine` (`type macvtap mode bridge`) strictly over `enp191s0` (NEVER `wlp192s0`), fixed MAC `52:54:00:07:01:12`, guest static IP `10.0.7.112/16`, gw `10.0.0.1` |

## Security & Isolation Architecture

1. **Minimal headless packages (`system/packages.fujiwara`)**:
   Installs `qemu-system-x86`, `qemu-img`, `edk2-ovmf`, and `python` — NOT
   `qemu-base` (which pulls `virtiofsd`) or `qemu-desktop` (GUI/SDL/GTK/SPICE).
2. **Unprivileged VM user (`sysusers.d/ko-vm-qemu.conf`)**:
   Locked system user `qemu` (`/var/empty`, `/usr/bin/nologin`) with supplemental
   group `kvm` ONLY. `sauyon` is NEVER added to `qemu`, `kvm`, or `libvirt`.
3. **Zero-root-window QEMU launch (`setpriv` + pre-opened FDs)**:
   In QEMU 11 (`system/vl.c` + `system/qemu-seccomp.c`), `parse_sandbox`
   installs the seccomp filter in `qemu_process_early_options()` *before*
   `os_setup_post()` calls `change_process_uid()` for `-run-with user=qemu`.
   Because `elevateprivileges=deny` blocks `setuid`/`setgid`/`setgroups`,
   combining `-sandbox on,...,elevateprivileges=deny` with `-run-with user=qemu`
   crashes QEMU at startup and also runs QEMU's CLI/qcow2/OVMF parsers as root.

   Instead, `/usr/local/libexec/ko-vm-keine` (root-owned `0755`, zero
   `/home/sauyon` paths) opens and `fstat`-verifies all four privileged
   descriptors with `O_NOFOLLOW`:
   - `FD 3`: `/dev/tap<ifindex>` (`macvtap-keine` on `enp191s0`, stays `root:root`)
   - `FD 4`: `/var/lib/machines/keine/keine.qcow2` (`-add-fd set=1,fd=4`, `root:root 0600`)
   - `FD 5`: `/var/lib/machines/keine/OVMF_VARS.fd` (`-add-fd set=2,fd=5`, `root:root 0600`)
   - `FD 6`: bound & listening `/var/lib/machines/keine/console.sock` (`root:root 0600`)

   Then it drops privileges **before** `exec`ing QEMU via:
   `/usr/bin/setpriv --reuid=qemu --regid=qemu --groups=kvm --inh-caps=-all --ambient-caps=-all --bounding-set=-all --no-new-privs -- /usr/bin/qemu-system-x86_64 ...`

   QEMU therefore never executes a single instruction as UID 0, enforces the full
   `-sandbox on,obsolete=deny,elevateprivileges=deny,spawn=deny,resourcecontrol=deny`
   seccomp filter, and cannot traverse `0700 root:root` `/var/lib/machines/keine`.
4. **Hard hypervisor isolation**:
   `-no-user-config`, `-nodefaults`, `-display none`, `-vga none`,
   `-sandbox on,obsolete=deny,elevateprivileges=deny,spawn=deny,resourcecontrol=deny`.
   Zero `virtiofs`, `9p`, shared folders, USB, TPM, PCI/GPU passthrough,
   `qemu-guest-agent`/`virtio-serial`, VNC, SPICE, QMP, or SLIRP user networking.
5. **Away-from-home guard**:
   Refuses to start unless `enp191s0` exists, is non-wireless (no `wireless` or
   `phy80211` in sysfs), has `carrier=1` and `operstate=up`, holds a global IPv4
   address in `10.0.0.0/16`, and has the IPv4 default route via `10.0.0.1` on
   `enp191s0`. Never touches `wlp192s0`.
6. **Bootstrap secret hygiene**:
   Zero RKE2 join tokens in QEMU argv, `/proc/cmdline`, Nix store, or
   `sauyon`-readable ISOs. `keine` boots strictly from `keine.qcow2`, and the
   RKE2 join token is delivered post-boot via `colmena` secret upload.

## Operations

- **Deploy host config** (installs unit/helper/sysusers/tmpfiles; does NOT
  enable or start `ko-vm-keine.service`):
  ```bash
  mise run system:deploy
  ```
- **Stage the disk image** (as root, inside the pre-created NOCOW `0700` dir):
  ```bash
  sudo install -m 0600 -o root -g root /path/to/keine.qcow2 /var/lib/machines/keine/keine.qcow2
  ```
- **Start / stop / inspect**:
  ```bash
  sudo systemctl start ko-vm-keine.service
  sudo systemctl status ko-vm-keine.service
  sudo systemctl stop ko-vm-keine.service
  ```
  `systemctl stop` sends `SIGTERM` to QEMU (`TimeoutStopSec=30`), which cleanly
  flushes block backends and exits before `ExecStopPost` removes `macvtap-keine`
  and `console.sock`.
- **Emergency lockdown (`panic-host-lockdown`)**:
  `sudo systemctl stop ko-vm-keine.service` cleanly terminates `keine` without
  waiting on guest ACPI cooperation and tears down `macvtap-keine`.
- **Attach to serial console** (root-only, local Unix socket):
  ```bash
  sudo /usr/bin/python3 -c '
  import os, select, socket, sys, termios, tty
  s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
  s.connect("/var/lib/machines/keine/console.sock")
  old = termios.tcgetattr(0)
  try:
      tty.setraw(0)
      while True:
          r, _, _ = select.select([0, s], [], [])
          if 0 in r:
              d = os.read(0, 1024)
              if not d or b"\x1d" in d: break
              s.sendall(d)
          if s in r:
              d = s.recv(4096)
              if not d: break
              os.write(1, d)
  finally:
      termios.tcsetattr(0, termios.TCSADRAIN, old)
  '
  ```
  (Press `Ctrl-]` to detach.)
