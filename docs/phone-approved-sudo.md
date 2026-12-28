# Phone-approved sudo on fujiwara

fujiwara is unattended and every Orca agent runs on it as `sauyon`, a `wheel`
member. Until this change `/etc/sudoers:128` (hand-edited 2026-05-25, never
managed) read `%wheel ALL=(ALL:ALL) NOPASSWD: ALL`, so every agent had root.

Normal sudo requires phone approval of the exact command and no password.
During a secguard outage, an interactive terminal can use the invoking user's
Linux password after the helper shows the command.

| Path to root | What it takes |
| --- | --- |
| `sudo <cmd>` | The owner taps **Approve sudo (1x)** on `oriko`. The phone shows exactly what will run (below). One approval, one invocation. |
| `sudo -n <cmd>` | Fails at once with `a password is required`. Never pages the phone. |
| A deny, no answer, a refused request, a token that fails verification | Nothing. sudo fails outright. |
| secguard unreachable (transport failure or 5xx) | A console or PTY, including interactive SSH, shows the command and asks for the Linux password. Without a controlling terminal, fallback fails. |
| `pkexec`, `run0`, `systemd-run`, `systemctl` as admin, `machinectl shell root@`, `su` | Nothing. polkit's only admin is root and root's password is locked. Use `sudo`. |
| `30-ko-nopasswd` rules | None today. See "Inventory". |

The pieces:

- `system/ko-sudo/`: `/etc/sudoers`, `sudoers.d/`, `/etc/pam.d/sudo`, the
  polkit rules, the rfkill udev rule, the helper's `config.json` template,
  the pinned phone biometric public keys (`konmori-approval-keys.json`, public
  keys only — zero secrets), and the helper's pinned sha256. Installed by
  `system/deploy`, fujiwara only.
- `system/ko-sudo.sh`: installer (preflight, online self-test, atomic install,
  visudo validation with rollback) and the host audit.
- `system/sudoers.sh`: the policy gates (NOPASSWD, exempt_group, timestamps,
  SETENV, includes, narrow-rule lint).
- `nix/ko-sudo-approve.nix`: builds the PAM helper from kube
  `images/secguard/cmd/ko-sudo-approve` with
  `patches/ko-sudo-password-fallback.patch` and runs its Go tests. Protocol and threat model: kube
  `docs/ko-auth.md`, "host:sudo".
- Tests: `tests/ko-sudo.sh` (sandbox; see its header), `tests/ko-sudo-env.sh`
  (real sudo against the policy, builds its own sandbox),
  `tests/ko-sudo-pin.sh` (helper build matches the pin; needs nix).

## What the phone shows

Built from the sudo process itself, never from what the caller says. One
labelled line per field; every caller-controlled value is quoted, so it cannot
add a line, hide a character, or pose as another field:

```
As: "root"
Runs: "/usr/bin/systemctl"
Argv: ["systemctl", "restart", "rke2-agent"]
Env (everything else reset): TERM="xterm-256color"; PATH="/usr/local/sbin:/usr/local/bin:/usr/bin"; HOME="/root"; ...
Cwd: "/home/sauyon/devel/kube"
Caller (unverified, self-named): "zsh"(4120) < "claude"(4011) [orca 2472c6ec] < "orca"(1200)
Caller cgroup: "/user.slice/.../orca-serve.service"; audit session "3"
WARNING: ...
```

- `Runs:` is the binary sudo will execute, resolved the way sudo resolves it
  (secure_path for a bare name) and with symlinks followed. sudo's own
  `argv[0]` is never shown, and must be `sudo`.
- `Argv:` is complete. A trailing empty argument shows as `""`. Only values
  that look like secrets are hidden, and visibly:
  `<REDACTED secret: 14 chars, sha256 1a2b3c4d>`. The command, paths and `VAR=`
  names are never hidden.
- `Env` is what the command actually gets: sudo resets everything except
  `TERM`, and the caller cannot add variables (`NOSETENV`; `tests/ko-sudo-env.sh`
  proves `LD_PRELOAD`, `LD_LIBRARY_PATH`, `PYTHONPATH`, `BASH_ENV`, `PS1`, ...
  never arrive, and that `sudo VAR=...`, `-E` and `--preserve-env` are refused).
- `WARNING:` lines: an interactive root shell (`-i`/`-s`), arguments a root
  shell will interpret, a binary (or a parent directory) writable by non-root,
  which can be swapped after approval.
- Refused before the phone rings: other sudo options (`-E`, `--preserve-env`,
  `-C`, `-R`, `-e`/sudoedit, ...), `VAR=value`, an unknown binary, and anything
  too long to show in full (no truncation anywhere).

**Deny if you see:** `REDACTED` where you did not expect a secret, `-i`/`-s`,
an interpreter or editor (`bash -c`, `python`, `vim`, `less`), a path under
`/home`, `/tmp` or a nix profile, a writable-binary warning, or anything you
did not ask for.

## How one approval works

1. sudo's PAM stack runs `ko-sudo-approve` as root, as a child of sudo.
2. It reads sudo's argv, uid, cwd, environment, start time and tty from `/proc`
   and builds the description above.
3. It derives a challenge from a secret nonce it keeps in memory.
4. It opens a `host:sudo` session on ko-secguard with
   `/etc/ko-sudo/request-secret`, which root generates on the host and which is
   in no sops file. Agents cannot read it, so they cannot use, exhaust or
   impersonate the host's budget (30 requests per 10 minutes, 3 pending, kept
   apart from every agent request).
5. The phone rings and the owner taps Approve. KonMori signs the full prompt
   digest (`CanonicalHostSudo(sha256(prompt))`), host, requester, session ID,
   and TTL with its hardware-attested biometric Android Keystore key
   (`sm-f976u1`, `ecdsa-p256-sha256`, fingerprint `a2f05e761e62bd4d`), and
   secguard embeds that evidence in the minted token (`ko_dev`).
6. The helper redeems the session's single token and verifies it locally
   against BOTH the pinned secguard ML-DSA-65 key (issuer, audience, host,
   session, challenge, prompt digest, lifetime at most 60s, unseen `jti`) AND
   the root-only pinned phone keys in `/etc/ko-sudo/konmori-approval-keys.json`
   (exact mode `0400`, `root:root`, `konmori_approval_enabled: true`,
   `konmori_approval_require: true`, `konmori_approval_origin: https://secguard.up.railway.app`,
   unseen `ko_dev` replay key).
7. Exit 0 only if all of that passed. Otherwise it revokes the session and
   fails.

`timestamp_timeout=0` (no cached approvals) and `passwd_tries=1` (a deny never
re-rings) are unchanged.

### When the fallback opens

| Outcome | PAM result |
| --- | --- |
| Approved, token verifies | success, nothing else asked |
| Denied, no answer within 125s, Ctrl-C | fail |
| Refused by the helper (options, `VAR=`, too long, unknown binary) | fail |
| Token fails verification, including a rotated or mismatched key | fail |
| secguard answers 4xx (wrong request secret, 429, too many pending) | fail |
| Transport failure or 5xx on a Linux virtual console or Unix98 PTY | password fallback |
| Same outage without a controlling terminal | fail |
| Missing or broken helper configuration | fail |

`pam_exec` reports every nonzero exit the same way. Only a secguard outage
(exit 2) on an eligible terminal creates a root-only marker under
`/run/ko-sudo/fallback/<sudo pid>`. The helper records the start time and
controlling terminal from `/proc` at entry. The requisite `fallback-gate`
consumes the marker, checks its age and the same PID, start time and terminal,
then displays the full command. Only then does `pam_unix.so` check the
invoking user's password. `pam_faillock.so` tracks failures on this path alone.

What an agent can still do about it:

- It cannot write the marker (`/run/ko-sudo` is root `0700`) and cannot reach
  the fallback by flooding secguard (a 429 is a refusal; the host budget is not
  shared with agents anyway).
- It cannot switch the network off: polkit denies every NetworkManager action
  to `sauyon` (`11-ko-no-network-control.rules`), and `/dev/rfkill` no longer
  carries the seat `uaccess` tag. (Group `network` no longer matters: no rule
  grants it anything.)
- A PTY does not prove human presence. An agent or GUI terminal can allocate
  one too. During an outage it still needs the password. Use a trusted SSH
  client or console and verify the command before typing it. Never enter the
  password in an agent-controlled terminal or provide it to an agent.
- `sudo -n` skips authentication and fails for commands requiring approval.
  The helper refuses `-S` and `-A`. A headless command can still request
  phone approval, but it cannot use the outage password path.

## Root-equivalent side doors

Phone-approved sudo means nothing while any of these stay open:

1. **polkit admin and sysupdate writes.** Closed: `10-ko-admin-root-only.rules`
   makes root the only admin identity, and the audit fails unless root's
   password is locked (`!` or `*` in `/etc/shadow`; an empty one fails too).
   `12-ko-no-sysupdate.rules` denies every mutating sysupdate action to non-root
   subjects instead of retaining systemd's `allow_active=yes` default. Explicit
   `addRule` grants such as `ko-panic-host` keep working, and `auth_self`
   actions (Bitwarden's unlock) are untouched.
2. **The nix trusted-user grant.** Removed on master (`9a81013`); the audit
   fails if it comes back. The daemon's builder configuration now comes only
   from the reviewed, root-fetched snapshot, never from a user-home file.
3. **Raw block-device write** (`disk`, or any group owning a writable disk
   node). `system/raw-disk.sh` refuses deploy while it holds.
4. **A Railway login on fujiwara** would let any agent read the signing seed
   and decide secret, or redeploy secguard. Never `railway login` on fujiwara;
   run every Railway step from another machine.
5. Flagged, not changed: **`tss`** membership plus a PCR 7-only LUKS TPM2
   token (disk-key exposure, not root by itself).
6. **Deploy's root boundary.** Credential JSON is parsed by root-owned
   `/usr/bin/jq`; only two strictly validated credential variables reach the
   user-side clean environment, and none is exported into root. Sops plaintext
   is passed as data on stdin, never sourced, evaluated, or placed in root
   command arguments. Tailscaled uses the distro's root-owned binaries; deploy
   no longer links or runs a user-built store path. The PAM helper remains
   pinned by sha256.

## Inventory: what ran sudo unattended (2026-12-18)

These sources were checked:

- `system/deploy` and the mise tasks in dotfiles and kube.
- Every `home.nix` service and script.
- The system and user systemd units on fujiwara.
- Orca's source.
- 60 days of `journalctl _COMM=sudo` on fujiwara: 427 invocations.

| Caller | What it ran | Needs root because | Now |
| --- | --- | --- | --- |
| `system/deploy` (owner, `mise run system:deploy`) | about 35 `sudo` calls: pacman, copies into `/etc`, udev, sysctl, nmcli, sshd, systemd, gcroots, secrets into `/etc` | It writes system state | **One** sudo for the whole privileged phase, running a fixed bootstrap that fetches the pushed commit from the forge into a root-owned snapshot. The phone shows the bootstrap text and the 40-hex commit. |
| `hypr-unstuck-lock` (`home.nix`) | `mkdir`/`ln` of `/run/wrappers/bin/unix_chkpwd` | It writes `/run` | Replaced by `system/etc/tmpfiles.d/ko-unix-chkpwd.conf`, created at boot and on deploy. The sudo branch in the script no longer triggers. |
| `mise run bootstrap` | `sudo -n` finalize, the Nix installer, `tailscale up` | First install | Unchanged. It only runs on a fresh host, under `install-base.sh`'s temporary `99-bootstrap` NOPASSWD file, and never on fujiwara again. |
| `mise run sops-fix` | `sudo rm -rf` of root-owned dirs in `$HOME` | Ownership repair | Interactive, so one approval each time it runs. |
| Agents, ad hoc (journal) | `cryptsetup`/`systemd-cryptenroll`, `crictl ps`, `journalctl -k`, `wg show`, `nmcli`, `wpa_cli`, `nft list`, `systemctl restart rke2-agent`, `reboot`, `tee /etc/...`, `rm -rf /opt/orca`, `pacman -Sy --dbpath ...` | Diagnostics and repairs | **Phone approval.** These are exactly the actions the owner should see. |
| quite-app tests, cities probes | `sudo -n true` (about 88 runs) | None. They check that `-n` exits. | It still exits, now with "password required", and never pages. |
| `panic:host` (sibling branch `panic-host-lockdown`) | `systemctl start ko-panic-host*.service` | Lockdown | polkit start-only rule, not sudo. Unaffected. |
| Orca, user units, timers | nothing | none | none |

No job has to run as root unattended, so `30-ko-nopasswd` grants nothing. To add
a rule, follow the rules in that file's header; `sudoers_narrow_ok` enforces
them. Prefer a fixed root unit with a polkit start-only rule, as
`ko-panic-host` does, over a sudoers line.

## Apply (owner), in this order

The first deploy assumes the request secret is new and unregistered.

0. **Open a root shell on a text console** (Ctrl+Alt+F3, log in, `sudo -i`) or
   over SSH *from another machine*. Reopen it after the reboot in step 4
   and keep it until step 7 passes. Avoid terminals controlled by agents.
1. **Generate the signing key on shiori** (Apple Silicon macOS) or another
   trusted x86_64 Linux workstation. Never sign in to Railway on fujiwara.
   Use a trusted checkout with Nix access to the private kube input, Git,
   OpenSSL, jq, SSH and the Railway CLI (flags checked with 5.85.0).
   Run from the dotfiles root with a clean public key path.

   ```sh
   scripts/ko-sudo-provision-offhost.sh --dry-run
   railway login
   scripts/ko-sudo-provision-offhost.sh --skip-request-secret
   ```

   The dry run discards its keypair and contacts neither SSH nor Railway.
   For first setup, step 5 creates the request secret. Also use
   `--skip-request-secret` when Railway already has it. **If the file exists
   and needs uploading**, omit that flag to fetch it via SSH and sudo
   (optionally `--host user@alias`). Only the SSH target changes. The allowed
   host remains fujiwara. Every live run generates a **new** signing key.

   The script pins kon-secguard production by ID, stages secguard variables
   without deploying, then installs only the public key. Record the live
   `kid` and fingerprint and run the printed Git commands. By default it
   unlinks the current directory, logs out and checks for an unauthorized
   response. Use `--keep-railway-login` for a batch including step 2, then
   unlink and log out yourself. On failure check for partial writes before
   deploying, and check your login. Use encrypted local storage since zero
   overwrites cannot guarantee erasure on APFS or SSDs.

   Manual equivalent for the first setup, in Bash on the same workstation
   after login and with Railway token overrides unset:

   ```bash
   (
     set -euo pipefail
     umask 077
     WORK=$(mktemp -d /tmp/ko-sudo.XXXXXXXX)
     trap 'dd if=/dev/zero of="$WORK/host-sudo-seed.b64" bs=44 count=1 conv=notrunc 2>/dev/null || true; rm -f "$WORK/host-sudo-seed.b64" "$WORK/host-sudo-pub.b64"; rmdir "$WORK"' EXIT
     case $(uname -sm) in
       'Darwin arm64') "$(nix build --no-link --print-out-paths .#ko-sudo-keygen)/bin/ko-sudo-keygen" "$WORK" ;;
       'Linux x86_64') "$(nix build --no-link --print-out-paths .#ko-sudo-approve)/bin/ko-sudo-approve" keygen "$WORK" ;;
       *) exit 1 ;;
     esac
     pin=(--project ee28ff13-a863-405f-bcfa-ec68e85d267f --environment 4e98d40d-afdb-4b68-a93b-5e81f6a7f14e)
     railway variable set "${pin[@]}" --service secguard --skip-deploys KO_AUTH_HOST_SUDO_HOSTS=fujiwara
     railway variable set "${pin[@]}" --service secguard --skip-deploys KO_AUTH_HOST_SUDO_SIGNING_SEED_B64 --stdin < "$WORK/host-sudo-seed.b64" >/dev/null 2>&1
     install -m 0644 "$WORK/host-sudo-pub.b64" system/ko-sudo/host-sudo-pub.b64
   )
   ```

   Commit and push `system/ko-sudo/host-sudo-pub.b64`.
2. **Ship ko-secguard.** Run
   `bash ops/railway/deploy.sh --secguard-only` from another machine. Check the
   log shows `host:sudo signer loaded kid=<the kid>` and `/readyz` is
   `ko_auth_operational: true`.
3. **Verify both paths before switching.** Check the enrolled phone's public
   key in `system/ko-sudo/konmori-approval-keys.json` and the signing public key
   from step 1. Run `bash tests/ko-sudo-pin.sh`. Confirm `passwd -S sauyon`
   reports an active local password and verify it in a separate trusted login.
   Preflight requires an unlocked password in `/etc/shadow`, `pam_unix.so` and
   `pam_faillock.so`. Arrange out-of-band recovery before the reboot
   in step 4 and verify access before deploying.
4. **Lock root's password and close the disk side door.** Run
   `sudo passwd -l root`. Then `homectl inspect sauyon` and
   `homectl update sauyon --member-of=<the list without disk>` (classic
   account: `sudo gpasswd -d sauyon disk`). **Reboot**: `Linger=yes` keeps
   agent processes alive across logout, holding the old groups.
5. **First deploy (generates the request secret).** Merge this branch to
   master, push, run `mise run system:deploy` from a terminal (NOPASSWD still
   applies; nothing rings). It generates `/etc/ko-sudo/request-secret`, the
   online self-test fails with 401, and it does **not** switch sudo. Then,
   from the trusted workstation, sign back in if necessary. Upload **only**
   the request secret with Railway token overrides unset:

   ```bash
   (
     set -euo pipefail
     umask 077
     f=$(mktemp /tmp/ko-request.XXXXXXXX)
     trap 'dd if=/dev/zero of="$f" bs=64 count=1 conv=notrunc 2>/dev/null || true; rm -f "$f"' EXIT
     ssh -o BatchMode=no fujiwara sudo cat /etc/ko-sudo/request-secret 2>/dev/null \
       | jq -Rsej 'select(test("\\A[0-9a-fA-F]{64}\\z"))' > "$f"
     railway variable set --project ee28ff13-a863-405f-bcfa-ec68e85d267f \
       --environment 4e98d40d-afdb-4b68-a93b-5e81f6a7f14e --service secguard \
       --skip-deploys KO_AUTH_HOST_SUDO_REQUEST_SECRET --stdin < "$f" >/dev/null 2>&1
   )
   ```

   On success, redeploy secguard (`ops/railway/deploy.sh --secguard-only`).
6. **Second deploy (switches).** `mise run system:deploy` again. The self-test
   now gets 404 (secret accepted), and deploy installs the pinned helper, PAM,
   sudoers, the polkit and udev rules, then runs the audit. Anything missing is
   named and nothing is switched; the audit then fails on the old NOPASSWD line
   until it is fixed.
7. **Verify** (keep the step-0 shell):
   1. `sudo -k; sudo -n true` prints `a password is required`, no push.
   2. `sudo true` rings `[ko-auth SUDO] root on fujiwara`; the body shows
      `Runs: "/usr/bin/true"`. Approve with biometrics. It succeeds without a password.
   3. `sudo true` again, Deny: fails at once, no password prompt;
      `faillock --user sauyon` shows nothing new.
   4. `sudo LD_PRELOAD=/tmp/x.so true` and `sudo -E true` are refused.
   5. `pkexec true` and `run0 true` fail without offering your password.
   6. `nmcli networking off` from a GUI terminal is refused.
   7. During a controlled secguard outage, keep SSH and the recovery shell
      connected. Do **not** disable networking on a remote server. From a
      trusted client, run `ssh -t fujiwara sudo true`. Check the displayed
      command. A wrong password must fail and the correct password on a fresh
      invocation must succeed. Repeat on a virtual console if available.
   8. During the same outage, `ssh -T fujiwara sudo true` and
      `ssh -t fujiwara sudo -n true` must fail without a password prompt.
      Restore secguard and repeat the approval and denial checks.
   9. `nix store info` says `Trusted: 0`.
8. Close the root shell.

## Recovery

- **Secguard outage.** Use a trusted interactive SSH session
  (`ssh -t fujiwara`) or a text console, read the command and enter your
  Linux password. Keep networking up for remote access.
- **Secguard answers but sudo fails, the phone is unavailable, or local
  configuration is broken.** There is no password fallback. Use the retained
  root shell or out-of-band recovery to repair the phone or configuration.
- **Rolling back to password sudo.** From a root shell:

  ```sh
  printf '#%%PAM-1.0\nauth include system-auth\naccount include system-auth\nsession include system-auth\nsession optional pam_systemd.so class=none\n' > /etc/pam.d/sudo
  rm /etc/polkit-1/rules.d/10-ko-admin-root-only.rules /etc/polkit-1/rules.d/11-ko-no-network-control.rules
  ```

  then revert the change in git.
- **Both authentication paths unavailable.** Boot the Arch ISO, unlock LUKS with the
  passphrase or recovery key, `arch-chroot`, restore `/etc/pam.d/sudo` as above.
- **Rotating the signing key.** Generate a new seed (step 1), set it on
  Railway, redeploy secguard, then commit the new public key and run deploy in
  the same sitting. In between, every sudo **fails outright** (the token does
  not verify against the old pinned key; that is not an outage). Do it with a
  recovery root shell open.
- **Updating the helper.** After changing the kube input or local helper patch, run
  `tests/ko-sudo-pin.sh --update`, review, commit. deploy refuses any helper
  binary that does not match the pin.

## For agents

- Run `sudo <cmd>`, one command per approval. A plain `sudo` waits up to about
  two minutes for the owner.
- Never use `sudo -n` to try for root. It always fails.
- Do not wrap work in `sudo bash -c '…'`, pass `VAR=` assignments, or use
  options other than `-u -g -H -i -s -k`: they are refused or will be denied.
- Pass secrets via files or stdin. Redaction on the prompt is pattern-only.

## Crypto

- Approval tokens (secguard -> host): **ML-DSA-65** (FIPS 204), verified in-house.
- Phone biometric approval (`ko_dev`, phone -> host): hardware-attested
  biometric Android Keystore **`ecdsa-p256-sha256`** (`sm-f976u1`, fingerprint
  `a2f05e761e62bd4d`, pinned in `/etc/ko-sudo/konmori-approval-keys.json`,
  `root:root` mode `0400`), binding the complete rendered prompt
  (`CanonicalHostSudo(sha256(prompt))`), session ID, host, requester, and TTL
  so a compromised secguard alone cannot forge or alter a `host:sudo` approval.
- Transport to Railway: TLS (Go offers X25519MLKEM768).
- Outage fallback uses the local Linux password. For remote use, SSH protects
  the terminal connection.
