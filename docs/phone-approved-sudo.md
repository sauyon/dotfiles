# Phone-approved sudo on fujiwara

fujiwara is unattended and every Orca agent runs on it as `sauyon`, a `wheel`
member. Until this change `/etc/sudoers:128` (hand-edited 2026-05-25, never
managed) read `%wheel ALL=(ALL:ALL) NOPASSWD: ALL`, so every agent had root.

Now:

| Path to root | What it takes |
| --- | --- |
| `sudo <cmd>` (normal) | The owner taps **Approve sudo (1x)** on `oriko`. The prompt shows the exact command (secret-looking arguments redacted), the process chain that asked (with the Orca session id) and the cwd. The approval is valid for that one invocation only. |
| `sudo -n <cmd>` | Fails at once with `a password is required`. It never pages the phone, so probes are harmless. |
| A deny, an unanswered prompt, or a token that fails verification | Nothing. sudo fails outright, with no key or password prompt. |
| `sudo` while ko-secguard or the network is down (no HTTP response, or a 5xx) | The console fallback: a touch of an enrolled hardware key **and** then the account password, at the machine. |
| `30-ko-nopasswd` rules | None today. See "Inventory". |

The pieces:

- `system/ko-sudo/`: `/etc/sudoers`, the `sudoers.d/` files, `/etc/pam.d/sudo`, and
  the helper's `config.json` template. All are installed by `system/deploy` on
  fujiwara only.
- `system/ko-sudo.sh`: the installer. It runs a preflight, installs the files
  atomically, validates them with `visudo`, rolls back on failure, and audits
  the result.
- `system/sudoers.sh`: the NOPASSWD gate, plus a stricter lint for narrow rules.
- `nix/ko-sudo-approve.nix`: builds the PAM helper from kube
  `images/secguard/cmd/ko-sudo-approve`. The protocol and threat model are in
  kube `docs/ko-auth.md`, under "host:sudo".
- `tests/ko-sudo.sh`: run it in the sandbox, as described in its header.

## How one approval works

1. sudo's PAM stack runs `ko-sudo-approve` as root.
2. The helper reads the parent sudo's argv from `/proc`.
3. It derives a challenge from a secret nonce it keeps in memory.
4. It opens a `host:sudo` session on ko-secguard, using the root-only
   `/etc/ko-sudo/request-secret`. The agents' `WEBHOOK_SECRET_AGENT` cannot open,
   read, mint or revoke this kind of session.
5. The phone rings and the owner taps Approve.
6. The helper redeems the session's single token.
7. It verifies the token locally against the ML-DSA-65 public key pinned in
   `/etc/ko-sudo/config.json`. The token must match:
   - the issuer and audience;
   - this host and this session;
   - this challenge;
   - a lifetime of at most 60s;
   - a `jti` the helper has not seen before.
8. It exits 0 only if all of that passed. An approval is sufficient on its own:
   no key and no password follow it. On any other outcome it exits non-zero and
   revokes the session.

### When the fallback opens

| Outcome | PAM result |
| --- | --- |
| Approved, token verifies | success, nothing else asked |
| Denied on the phone | fail, stack ends |
| No answer within 125s, or Ctrl-C | fail, stack ends |
| Token fails verification (key, host, session, challenge, lifetime, replay) | fail, stack ends |
| secguard answers 4xx: refused, rate limited (429), too many pending | fail, stack ends |
| No HTTP response (DNS, TCP, TLS, timeout) or a 5xx, at any step | **fallback**: key touch, then password |
| This host's helper config is broken (ownership, wrong host, bad URL) | **fallback** |

pam_exec reports every non-zero exit the same way, so the helper cannot pass
this decision to PAM in its exit code. Instead, only for the two fallback rows,
it writes a marker `/run/ko-sudo/fallback/<sudo pid>`. The directory is root
only, and the marker records the sudo process's start time. The next PAM line,
`ko-sudo-approve fallback-gate`, succeeds only for a marker of its own parent
sudo that matches the start time and is under five minutes old, and it deletes
the marker. Without a marker, that `requisite` line ends the stack.

What an agent can and cannot do about it:

- It cannot write the marker: `/run/ko-sudo` is root `0700`.
- It cannot reach the fallback by flooding secguard: a 429 is a refusal, not
  an outage.
- It **can** force an outage by cutting fujiwara's network. `sauyon` is in group
  `network`, so `nmcli networking off` works for it. Even then the fallback needs
  a physical touch of an enrolled key before the password is even asked, so the
  most it gains is a `touch your key` prompt nobody is there to answer.
  Removing `sauyon` from `network` would close even that; it is not done here.

`timestamp_timeout=0` means an approval never turns into a few minutes of root
on that tty. `passwd_tries=1` means a deny does not ring the phone again. Both
are unchanged.

## Inventory: what ran sudo unattended (2026-12-18)

These sources were checked:

- `system/deploy` and the mise tasks in dotfiles and kube.
- Every `home.nix` service and script.
- The system and user systemd units on fujiwara.
- Orca's source.
- 60 days of `journalctl _COMM=sudo` on fujiwara: 427 invocations.

| Caller | What it ran | Needs root because | Now |
| --- | --- | --- | --- |
| `system/deploy` (owner, `mise run system:deploy`) | about 35 `sudo` calls: pacman, copies into `/etc`, udev, sysctl, nmcli, sshd, systemd, gcroots, secrets into `/etc` | It writes system state | **One** sudo for the whole privileged phase. The script re-runs itself under one `sudo` and still runs sops and nix as the user. That is one phone approval, which shows the script's path. |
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

## Root-equivalent side doors

Phone-approved sudo means nothing while any of these stay open:

1. **The nix trusted-user grant.** master `9a81013` removed it from
   `nix-conf/nix.custom.conf` on every host. `ko_sudo_audit_host` fails deploy
   if `/etc/nix/nix.custom.conf` or `/etc/nix/nix.conf` grants it again.
2. **Raw block-device write.** That means membership of `disk`, or of any group
   owning a group-writable disk node. On 2026-12-18 `sauyon` was in `disk`.
   master's `system/raw-disk.sh` refuses deploy while that holds. It reads
   `id -nG`, so it also catches homed `memberOf`. With this change the check
   runs before deploy's single sudo, and again in the root phase for the
   deploying user.
3. Flagged, not changed: membership of **`tss`**. deploy adds it for the
   gnome-keyring unseal. The LUKS TPM2 token is sealed to PCR 7 only, so a
   process in `tss` can probably ask the TPM to unseal the volume key while the
   machine is booted. That is not root by itself, but it is disk-key exposure.
   Consider a PIN or extra PCRs on that token.
4. Flagged, not changed: **polkit `auth_admin`**. This covers `pkexec`, `run0`
   and `systemctl` with admin rights. It authenticates through
   `/etc/pam.d/polkit-1`, where a **fingerprint is `sufficient`**. If an agent
   starts such a dialog, one finger on the reader answers it. That path does
   not go through the phone.
5. Flagged: kube `kube:breakglass` reaches cluster-admin, which can schedule a
   privileged pod onto fujiwara. That is already phone-only.

## Apply (owner), in this order

Each step comes before the one that could lock you out. **Steps 1–5 change
nothing about how sudo behaves.** Expect about 45 minutes in total, most of it
waiting on Railway and `hms`.

0. **Open a root shell now and keep it open until step 8.** Run `sudo -i` in a
   terminal of its own, while NOPASSWD still exists. It is the undo button.

1. **Generate the signing key on another machine.** Use the owner's workstation,
   not fujiwara. From the dotfiles branch:

   ```sh
   bin=$(nix build --no-link --print-out-paths .#ko-sudo-approve)/bin/ko-sudo-approve
   ( umask 077; WORK=$(mktemp -d); chmod 700 "$WORK"
     trap 'shred -u "$WORK"/host-sudo-seed.b64 2>/dev/null; rm -rf "$WORK"' EXIT
     "$bin" keygen "$WORK"
     railway variable set --service secguard KO_AUTH_HOST_SUDO_SIGNING_SEED_B64 --stdin < "$WORK/host-sudo-seed.b64"
     cp "$WORK/host-sudo-pub.b64" system/ko-sudo/host-sudo-pub.b64 )
   ```

   Write down the printed `kid`. Commit `system/ko-sudo/host-sudo-pub.b64`; it
   is a public key.

2. **Create the request secret.** It goes to Railway and into sops, and never
   onto argv:

   ```sh
   ( umask 077; WORK=$(mktemp -d); trap 'shred -u "$WORK"/s 2>/dev/null; rm -rf "$WORK"' EXIT
     openssl rand -hex 32 | tr -d '\n' > "$WORK/s"
     railway variable set --service secguard KO_AUTH_HOST_SUDO_REQUEST_SECRET --stdin < "$WORK/s"
     jq -Rs . < "$WORK/s" | mise run sops -- set --value-stdin secrets.yaml '["hostSudoRequestSecret"]' )
   railway variable set --service secguard KO_AUTH_HOST_SUDO_HOSTS=fujiwara
   ```

3. **Ship ko-secguard.**
   1. Merge kube `phone-approved-sudo` (Go 1.27 for `crypto/mldsa`).
   2. Run `bash ops/railway/deploy.sh --secguard-only`.
   3. Check the deploy log for `host:sudo signer loaded kid=<the kid from step 1>`.
   4. Check that `/readyz` is still `ko_auth_operational: true`.

4. **Enrol the hardware keys at the console.** Do both YubiKeys. pam_u2f is
   USB-local, so a remote session will not do. pacman installs `pam-u2f` in
   step 6; to enrol before that, run `sudo pacman -S pam-u2f` here.

   ```sh
   pamu2fcfg -u sauyon -o pam://fujiwara -i pam://fujiwara > /tmp/u2f    # touch key 1
   pamu2fcfg -n -o pam://fujiwara -i pam://fujiwara >> /tmp/u2f           # touch key 2
   tr -d '\n' < /tmp/u2f > /tmp/u2f.1 && echo >> /tmp/u2f.1               # one line: sauyon:<k1>:<k2>
   sudo install -D -m 0644 -o root -g root /tmp/u2f.1 /etc/ko-sudo/u2f_keys && rm /tmp/u2f /tmp/u2f.1
   ```

5. **Close the disk-group side door.** deploy refuses to run until you do, and
   it explains why.
   1. Check what actually needs the group.
   2. `sauyon` is a homed account, so run `homectl inspect sauyon` and then
      `homectl update sauyon --member-of=<the list without disk>`. On a classic
      account, run `sudo gpasswd -d sauyon disk` instead.
   3. Log out and back in, or reboot, before step 7, so that running agents
      lose the group.

6. **Deploy the dotfiles change.**
   1. Merge this branch to master.
   2. Run `mise run system:deploy` from a terminal. NOPASSWD still applies, so
      nothing rings.
   3. deploy runs a preflight, then installs the helper, PAM and sudoers.
   4. It runs the audit: no NOPASSWD: ALL anywhere, and no nix trusted-user.
   5. If anything is missing, deploy names it and fails at the end. The old
      NOPASSWD line stays and the audit flags it. Fix it and re-run.

7. **Verify in a new terminal**, keeping the root shell from step 0:
   1. Run `sudo -k; sudo -n true`. Expect `a password is required` and no push.
   2. Run `sudo true`. The phone shows `[ko-auth SUDO] root on fujiwara`.
      Approve, and the command succeeds.
   3. Run `sudo true` again and Deny. It fails at once, with no key or password
      prompt. Check `faillock --user sauyon` shows no new failure.
   4. Test the fallback at the console. In the root shell, block secguard:
      `nft add table inet kosudotest; nft add chain inet kosudotest o '{ type filter hook output priority 0; }'; nft add rule inet kosudotest o tcp dport 443 reject`.
      Run `sudo true`. Expect `secguard unreachable`, then a prompt to touch the
      key. Touch it, enter the password, and the command succeeds.
   5. Run `sudo true` again with the block still in place, and do not touch
      the key. It fails with no password prompt and no faillock count.
   6. Remove the block: `nft delete table inet kosudotest`.
   7. Check that `nix store info` says `Trusted: 0`.
   8. From an agent, run `sudo true`. The prompt names the agent's
      `claude(…) [orca xxxxxxxx]` chain.

8. Close the root shell.

## Recovery

- **Secguard or the network is down, and you are at the machine.** Run `sudo`.
  It prints `secguard unreachable …` and then `touch your hardware key, then
  enter your password`. Touch the key, then enter the password.
- **The phone is lost or dead, but secguard is up.** There is no fallback for
  this on purpose: an unanswered prompt is not an outage. Use the root shell if
  one is open, or the ISO recovery below. To force the fallback deliberately at
  the console, block secguard as in apply step 7.4.
- **Secguard is down and you are only on SSH.** This is a known gap: pam_u2f
  cannot use a key that is plugged in somewhere else. Wait for Railway, use the
  console, or JetKVM plus someone at the machine. Follow-up: a second remote
  factor that does not depend on secguard. One option is the Authentik WebAuthn
  step-up, as kubectl uses it, verified locally. That path is classical RS256.
- **A phone deny loops or the phone rings repeatedly.** That should not happen,
  because `passwd_tries=1`. If it does, use the kill switch (`panic:agents`).
  It revokes every pending and approved `host:sudo` session along with the rest.
- **Roll back to password sudo.** From a root shell:

  ```sh
  printf '#%%PAM-1.0\nauth include system-auth\naccount include system-auth\nsession include system-auth\nsession optional pam_systemd.so class=none\n' > /etc/pam.d/sudo
  ```

  Then revert the change in git. A deploy on the reverted tree no longer manages
  sudoers. Password sudo then works for wheel: the managed files require
  authentication but no longer insist on the phone.
- **Both keys are lost and secguard is down.** Boot the Arch ISO, unlock LUKS
  with the passphrase or recovery key, `arch-chroot`, and restore
  `/etc/pam.d/sudo` as above.
- **Rotating the signing key.** Repeat step 1 and redeploy secguard, then commit
  the new public key and run deploy in the same sitting. A `sudo` attempted
  between the two falls through to the break-glass.

## For agents

- Run `sudo <cmd>`, one command per approval. A plain `sudo` waits up to about
  two minutes for the owner.
- Never use `sudo -n` to try for root. It always fails now.
- Do not wrap work in `sudo bash -c '…'` to get several things approved at once.
  The owner sees the whole string and will likely deny it.
- Secrets on a sudo command line are redacted from the prompt by pattern only.
  Pass secrets via files or stdin, as always.

## Crypto

- Approval tokens are **ML-DSA-65** (FIPS 204). They are verified in-house by
  `ko-sudo-approve`.
- Transport is TLS to Railway. Go offers X25519MLKEM768.
- The break-glass `pam_u2f` assertion is **classical** (FIDO2 ECDSA P-256 or
  Ed25519). It is local only, and no PQ FIDO2 authenticators exist yet.
- Nothing else asymmetric is introduced.
