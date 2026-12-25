# dotfiles

> **GitHub is a mirror.** The canonical repo is
> [forge.ko.ag/sauyon/dotfiles](https://forge.ko.ag/sauyon/dotfiles), a Forgejo
> instance that push-mirrors every branch here on each push, with an 8h fallback
> sync. The mirror is one-way: a pull request opened on GitHub cannot be merged,
> and issues there are not watched.

Home Manager configuration for `sauyon`.

## New machine setup

For a blank machine (ISO, disk, base Arch install), see
[docs/new-host.md](docs/new-host.md). The steps below assume Arch is already
running.

```bash
# 1. Clone into ~/devel/dotfiles — from the forge, not the GitHub mirror, so
#    `origin` is the remote `hms` pushes to and polls for CI. Anonymous HTTPS
#    clone works; no forge login is needed until the first push.
mkdir -p ~/devel
git clone https://forge.ko.ag/sauyon/dotfiles.git ~/devel/dotfiles

# 2. If this is a new host, add a homeConfigurations entry for it in flake.nix
#    (hostname, gui, gpu). Otherwise the matching entry already exists.

# 3. Install Nix
curl --proto '=https' --tlsv1.2 -sSf -L https://install.determinate.systems/nix \
  | sudo sh -s -- install --no-confirm

# 4. Source Nix and trust mise
. /nix/var/nix/profiles/default/etc/profile.d/nix-daemon.sh
mise trust ~/devel/dotfiles/mise.toml

# 5. Apply (flake attr matches hostname)
nix run github:nix-community/home-manager -- switch --flake ~/devel/dotfiles#$HOST
```

After the first switch, `home-manager switch` is available directly.

## Applying changes: `hms`

`hms` is the normal way to switch. It does **not** build locally by default — it
pushes, waits for the commit's CI run, then switches, which turns the switch into
a download of the closure the runner already built and pushed to attic.

```bash
hms              # push, wait for the run, then switch
hms --local      # skip CI and build here (the old `home-manager switch` alias)
```

Things it deliberately refuses rather than works around:

- **A dirty tree.** CI builds a pushed commit, so an uncommitted switch is one CI
  can never reproduce. Commit, or use `--local`.
- **A diverged checkout.** If `origin/master` has commits you do not have and
  you have commits it does not, it says so and stops — rebasing is your call,
  and waiting on a run for a SHA that is not `origin/master` would be waiting
  on the wrong build. Strictly behind, on master, is not a decision at all: it
  fast-forwards to the fetched SHA and carries on. (Strictly behind on any
  other checkout — another branch, a detached HEAD — still stops.)

It falls back to a local build, with a note, when the host has no CI job (mari)
or when the commit touched nothing `nix-home.yml`'s `paths:` filter matches. On a
red run it prints the job's actual `error:` lines, not just a status.

Why this is worth a wait: see `docs/ci-nix-home.md`. The short version is that
the runner has far more of everything than these boxes, and its output is
bit-identical to what a local build would produce.

## Checking changes: `hmeval`

`hmeval` answers "does this still evaluate?" without building anything, and
unlike `hms` it is happy with a dirty tree.

```bash
hmeval                 # every host, locally, bounded to two cores
hmeval utsuho          # just this one
hmeval --ci            # same question, on the runner
hmeval --tests         # run tests/*.sh on the runner (implies --ci)
```

Local is the default and cannot turn into a build: it passes `--max-jobs 0`, so
nix substitutes or stops. If it stops, the answer needs a builder and `--ci` is
one flag away — that pushes your working tree, uncommitted edits included, to a
throwaway `eval/<host>` branch and reads the result back out of CI.

Details, and the contract between the script and `.forgejo/workflows/nix-eval.yml`:
`docs/ci-nix-eval.md`.

## Tests

Nothing here has a suite. Two things earn one, and a case has to fail silently
either way — anything you would notice the first time you used it does not:

  * **Logic that is a model of someone else's.** A comment claiming the model is
    right proves nothing; rename the thing upstream and nix still builds.
  * **An operation that cannot be taken back.** Removing a kid from the
    published JWKS de-authorises the fleet instantly, and every visible signal
    stays green while it happens.

Host-membership lists and package-build smoke tests used to be in here and are
not any more: a drifted host gate shows up the first time you run the tool, and
what a build produced belongs to that derivation's own `installCheckPhase`,
where it gates the build instead of being checked after the fact.

```bash
./tests/hyprlock-faillock.sh     # builds the script, then drives 33 cases
./tests/system-packages.sh       # sources system/pacman.sh, drives 29 cases
./tests/nix-command-not-found.sh # nix-index-database + command-not-found across all hosts, plus live zsh/bash handler checks
./tests/net-tools.sh             # each net command against the package shipping it, per host
./tests/cjk-fonts.sh             # CJK font in every host, and fontconfig sees ja/ko/zh
./tests/symbol-fonts.sh          # gap-only Noto Sans Symbols 2 per host: yields to exactly the profile's fonts, covers ⏵, emoji stay colour
./tests/orca-gui-unsandboxed.sh  # orca's children see the host; headless render, sandboxed renderers; serve dies with its CLI
./tests/ligature-nerd-font.sh    # JetBrainsMono Nerd Font installed, with powerline glyphs and ligatures (calt)
./tests/brotli-cve-2026-111497.sh # every node in the profile loads a libbrotlidec with the fix
./tests/system-secrets.sh        # sources system/secrets.sh, drives 32 cases
./tests/raw-disk-guard.sh        # sources system/raw-disk.sh with stub id/stat, drives 18 cases
./tests/thermald-setup.sh        # drives 8 cases against system/thermald-setup
./tests/ghostty-p10k-prompt.sh   # drives 13 cases against the live zsh config
./tests/zsh-compinit-once.sh     # drives 4 cases against the live zsh config
./tests/hms-ci-poll.sh           # drives 29 cases against the built hms
./tests/hmeval.sh                # drives 38 cases against the built hmeval
./tests/orca-agent-hooks.sh      # Orca's Claude + Cursor hooks on every Orca host, generated from this Orca
./tests/orca-cli-skills.sh       # orca-ide/orca are the CLI, the GUI is orca-ide-app, skills match this Orca's manifest; GUI argv flags (ozone, password-store)
./tests/hyprland-zen-popup.sh    # drives 9 cases against the live generated hyprland.lua
./tests/polkit-agent.sh          # evaluates 5 hosts + a synthetic one, 17 cases
./tests/ko-panic-host.sh          # fixed units + polkit + generated scripts + deploy race; bwrap + KUBE_PANIC_NFT only
./tests/insecure-packages.sh     # 2 cases per host, plus mari's darwin system
./tests/gnome-keyring-seal.sh    # builds the script, drives 14 cases with stub tpm2
./tests/elephant-reindex.sh      # renders each walker host's unit, plus sd-switch's job type
./tests/hyprlock-pending-race.sh # reads the pinned hyprlock source, 5 cases
./tests/hyprland-graceful-exit.sh # drives the built script under a stub hyprctl
./tests/bootstrap-ssh-finalize.sh # drives install/finalize-ssh.sh, stubbed systemctl
./tests/kon-wireguard-profile.sh # sources system/network.sh, drives 39 cases incl. PSK carry-over and route isolation
./tests/ssh-pqc.sh               # sshd 05-pqc.conf and evaluated client PQC rules, 15 cases
./tests/claude-main-edit-guard.sh # drives the evaluated PreToolUse hook, 19 cases on throwaway repos
./tests/nur-pin.sh               # NUR pin is on main, not master; zen bitwarden within 6 months of desktop, per host
./tests/emacs-treesit-init.sh    # built emacs + grammars, init with an empty elpa, 4 cases

# The WIF kit. These guard the trust root, so most are offline and static on
# purpose: `wif-tpm.sh` is the only one that talks to Google, and it does a real
# token exchange with the superseded file key on every run (see its header).
./tests/sops-recipients.sh       # .sops.yaml's one key group, and what secrets.yaml is encrypted to
./tests/migrate-cryptomator-to-keepass.sh # KDBX 4 Argon2id recovery-vault migration, round-trip & safety guards
./tests/wif-jwks.sh              # jwks-remove-kid.py's refusals, on crafted files
./tests/wif-publish-guard.sh     # jwks-publish-guard.py, the de-authorise-the-fleet preflight
./tests/wif-sts-classify.sh      # sts-classify.py: accepted vs rejected vs void
./tests/wif-keygen.sh            # device-keygen.sh: the key path the system signs with
./tests/wif-admin-setup.sh       # static contracts on the trust-root publisher
./tests/wif-revoke-kid.sh        # revoke-kid.sh: measurement contracts + a stubbed gcp:admin publish
./tests/wif-tpm.sh               # the TPM device key, and whether the old one is revoked
```

`patches/hyprlock-fix-lost-finished-event.patch` works around
[hyprwm/hyprlock#1071](https://github.com/hyprwm/hyprlock/issues/1071): the lock
screen's clock freezes at whatever it showed a few seconds after locking,
because `CAsyncResourceManager::enqueue()` hands the resource to the gatherer
thread before attaching the listener that would notice it finished. The test
exists for the *un*-patching: case 1 reads the source nixpkgs pins and fails the
day upstream reorders those statements itself, which is the only thing that
would otherwise tell you the patch has quietly become a no-op. When it fails,
delete the patch, its entry in `home.nix`, and the test.

`hyprlock-faillock` (in `home.nix`) reproduces pam_faillock's two tally windows
to tell the lock screen whether the account is locked out. The cases drive the
real built script through its `FAILLOCK_BIN` / `FAILLOCK_CONF` / `FAILLOCK_USER`
seams, so a stub reader supplies synthetic tally records -- no real failed
logins, no waiting out a real ten-minute lockout.

`system/pacman.sh` holds the parts of `system/deploy`'s package convergence that
model someone else's rules: the list format plus the per-host overlay, and the
single `Include` line appended to `/etc/pacman.conf` (whole-line matched, so the
stock config's commented-out examples don't read as "already enabled"). The
cases source it and run against a temp tree through its `SUDO` seam, then hand a
copy of this host's real `pacman.conf` to `pacman-conf` to confirm pacman does
glob an `Include` and does register a `[multilib]` section reached through one --
the assumption the whole drop-in design rests on. Nothing writes to `/etc`, and
no case needs root.

`system/secrets.sh` holds `system/deploy`'s sops half, and exists because both
of its bugs were silent. The credential is per-host — a WIF host has no
decryption key on disk at all — and `home.nix` already decides that in
`sops.environment`, so the helper reads it back out of the flake rather than
keeping a second copy of the host list in bash. `PATH` is dropped from that
attrset: sops-nix sets it empty for its own sandboxed activation, and inheriting
it would blank deploy's. The other half is ordering: the old
`sops | sed | sudo install /dev/stdin` ran concurrently, so a failed decrypt had
already truncated the destination, which is how `shiori` ended up with a 0-byte
`/etc/determinate/netrc.custom` that looked provisioned while every later step
never ran. Decrypting into a variable first fixes that and costs an `xtrace`
exposure the pipeline never had, so tracing is suppressed for the secret's
lifetime — `bash -x system/deploy` would otherwise print the attic token and the
mari SSH private key. The cases pin all of it through `SUDO`/`SOPS`/`NIX`/`JQ`
seams, including that an explicit credential override does *not* enable
`GOOGLE_EXTERNAL_ACCOUNT_ALLOW_EXECUTABLES`, which is a code-execution interlock
and not a compatibility flag.

`system/thermald-setup` (run from `system/deploy`) is the *enable* half that a
package list cannot express: `pacman -S` installs a unit, it does not start one.
Which hosts want thermald is decided upstream of it, by `thermald` appearing in
`system/packages.<host>` — so the script's own gate is just "is it installed",
and a host whose list never asked for it is one it never touches. The cases drive
the real script with stub `pacman`/`sudo`/`systemctl` on `PATH`, asserting both
halves: a host without the package does nothing at all, and a converged host
escalates zero times.

The `_ghostty_saved_ps1` priming in `zsh.nix` is a model of ghostty's
`ghostty-integration`: it pre-sets variables private to that script so its own
`ps1_changed` guard fires on the first precmd, which is what stops the PS1
rewrite that corrupts powerlevel10k's `PROMPT` into a literal `}}`. Rename those
variables upstream and nix still builds, `hms` still succeeds, and the only
symptom is the artifact coming back. The cases render the *live generated* config
in a pty and assert the `}}` is gone with the line and still returns without it,
so a workaround that has quietly stopped working fails out loud, and so does one
that has become unnecessary.

Which of the two shell startup paths is involved is the subtle part, and the
cases pin it down rather than assuming: the artifact only appears when the
integration is sourced from `.zshrc`, after p10k, and never when ghostty hands
the shell over via `ZDOTDIR` before it. Driving that second path takes
`SHELL=/bin/sh`, because `script -c` otherwise runs the command through zsh and
that outer shell quietly eats the handoff -- so two cases check the paths are
still distinct before the rest trusts them.

`hyprpolkitagent` (in `home.nix`) is the unit whose absence is silent: polkit has
no prompt of its own, so with no agent registered it refuses every `auth_self`
action outright — no dialog, nothing in polkitd's journal. That is what makes
`fprintd-enroll` fail on a fresh box and what would make Bitwarden's "unlock with
system authentication" fail the same way, which in turn means
`system/etc/pam.d/polkit-1` is never reached and its fingerprint wiring reads as
broken when it is only unreachable. `pkexec` hid this for a long time by carrying
its own text agent. The cases evaluate the flake's home configs rather than the
running host: that the unit exists on a `gui = true` host, that its `ExecStart`
goes through both `nixGL` and the `withHostNss` join, that `Install.WantedBy` is
set so a `.wants` link actually gets made, that `Restart`/`RestartSec`/
`StartLimitIntervalSec` are pinned as one trio, and that headless and Darwin hosts
get no unit at all. The trio is arithmetic, not taste: systemd's 100ms default
burns this host's five-attempt budget in half a second and gives up for the
session, while a 5s delay overcorrects so far that the limiter becomes
*unreachable* and a permanently broken agent restarts forever reading
`active (running)`. Both ends of that reproduce the very silence the unit removes,
so the window is widened until five failures stick. An eval that *fails* aborts
the run rather than being read as "the unit is absent", which is what the gating
cases would otherwise have called a pass.

Which GL stack a desktop host's nix GUI apps get is one decision, `glWrapper`, with
two consumers that are reached by different code paths: `targets.genericLinux.nixGL.defaultWrapper`
for everything going through `config.lib.nixGL.wrap` (ghostty, hyprlock,
hyprpaper), and the `nixGL` shim for hyprpolkitagent's `ExecStart` and the `nixGL` on
PATH. It is derived from `machine.gpu` and **refuses** a value it has no wrapper
for. nixgl's mesa wrapper is *named* `nixGLIntel` but covers AMD too (radeonsi
ships in mesa's `lib/dri`), so utsuho is correctly served by it and has a case
pinning that literally. A proprietary driver is not, and quietly handing it mesa
reproduces the EGL abort above — invisible until someone tries to render. So a
**desktop** host declaring `gpu = "nvidia"` fails to evaluate, naming the gpu and
the host, until both consumers are wired up; a headless one is unaffected, since
nothing forces `glWrapper` there (fujiwara already carries `gpu = "amd"` with
`gui = false`).

Testing that refusal takes a host that does not exist, and the obvious shortcut is
vacuous: asserting `defaultWrapper = "mesa"` on a real host passes whether or not
`home.nix` sets it, because `"mesa"` *is* home-manager's default — so the case
cannot tell the wired-up state from the drift it was written to catch. Instead the
cases inject a synthetic `machine` through `extendModules`, overriding the
`extraSpecialArgs` `flake.nix` passes in, and require `gpu = "nvidia"` to be refused
by **both** consumers, with a `gpu = "amd"` control so a refusal can't pass just
because evaluation is broken. Verified by deleting the `defaultWrapper` assignment:
the old pins stayed green, the linkage case goes red.

`insecure-packages` is the odd one out: it models nothing, it holds a claim
`home.nix` makes by omission. There is no `permittedInsecurePackages` entry in
`nixpkgs.config` because nothing needs one -- and the entry that used to be there
is why this is a test rather than a comment. It was scoped to `electron-39.8.10`
so that a bitwarden-desktop bump onto a different Electron would re-raise the
flag for review; the bump happened, the comment kept describing the old version,
and the permit sat on as a dangling exception that read like a live dependency on
an EOL Electron. nixpkgs raises its insecure error while *evaluating* the flagged
derivation, so forcing each home configuration's `activationPackage.drvPath` --
and `mari`'s darwin system, which carries its own `nixpkgs.config` -- is the claim
rather than a proxy for it. Both host lists are read out of the flake, so a new
host is covered the day it lands.

Its teeth are a second case per host, because "every host evaluates" is also true
of a config that has switched the check off, and `allowInsecurePredicate` switches
it off wholesale -- `check-meta.nix` short-circuits on it before it ever consults
the permit list. So a package nixpkgs still flags is evaluated through each host's
*own* `pkgs`, and has to fail with nixpkgs' "marked as insecure" specifically. A
permit or a predicate reappearing in `home.nix` stops it throwing; a typo or a
renamed attr fails it for the wrong reason and says so. Not to be confused with
`.forgejo/workflows/vulnix-scan.yml`, which scans the realised closure for CVEs
weekly and never fails -- that one is a report, this is a gate.

`gnome-keyring-tpm-seal` (in `home.nix`) has cases because its failure is
irreversible rather than noisy. The passphrase is generated per host and escrowed
nowhere, so a *new* one cannot open an *existing* `login.keyring` — sealing over a
live keyring destroys every secret in it with no way back, and the symptom looks
like a corrupt keyring rather than something you did. The cases drive the built
script through `SEAL_TPM2_BIN` / `SEAL_KEYRING_DIR` seams — both gated behind
`SEAL_TEST=1`, since `SEAL_KEYRING_DIR` *is* the guard and a stray exported
variable should not be able to switch it off — with stub `tpm2_*` binaries, so none
of them needs a TPM or goes near the real keyring.

Three of the cases are there because review found the bugs they now pin. The
passphrase must be **text**: the daemon reads it back with `PW="$(unseal)"` and
pipes it to `--unlock`, and command substitution drops NUL bytes while `--unlock`
stops at a newline — so raw `/dev/urandom` silently shortened the passphrase for
about a fifth of enrolments, and emptied it when the first byte was `0x0a`, with
the seal's own round-trip check blind to it because that compares files rather than
what the daemon receives. A rejected seal must be **inert**: sealing straight into
place meant the blob the script had just called untrusted was the one the daemon
would read, after destroying the enrolment it replaced. And `--force` must **finish
the job**: sealing a new passphrase while leaving the old `login.keyring` gives the
daemon a collection it cannot unlock, which is the prompt-loop this design exists
to remove. The rest pin enrolling with nothing on stdin, a fresh passphrase per
run, and the refusal naming the file while writing no seal files.

A caveat the cases cannot carry: removing the escrowed value does not rotate a
host that is already enrolled. shiori's sealed blob predates this change and still
holds the old shared passphrase, and the old ciphertext stays in history where its
recipients still open it. "Escrowed nowhere" becomes true for a given host only once
it re-enrols with `--force`, which costs that host's keyring.

The `nixGL` half of that `ExecStart` is why this shipped broken once. The agent
builds its Qt Quick dialog only when a challenge arrives, and nix-built Qt
resolves libEGL/GBM/DRI out of the store, which has no driver for this GPU. So the
unit started clean, stayed `active` for hours, and then SIGABRTed on the first
prompt with "EGL not available" — which polkitd records as the operator *failing
to authenticate*, so the caller sees the identical bare `PermissionDenied` it sees
with no agent at all, and `RestartSec` brings the unit back looking healthy. A
green eval says the unit is shaped right, not that a prompt can be drawn; the
check that answers that is `coredumpctl list hyprpolkitagent` after trying one.

## Phone debugging: `nix develop .#phone`

A dev shell with `adb`, `fastboot`, `scrcpy`, `tshark` and `jq`, for debugging an
Android phone over USB. Not in `home.packages`: `adb` leaves a server running
behind it. Turn on USB debugging on the phone first.

```bash
nix develop .#phone
adb devices -l                    # is the phone seen, and authorised
adb logcat -b all -v threadtime   # live log, every buffer
adb bugreport ./bugreport         # full state, incl. the Bluetooth HCI snoop log
```

What each tool is there for: `nix/phone-shell.nix`.

## System config

Files under `system/` mirror `/` and require root to deploy:

```bash
system/deploy
```

`system/packages` is the pacman list every Arch host must satisfy;
`system/packages.<hostname>` is layered on it for one box (shiori's `steam` and
its 32-bit drivers). Deploy converges pacman onto both on every run, and enables
multilib via `system/etc/pacman.d/conf.d/multilib.conf` plus one `Include` in
`/etc/pacman.conf`. A newly enabled repo has no sync db, so the first deploy
after this asks for a `sudo pacman -Syu` rather than refreshing behind your back
(`-Sy` without the `-u` is the partial-upgrade footgun).

## Storage tuning

One-shot tuning for the btrfs-on-LUKS-on-loop-on-ext4 home stack: sets LUKS
workqueue-bypass flags, `noatime` on host `/home`, grows btrfs into LUKS
device slack. Idempotent. The LUKS step prompts for the passphrase.

```bash
system/storage-tuning.sh
```

## Secrets (sops-nix) & post-quantum posture

`secrets.yaml` is encrypted to two OR recipients in `.sops.yaml`:

- **GCP KMS `host-key`:** Enrolled hosts (`wifHosts` in `home.nix`) authenticate
  via Workload Identity Federation using a per-host TPM-resident P-256 key
  (`install/wif/tpm-keygen.sh`; plain P-256 on darwin `mari`) rather than a
  shared static key.
- **Offline paper recovery key:** Generated with `install/wif/paper-keygen.sh`
  (`age-keygen -pq`, hybrid ML-KEM-768 + X25519) so `secrets.yaml` remains
  recoverable with no Google account and no network.

Verify `.sops.yaml` and `secrets.yaml` recipient agreement with
`./tests/sops-recipients.sh`. For the full post-quantum posture (SSH hardening,
WireGuard PSK preservation, TPM 2.0 rationale, and per-host rollout steps), see
[docs/pqc.md](docs/pqc.md).

## Phone-approved sudo (fujiwara)

fujiwara has no `NOPASSWD: ALL`. Every `sudo` there rings the owner's phone
through ko-secguard (`host:sudo`) showing exactly what will run, and is
verified locally against BOTH a pinned secguard ML-DSA-65 key and the owner's
root-only pinned KonMori phone biometric key (`/etc/ko-sudo/konmori-approval-keys.json`,
mode `0400`). A deny or bad token fails
outright. Only when secguard is unreachable, and only at a text console that
first shows the command, does sudo fall back to a hardware-key touch plus the
password. polkit admin (pkexec, run0, systemctl) is root-only, sysupdate writes
are denied, and agents get no NetworkManager or rfkill control. `system/deploy` asks for root once per
run, runs a root-owned snapshot of the pushed commit, and fails if any of this
regresses. Inventory, apply order and recovery:
[docs/phone-approved-sudo.md](docs/phone-approved-sudo.md). Tests:
`tests/ko-sudo.sh` (sandbox), `tests/ko-sudo-env.sh`, `tests/ko-sudo-pin.sh`.
