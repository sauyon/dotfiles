# Post-quantum cryptography (PQC) posture & runbook

Tracks what this repo already hardens against quantum threats, why the TPM and
ecosystem items intentionally stay classical for now, and the per-host manual
steps that cannot be committed to git.

## Threat model

- **Confidentiality / Harvest-Now-Decrypt-Later (HNDL) — urgent now.** Recorded
  network traffic or git-committed ciphertext wrapped with classical asymmetric
  crypto (RSA, ECDH, X25519) can be decrypted once a cryptographically relevant
  quantum computer (CRQC) exists. Priority 1 is closing every classical key
  exchange and every classical key-wrapping layer over persisted secrets.
- **Authentication / signing — lower urgency.** Forging an SSH login, JWT, or
  certificate requires a *live* CRQC at the time of authentication; recording a
  signature today does not compromise it retroactively. Still worth migrating
  where the ecosystem supports it (e.g. OpenSSH 10.6+ host keys), without
  sacrificing present-day hardware isolation to do so prematurely.
- **Symmetric crypto at rest — quantum-safe.** AES-256-GCM, ChaCha20-Poly1305,
  LUKS2, GCP KMS `host-key`, `secrets.yaml` payload encryption, and the
  KeePass recovery vault (KDBX 4, AES-256 + Argon2id; migrated from
  Cryptomator) remain secure at 256-bit key strength.

## What this repo enforces

### 1. SSH (OpenSSH 10.6+ on managed Arch hosts)

- **Server (`system/etc/ssh/sshd_config.d/05-pqc.conf`, `system/deploy`):**
  - `KexAlgorithms` is restricted to PQ-hybrid only
    (`mlkem768x25519-sha256`, `sntrup761x25519-sha512`,
    `sntrup761x25519-sha512@openssh.com`) — no classical ECDH/DH downgrade.
  - `HostKey` / `HostKeyAlgorithms` serve only
    `/etc/ssh/ssh_host_mldsa44_ed25519_key` and `/etc/ssh/ssh_host_ed25519_key`
    (RSA and NIST ECDSA host keys are no longer loaded). `system/deploy`
    generates the `mldsa44-ed25519` host key if missing without invoking
    `ssh-keygen -A` (which would recreate deleted RSA/ECDSA keys) and reloads
    `sshd.service` after `sshd -t`.
  - `PubkeyAcceptedAlgorithms` rejects all `rsa-sha2-*` client keys while
    keeping `ssh-mldsa44-ed25519`, Ed25519, FIDO2 `sk-*`, and
    `ecdsa-sha2-nistp256` (required by `ssh-tpm-agent`).
- **Client (`home.nix`, gated on `isArchHost`):**
  - Cluster blocks (`yui mio meiko setsuna unzan ritsu mugi`, plus `azusa`
    without `ForwardAgent`): fail closed on PQ-hybrid KEX only and
    `ssh-mldsa44-ed25519` / `ssh-ed25519` host keys only.
  - `Host *`: prefers PQ-hybrid KEX with `curve25519-sha256` fallback (drops
    NIST ECDH and FFDHE) and prepends `^ssh-mldsa44-ed25519-cert,ssh-mldsa44-ed25519`
    ahead of OpenSSH defaults for `HostKeyAlgorithms` and
    `PubkeyAcceptedAlgorithms`.
  - Non-Arch hosts (`kyuusaku`, `mari`) stay outside the `isArchHost` gate so
    older distro OpenSSH versions do not reject unknown algorithm names.
- **Test:** `./tests/ssh-pqc.sh`.

### 2. WireGuard (`system/network.sh`)

- WireGuard's Noise IKpsk2 handshake mixes an optional 256-bit `PresharedKey`
  into session key derivation, giving immediate PQ confidentiality on top of
  X25519 without protocol changes.
- `install_wg_profile` in `system/network.sh` carries over any `preshared-key`
  (and `preshared-key-flags`, defaulting to `0`) already present in the live
  root-owned NetworkManager keyfile, so `system/deploy` never wipes or logs it.
- **Test:** `./tests/kon-wireguard-profile.sh`.

### 3. SOPS offline paper recovery key (`install/wif/paper-keygen.sh`)

- `secrets.yaml` is encrypted to two OR recipients in `.sops.yaml`: GCP KMS
  `host-key` (symmetric AES-256) and an offline `age` paper recovery key.
- `install/wif/paper-keygen.sh` generates hybrid post-quantum `age` keys via
  `age-keygen -pq` (`ML-KEM-768 + X25519`, `age1pq1...` recipient, 77-char
  printable `AGE-SECRET-KEY-PQ-1...` secret key).
- Verified compatible with `sops 3.13+`, `age 1.3+`, and this flake's
  `sops-install-secrets`.
- **Test:** `./tests/sops-recipients.sh` (accepts both classical `age1...` and
  PQ `age1pq1...` recipients while validating exact bech32 charset and length).

### 4. TLS baseline

- OpenSSL 3.6+ on the Arch hosts includes PQ-hybrid TLS 1.3 groups
  (`X25519MLKEM768`, `SecP256r1MLKEM768`, `SecP384r1MLKEM1024`), covering
  in-transit confidentiality for HTTPS endpoints (including Google STS/KMS) even
  while Web PKI certificates remain RSA/ECDSA.

## TPM 2.0 posture

TPM 2.0 chips on current hosts only implement classical RSA and NIST ECC in
silicon. The right move today is to **keep using them**, because none of our TPM
uses is an HNDL gap:

1. **Local sealing (`systemd-cryptenroll` LUKS2 and `gnome-keyring-tpm` in
   `home.nix`) — already symmetric at rest.**
   Even though the parent SRK (`0x81000001` RSA-2048) or transient `-G ecc`
   primary is classical, `TPM2_Create` does **not** use RSA or ECC to encrypt
   sealed child blobs (`seal.priv`, LUKS2 TPM2 tokens). Under the TPM 2.0
   Architecture spec, a storage parent wraps child sensitive areas with
   symmetric AES-CFB + HMAC-SHA256 derived from the parent's internal
   `seedValue` (which never leaves the chip). Stealing the disk yields no
   RSA/ECC ciphertext for Shor's algorithm; classical SRK keys only appear on
   the physical SPI/LPC bus for salted parameter-encryption sessions. Do not
   remove TPM sealing — that trades real theft protection for no practical PQ
   gain.

2. **GCP Workload Identity Federation (`~/.config/ko/wif-tpm.pem`, P-256) —
   keep on TPM.**
   The TPM key only signs 5-minute JWTs sent over PQ-KEX TLS to
   `sts.googleapis.com` (not HNDL-vulnerable), and Google Cloud STS does not
   verify ML-DSA JWTs yet (Google's PQC roadmap places IAM/STS/JWT signatures in
   2027–2028). Moving off the TPM now would sacrifice hardware non-exportability
   without becoming post-quantum. Revisit once Google STS accepts ML-DSA JWKs.

3. **SSH user authentication (`ssh-tpm-agent`, `~/.ssh/id_ecdsa.tpm`, P-256) —
   keep for now, with an optional bridge.**
   Session confidentiality is already protected by PQ-hybrid KEX, so P-256 auth
   is only vulnerable to a live CRQC impersonating a login.
   - **Default posture:** Keep `ssh-tpm-agent` P-256 for hardware key isolation
     against live host compromise.
   - **Optional bridge (if PQ wire auth is wanted before PQC hardware):**
     Generate a software `ssh-keygen -t mldsa44-ed25519` key encrypted with a
     random 256-bit passphrase sealed to the TPM (the same symmetric sealing
     pattern `gnome-keyring-tpm` uses). That gives PQ auth on the wire and
     binds the key file to the machine's TPM at rest, at the cost of the
     decrypted key living in host RAM (`ssh-agent`) while loaded.

4. **Hardware / standards horizon.**
   TCG published **TPM 2.0 Library Spec v1.85** (March 2026) and **PC Client
   PTP 1.07** (mid-2026) defining native ML-KEM (EK) and ML-DSA (AK/signing),
   plus *TCG PQC-ready* (new silicon) and *TCG PQC-upgradable* (firmware TPM)
   designations. Existing discrete TPM 2.0 chips are unlikely to receive ML-DSA
   firmware; native hardware PQC is a next-hardware-cycle (2027–2029) or
   external security-key transition (e.g. ML-DSA-capable FIDO2 keys once OpenSSH
   `sk-mldsa*` support lands).

## Other ecosystem / hardware constraints (wait on upstream)

- **UEFI Secure Boot (`sbctl`):** Constrained to RSA by UEFI firmware.
- **ADB (`~/.android/adbkey`):** ADB protocol mandates RSA-2048.
- **Arch `pacman` keyring & Nix binary cache keys:** Upstream packaging
  ecosystems (mixed RSA/Ed25519 and Ed25519 respectively).
- **Kubernetes CAs / client certs & public Web PKI:** Waiting on upstream CA and
  control-plane PQC support (TLS traffic confidentiality is already covered by
  ML-KEM KEX).

## Per-host rollout & manual steps

These touch live root state, the router, or physical paper recovery material, so
they are run interactively per host rather than automated by `hms`.

### 1. Activate SSH PQC config and retire classical host keys

```bash
hms
cd ~/devel/dotfiles/system && ./deploy

# Verify live client & server effective settings before deleting old keys:
ssh -G yui | grep -iE '^(kexalgorithms|hostkeyalgorithms) '
sudo sshd -T | grep -iE '^(hostkey|hostkeyalgorithms|kexalgorithms|pubkeyacceptedalgorithms) '

# Remove the unused RSA and ECDSA host keys:
sudo rm -f /etc/ssh/ssh_host_rsa_key{,.pub} /etc/ssh/ssh_host_ecdsa_key{,.pub}
```

On clients that previously connected to this host using its RSA or ECDSA host
key, prune the stale entries in `~/.ssh/known_hosts` once `ssh-mldsa44-ed25519`
/ `ssh-ed25519` is pinned.

### 2. Provision a WireGuard `PresharedKey`

1. Generate a 256-bit key: `wg genpsk`
2. Add it to this host's peer entry on the home WireGuard router (UCG).
3. Add it under `[wireguard-peer.<peer>]` in
   `/etc/NetworkManager/system-connections/Kon-<host>.nmconnection`:
   ```ini
   preshared-key=<psk>
   preshared-key-flags=0
   ```
4. Reload and reactivate:
   ```bash
   sudo nmcli connection reload
   sudo nmcli connection up Kon-<host>
   ```
   Future `system/deploy` runs carry `preshared-key` and `preshared-key-flags`
   over automatically.

### 3. Rotate the offline SOPS paper recovery key to `age1pq1...`

```bash
cd ~/devel/dotfiles
./install/wif/paper-keygen.sh
```

1. Replace the `age:` entry in `.sops.yaml` with the printed `age1pq1...`
   recipient (keep it in the same creation rule as `gcp_kms` — no `key_groups`).
2. From a principal with KMS **encrypt** rights on `host-key` (device WIF
   identities are decrypt-only by design):
   ```bash
   sops updatekeys -y secrets.yaml
   ```
3. Verify both `.sops.yaml` agreement and offline decryption before shredding:
   ```bash
   ./tests/sops-recipients.sh ~/.config/ko/paper-host-key.txt
   ```
4. Print `~/.config/ko/paper-host-key.txt`, store the paper safely, and shred the
   file:
   ```bash
   shred -u ~/.config/ko/paper-host-key.txt
   ```
5. To close HNDL exposure on historical git commits that still carry the older
   classical X25519 recipient wrapper, rotate the underlying secret values inside
   `secrets.yaml` after re-wrapping.

### 4. Host key hygiene (optional cleanup)

Audit and remove leftover classical private keys that are no longer in use on a
host — for example:
- Stale cloud CLI keys (`~/.ssh/google_compute_engine*`, legacy GCP service
  account JSON keys once a host is on WIF and nothing outside dotfiles reads
  them, retired OCI API PEMs).
- Expired local TLS certs (e.g. `~/.config/quite/certs/`).
- Expired third-party RSA/DSA public keys in `~/.gnupg/pubring.kbx` and stale
  `ssh-rsa` / `ecdsa-sha2-nistp256` entries in `~/.ssh/known_hosts`.
