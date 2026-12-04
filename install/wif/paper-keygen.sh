#!/usr/bin/env bash
# Generates the offline post-quantum paper recipient (ML-KEM-768 + X25519 via
# `age-keygen -pq`, age v1.3+) for the dotfiles secrets (report A6.4, A7 step 1)
# and writes it as ONE file that is both the printable sheet and a working
# `SOPS_AGE_KEY_FILE`.
#
# That is not a convenience: age key files ignore `#` lines, so the recovery
# procedure can live on the paper next to the key it applies to, and retyping
# the sheet verbatim gives you a file sops accepts with no editing -- at the
# moment you need it you will not remember which lines were decoration.
#
#   ./install/wif/paper-keygen.sh [path]        # default: ~/.config/ko/paper-host-key.txt
#
# Prints only the PUBLIC recipient. Put that in `.sops.yaml` (an `age:` entry in
# the same creation rule as `gcp_kms`, so either decrypts), then run
# `sops updatekeys secrets.yaml` on a machine that can already decrypt.
#
# A6.4: text only. No QR, no photo, no password manager, no online copy. The
# paper key is unrevocable and unauditable; print it, store the paper, shred the
# file.
set -euo pipefail

out="${1:-${XDG_CONFIG_HOME:-$HOME/.config}/ko/paper-host-key.txt}"
repo="$(cd "$(dirname "$0")/../.." && pwd)"

# The dotfiles repo is public. Refusing here is cheaper than noticing in a diff.
# `realpath -m` resolves a path whose directory does not exist yet, which is the
# normal case the first time this runs.
case "$(realpath -m "$out")" in
  "$repo"/*) echo "refusing to write a private key inside the repo: $out" >&2; exit 1 ;;
esac
if [ -e "$out" ]; then
  echo "exists, refusing to overwrite: $out" >&2; exit 1
fi

# Probe --version rather than taking `command -v` at face value: on hosts with
# an unconfigured mise shim, `command -v age-keygen` succeeds on a wrapper that
# exits 1 when invoked. Require -pq support (age >= 1.3.0), falling back to
# nixpkgs#age otherwise.
keygen=""
if c=$(command -v age-keygen 2>/dev/null) \
   && "$c" --version >/dev/null 2>&1 \
   && "$c" --help 2>&1 | grep -q -- '-pq'; then
  keygen="$c"
else
  d=$(nix build --no-link --print-out-paths nixpkgs#age) || { echo "need age-keygen >= 1.3.0 (nixpkgs#age)" >&2; exit 1; }
  keygen="$d/bin/age-keygen"
fi

dir="$(dirname "$out")"
mkdir -p "$dir"
umask 077
# A directory, not `mktemp "$out.XXXXXX"`: age-keygen -o refuses a path that
# already exists, and mktemp's whole job is to create the file. Keeping it beside
# $out also keeps the final mv on one filesystem, so the sheet appears whole or
# not at all.
tmpd="$(mktemp -d "$dir/.paper-keygen.XXXXXX")"
trap 'rm -rf "$tmpd"' EXIT

# age-keygen -pq writes the compact 77-char AGE-SECRET-KEY-PQ-1... identity
# plus its `# created:`/`# public key: age1pq1...` comments. Keep those and
# prepend the procedure; the secret key line stays last so a retyped sheet
# cannot end mid-key without being obvious.
if ! err="$("$keygen" -pq -o "$tmpd/key" 2>&1)"; then
  printf '%s\n' "age-keygen -pq failed: $err" >&2; exit 1
fi
recipient="$("$keygen" -y "$tmpd/key")"

body="$(cat "$tmpd/key")"
cat > "$tmpd/sheet" <<SHEET
# ─────────────────────────────────────────────────────────────────────────────
# DOTFILES SECRETS — OFFLINE POST-QUANTUM PAPER RECOVERY KEY
#
# Algorithm: ML-KEM-768 + X25519 (hybrid post-quantum, age v1.3+ / sops 3.13+).
# Decrypts secrets.yaml in the dotfiles git repo, at any commit, forever. It
# cannot be revoked and its use is not logged anywhere. Treat this sheet as the
# secrets themselves.
#
# Generated: $(date -u '+%Y-%m-%d %H:%M:%SZ')  (UTC)
# Recipient: ${recipient:0:24}... (${#recipient} chars; full public key below)
#
# TO RECOVER, on any machine, with no Google account and no network:
#   1. Retype the AGE-SECRET-KEY-PQ-1... line at the bottom into a file, say
#      paper.txt (77 characters — the '#' comment lines are optional).
#   2. chmod 600 paper.txt
#   3. git clone the dotfiles repo, then from its root:
#        env -u GOOGLE_APPLICATION_CREDENTIALS -u GOOGLE_CREDENTIALS \\
#          SOPS_AGE_KEY_FILE=paper.txt sops -d secrets.yaml
#      Requires sops >= 3.13 (nixpkgs#sops) for ML-KEM-768 + X25519 age keys.
#
# AFTER USING IT, or if the paper is ever lost: this key must be replaced, not
# just removed. Generate a new one (install/wif/paper-keygen.sh), swap the
# 'age:' recipient in .sops.yaml, run 'sops updatekeys secrets.yaml' — and
# rotate the secrets themselves: the old ciphertext stays in git history, where
# the old paper key still opens it.
#
# NOW: print this file, store the paper, then shred the file:
#   shred -u <this file>
# Before shredding, prove the key works — from the dotfiles repo root:
#   ./tests/sops-recipients.sh <this file>
# ─────────────────────────────────────────────────────────────────────────────
$body
SHEET

chmod 400 "$tmpd/sheet"
mv "$tmpd/sheet" "$out"

echo "wrote $out (mode 400) — print it, then shred it"
echo
echo "recipient (public, safe to commit):"
echo "  $recipient"
echo
echo "Next:"
echo "  1. add it to .sops.yaml as an 'age:' entry in the same creation rule as gcp_kms"
echo "  2. on a machine that can already decrypt (NOT one whose only key is a device"
echo "     WIF identity — that grants decrypt on host-key but not encrypt):"
echo "       sops updatekeys -y secrets.yaml"
echo "  3. ./tests/sops-recipients.sh $out"
