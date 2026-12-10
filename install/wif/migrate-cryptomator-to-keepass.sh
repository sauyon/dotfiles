#!/usr/bin/env bash
# Wrapper for install/wif/migrate-cryptomator-to-keepass.py.
#
# Resolves a Python interpreter with `pykeepass` (plus `keepassxc-cli` when not
# yet on PATH) from the flake's pinned nixpkgs so the migration works both
# before and after `hms` installs KeePassXC.
#
# Examples:
#   # End-to-end from Google Drive via gwscli (auto-finds vault.cryptomator ->
#   # downloads into tmpfs -> unlocks -> writes KDBX 4 -> uploads .kdbx):
#   gwscli auth login drive
#   ./install/wif/migrate-cryptomator-to-keepass.sh \
#     --drive-auto \
#     -o "${XDG_RUNTIME_DIR:-/tmp}/recovery.kdbx" \
#     --upload-drive
#   gwscli auth logout
#
#   # Or specify the Drive folder ID explicitly:
#   ./install/wif/migrate-cryptomator-to-keepass.sh \
#     --drive-vault-id <VAULT_FOLDER_ID> \
#     -o "${XDG_RUNTIME_DIR:-/tmp}/recovery.kdbx" \
#     --upload-drive
#
#   # From an already-downloaded local Cryptomator vault:
#   ./install/wif/migrate-cryptomator-to-keepass.sh \
#     --vault-dir /path/to/vault \
#     -o ~/recovery.kdbx
#
#   # From an already-unlocked/mounted Cryptomator directory:
#   ./install/wif/migrate-cryptomator-to-keepass.sh \
#     --plaintext-dir /path/to/mounted-vault \
#     -o ~/recovery.kdbx
set -euo pipefail

script_dir="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
repo="$(cd "$script_dir/../.." && pwd)"
py_script="$script_dir/migrate-cryptomator-to-keepass.py"

# Resolve a Python with pykeepass: prefer one already on PATH, otherwise build
# from this flake's pinned nixpkgs (cached binary substitution + tiny buildEnv).
py="${MIGRATE_PYTHON:-}"
if [ -z "$py" ]; then
  if c=$(command -v python3 2>/dev/null) && "$c" -c 'import pykeepass' >/dev/null 2>&1; then
    py="$c"
  else
    sys=$(nix eval --raw --impure --expr builtins.currentSystem)
    py_env=$(nix build --no-link --print-out-paths --impure --expr \
      "let f = builtins.getFlake \"path:$repo\"; p = f.inputs.nixpkgs.legacyPackages.\"$sys\"; in p.python3.withPackages (ps: [ ps.pykeepass ])")
    py="$py_env/bin/python3"
  fi
fi

# Resolve keepassxc-cli for independent round-trip verification when available.
kpx_arg=()
if ! command -v keepassxc-cli >/dev/null 2>&1; then
  if kpx_out=$(nix build --inputs-from "$repo" --no-link --print-out-paths nixpkgs#keepassxc.out 2>/dev/null); then
    if [ -x "$kpx_out/bin/keepassxc-cli" ]; then
      kpx_arg=(--keepassxc-cli "$kpx_out/bin/keepassxc-cli")
    fi
  fi
fi

exec "$py" "$py_script" "${kpx_arg[@]}" "$@"
