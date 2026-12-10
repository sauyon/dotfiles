#!/usr/bin/env bash
# Cases for install/wif/migrate-cryptomator-to-keepass.{sh,py}.
#
# Exercises the real wrapper, pykeepass KDBX 4.0 + Argon2id writer, and
# keepassxc-cli independent verification against a throwaway mock vault tree
# (no real recovery keys, no Google Drive calls):
#
#   1. Nested directory hierarchy, UTF-8 recovery text (incl. AGE-SECRET-KEY),
#      binary blobs with NUL bytes, filenames with spaces, and .DS_Store skip.
#   2. Output file is mode 0600, KDBX 4.0, AES-256, Argon2id (verified by
#      keepassxc-cli db-info).
#   3. keepassxc-cli attachment-export reproduces every file byte-for-byte.
#   4. keepassxc-cli show -a Notes carries exact UTF-8 text for text files and
#      stays empty for binary files.
#   5. Zero secret content appears in stdout/stderr.
#   6. Safety guards: refuses writing inside the dotfiles repo, refuses
#      clobbering an existing .kdbx without --force, refuses symlinks.
set -euo pipefail

repo="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
script="$repo/install/wif/migrate-cryptomator-to-keepass.sh"

tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT

fails=0; n=0
ok()  { n=$((n+1)); printf 'ok %d - %s\n' "$n" "$1"; }
bad() { n=$((n+1)); fails=$((fails+1)); printf 'FAIL %d - %s\n' "$n" "$1"; }

# Resolve keepassxc-cli once for independent round-trip assertions.
KPX_CLI=""
if c=$(command -v keepassxc-cli 2>/dev/null); then
  KPX_CLI="$c"
else
  kpx_out=$(nix build --inputs-from "$repo" --no-link --print-out-paths nixpkgs#keepassxc.out)
  KPX_CLI="$kpx_out/bin/keepassxc-cli"
fi

# Build mock plaintext vault tree.
vault="$tmp/mock-vault"
mkdir -p "$vault/dotfiles" "$vault/accounts/github"
secret_age="AGE-SECRET-KEY-PQ-1TESTMOCKKEYDONOTUSE00000000000000000000000000000000000"
secret_codes=$'1111-2222\n3333-4444\n'
printf '# dotfiles recovery\n%s\n' "$secret_age" > "$vault/dotfiles/paper-host-key.txt"
printf '%s' "$secret_codes" > "$vault/accounts/github/backup codes.txt"
printf '\x89PNG\r\n\x1a\n\x00\x00\x00\rIHDR\xff\xfe\x00binary-payload' > "$vault/accounts/recovery-qr.bin"
printf 'junk' > "$vault/.DS_Store"

pw_file="$tmp/kdbx.pw"
printf 'correct-horse-test-passphrase\n' > "$pw_file"
chmod 600 "$pw_file"

out_db="$tmp/recovery.kdbx"

# ── 1. End-to-end migration with fast Argon2id params for test speed ────────
if out=$("$script" \
    --plaintext-dir "$vault" \
    -o "$out_db" \
    --argon2-memory-mib 16 \
    --argon2-iterations 2 \
    --argon2-parallelism 2 \
    --keepass-password-file "$pw_file" \
    --keepassxc-cli "$KPX_CLI" 2>&1); then
  ok "migration script succeeds on mock vault"
else
  bad "migration script succeeds on mock vault"$'\n'"$out"
fi

# ── 2. Permissions + no secret leakage in output ────────────────────────────
mode=$(stat -c '%a' "$out_db")
if [ "$mode" = "600" ]; then
  ok "output .kdbx has mode 0600"
else
  bad "output .kdbx has mode 0600 (got $mode)"
fi

if printf '%s' "$out" | grep -qF "$secret_age" || printf '%s' "$out" | grep -qF "1111-2222"; then
  bad "stdout/stderr contains no secret plaintext"
else
  ok "stdout/stderr contains no secret plaintext"
fi

if printf '%s' "$out" | grep -qF ".DS_Store"; then
  bad ".DS_Store skipped during migration"
else
  ok ".DS_Store skipped during migration"
fi

# ── 3. Independent keepassxc-cli verification: KDF, cipher, entries ─────────
info=$(printf 'correct-horse-test-passphrase\n' | "$KPX_CLI" db-info -q "$out_db")
if printf '%s' "$info" | grep -q 'Cipher: AES 256-bit' \
   && printf '%s' "$info" | grep -q 'KDF: Argon2id' \
   && printf '%s' "$info" | grep -q 'Number of entries: 3'; then
  ok "keepassxc-cli confirms AES-256, Argon2id, and 3 entries"
else
  bad "keepassxc-cli confirms AES-256, Argon2id, and 3 entries"$'\n'"$info"
fi

# ── 4. Byte-for-byte attachment round-trip (text + spaces + binary) ─────────
# Export to a file path rather than --stdout: keepassxc-cli's --stdout writes
# through QTextStream and replaces non-UTF-8 bytes (0x89, 0xff, 0xfe) with
# U+FFFD, whereas file export writes the raw attachment bytes verbatim.
check_roundtrip() {
  local entry="$1" att="$2" src="$3"
  local got="$tmp/exported.bin"
  rm -f "$got"
  printf 'correct-horse-test-passphrase\n' \
    | "$KPX_CLI" attachment-export -q "$out_db" "$entry" "$att" "$got"
  if cmp -s "$src" "$got"; then
    ok "attachment round-trip byte-identical: $entry"
  else
    bad "attachment round-trip byte-identical: $entry"
  fi
}

check_roundtrip "dotfiles/paper-host-key.txt" "paper-host-key.txt" "$vault/dotfiles/paper-host-key.txt"
check_roundtrip "accounts/github/backup codes.txt" "backup codes.txt" "$vault/accounts/github/backup codes.txt"
check_roundtrip "accounts/recovery-qr.bin" "recovery-qr.bin" "$vault/accounts/recovery-qr.bin"

# ── 5. Notes populated for UTF-8 text and empty for binary ──────────────────
notes_age=$(printf 'correct-horse-test-passphrase\n' \
  | "$KPX_CLI" show -q -a Notes "$out_db" "dotfiles/paper-host-key.txt")
if printf '%s' "$notes_age" | grep -qF "$secret_age"; then
  ok "UTF-8 text entry carries recovery key in Notes"
else
  bad "UTF-8 text entry carries recovery key in Notes"
fi

notes_bin=$(printf 'correct-horse-test-passphrase\n' \
  | "$KPX_CLI" show -q -a Notes "$out_db" "accounts/recovery-qr.bin")
if [ -z "$notes_bin" ]; then
  ok "binary entry leaves Notes empty"
else
  bad "binary entry leaves Notes empty (got non-empty notes)"
fi

# ── 6. Safety guards ────────────────────────────────────────────────────────
if err=$("$script" --plaintext-dir "$vault" -o "$repo/should-not-exist.kdbx" \
    --keepass-password-file "$pw_file" 2>&1); then
  bad "refuses to write .kdbx inside dotfiles repo"
elif printf '%s' "$err" | grep -qi 'inside the dotfiles repo'; then
  ok "refuses to write .kdbx inside dotfiles repo"
else
  bad "refuses to write .kdbx inside dotfiles repo (unexpected error: $err)"
fi

if err=$("$script" --plaintext-dir "$vault" -o "$out_db" \
    --keepass-password-file "$pw_file" 2>&1); then
  bad "refuses to overwrite existing .kdbx without --force"
elif printf '%s' "$err" | grep -qi 'already exists'; then
  ok "refuses to overwrite existing .kdbx without --force"
else
  bad "refuses to overwrite existing .kdbx without --force (unexpected error: $err)"
fi

sym_vault="$tmp/sym-vault"
mkdir -p "$sym_vault"
ln -s /etc/hosts "$sym_vault/escape.txt"
if err=$("$script" --plaintext-dir "$sym_vault" -o "$tmp/sym.kdbx" \
    --keepass-password-file "$pw_file" 2>&1); then
  bad "refuses symlink escaping source vault"
elif printf '%s' "$err" | grep -qi 'refusing symlink'; then
  ok "refuses symlink escaping source vault"
else
  bad "refuses symlink escaping source vault (unexpected error: $err)"
fi

# ── 7. Stubbed gwscli upload path ───────────────────────────────────────────
stub_gwscli="$tmp/stub-gwscli"
gws_log="$tmp/gwscli.log"
cat > "$stub_gwscli" <<STUB
#!/usr/bin/env bash
printf '%s\n' "\$*" >> "$gws_log"
if [ "\$1" = "drive" ] && [ "\$2" = "create_file" ]; then
  printf '{"id":"mock-kdbx-file-id-123","title":"recovery.kdbx"}\n'
  exit 0
fi
echo "unexpected stub call: \$*" >&2
exit 1
STUB
chmod +x "$stub_gwscli"

if up_out=$("$script" \
    --plaintext-dir "$vault" \
    -o "$tmp/uploaded.kdbx" \
    --argon2-memory-mib 16 \
    --argon2-iterations 2 \
    --argon2-parallelism 2 \
    --keepass-password-file "$pw_file" \
    --keepassxc-cli "$KPX_CLI" \
    --gwscli-bin "$stub_gwscli" \
    --upload-drive \
    --drive-parent "folder-xyz" 2>&1); then
  if printf '%s' "$up_out" | grep -q 'mock-kdbx-file-id-123' \
     && grep -q -- '--contentMimeType application/x-keepass2' "$gws_log" \
     && grep -q -- '--disableConversionToGoogleType' "$gws_log" \
     && grep -q -- '--parentId folder-xyz' "$gws_log"; then
    ok "gwscli upload invokes drive create_file with binary mime + parentId"
  else
    bad "gwscli upload invokes drive create_file with binary mime + parentId"$'\n'"$up_out"$'\n'"$(cat "$gws_log")"
  fi
else
  bad "gwscli upload path succeeds"$'\n'"$up_out"
fi

echo
if [ "$fails" -eq 0 ]; then
  echo "$n checks, all good"
else
  echo "$n checks, $fails failed"
fi
[ "$fails" -eq 0 ]
