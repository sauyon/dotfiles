#!/usr/bin/env bash
# Cases for Zen Browser's writable customKeys.json activation (defined in
# home.nix as zenCustomKeysOverrides / zenCustomKeysMerge /
# home.activation.zenCustomKeys).
#
# Why this exists: Zen 1.25.1b moved DevTools Inspector (key_inspector) to
# accel+shift+L, which collides with Bitwarden's autofill_login (Win+Shift+L
# with ui.key.accelKey = 91 on Linux, Cmd+Shift+L on macOS). Clearing
# key_inspector (`"key_inspector": {}`) in each profile's customKeys.json frees
# the chord while leaving accel+shift+I (toggle DevTools) intact.
#
# Contracts pinned here:
#   * Host & profile scoping across every homeConfiguration:
#       - Desktop hosts with programs.zen-browser.enable == true get
#         home.activation.zenCustomKeys ordered after writeBoundary, invoking
#         the merge script under $DRY_RUN_CMD for every managed profile under
#         programs.zen-browser.profilesPath (including both default & work on
#         workHosts, and ~/Library/Application Support/Zen/Profiles on Darwin).
#       - Headless hosts (programs.zen-browser.enable == false) omit it.
#       - customKeys.json is never managed as a read-only home.file symlink,
#         and profiles.<n>.keyboardShortcuts stays empty (avoiding the flake
#         module's dry-run-unsafe state-writer.nix).
#   * Merge behavior (tested against the real built script in a throwaway dir):
#       - Creates parent dir & writable file when absent, populates
#         {"key_inspector": {}}, leaves no temp files.
#       - Idempotent: re-running on an already-converged file does not rewrite
#         it (inode and content untouched).
#       - Handles empty (0-byte) files, preserves unrelated about:keyboard
#         entries, replaces non-empty key_inspector bindings (top-level `+`,
#         not recursive `*`), works with spaces in paths, preserves file mode
#         while repairing read-only files to user-writable.
#       - Leaves malformed / non-object / concatenated JSON, Nix store symlinks,
#         and directories untouched with exit 0 so activation never aborts.
#       - Dry-run ($DRY_RUN_CMD=echo) creates neither directories nor files.
#
#   ./tests/zen-custom-keys.sh                  # evaluates + builds, then tests
#   ./tests/zen-custom-keys.sh /path/to/merge   # tests a given merge script
set -u
set -o pipefail

FLAKE=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
MERGE="${1:-}"

fails=0; n=0
pass() { n=$((n+1)); echo "ok   $1"; }
fail() { n=$((n+1)); echo "FAIL $1: $2"; fails=$((fails+1)); }

hosts=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations" \
  --apply builtins.attrNames 2>/dev/null | jq -r '.[]') \
  || { echo "could not list homeConfigurations" >&2; exit 1; }
[ -n "$hosts" ] || { echo "this flake has no homeConfigurations" >&2; exit 1; }

# 1. Host & profile scoping, activation wiring, and safety invariants across
#    every homeConfiguration (Linux desktops, workHosts, headless, Darwin).
for h in $hosts; do
  info=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.$h.config" --apply 'c: {
    zenEnable = c.programs.zen-browser.enable;
    profilesPath = c.programs.zen-browser.profilesPath;
    profilePaths = map (p: p.path) (builtins.attrValues c.programs.zen-browser.profiles);
    keyboardShortcutsCounts = map (p: builtins.length (p.keyboardShortcuts or []))
      (builtins.attrValues c.programs.zen-browser.profiles);
    hasActivation = c.home.activation ? zenCustomKeys;
    hasInstallsIni = c.home.activation ? zenInstallsIni;
    activationData = if c.home.activation ? zenCustomKeys then c.home.activation.zenCustomKeys.data else "";
    activationAfter = if c.home.activation ? zenCustomKeys then c.home.activation.zenCustomKeys.after else [];
    managedCustomKeysFiles = builtins.filter (k: builtins.match ".*customKeys\\.json$" k != null)
      (builtins.attrNames c.home.file);
  }' 2>/dev/null) || { fail "$h" "failed to evaluate config"; continue; }

  zen_enable=$(jq -r '.zenEnable' <<<"$info")
  has_act=$(jq -r '.hasActivation' <<<"$info")
  has_installs_ini=$(jq -r '.hasInstallsIni' <<<"$info")
  managed_files=$(jq -c '.managedCustomKeysFiles' <<<"$info")
  ks_counts=$(jq -c '[.keyboardShortcutsCounts[] | select(. > 0)]' <<<"$info")

  if [ "$managed_files" = "[]" ]; then
    pass "$h: customKeys.json is not a read-only home.file symlink"
  else
    fail "$h: home.file" "unexpected managed customKeys.json entries: $managed_files"
  fi

  if [ "$ks_counts" = "[]" ]; then
    pass "$h: profiles.*.keyboardShortcuts stays empty (no dry-run-unsafe flake writer)"
  else
    fail "$h: keyboardShortcuts" "non-empty flake keyboardShortcuts counts: $ks_counts"
  fi

  if [ "$zen_enable" = "false" ]; then
    if [ "$has_act" = "false" ]; then
      pass "$h: headless host omits home.activation.zenCustomKeys"
    else
      fail "$h: headless" "expected no zenCustomKeys activation when zen-browser is disabled"
    fi
    if [ "$has_installs_ini" = "false" ]; then
      pass "$h: headless host omits home.activation.zenInstallsIni"
    else
      fail "$h: headless" "expected no zenInstallsIni activation when zen-browser is disabled"
    fi
    continue
  fi

  if [ "$has_installs_ini" = "true" ]; then
    pass "$h: Zen-enabled host defines home.activation.zenInstallsIni"
  else
    fail "$h: zenInstallsIni" "missing home.activation.zenInstallsIni on Zen-enabled host"
  fi

  if [ "$has_act" != "true" ]; then
    fail "$h: zenCustomKeys" "missing home.activation.zenCustomKeys on Zen-enabled host"
    continue
  fi

  has_wb=$(jq -r '.activationAfter | index("writeBoundary") != null' <<<"$info")
  if [ "$has_wb" = "true" ]; then
    pass "$h: zenCustomKeys runs after writeBoundary"
  else
    fail "$h: ordering" "zenCustomKeys.after does not include writeBoundary"
  fi

  act_data=$(jq -r '.activationData' <<<"$info")
  profiles_path=$(jq -r '.profilesPath' <<<"$info")
  while IFS= read -r ppath; do
    [ -n "$ppath" ] || continue
    target="$profiles_path/$ppath/customKeys.json"
    if grep -Fq '$DRY_RUN_CMD ' <<<"$act_data" && grep -Fq "$target" <<<"$act_data"; then
      pass "$h: activation merges $target under \$DRY_RUN_CMD"
    else
      fail "$h: activation" "missing \$DRY_RUN_CMD invocation for $target in: $act_data"
    fi
  done < <(jq -r '.profilePaths[]' <<<"$info")
done

# Pin that utsuho covers both default and work profiles, and mari targets macOS Profiles dir.
utsuho_data=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.utsuho.config.home.activation.zenCustomKeys.data")
if grep -Fq "/.config/zen/default/customKeys.json" <<<"$utsuho_data" \
   && grep -Fq "/.config/zen/work/customKeys.json" <<<"$utsuho_data"; then
  pass "utsuho: targets both default and work profiles"
else
  fail "utsuho: multi-profile" "got: $utsuho_data"
fi

mari_data=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.mari.config.home.activation.zenCustomKeys.data")
if grep -Fq "'/Users/sauyon/Library/Application Support/Zen/Profiles/default/customKeys.json'" <<<"$mari_data"; then
  pass "mari: quotes Darwin Application Support/Zen/Profiles path"
else
  fail "mari: darwin path" "got: $mari_data"
fi

# 2. Build the real merge script from the current host's activation context.
if [ -z "$MERGE" ]; then
  host=$(cat /etc/hostname 2>/dev/null || uname -n)
  if ! grep -qx "$host" <<<"$hosts" \
     || [ "$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.$host.config.programs.zen-browser.enable")" != "true" ]; then
    host="utsuho"
  fi
  drv=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$host.config.home.activation.zenCustomKeys.data" \
    --apply 'd: builtins.head (builtins.attrNames (builtins.getContext d))') \
    || { echo "could not evaluate zenCustomKeys drv on $host" >&2; exit 1; }
  MERGE=$(nix-store --realise "$drv" | tail -1) \
    || { echo "could not build $drv" >&2; exit 1; }
fi
[ -x "$MERGE" ] || { echo "merge script not executable: $MERGE" >&2; exit 1; }
echo "testing merge script: $MERGE"

T=$(mktemp -d); trap 'rm -rf "$T"' EXIT

# 3. Fresh profile: missing parent dir & file -> creates dir and writable customKeys.json.
f="$T/fresh/sub/customKeys.json"
if "$MERGE" "$f" 2>"$T/err" && [ ! -s "$T/err" ]; then
  got=$(jq -c '.' "$f" 2>/dev/null || true)
  leftover=$(find "$T/fresh/sub" -maxdepth 1 -name '.customKeys.json.nix.*' | wc -l)
  mode=$(stat -c '%A' "$f")
  if [ "$got" = '{"key_inspector":{}}' ] && [ "$leftover" -eq 0 ] && [[ "$mode" == -rw* ]]; then
    pass "fresh profile creates dir and writable customKeys.json with key_inspector cleared"
  else
    fail "fresh" "got=$got leftover=$leftover mode=$mode"
  fi
else
  fail "fresh" "merge failed or printed stderr: $(cat "$T/err")"
fi

# 4. Idempotence: second run does not rewrite inode or content.
ino1=$(stat -c '%i' "$f")
cp "$f" "$T/fresh.before"
if "$MERGE" "$f" 2>"$T/err" && [ ! -s "$T/err" ]; then
  ino2=$(stat -c '%i' "$f")
  if [ "$ino1" = "$ino2" ] && cmp -s "$T/fresh.before" "$f"; then
    pass "idempotent: second run skips rewrite (inode unchanged)"
  else
    fail "idempotent" "inode $ino1 -> $ino2 or content changed"
  fi
else
  fail "idempotent" "second run failed: $(cat "$T/err")"
fi

# 5. Empty (0-byte) file -> populated cleanly.
f="$T/empty/customKeys.json"
mkdir -p "$(dirname "$f")"; : > "$f"
if "$MERGE" "$f" 2>"$T/err" && [ ! -s "$T/err" ]; then
  got=$(jq -c '.' "$f" 2>/dev/null || true)
  [ "$got" = '{"key_inspector":{}}' ] \
    && pass "empty 0-byte file populated cleanly" \
    || fail "empty" "got $got"
else
  fail "empty" "failed: $(cat "$T/err")"
fi

# 6. Preserves existing about:keyboard customizations while adding key_inspector: {}.
f="$T/preserve/customKeys.json"
mkdir -p "$(dirname "$f")"
cat > "$f" <<'EOF'
{
  "key_gotoHistory": {
    "modifiers": "accel",
    "key": "Y"
  },
  "zen-compact-mode-toggle": {
    "modifiers": "alt,control",
    "key": "C"
  }
}
EOF
if "$MERGE" "$f" 2>"$T/err" && [ ! -s "$T/err" ]; then
  got=$(jq -cS '.' "$f")
  want='{"key_gotoHistory":{"key":"Y","modifiers":"accel"},"key_inspector":{},"zen-compact-mode-toggle":{"key":"C","modifiers":"alt,control"}}'
  [ "$got" = "$want" ] \
    && pass "preserves unrelated about:keyboard entries" \
    || fail "preserve" "want $want, got $got"
else
  fail "preserve" "failed: $(cat "$T/err")"
fi

# 7. Replaces non-empty key_inspector binding (verifies top-level +, not recursive *).
f="$T/overwrite/customKeys.json"
mkdir -p "$(dirname "$f")"
cat > "$f" <<'EOF'
{
  "key_inspector": {
    "modifiers": "accel,shift",
    "key": "L"
  },
  "key_gotoHistory": {
    "modifiers": "accel",
    "key": "Y"
  }
}
EOF
if "$MERGE" "$f" 2>"$T/err" && [ ! -s "$T/err" ]; then
  got=$(jq -cS '.' "$f")
  want='{"key_gotoHistory":{"key":"Y","modifiers":"accel"},"key_inspector":{}}'
  [ "$got" = "$want" ] \
    && pass "replaces non-empty key_inspector binding with {}" \
    || fail "overwrite" "want $want, got $got"
else
  fail "overwrite" "failed: $(cat "$T/err")"
fi

# 8. Spaces in path (Darwin Application Support layout).
f="$T/Library/Application Support/Zen/Profiles/default/customKeys.json"
if "$MERGE" "$f" 2>"$T/err" && [ ! -s "$T/err" ]; then
  got=$(jq -c '.' "$f" 2>/dev/null || true)
  [ "$got" = '{"key_inspector":{}}' ] \
    && pass "handles spaces in profile path (Darwin layout)" \
    || fail "spaces" "got $got"
else
  fail "spaces" "failed: $(cat "$T/err")"
fi

# 9. Preserves 0600 permissions on merge and repairs 0444 to user-writable.
f="$T/mode600/customKeys.json"
mkdir -p "$(dirname "$f")"
printf '{"key_gotoHistory":{"key":"Y","modifiers":"accel"}}\n' > "$f"
chmod 0600 "$f"
if "$MERGE" "$f" 2>"$T/err" && [ "$(stat -c '%a' "$f")" = "600" ]; then
  pass "preserves 0600 file permissions"
else
  fail "mode600" "got mode $(stat -c '%a' "$f") err=$(cat "$T/err")"
fi

f="$T/mode444/customKeys.json"
mkdir -p "$(dirname "$f")"
printf '{"key_inspector":{}}\n' > "$f"
chmod 0444 "$f"
if "$MERGE" "$f" 2>"$T/err" && [[ "$(stat -c '%A' "$f")" == -rw* ]]; then
  pass "repairs read-only 0444 customKeys.json to user-writable"
else
  fail "mode444" "got mode $(stat -c '%A' "$f") err=$(cat "$T/err")"
fi

# 10. Malformed, non-object, and multi-document JSON left untouched, exit 0.
for case_name in broken array null multi; do
  f="$T/$case_name/customKeys.json"
  mkdir -p "$(dirname "$f")"
  case "$case_name" in
    broken) payload='{not json' ;;
    array)  payload='[]' ;;
    null)   payload='null' ;;
    multi)  payload='{}{}' ;;
  esac
  printf '%s' "$payload" > "$f"
  if "$MERGE" "$f" 2>"$T/err" && [ "$(cat "$f")" = "$payload" ] \
     && [ -s "$T/err" ] \
     && [ "$(find "$(dirname "$f")" -maxdepth 1 -name '.customKeys.json.nix.*' | wc -l)" -eq 0 ]; then
    pass "invalid input ($case_name) left untouched with warning and exit 0"
  else
    fail "invalid:$case_name" "file modified, missing warning, leftover tmp, or non-zero exit"
  fi
done

# 11. Refuses to overwrite a /nix/store symlink or a directory, exit 0.
f="$T/storelink/customKeys.json"
mkdir -p "$(dirname "$f")"
ln -s "$MERGE" "$f"
if "$MERGE" "$f" 2>"$T/err" && [ -L "$f" ] && [ "$(readlink "$f")" = "$MERGE" ] && [ -s "$T/err" ]; then
  pass "refuses to overwrite /nix/store symlink (exit 0)"
else
  fail "storelink" "symlink altered or missing warning"
fi

f="$T/isdir/customKeys.json"
mkdir -p "$f"
if "$MERGE" "$f" 2>"$T/err" && [ -d "$f" ] && [ -s "$T/err" ]; then
  pass "leaves directory at customKeys.json untouched (exit 0)"
else
  fail "isdir" "directory altered or missing warning"
fi

# 12. Real generated activation snippets: dry-run ($DRY_RUN_CMD=echo) creates
#     nothing on both Linux multi-profile (utsuho) and Darwin (mari, with spaces);
#     normal run ($DRY_RUN_CMD="") creates both utsuho profile files cleanly.
dry_dir="$T/dryrun"
utsuho_snippet="${utsuho_data//\/home\/sauyon/$dry_dir}"
dry_out=$(DRY_RUN_CMD=echo bash -c "$utsuho_snippet" 2>"$T/err")
if [ ! -e "$dry_dir" ] && [ ! -s "$T/err" ] \
   && grep -Fq "$dry_dir/.config/zen/default/customKeys.json" <<<"$dry_out" \
   && grep -Fq "$dry_dir/.config/zen/work/customKeys.json" <<<"$dry_out"; then
  pass "utsuho activation dry-run (\$DRY_RUN_CMD=echo) prints both profiles and creates nothing"
else
  fail "dryrun:utsuho" "exists=$( [ -e "$dry_dir" ] && echo yes || echo no ) err=$(cat "$T/err") out=$dry_out"
fi

mari_dry_dir="$T/dryrun-mari"
mari_snippet="${mari_data//\/Users\/sauyon/$mari_dry_dir}"
mari_dry_out=$(DRY_RUN_CMD=echo bash -c "$mari_snippet" 2>"$T/err")
if [ ! -e "$mari_dry_dir" ] && [ ! -s "$T/err" ] \
   && grep -Fq "$mari_dry_dir/Library/Application Support/Zen/Profiles/default/customKeys.json" <<<"$mari_dry_out"; then
  pass "mari activation dry-run (\$DRY_RUN_CMD=echo) preserves spaces and creates nothing"
else
  fail "dryrun:mari" "exists=$( [ -e "$mari_dry_dir" ] && echo yes || echo no ) err=$(cat "$T/err") out=$mari_dry_out"
fi

if DRY_RUN_CMD="" bash -c "$utsuho_snippet" 2>"$T/err" && [ ! -s "$T/err" ]; then
  got_def=$(jq -c '.' "$dry_dir/.config/zen/default/customKeys.json" 2>/dev/null || true)
  got_wrk=$(jq -c '.' "$dry_dir/.config/zen/work/customKeys.json" 2>/dev/null || true)
  if [ "$got_def" = '{"key_inspector":{}}' ] && [ "$got_wrk" = '{"key_inspector":{}}' ]; then
    pass "utsuho activation normal run populates both default and work profiles"
  else
    fail "act:utsuho" "default=$got_def work=$got_wrk"
  fi
else
  fail "act:utsuho" "failed: $(cat "$T/err")"
fi

echo
echo "$((n - fails))/$n passed"
[ "$fails" -eq 0 ]
