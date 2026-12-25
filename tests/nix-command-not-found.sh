#!/usr/bin/env bash
# Cases for the Nix-based command-not-found setup (nix-index-database +
# programs.nix-index + comma-with-db) and the removal of Arch's pkgfile wiring.
#
#   * Every host in `homeConfigurations` (Linux and macOS) enables
#     `programs.nix-index` (with both Zsh and Bash integration) backed by
#     `nix-index-with-*-db-*` (prebuilt store database, not bare `nix-index`),
#     symlinks `.cache/nix-index/files`, and enables `comma-with-db` with no
#     unwrapped `pkgs.comma` collision in `home.packages`.
#   * Every host's generated `.config/zsh/.zshrc` (and `programs.bash.initExtra`)
#     sources `nix-index`'s `command-not-found.sh` and carries no `pkgfile` or
#     `pacman -F` handler.
#   * Repo files (`zsh.nix`, `system/packages*`, `system/deploy`, `system/pacman.sh`)
#     have no leftover `pkgfile` wiring.
#   * On this host, the built `nix-index-with-full-db` and `comma-with-db`
#     packages work end-to-end: `nix-locate` resolves `/bin/hello` with
#     `NIX_INDEX_DATABASE` unset, and sourcing `command-not-found.sh` in real
#     `zsh` and `bash` suggests Nix packages on a TTY (exit 127), handles
#     unknown commands cleanly (exit 127), and skips lookup when non-TTY.
#
#   ./tests/nix-command-not-found.sh                  # tests this checkout
#   ./tests/nix-command-not-found.sh /path/to/flake
set -u
set -o pipefail

FLAKE="${1:-$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)}"
[ -f "$FLAKE/flake.nix" ] || { echo "no flake.nix in: $FLAKE" >&2; exit 1; }
echo "testing $FLAKE"

fails=0; n=0
pass() { n=$((n+1)); printf 'ok %d - %s\n' "$n" "$1"; }
fail() { n=$((n+1)); printf 'FAIL %d - %s: %s\n' "$n" "$1" "$2"; fails=$((fails+1)); }

# ── Per-host evaluation (--max-jobs 0: never builds) ─────────────────────────
data=$(nix eval --max-jobs 0 --cores 1 --json "$FLAKE#homeConfigurations" --apply '
  hs: builtins.mapAttrs (_: h: let
    c = h.config;
    ni = c.programs.nix-index;
    pkgNames = map (p: p.name or p.pname or "") c.home.packages;
    commas = builtins.filter (x: builtins.match "comma.*" x != null) pkgNames;
    nis = builtins.filter (x: builtins.match "nix-index.*" x != null) pkgNames;
    cacheTargets = builtins.filter (t: t == ".cache/nix-index/files")
      (map (f: f.target) (builtins.attrValues c.home.file));
    zshrc = builtins.unsafeDiscardStringContext (c.home.file.".config/zsh/.zshrc".text or "");
    bashrc = builtins.unsafeDiscardStringContext (c.programs.bash.initExtra or "");
    cnfPath = builtins.unsafeDiscardStringContext "${ni.package}/etc/profile.d/command-not-found.sh";
    hasSubstr = needle: hay:
      builtins.stringLength (builtins.replaceStrings [ needle ] [ "" ] hay)
      != builtins.stringLength hay;
  in {
    enable = ni.enable;
    zsh = ni.enableZshIntegration;
    bash = ni.enableBashIntegration;
    pkgName = ni.package.name;
    commaEnable = c.programs.nix-index-database.comma.enable;
    inherit commas nis cacheTargets cnfPath;
    zshrcHasCnf = hasSubstr ("source " + cnfPath) zshrc;
    zshrcHasOld = hasSubstr "pkgfile" zshrc || hasSubstr "pacman -F" zshrc;
    bashrcHasCnf = hasSubstr ("source " + cnfPath) bashrc;
  }) hs
' 2>/dev/null) || { echo "could not evaluate homeConfigurations" >&2; exit 1; }

hosts=$(jq -r 'keys[]' <<<"$data")
[ -n "$hosts" ] || { echo "this flake has no homeConfigurations" >&2; exit 1; }

for h in $hosts; do
  row=$(jq -c --arg h "$h" '.[$h]' <<<"$data")
  enable=$(jq -r '.enable' <<<"$row")
  zsh_int=$(jq -r '.zsh' <<<"$row")
  bash_int=$(jq -r '.bash' <<<"$row")
  pkg_name=$(jq -r '.pkgName' <<<"$row")
  comma_en=$(jq -r '.commaEnable' <<<"$row")
  comma_count=$(jq -r '.commas | length' <<<"$row")
  comma_first=$(jq -r '.commas[0] // ""' <<<"$row")
  ni_count=$(jq -r '.nis | length' <<<"$row")
  cache_count=$(jq -r '.cacheTargets | length' <<<"$row")
  zshrc_cnf=$(jq -r '.zshrcHasCnf' <<<"$row")
  zshrc_old=$(jq -r '.zshrcHasOld' <<<"$row")
  bashrc_cnf=$(jq -r '.bashrcHasCnf' <<<"$row")

  if [ "$enable" = true ] && [ "$zsh_int" = true ] && [ "$bash_int" = true ]; then
    pass "$h: programs.nix-index enabled with zsh and bash integration"
  else
    fail "$h" "programs.nix-index enable=$enable zsh=$zsh_int bash=$bash_int"
  fi

  if [[ "$pkg_name" == nix-index-with-*-db-* ]] && [ "$ni_count" -eq 1 ]; then
    pass "$h: programs.nix-index uses wrapped prebuilt db ($pkg_name)"
  else
    fail "$h" "expected single nix-index-with-*-db-* package, got pkg=$pkg_name count=$ni_count"
  fi

  if [ "$comma_en" = true ] && [ "$comma_count" -eq 1 ] && [[ "$comma_first" == comma-with-db-* ]]; then
    pass "$h: comma-with-db enabled without bare comma duplicate ($comma_first)"
  else
    fail "$h" "comma enable=$comma_en count=$comma_count first=$comma_first"
  fi

  if [ "$cache_count" -eq 1 ]; then
    pass "$h: home.file symlinks .cache/nix-index/files"
  else
    fail "$h" "missing .cache/nix-index/files symlink in home.file"
  fi

  if [ "$zshrc_cnf" = true ] && [ "$zshrc_old" = false ]; then
    pass "$h: generated .zshrc sources nix-index command-not-found.sh with no pkgfile/pacman handler"
  else
    fail "$h" ".zshrc hasCnf=$zshrc_cnf hasOld=$zshrc_old"
  fi

  if [ "$bashrc_cnf" = true ]; then
    pass "$h: programs.bash.initExtra sources nix-index command-not-found.sh"
  else
    fail "$h" "programs.bash.initExtra missing nix-index command-not-found.sh"
  fi
done

# ── Static hygiene: no leftover pkgfile wiring ───────────────────────────────
if grep -qE 'pkgfile|command_not_found_handler' "$FLAKE/zsh.nix"; then
  fail "zsh.nix" "still contains pkgfile or hand-rolled command_not_found_handler"
else
  pass "zsh.nix has no pkgfile or hand-rolled command_not_found_handler"
fi

leftover=$(grep -rn 'pkgfile' \
  "$FLAKE/system/packages" \
  "$FLAKE/system/packages."* \
  "$FLAKE/system/deploy" \
  "$FLAKE/system/pacman.sh" 2>/dev/null || true)
if [ -z "$leftover" ]; then
  pass "system/{packages*,deploy,pacman.sh} have no leftover pkgfile references"
else
  fail "system/" "found leftover pkgfile references: $leftover"
fi

# ── Runtime verification on current host ─────────────────────────────────────
host=$(cat /etc/hostname 2>/dev/null || uname -n)
if ! grep -qx "$host" <<<"$hosts"; then
  host=$(head -n1 <<<"$hosts")
fi

ni_drv=$(nix eval --max-jobs 0 --cores 1 --raw \
  "$FLAKE#homeConfigurations.$host.config.programs.nix-index.package.drvPath") \
  || { echo "could not evaluate nix-index drvPath for $host" >&2; exit 1; }
comma_drv=$(nix eval --max-jobs 0 --cores 1 --raw \
  "$FLAKE#homeConfigurations.$host.config.home.packages" \
  --apply 'ps: (builtins.head (builtins.filter (p: (p.meta.mainProgram or "") == "comma") ps)).drvPath') \
  || { echo "could not evaluate comma drvPath for $host" >&2; exit 1; }

built=$(nix build --no-link --print-out-paths --max-jobs 2 --cores 4 \
  "${ni_drv}^out" "${comma_drv}^out") \
  || { echo "could not build nix-index-with-db / comma-with-db for $host" >&2; exit 1; }
ni_out=$(sed -n '1p' <<<"$built")
comma_out=$(sed -n '2p' <<<"$built")

cnf="$ni_out/etc/profile.d/command-not-found.sh"
if [ -r "$cnf" ] && grep -Fq "$ni_out/bin/nix-locate" "$cnf"; then
  pass "$host: command-not-found.sh points at wrapped nix-locate"
else
  fail "$host" "command-not-found.sh missing or does not point at $ni_out/bin/nix-locate"
fi

if [ -x "$comma_out/bin/," ] && [ -x "$comma_out/bin/comma" ]; then
  pass "$host: comma-with-db provides executable bin/, and bin/comma"
else
  fail "$host" "comma-with-db missing bin/, or bin/comma in $comma_out"
fi

locate_out=$(env -u NIX_INDEX_DATABASE "$ni_out/bin/nix-locate" \
  --minimal --no-group --type x --type s --whole-name --at-root /bin/hello 2>/dev/null || true)
if grep -qx 'hello\.out' <<<"$locate_out"; then
  pass "$host: wrapped nix-locate finds hello.out without NIX_INDEX_DATABASE"
else
  fail "$host" "nix-locate /bin/hello returned: ${locate_out:-<empty>}"
fi

# Controlled minimal PATH with only grep and cat so `hello` is guaranteed
# absent regardless of what the host has installed.
T=$(mktemp -d); trap 'rm -rf "$T"' EXIT
mkdir -p "$T/bin"
ln -s "$(command -v grep)" "$T/bin/grep"
ln -s "$(command -v cat)" "$T/bin/cat"

run_in_pty() {
  python3 - "$@" <<'PY'
import os, pty, select, subprocess, sys

cmd = sys.argv[1:]
master, slave = pty.openpty()
p = subprocess.Popen(cmd, stdin=slave, stdout=slave, stderr=slave, close_fds=True)
os.close(slave)
chunks = []
while True:
    r, _, _ = select.select([master], [], [], 30)
    if not r:
        break
    try:
        data = os.read(master, 4096)
    except OSError:
        break
    if not data:
        break
    chunks.append(data)
os.close(master)
rc = p.wait()
sys.stdout.buffer.write(b"".join(chunks))
sys.exit(rc)
PY
}

if command -v zsh >/dev/null && command -v python3 >/dev/null; then
  zsh_bin=$(command -v zsh)
  out=$(run_in_pty env -u NIX_INDEX_DATABASE -u MC_SID PATH="$T/bin" HOME="$T" \
    "$zsh_bin" -f -c "source '$cnf'; hello" 2>&1); rc=$?
  if [ "$rc" -eq 127 ] && grep -q 'hello\.out' <<<"$out" && grep -qE 'nix-shell -p|nix shell nixpkgs#' <<<"$out" && ! grep -qi 'pkgfile' <<<"$out"; then
    pass "$host: zsh TTY handler suggests Nix package for missing command (exit 127)"
  else
    fail "$host" "zsh TTY handler rc=$rc out=[$out]"
  fi

  out=$(run_in_pty env -u NIX_INDEX_DATABASE -u MC_SID PATH="$T/bin" HOME="$T" \
    "$zsh_bin" -f -c "source '$cnf'; __definitely_no_such_cmd_9f8e7d__" 2>&1); rc=$?
  if [ "$rc" -eq 127 ] && grep -q 'command not found' <<<"$out"; then
    pass "$host: zsh TTY handler reports unknown command cleanly (exit 127)"
  else
    fail "$host" "zsh unknown command rc=$rc out=[$out]"
  fi

  out=$(env -u NIX_INDEX_DATABASE -u MC_SID PATH="$T/bin" HOME="$T" \
    "$zsh_bin" -f -c "source '$cnf'; hello" </dev/null 2>&1); rc=$?
  if [ "$rc" -eq 127 ] && grep -q 'hello: command not found' <<<"$out" && ! grep -q 'hello\.out' <<<"$out"; then
    pass "$host: zsh non-TTY handler skips nix-locate (exit 127)"
  else
    fail "$host" "zsh non-TTY handler rc=$rc out=[$out]"
  fi
else
  echo "skip - zsh or python3 absent; skipping zsh runtime handler checks"
fi

if command -v bash >/dev/null && command -v python3 >/dev/null; then
  bash_bin=$(command -v bash)
  out=$(run_in_pty env -u NIX_INDEX_DATABASE -u MC_SID PATH="$T/bin" HOME="$T" \
    "$bash_bin" --norc --noprofile -c "source '$cnf'; hello" 2>&1); rc=$?
  if [ "$rc" -eq 127 ] && grep -q 'hello\.out' <<<"$out" && grep -qE 'nix-shell -p|nix shell nixpkgs#' <<<"$out"; then
    pass "$host: bash TTY handler suggests Nix package for missing command (exit 127)"
  else
    fail "$host" "bash TTY handler rc=$rc out=[$out]"
  fi

  out=$(env -u NIX_INDEX_DATABASE -u MC_SID PATH="$T/bin" HOME="$T" \
    "$bash_bin" --norc --noprofile -c "source '$cnf'; hello" </dev/null 2>&1); rc=$?
  if [ "$rc" -eq 127 ] && grep -q 'hello: command not found' <<<"$out" && ! grep -q 'hello\.out' <<<"$out"; then
    pass "$host: bash non-TTY handler skips nix-locate (exit 127)"
  else
    fail "$host" "bash non-TTY handler rc=$rc out=[$out]"
  fi
else
  echo "skip - bash or python3 absent; skipping bash runtime handler checks"
fi

printf '\n%d/%d passed\n' "$((n-fails))" "$n"
[ "$fails" -eq 0 ]
