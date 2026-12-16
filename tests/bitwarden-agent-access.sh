#!/usr/bin/env bash
# Cases for bitwarden-agent-access.nix:
#   * Every host gets `bitwarden-agent-access` (`aac`) and `bitwarden-cli`
#     (`bw`) in home.packages (`aac listen` shells out to `bw` and tells
#     unauthenticated users to run `bw login`).
#   * Every host installs the `agent-access` skill in .agents/skills,
#     .claude/skills, and .gemini/config/skills; .cursor/skills only on utsuho
#     (matching isCursorHost / tests/agent-clis.sh).
#   * Building `bitwarden-agent-access` for this host produces a working `aac`
#     wrapper whose `--version` matches the derivation, puts `bitwarden-cli`
#     and `which` on PATH, defaults `--proxy-url` to `wss://koap.up.railway.app` (with
#     `AAC_PROXY_URL` / `AAC_PROXY_URL=default` / explicit `--proxy-url`
#     overrides, skipping help/version/connections), and ships a non-empty
#     SKILL.md.
#
# Usage:
#   ./tests/bitwarden-agent-access.sh
set -u
set -o pipefail

repo="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
flake="${1:-$repo}"

fails=0; n=0
ok()  { n=$((n+1)); printf 'ok %d - %s\n' "$n" "$1"; }
bad() { n=$((n+1)); fails=$((fails+1)); printf 'FAIL %d - %s\n' "$n" "$1"; }

ev() { # ev <host> <attr-path> [apply]
  nix eval --max-jobs 0 --raw "$flake#homeConfigurations.$1.config.$2" ${3:+--apply "$3"}
}

hosts="utsuho fujiwara shiori chiyari kyuusaku mari"

for host in $hosts; do
  pkgs=$(ev "$host" home.packages 'ps: builtins.concatStringsSep " " (map (p: p.pname or p.name or "") ps)') \
    || { echo "could not evaluate $host home.packages" >&2; exit 1; }
  files=$(ev "$host" home.file 'fs: builtins.concatStringsSep "\n" (map (f: f.target) (builtins.attrValues fs))') \
    || { echo "could not evaluate $host home.file" >&2; exit 1; }

  case " $pkgs " in
    *" bitwarden-agent-access "*) ok "$host has bitwarden-agent-access" ;;
    *) bad "$host is missing bitwarden-agent-access" ;;
  esac
  case " $pkgs " in
    *" bitwarden-cli "*) ok "$host has bitwarden-cli" ;;
    *) bad "$host is missing bitwarden-cli" ;;
  esac

  for dir in .agents/skills .claude/skills .gemini/config/skills; do
    if printf '%s\n' "$files" | grep -Fxq "$dir/agent-access"; then
      ok "$host installs $dir/agent-access"
    else
      bad "$host is missing $dir/agent-access"
    fi
  done

  has_cursor=no
  printf '%s\n' "$files" | grep -Fxq ".cursor/skills/agent-access" && has_cursor=yes
  want_cursor=no; [ "$host" = utsuho ] && want_cursor=yes
  if [ "$has_cursor" = "$want_cursor" ]; then
    ok "$host .cursor/skills/agent-access: $want_cursor"
  else
    bad "$host .cursor/skills/agent-access: want $want_cursor, got $has_cursor"
  fi
done

host=$(cat /etc/hostname 2>/dev/null); host=${host:-$(uname -n)}
drv=$(nix eval --raw "$flake#homeConfigurations.$host.config.home.packages" \
  --apply 'ps: (builtins.head (builtins.filter (p: (p.pname or "") == "bitwarden-agent-access") ps)).drvPath') \
  || { echo "could not locate bitwarden-agent-access drvPath on $host" >&2; exit 1; }
want_version=$(nix eval --raw "$flake#homeConfigurations.$host.config.home.packages" \
  --apply 'ps: (builtins.head (builtins.filter (p: (p.pname or "") == "bitwarden-agent-access") ps)).version') \
  || { echo "could not locate bitwarden-agent-access version on $host" >&2; exit 1; }
out=$(nix-store --realise "$drv" | tail -1) \
  || { echo "could not realise $drv" >&2; exit 1; }

got_version=$("$out/bin/aac" --version 2>&1)
rc=$?
if [ "$rc" -eq 0 ] && case "$got_version" in *"aac $want_version"*|*"$want_version"*) true ;; *) false ;; esac; then
  ok "built aac runs and matches version $want_version ($got_version)"
else
  bad "aac version (rc=$rc): got '$got_version', want '$want_version'"
fi

if grep -q 'bitwarden-cli-[^/]*/bin' "$out/bin/aac" && grep -q 'which-[^/]*/bin' "$out/bin/aac"; then
  ok "aac wrapper puts bitwarden-cli and which on PATH"
else
  bad "aac wrapper is missing bitwarden-cli or which on PATH"
fi

skill="$out/share/bitwarden-agent-access/skills/agent-access/SKILL.md"
if [ -s "$skill" ] && grep -q '^name: agent-access$' "$skill"; then
  ok "bitwarden-agent-access ships share/bitwarden-agent-access/skills/agent-access/SKILL.md"
else
  bad "bitwarden-agent-access SKILL.md missing or malformed in $out"
fi

# --- Wrapper unit tests (substituting real_aac with an argv-recording stub) ---
tmp_dir=$(mktemp -d)
trap 'rm -rf "$tmp_dir"' EXIT

{
  printf '#!%s\n' "$BASH"
  cat <<'EOF'
if [ -n "${STUB_PRINT_PATH:-}" ]; then
  printf '%s\n' "$PATH"
  exit 0
fi
for a in "$@"; do
  printf '[%s]' "$a"
done
printf '\n'
exit "${STUB_EXIT_CODE:-0}"
EOF
} > "$tmp_dir/stub-aac"
chmod 0755 "$tmp_dir/stub-aac"

sed "s|^real_aac=.*|real_aac=\"$tmp_dir/stub-aac\"|" "$out/bin/aac" > "$tmp_dir/aac"
chmod 0755 "$tmp_dir/aac"

assert_argv() {
  local label="$1" want="$2"
  shift 2
  local got rc
  got=$("$@" 2>&1)
  rc=$?
  if [ "$rc" -eq 0 ] && [ "$got" = "$want" ]; then
    ok "wrapper: $label"
  else
    bad "wrapper: $label (rc=$rc): got '$got', want '$want'"
  fi
}

assert_argv "injects default relay for top-level --domain fetch" \
  "[--proxy-url][wss://koap.up.railway.app][--domain][example.com][--output][json]" \
  env -u AAC_PROXY_URL "$tmp_dir/aac" --domain example.com --output json

assert_argv "injects default relay for connect" \
  "[--proxy-url][wss://koap.up.railway.app][connect][--domain][example.com]" \
  env -u AAC_PROXY_URL "$tmp_dir/aac" connect --domain example.com

assert_argv "injects default relay for listen" \
  "[--proxy-url][wss://koap.up.railway.app][listen][--reusable-psk]" \
  env -u AAC_PROXY_URL "$tmp_dir/aac" listen --reusable-psk

assert_argv "injects default relay for run even when child command has --help and --proxy-url after --" \
  "[--proxy-url][wss://koap.up.railway.app][run][--domain][example.com][--env-all][--][mycmd][--help][--proxy-url][http://ignored]" \
  env -u AAC_PROXY_URL "$tmp_dir/aac" run --domain example.com --env-all -- mycmd --help --proxy-url http://ignored

assert_argv "injects default relay for run without -- when child command has --help" \
  "[--proxy-url][wss://koap.up.railway.app][run][--domain][example.com][--env-all][mycmd][--help]" \
  env -u AAC_PROXY_URL "$tmp_dir/aac" run --domain example.com --env-all mycmd --help

assert_argv "respects AAC_PROXY_URL override" \
  "[--proxy-url][wss://custom.example][--domain][example.com]" \
  env AAC_PROXY_URL=wss://custom.example "$tmp_dir/aac" --domain example.com

assert_argv "empty AAC_PROXY_URL falls back to default wss://koap.up.railway.app" \
  "[--proxy-url][wss://koap.up.railway.app][listen]" \
  env AAC_PROXY_URL= "$tmp_dir/aac" listen

assert_argv "AAC_PROXY_URL=default omits --proxy-url (upstream default)" \
  "[--domain][example.com]" \
  env AAC_PROXY_URL=default "$tmp_dir/aac" --domain example.com

assert_argv "explicit --proxy-url (separate arg) skips injection" \
  "[--proxy-url][wss://ap.lesspassword.dev][--domain][example.com]" \
  env -u AAC_PROXY_URL "$tmp_dir/aac" --proxy-url wss://ap.lesspassword.dev --domain example.com

assert_argv "explicit --proxy-url= skips injection" \
  "[--proxy-url=wss://ap.lesspassword.dev][listen]" \
  env -u AAC_PROXY_URL "$tmp_dir/aac" --proxy-url=wss://ap.lesspassword.dev listen

assert_argv "explicit --proxy-url after subcommand skips injection" \
  "[connect][--proxy-url][wss://other.example][--domain][example.com]" \
  env -u AAC_PROXY_URL "$tmp_dir/aac" connect --proxy-url wss://other.example --domain example.com

assert_argv "does not inject for --help" \
  "[--help]" \
  env -u AAC_PROXY_URL "$tmp_dir/aac" --help

assert_argv "does not inject for -h" \
  "[-h]" \
  env -u AAC_PROXY_URL "$tmp_dir/aac" -h

assert_argv "does not inject for --version" \
  "[--version]" \
  env -u AAC_PROXY_URL "$tmp_dir/aac" --version

assert_argv "does not inject for -V" \
  "[-V]" \
  env -u AAC_PROXY_URL "$tmp_dir/aac" -V

assert_argv "does not inject for combined short -vh" \
  "[-vh]" \
  env -u AAC_PROXY_URL "$tmp_dir/aac" -vh

assert_argv "does not inject for help subcommand" \
  "[help][connect]" \
  env -u AAC_PROXY_URL "$tmp_dir/aac" help connect

assert_argv "does not inject for subcommand --help" \
  "[listen][--help]" \
  env -u AAC_PROXY_URL "$tmp_dir/aac" listen --help

assert_argv "does not inject for no arguments" \
  "" \
  env -u AAC_PROXY_URL "$tmp_dir/aac"

assert_argv "does not inject for connections list" \
  "[connections][list]" \
  env -u AAC_PROXY_URL "$tmp_dir/aac" connections list

assert_argv "does not inject for -v connections clear" \
  "[-v][connections][clear]" \
  env -u AAC_PROXY_URL "$tmp_dir/aac" -v connections clear

assert_argv "option value named help does not suppress injection" \
  "[--proxy-url][wss://koap.up.railway.app][--domain][help]" \
  env -u AAC_PROXY_URL "$tmp_dir/aac" --domain help

assert_argv "preserves whitespace in arguments" \
  "[--proxy-url][wss://koap.up.railway.app][--domain][my host]" \
  env -u AAC_PROXY_URL "$tmp_dir/aac" --domain "my host"

env -u AAC_PROXY_URL STUB_EXIT_CODE=4 "$tmp_dir/aac" --domain example.com >/dev/null 2>&1
rc=$?
if [ "$rc" -eq 4 ]; then
  ok "wrapper: preserves non-zero exit code from wrapped binary"
else
  bad "wrapper: expected exit code 4, got $rc"
fi

got_path=$(env -i STUB_PRINT_PATH=1 "$tmp_dir/aac" --version)
if printf '%s\n' "$got_path" | grep -q 'bitwarden-cli-[^/]*/bin' \
   && printf '%s\n' "$got_path" | grep -q 'which-[^/]*/bin'; then
  ok "wrapper: works with empty env and prepends bitwarden-cli and which to PATH"
else
  bad "wrapper: unexpected PATH under empty env: '$got_path'"
fi

# --- Real binary integration checks (no network required) ---
if "$out/bin/aac" --help >/dev/null 2>&1; then
  ok "real aac --help succeeds"
else
  bad "real aac --help failed"
fi

if "$out/bin/aac" connections list >/dev/null 2>&1; then
  ok "real aac connections list succeeds"
else
  bad "real aac connections list failed"
fi

json_out=$(AAC_PROXY_URL=not-a-url "$out/bin/aac" --domain example.com --output json 2>/dev/null)
rc=$?
if [ "$rc" -eq 1 ] && printf '%s\n' "$json_out" | grep -Fq '"success":false' \
   && printf '%s\n' "$json_out" | grep -Fq 'URL scheme not supported'; then
  ok "real aac honors injected AAC_PROXY_URL and preserves JSON error + exit code"
else
  bad "real aac JSON/AAC_PROXY_URL check failed (rc=$rc): '$json_out'"
fi

override_out=$(AAC_PROXY_URL=not-a-url "$out/bin/aac" --proxy-url ws://127.0.0.1:1 --domain example.com --output json 2>/dev/null)
rc=$?
if [ "$rc" -ne 0 ] && printf '%s\n' "$override_out" | grep -Fq 'Connection refused'; then
  ok "real aac lets explicit --proxy-url override AAC_PROXY_URL"
else
  bad "real aac explicit --proxy-url override failed (rc=$rc): '$override_out'"
fi

listen_out=$(AAC_PROXY_URL=not-a-url "$out/bin/aac" listen --provider example 2>&1)
rc=$?
if [ "$rc" -ne 0 ] && printf '%s\n' "$listen_out" | grep -Fq 'URL scheme not supported'; then
  ok "real aac listen receives injected AAC_PROXY_URL"
else
  bad "real aac listen AAC_PROXY_URL check failed (rc=$rc): '$listen_out'"
fi

[ "$fails" -eq 0 ]
