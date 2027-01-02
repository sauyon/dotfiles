#!/usr/bin/env bash
# Cases for ko-mail (`nix/ko-mail.nix`, `flake.nix`, `home.nix`):
#   * Every host in `homeConfigurations` ships `ko-mail` (`bin/ko-mail`) in
#     `home.packages`.
#   * `packages.x86_64-linux.ko-mail` and `packages.aarch64-darwin.ko-mail`
#     both evaluate with `meta.mainProgram == "ko-mail"`.
#   * `flake.lock` pins the `kube` input to a full 40-char commit rev and
#     `narHash`.
#   * Building `ko-mail` for this host produces a working, statically linked
#     `bin/ko-mail` whose `--help` exposes all subcommands (`mailboxes`,
#     `list`, `search`, `read`, `thread`, `send`, `revoke`) plus v2 flags/env
#     (`--from`, `--reason`, `KO_MAIL_DRAFT_TOKEN_FILE`), flag-bearing
#     subcommands print their flag usage (including `send` `-from`, `-reason`,
#     and body/envelope flags), missing/blank `--reason` and invalid `--from`
#     fail closed with zero network/auth calls, draft-token file loading and
#     env resolution fail closed cleanly offline, and CLI argv secret/token/
#     draft-token/body flags are rejected fail-closed.
#
#   ./tests/ko-mail.sh                  # tests this checkout
#   ./tests/ko-mail.sh /path/to/flake
set -u
set -o pipefail

FLAKE="${1:-$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)}"
[ -f "$FLAKE/flake.nix" ] || { echo "no flake.nix in: $FLAKE" >&2; exit 1; }
echo "testing $FLAKE"

fails=0; n=0
pass() { n=$((n+1)); echo "ok   $1"; }
fail() { n=$((n+1)); echo "FAIL $1: $2"; fails=$((fails+1)); }

hosts=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations" \
  --apply builtins.attrNames 2>/dev/null | jq -r '.[]') \
  || { echo "could not list homeConfigurations" >&2; exit 1; }
[ -n "$hosts" ] || { echo "this flake has no homeConfigurations" >&2; exit 1; }

for h in $hosts; do
  name=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$h.config.home.packages" \
    --apply 'ps: let m = builtins.filter (p: (p.meta.mainProgram or "") == "ko-mail") ps;
             in if m == [] then "" else (builtins.head m).name' 2>/dev/null) \
    || { fail "$h" "home.packages did not evaluate"; continue; }
  if [ -z "$name" ]; then
    fail "$h" "no package with meta.mainProgram == ko-mail in home.packages"
  elif [[ "$name" == ko-mail-* ]]; then
    pass "$h: ko-mail in home.packages ($name)"
  else
    fail "$h" "unexpected ko-mail package name: $name"
  fi
done

for sys in x86_64-linux aarch64-darwin; do
  prog=$(nix eval --max-jobs 0 --raw "$FLAKE#packages.$sys.ko-mail.meta.mainProgram" 2>/dev/null) \
    || { fail "packages.$sys.ko-mail" "did not evaluate"; continue; }
  if [ "$prog" = "ko-mail" ]; then
    pass "packages.$sys.ko-mail exposes mainProgram=ko-mail"
  else
    fail "packages.$sys.ko-mail" "want mainProgram=ko-mail, got ${prog:-<empty>}"
  fi
done

kube_rev=$(jq -r '.nodes.kube.locked.rev // ""' "$FLAKE/flake.lock" 2>/dev/null || true)
kube_hash=$(jq -r '.nodes.kube.locked.narHash // ""' "$FLAKE/flake.lock" 2>/dev/null || true)
if [[ "$kube_rev" =~ ^[0-9a-f]{40}$ ]] && [[ "$kube_hash" == sha256-* ]]; then
  pass "flake.lock pins kube ($kube_rev, $kube_hash)"
else
  fail "flake.lock" "kube pin incomplete (rev=${kube_rev:-<empty>}, narHash=${kube_hash:-<empty>})"
fi

host=$(cat /etc/hostname 2>/dev/null || uname -n)
if ! grep -qx "$host" <<<"$hosts"; then
  host=$(head -n1 <<<"$hosts")
fi

drv=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$host.config.home.packages" \
  --apply 'ps: (builtins.head (builtins.filter (p: (p.meta.mainProgram or "") == "ko-mail") ps)).drvPath') \
  || { echo "could not locate ko-mail drvPath on $host" >&2; exit 1; }
out=$(nix build --no-link --print-out-paths "${drv}^out") \
  || { echo "could not build ko-mail for $host" >&2; exit 1; }

bin="$out/bin/ko-mail"
if [ -x "$bin" ]; then
  pass "$host: bin/ko-mail is executable ($out)"
else
  fail "$host" "bin/ko-mail missing or not executable in $out"
fi

if [ "$(uname -s)" = "Linux" ] && command -v file >/dev/null 2>&1; then
  file_desc=$(file "$bin" 2>/dev/null || true)
  if [[ "$file_desc" == *"statically linked"* ]]; then
    pass "$host: bin/ko-mail is statically linked (CGO_ENABLED=0)"
  else
    fail "$host" "expected statically linked binary, got: $file_desc"
  fi
fi

T=$(mktemp -d); trap 'rm -rf "$T"' EXIT

help_out=$(HOME="$T" XDG_RUNTIME_DIR="$T" "$bin" --help 2>&1)
help_rc=$?
if [ "$help_rc" -eq 0 ]; then
  pass "$host: ko-mail --help exits 0"
else
  fail "$host" "ko-mail --help exited $help_rc"
fi

for sub in mailboxes list search read thread send revoke "archive-receipts (inspect | read)"; do
  if grep -Fq "$sub" <<<"$help_out"; then
    pass "$host: --help documents subcommand $sub"
  else
    fail "$host" "--help missing subcommand $sub"
  fi
done

for tok in --from --reason --no-prompt KO_MAIL_DRAFT_TOKEN_FILE KO_MAIL_ARCHIVE_DIR; do
  if grep -Fq -- "$tok" <<<"$help_out"; then
    pass "$host: --help documents $tok"
  else
    fail "$host" "--help missing '$tok'"
  fi
done

for sub in mailboxes list search read thread send; do
  sub_out=$(HOME="$T" XDG_RUNTIME_DIR="$T" "$bin" "$sub" --help 2>&1 || true)
  if grep -Fq "Usage of $sub:" <<<"$sub_out"; then
    pass "$host: ko-mail $sub --help prints usage"
  else
    fail "$host" "ko-mail $sub --help missing 'Usage of $sub:' (got: $sub_out)"
  fi
done

send_help=$(HOME="$T" XDG_RUNTIME_DIR="$T" "$bin" send --help 2>&1 || true)
for tok in -from -reason -body-file -body-stdin -to -subject -in-reply-to; do
  if grep -Fq -- "$tok" <<<"$send_help"; then
    pass "$host: ko-mail send --help documents $tok"
  else
    fail "$host" "ko-mail send --help missing '$tok'"
  fi
done

printf 'offline test body\n' > "$T/body.txt"
cat > "$T/ko-auth-spy" <<EOF
#!/usr/bin/env bash
touch "$T/ko-auth-called"
exit 99
EOF
chmod 0700 "$T/ko-auth-spy"

check_offline_fail() {
  local desc="$1"
  local want_rc="$2"
  local want_substr="$3"
  shift 3
  local cmd_out cmd_rc
  cmd_out=$(HOME="$T" XDG_RUNTIME_DIR="$T" KO_AUTH_BIN="$T/ko-auth-spy" KO_MAIL_URL="http://non-loopback.invalid" "$bin" "$@" 2>&1)
  cmd_rc=$?
  if [ "$cmd_rc" -eq "$want_rc" ] && grep -Fq -- "$want_substr" <<<"$cmd_out"; then
    pass "$host: $desc"
  else
    fail "$host" "$desc (want rc=$want_rc containing '$want_substr', got rc=$cmd_rc output=$cmd_out)"
  fi
}

# Required non-empty --reason enforcement (zero network/auth calls)
check_offline_fail "send rejects missing --reason (exit 2)" 2 "--reason is required" \
  send --to recipient@example.com --subject "Test" --body-file "$T/body.txt"
check_offline_fail "send rejects empty --reason (exit 2)" 2 "--reason is required" \
  send --to recipient@example.com --subject "Test" --reason "" --body-file "$T/body.txt"
check_offline_fail "send rejects whitespace-only --reason (exit 2)" 2 "--reason is required" \
  send --to recipient@example.com --subject "Test" --reason "   " --body-file "$T/body.txt"
check_offline_fail "send rejects tab/newline --reason (exit 2)" 2 "--reason is required" \
  send --to recipient@example.com --subject "Test" --reason $'\t \n' --body-file "$T/body.txt"
check_offline_fail "mailboxes rejects missing --reason without --no-prompt (exit 2)" 2 "--reason is required" \
  mailboxes
check_offline_fail "list rejects whitespace-only --reason (exit 2)" 2 "--reason is required" \
  list --reason "   "
check_offline_fail "search rejects missing --reason (exit 2)" 2 "--reason is required" \
  search --query invoice
check_offline_fail "read rejects missing --reason (exit 2)" 2 "--reason is required" \
  read 1
check_offline_fail "thread rejects empty --reason (exit 2)" 2 "--reason is required" \
  thread '<msg@example.com>' --reason ""

# --from fail-closed addr-spec validation (zero network/auth calls)
check_offline_fail "send rejects whitespace-only --from" 1 "from:" \
  send --from "   " --to recipient@example.com --subject "Test" --reason "Offline validation" --body-file "$T/body.txt"
check_offline_fail "send rejects invalid --from addr-spec" 1 "from:" \
  send --from "not-an-email" --to recipient@example.com --subject "Test" --reason "Offline validation" --body-file "$T/body.txt"
check_offline_fail "send rejects --from with embedded whitespace" 1 "from:" \
  send --from "bad addr@example.com" --to recipient@example.com --subject "Test" --reason "Offline validation" --body-file "$T/body.txt"
check_offline_fail "send rejects --from with display name / angle brackets" 1 "from:" \
  send --from "Display <alias@example.com>" --to recipient@example.com --subject "Test" --reason "Offline validation" --body-file "$T/body.txt"
check_offline_fail "send rejects --from with single-label domain" 1 "from:" \
  send --from "alias@localhost" --to recipient@example.com --subject "Test" --reason "Offline validation" --body-file "$T/body.txt"
check_offline_fail "send rejects --from with control character" 1 "from:" \
  send --from $'alias@example.com\n' --to recipient@example.com --subject "Test" --reason "Offline validation" --body-file "$T/body.txt"

# Draft-token / draft-staging flag & env handling in offline test mode
env -u KO_MAIL_DRAFT_TOKEN_FILE -u XDG_CONFIG_HOME \
  HOME="$T" XDG_RUNTIME_DIR="$T" KO_AUTH_BIN="$T/ko-auth-spy" KO_MAIL_URL="http://non-loopback.invalid" \
  "$bin" send --from alias@example.com --to recipient@example.com --subject "Test" --reason "Draft default path" --body-file "$T/body.txt" >"$T/default-tok.out" 2>&1
default_tok_rc=$?
default_tok_out=$(cat "$T/default-tok.out")
if [ "$default_tok_rc" -eq 1 ] && grep -Fq -- "$T/.config/ko-mail/draft-token" <<<"$default_tok_out"; then
  pass "$host: default draft-token resolves to ~/.config/ko-mail/draft-token and fails closed when missing"
else
  fail "$host" "default draft-token path check failed (rc=$default_tok_rc output=$default_tok_out)"
fi

env -u KO_MAIL_DRAFT_TOKEN_FILE \
  HOME="$T" XDG_CONFIG_HOME="$T/xdg" XDG_RUNTIME_DIR="$T" KO_AUTH_BIN="$T/ko-auth-spy" KO_MAIL_URL="http://non-loopback.invalid" \
  "$bin" send --from alias@example.com --to recipient@example.com --subject "Test" --reason "Draft XDG path" --body-file "$T/body.txt" >"$T/xdg-tok.out" 2>&1
xdg_tok_rc=$?
xdg_tok_out=$(cat "$T/xdg-tok.out")
if [ "$xdg_tok_rc" -eq 1 ] && grep -Fq -- "$T/xdg/ko-mail/draft-token" <<<"$xdg_tok_out"; then
  pass "$host: XDG_CONFIG_HOME draft-token resolves to \$XDG_CONFIG_HOME/ko-mail/draft-token"
else
  fail "$host" "XDG_CONFIG_HOME draft-token path check failed (rc=$xdg_tok_rc output=$xdg_tok_out)"
fi

KO_MAIL_DRAFT_TOKEN_FILE="$T/missing-token" \
  check_offline_fail "missing KO_MAIL_DRAFT_TOKEN_FILE fails closed" 1 "open draft token file" \
  send --from alias@example.com --to recipient@example.com --subject "Test" --reason "Draft missing" --body-file "$T/body.txt"

printf 'offline-draft-token\n' > "$T/loose-token"
chmod 0644 "$T/loose-token"
KO_MAIL_DRAFT_TOKEN_FILE="$T/loose-token" \
  check_offline_fail "permissive 0644 KO_MAIL_DRAFT_TOKEN_FILE fails closed" 1 "overly permissive mode" \
  send --from alias@example.com --to recipient@example.com --subject "Test" --reason "Draft permissive" --body-file "$T/body.txt"

printf '   \n' > "$T/empty-token"
chmod 0600 "$T/empty-token"
KO_MAIL_DRAFT_TOKEN_FILE="$T/empty-token" \
  check_offline_fail "empty 0600 KO_MAIL_DRAFT_TOKEN_FILE fails closed" 1 "is empty" \
  send --from alias@example.com --to recipient@example.com --subject "Test" --reason "Draft empty" --body-file "$T/body.txt"

mkdir -p "$T/token-dir"
chmod 0700 "$T/token-dir"
KO_MAIL_DRAFT_TOKEN_FILE="$T/token-dir" \
  check_offline_fail "directory KO_MAIL_DRAFT_TOKEN_FILE fails closed" 1 "must be a regular file" \
  send --from alias@example.com --to recipient@example.com --subject "Test" --reason "Draft dir" --body-file "$T/body.txt"

printf 'offline-draft-token\n' > "$T/valid-token"
chmod 0600 "$T/valid-token"
ln -s "$T/valid-token" "$T/link-token"
KO_MAIL_DRAFT_TOKEN_FILE="$T/link-token" \
  check_offline_fail "symlink KO_MAIL_DRAFT_TOKEN_FILE rejected via O_NOFOLLOW" 1 "open draft token file" \
  send --from alias@example.com --to recipient@example.com --subject "Test" --reason "Draft symlink" --body-file "$T/body.txt"

KO_MAIL_DRAFT_TOKEN_FILE="$T/valid-token" \
  check_offline_fail "valid 0600 KO_MAIL_DRAFT_TOKEN_FILE reaches draft staging gateway URL check cleanly" 1 "stage draft: refusing plaintext http:// KO_MAIL_URL" \
  send --from alias@example.com --to recipient@example.com --subject "Test" --reason "Draft staging offline" --body-file "$T/body.txt"

# archive-receipts --help exits 0 offline without reading identity files or contacting Secguard
ar_help_out=$(env -u KO_MAIL_ARCHIVE_DIR -u XDG_CONFIG_HOME \
  HOME="$T" XDG_RUNTIME_DIR="$T" KO_AUTH_BIN="$T/ko-auth-spy" \
  "$bin" archive-receipts --help 2>&1)
ar_help_rc=$?
if [ "$ar_help_rc" -eq 0 ] \
  && grep -Fq "Usage: ko-mail archive-receipts (inspect | read) --reason" <<<"$ar_help_out" \
  && grep -Fq "127.0.0.1:19443" <<<"$ar_help_out" \
  && grep -Fq "secguard.up.railway.app" <<<"$ar_help_out"; then
  pass "$host: archive-receipts --help exits 0 offline with expected usage"
else
  fail "$host" "archive-receipts --help failed (rc=$ar_help_rc output=$ar_help_out)"
fi

# archive-receipts fails closed offline on bad usage/reason or missing/permissive ~/.config/ko/archive identity files
env -u KO_MAIL_ARCHIVE_DIR -u XDG_CONFIG_HOME \
  HOME="$T" XDG_RUNTIME_DIR="$T" KO_AUTH_BIN="$T/ko-auth-spy" \
  "$bin" archive-receipts >"$T/ar-usage.out" 2>&1
ar_usage_rc=$?
ar_usage_out=$(cat "$T/ar-usage.out")
if [ "$ar_usage_rc" -eq 2 ] && grep -Fq "usage: ko-mail archive-receipts inspect|read --reason" <<<"$ar_usage_out"; then
  pass "$host: archive-receipts missing args fails closed (exit 2)"
else
  fail "$host" "archive-receipts missing args failed (rc=$ar_usage_rc output=$ar_usage_out)"
fi

check_offline_fail "archive-receipts rejects short --reason (exit 2)" 2 \
  "archive reason must be at least 10 characters" \
  archive-receipts inspect --reason "too short"

env -u KO_MAIL_ARCHIVE_DIR -u XDG_CONFIG_HOME \
  HOME="$T" XDG_RUNTIME_DIR="$T" KO_AUTH_BIN="$T/ko-auth-spy" \
  "$bin" archive-receipts inspect --reason "Offline archive receipt test" >"$T/ar-missing-home.out" 2>&1
ar_missing_home_rc=$?
ar_missing_home_out=$(cat "$T/ar-missing-home.out")
if [ "$ar_missing_home_rc" -eq 1 ] && grep -Fq "archive identity directory unavailable" <<<"$ar_missing_home_out"; then
  pass "$host: archive-receipts inspect fails closed when ~/.config/ko/archive is absent"
else
  fail "$host" "archive-receipts missing ~/.config/ko/archive check failed (rc=$ar_missing_home_rc output=$ar_missing_home_out)"
fi

env -u KO_MAIL_ARCHIVE_DIR \
  HOME="$T" XDG_CONFIG_HOME="$T/xdg" XDG_RUNTIME_DIR="$T" KO_AUTH_BIN="$T/ko-auth-spy" \
  "$bin" archive-receipts read --reason "Offline archive receipt test" >"$T/ar-missing-xdg.out" 2>&1
ar_missing_xdg_rc=$?
ar_missing_xdg_out=$(cat "$T/ar-missing-xdg.out")
if [ "$ar_missing_xdg_rc" -eq 1 ] && grep -Fq "archive identity directory unavailable" <<<"$ar_missing_xdg_out"; then
  pass "$host: archive-receipts read fails closed when \$XDG_CONFIG_HOME/ko/archive is absent"
else
  fail "$host" "archive-receipts missing XDG archive dir check failed (rc=$ar_missing_xdg_rc output=$ar_missing_xdg_out)"
fi

mkdir -p "$T/archive-perm"
chmod 0755 "$T/archive-perm"
KO_MAIL_ARCHIVE_DIR="$T/archive-perm" \
  check_offline_fail "archive-receipts refuses permissive 0755 archive identity dir" 1 \
  "overly permissive mode" \
  archive-receipts inspect --reason "Offline archive receipt test"

mkdir -p "$T/archive-empty"
chmod 0700 "$T/archive-empty"
ln -s "$T/archive-empty" "$T/archive-link"
KO_MAIL_ARCHIVE_DIR="$T/archive-link" \
  check_offline_fail "archive-receipts refuses symlinked archive identity dir" 1 \
  "archive identity directory unavailable" \
  archive-receipts inspect --reason "Offline archive receipt test"

KO_MAIL_ARCHIVE_DIR="$T/archive-empty" \
  check_offline_fail "archive-receipts fails closed when 0700 archive dir lacks identity files" 1 \
  "open archive client certificate" \
  archive-receipts inspect --reason "Offline archive receipt test"

mkdir -p "$T/archive-loose-cert"
chmod 0700 "$T/archive-loose-cert"
printf 'dummy\n' > "$T/archive-loose-cert/keiki-client.crt"
chmod 0666 "$T/archive-loose-cert/keiki-client.crt"
KO_MAIL_ARCHIVE_DIR="$T/archive-loose-cert" \
  check_offline_fail "archive-receipts refuses world-writable keiki-client.crt" 1 \
  "overly permissive mode" \
  archive-receipts inspect --reason "Offline archive receipt test"

if [ ! -e "$T/ko-auth-called" ]; then
  pass "$host: offline fail-closed checks made zero ko-auth calls"
else
  fail "$host" "ko-auth spy was unexpectedly invoked during offline fail-closed checks"
fi

for flag in --token=test --secret=test --body=test --draft-token=test -draft-token=test; do
  sens_out=$(HOME="$T" XDG_RUNTIME_DIR="$T" "$bin" "$flag" 2>&1)
  sens_rc=$?
  if [ "$sens_rc" -eq 2 ] && grep -Fq "refusing sensitive value on argv" <<<"$sens_out"; then
    pass "$host: ko-mail rejects $flag on argv (exit 2)"
  else
    fail "$host" "expected argv rejection for $flag exit 2, got rc=$sens_rc output=$sens_out"
  fi
done

unknown_out=$(HOME="$T" XDG_RUNTIME_DIR="$T" "$bin" nonexistent-subcommand 2>&1)
unknown_rc=$?
if [ "$unknown_rc" -eq 2 ] && grep -Fq "unknown subcommand" <<<"$unknown_out"; then
  pass "$host: ko-mail rejects unknown subcommand (exit 2)"
else
  fail "$host" "expected unknown subcommand exit 2, got rc=$unknown_rc output=$unknown_out"
fi

# archive-receipt-gateway isolated package (x86_64-linux only, NOT in home.packages)
gw_prog=$(nix eval --max-jobs 0 --raw "$FLAKE#packages.x86_64-linux.archive-receipt-gateway.meta.mainProgram" 2>/dev/null) \
  || { fail "packages.x86_64-linux.archive-receipt-gateway" "did not evaluate"; gw_prog=""; }
if [ "$gw_prog" = "archive-receipt-gateway" ]; then
  pass "packages.x86_64-linux.archive-receipt-gateway exposes mainProgram=archive-receipt-gateway"
else
  fail "packages.x86_64-linux.archive-receipt-gateway" "want mainProgram=archive-receipt-gateway, got ${gw_prog:-<empty>}"
fi

for h in $hosts; do
  leaked=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$h.config.home.packages" \
    --apply 'ps: let m = builtins.filter (p: (p.meta.mainProgram or "") == "archive-receipt-gateway") ps;
             in if m == [] then "" else (builtins.head m).name' 2>/dev/null) \
    || { fail "$h" "home.packages did not evaluate for archive-receipt-gateway check"; continue; }
  if [ -z "$leaked" ]; then
    pass "$h: archive-receipt-gateway is NOT in home.packages (isolated service only)"
  else
    fail "$h" "archive-receipt-gateway leaked into home.packages ($leaked)"
  fi
done

if [ "$(uname -s)" = "Linux" ] && [ "$(uname -m)" = "x86_64" ]; then
  gw_out=$(nix build --no-link --print-out-paths "$FLAKE#packages.x86_64-linux.archive-receipt-gateway") \
    || { fail "archive-receipt-gateway" "nix build failed"; gw_out=""; }
  if [ -n "$gw_out" ]; then
    if [ -x "$gw_out/bin/archive-receipt-gateway" ] \
      && [ -x "$gw_out/libexec/ko-mail-archive/archive_gateway_supervisor.py" ] \
      && [ -x "$gw_out/libexec/ko-mail-archive/keiki_principal.py" ]; then
      pass "archive-receipt-gateway package ships static binary + supervisor + keiki_principal.py"
    else
      fail "archive-receipt-gateway" "missing expected binary or libexec scripts in $gw_out"
    fi
  fi
fi

echo "$((n-fails))/$n passed"
[ "$fails" -eq 0 ]
