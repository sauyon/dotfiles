#!/usr/bin/env bash
# Cases for RTK (`rtk.nix`, `home/skills/rtk/SKILL.md`, `home/.claude/CLAUDE.md`):
#   * Every host in `homeConfigurations` installs `rtk` (`bin/rtk`) in
#     `home.packages`.
#   * Every host sets `RTK_SUPPRESS_HOOK_WARNING = "1"` in `home.sessionVariables`.
#   * Every host installs the `rtk` skill in .agents/skills, .claude/skills,
#     and .gemini/config/skills; .cursor/skills only on utsuho (matching
#     tests/agent-clis.sh).
#   * `~/.claude/CLAUDE.md` carries concise `rtk` guidance.
#   * Building `rtk` for this host produces a working `bin/rtk` whose
#     `--version` matches the derivation's version and whose stderr is clean
#     under `RTK_SUPPRESS_HOOK_WARNING=1` even with `~/.claude/settings.json`.
#
#   ./tests/rtk.sh                  # tests this checkout
#   ./tests/rtk.sh /path/to/flake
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
    --apply 'ps: let m = builtins.filter (p: (p.meta.mainProgram or "") == "rtk") ps;
             in if m == [] then "" else (builtins.head m).name' 2>/dev/null) \
    || { fail "$h" "home.packages did not evaluate"; continue; }
  if [ -z "$name" ]; then
    fail "$h" "no package with meta.mainProgram == rtk in home.packages"
  elif [[ "$name" == rtk-* ]]; then
    pass "$h: rtk in home.packages ($name)"
  else
    fail "$h" "unexpected rtk package name: $name"
  fi

  suppress=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$h.config.home.sessionVariables" \
    --apply 'sv: sv.RTK_SUPPRESS_HOOK_WARNING or ""' 2>/dev/null) \
    || { fail "$h" "home.sessionVariables did not evaluate"; continue; }
  if [ "$suppress" = "1" ]; then
    pass "$h: RTK_SUPPRESS_HOOK_WARNING=1"
  else
    fail "$h" "RTK_SUPPRESS_HOOK_WARNING: want 1, got ${suppress:-<unset>}"
  fi

  files=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$h.config.home.file" \
    --apply 'fs: builtins.concatStringsSep "\n" (map (f: f.target) (builtins.attrValues fs))' 2>/dev/null) \
    || { fail "$h" "home.file did not evaluate"; continue; }

  for dir in .agents/skills .claude/skills .gemini/config/skills; do
    if printf '%s\n' "$files" | grep -Fxq "$dir/rtk"; then
      pass "$h: $dir/rtk installed"
    else
      fail "$h" "missing $dir/rtk"
    fi
  done

  has_cursor=no
  printf '%s\n' "$files" | grep -Fxq ".cursor/skills/rtk" && has_cursor=yes
  want_cursor=no; [ "$h" = utsuho ] && want_cursor=yes
  if [ "$has_cursor" = "$want_cursor" ]; then
    pass "$h: .cursor/skills/rtk is $want_cursor"
  else
    fail "$h" ".cursor/skills/rtk: want $want_cursor, got $has_cursor"
  fi
done

if grep -q '`rtk`' "$FLAKE/home/.claude/CLAUDE.md" && grep -q 'rtk go test' "$FLAKE/home/.claude/CLAUDE.md"; then
  pass "home/.claude/CLAUDE.md includes concise rtk guidance"
else
  fail "CLAUDE.md" "missing expected rtk guidance in home/.claude/CLAUDE.md"
fi

if [ -s "$FLAKE/home/skills/rtk/SKILL.md" ] && grep -q '^name: rtk$' "$FLAKE/home/skills/rtk/SKILL.md"; then
  pass "home/skills/rtk/SKILL.md has valid skill header"
else
  fail "SKILL.md" "home/skills/rtk/SKILL.md missing or malformed"
fi

host=$(cat /etc/hostname 2>/dev/null || uname -n)
if ! grep -qx "$host" <<<"$hosts"; then
  host=$(head -n1 <<<"$hosts")
fi

drv=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$host.config.home.packages" \
  --apply 'ps: (builtins.head (builtins.filter (p: (p.meta.mainProgram or "") == "rtk") ps)).drvPath') \
  || { echo "could not locate rtk drvPath on $host" >&2; exit 1; }
want_version=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$host.config.home.packages" \
  --apply 'ps: (builtins.head (builtins.filter (p: (p.meta.mainProgram or "") == "rtk") ps)).version') \
  || { echo "could not locate rtk version on $host" >&2; exit 1; }
out=$(nix build --no-link --print-out-paths "${drv}^out") \
  || { echo "could not build rtk for $host" >&2; exit 1; }

if [ -x "$out/bin/rtk" ]; then
  pass "$host: bin/rtk is executable"
else
  fail "$host" "bin/rtk missing or not executable in $out"
fi

ver_out=$("$out/bin/rtk" --version 2>/dev/null || true)
if [ "$ver_out" = "rtk $want_version" ]; then
  pass "$host: rtk --version matches derivation ($ver_out)"
else
  fail "$host" "rtk --version mismatch: want 'rtk $want_version', got '${ver_out:-<empty>}'"
fi

T=$(mktemp -d); trap 'rm -rf "$T"' EXIT
mkdir -p "$T/.claude"
printf '{}\n' > "$T/.claude/settings.json"
HOME="$T" XDG_CONFIG_HOME="$T/.config" XDG_DATA_HOME="$T/.local/share" \
  RTK_SUPPRESS_HOOK_WARNING=1 "$out/bin/rtk" git status >"$T/out" 2>"$T/err" \
  || fail "$host" "rtk git status failed"
if [ ! -s "$T/err" ]; then
  pass "$host: RTK_SUPPRESS_HOOK_WARNING=1 suppresses hook warning on stderr"
else
  fail "$host" "unexpected stderr from rtk git status: $(cat "$T/err")"
fi

echo "$((n-fails))/$n passed"
[ "$fails" -eq 0 ]
