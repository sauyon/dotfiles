#!/usr/bin/env bash
# Cases for the local Mumble voice server (Murmur; pkgs.murmur) landing on
# fujiwara and nowhere else:
#
#   * fujiwara ships `murmur` (meta.mainProgram == "mumble-server") in
#     `home.packages`.
#   * fujiwara manages `~/.config/mumble-server/mumble-server.ini` with the
#     expected LAN-friendly settings (SQLite under XDG data home, port 64738,
#     bind-all host=, open password, 558000 bps bandwidth, 50 users, stderr
#     logging, bonjour=false, allowping=true).
#   * fujiwara defines `systemd.user.services.mumble-server` enabled in
#     `default.target`, restarting on failure, pre-creating the data dir,
#     running `mumble-server -fg -ini ...`, and carrying X-Restart-Triggers.
#   * Every other host in `homeConfigurations` (including Darwin `mari`) has
#     none of the package, ini file, or systemd user service.
#
# Evaluation only (--max-jobs 0): this never builds a derivation.
#
#   ./tests/mumble-server.sh
#   ./tests/mumble-server.sh /path/to/flake
set -u
set -o pipefail

FLAKE="${1:-$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)}"
[ -f "$FLAKE/flake.nix" ] || { echo "no flake.nix in: $FLAKE" >&2; exit 1; }
echo "testing $FLAKE"

fails=0; n=0
ok()  { n=$((n+1)); printf 'ok %d - %s\n' "$n" "$1"; }
bad() { n=$((n+1)); fails=$((fails+1)); printf 'FAIL %d - %s\n' "$n" "$1"; }

hosts=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations" \
  --apply builtins.attrNames 2>/dev/null | jq -r '.[]') \
  || { echo "could not list homeConfigurations" >&2; exit 1; }
[ -n "$hosts" ] || { echo "this flake has no homeConfigurations" >&2; exit 1; }

# ── Case 1: fujiwara package ─────────────────────────────────────────────────
pkg_name=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.fujiwara.config.home.packages" \
  --apply 'ps: let m = builtins.filter (p: (p.pname or "") == "murmur" && (p.meta.mainProgram or "") == "mumble-server") ps;
           in if m == [] then "" else (builtins.head m).name' 2>/dev/null)
if [[ "$pkg_name" == murmur-* ]]; then
  ok "fujiwara home.packages includes murmur ($pkg_name, mainProgram=mumble-server)"
else
  bad "fujiwara home.packages missing murmur with mainProgram=mumble-server (got ${pkg_name:-<none>})"
fi

# ── Case 2: fujiwara mumble-server.ini ───────────────────────────────────────
xdg_json=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.fujiwara.config.xdg" \
  --apply 'x: { inherit (x) configHome dataHome; }' 2>/dev/null) \
  || { echo "could not evaluate fujiwara xdg paths" >&2; exit 1; }
config_home=$(jq -r '.configHome' <<<"$xdg_json")
data_home=$(jq -r '.dataHome' <<<"$xdg_json")

ini_enabled=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.fujiwara.config.xdg.configFile" \
  --apply 'f: if (f ? "mumble-server/mumble-server.ini") && (f."mumble-server/mumble-server.ini".enable or false) then "yes" else "no"' 2>/dev/null)
if [ "$ini_enabled" = "yes" ]; then
  ok "fujiwara manages xdg.configFile.\"mumble-server/mumble-server.ini\""
else
  bad "fujiwara missing or disabled xdg.configFile.\"mumble-server/mumble-server.ini\""
fi

ini_text=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.fujiwara.config.xdg.configFile.\"mumble-server/mumble-server.ini\".text" 2>/dev/null || true)
expected_lines=(
  "database=${data_home}/mumble-server/mumble-server.sqlite"
  "port=64738"
  "host="
  "serverpassword="
  "bandwidth=558000"
  "users=50"
  'welcometext="Welcome to fujiwara Mumble."'
  "logfile="
  "bonjour=false"
  "allowping=true"
)
missing_lines=""
for line in "${expected_lines[@]}"; do
  if ! grep -Fqx "$line" <<<"$ini_text"; then
    missing_lines="${missing_lines}${missing_lines:+, }${line}"
  fi
done
if [ -z "$missing_lines" ]; then
  ok "fujiwara mumble-server.ini carries all expected LAN settings"
else
  bad "fujiwara mumble-server.ini missing lines: $missing_lines"
fi

# ── Case 3: fujiwara systemd.user.services.mumble-server ─────────────────────
svc_json=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.fujiwara.config.systemd.user.services" \
  --apply 's: if s ? "mumble-server" then {
    present = true;
    wantedBy = s.mumble-server.Install.WantedBy or [];
    restart = s.mumble-server.Service.Restart or "";
    execStartPre = s.mumble-server.Service.ExecStartPre or "";
    execStart = s.mumble-server.Service.ExecStart or "";
    triggers = builtins.length (s.mumble-server.Unit.X-Restart-Triggers or []);
  } else { present = false; }' 2>/dev/null) \
  || { echo "could not evaluate fujiwara systemd.user.services" >&2; exit 1; }

if [ "$(jq -r '.present' <<<"$svc_json")" = "true" ]; then
  ok "fujiwara defines systemd.user.services.mumble-server"
else
  bad "fujiwara missing systemd.user.services.mumble-server"
fi

if jq -e '.wantedBy | index("default.target") != null' <<<"$svc_json" >/dev/null; then
  ok "fujiwara mumble-server.service is WantedBy default.target"
else
  bad "fujiwara mumble-server.service WantedBy does not include default.target"
fi

got_restart=$(jq -r '.restart' <<<"$svc_json")
if [ "$got_restart" = "on-failure" ]; then
  ok "fujiwara mumble-server.service has Restart=on-failure"
else
  bad "fujiwara mumble-server.service Restart: want on-failure, got ${got_restart:-<empty>}"
fi

got_pre=$(jq -r '.execStartPre' <<<"$svc_json")
if [[ "$got_pre" == */bin/mkdir\ -p\ "${data_home}/mumble-server" ]]; then
  ok "fujiwara mumble-server.service ExecStartPre creates ${data_home}/mumble-server"
else
  bad "fujiwara mumble-server.service ExecStartPre unexpected: ${got_pre:-<empty>}"
fi

got_start_count=$(jq -r 'if (.execStart | type) == "array" then (.execStart | length) else 1 end' <<<"$svc_json")
got_start=$(jq -r 'if (.execStart | type) == "array" then (.execStart[0] // "") else .execStart end' <<<"$svc_json")
if [ "$got_start_count" -eq 1 ] && [[ "$got_start" == */bin/mumble-server\ -fg\ -ini\ "${config_home}/mumble-server/mumble-server.ini" ]]; then
  ok "fujiwara mumble-server.service ExecStart invokes mumble-server -fg -ini"
else
  bad "fujiwara mumble-server.service ExecStart unexpected (count=$got_start_count): ${got_start:-<empty>}"
fi

got_triggers=$(jq -r '.triggers' <<<"$svc_json")
if [ "${got_triggers:-0}" -ge 1 ]; then
  ok "fujiwara mumble-server.service sets Unit.X-Restart-Triggers"
else
  bad "fujiwara mumble-server.service missing Unit.X-Restart-Triggers"
fi

# ── Case 4: no leakage onto non-fujiwara hosts (Linux or Darwin) ─────────────
for h in $hosts; do
  [ "$h" = "fujiwara" ] && continue
  leak_json=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.$h.config" \
    --apply 'c: {
      hasPkg = builtins.any (p: (p.pname or "") == "murmur") c.home.packages;
      hasIni = (c.xdg.configFile ? "mumble-server/mumble-server.ini")
               && (c.xdg.configFile."mumble-server/mumble-server.ini".enable or false);
      hasSvc = (c.systemd.user.services or {}) ? "mumble-server";
    }' 2>/dev/null) \
    || { bad "$h: failed to evaluate leakage check"; continue; }

  leaks=$(jq -r '[
    (if .hasPkg then "package" else empty end),
    (if .hasIni then "ini" else empty end),
    (if .hasSvc then "service" else empty end)
  ] | join(", ")' <<<"$leak_json")
  if [ -z "$leaks" ]; then
    ok "$h has no murmur package, ini, or systemd service"
  else
    bad "$h leaked mumble-server artifacts: $leaks"
  fi
done

echo "$((n-fails))/$n passed"
[ "$fails" -eq 0 ]
