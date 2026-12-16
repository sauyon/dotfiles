#!/usr/bin/env bash
# Cases for the local Mumble voice server (Murmur; pkgs.murmur) landing on
# fujiwara and nowhere else:
#
#   * fujiwara ships `murmur` (meta.mainProgram == "mumble-server") in
#     `home.packages`.
#   * fujiwara manages `~/.config/mumble-server/mumble-server.ini` with the
#     expected base LAN settings (SQLite under XDG data home, port 64738,
#     open password, 558000 bps bandwidth, 50 users, stderr logging,
#     bonjour=false, allowping=true) and NO uncommented `host=` line (neither
#     wildcard nor hardcoded DHCP IP).
#   * fujiwara defines `systemd.user.services.mumble-server` enabled in
#     `default.target`, ordered after `network-online.target`, restarting on
#     failure (`RestartSec=5`), pre-creating the data dir, carrying
#     X-Restart-Triggers, and running the `mumble-server-start` wrapper that:
#       - carries `pkgs.iproute2` in PATH (no ambient `/usr/bin/ip`),
#       - resolves `wlp192s0`'s current global IPv4 via `ip -4 -o addr show`,
#       - refuses to start if `wlp192s0` has no global IPv4 (no `0.0.0.0`
#         or wildcard fallback),
#       - writes `$XDG_RUNTIME_DIR/mumble-server.ini` combining the base ini
#         with `host=<wifi_ip>`, and
#       - execs `mumble-server -fg -ini "$runtime_ini"`.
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

tmp_dir=$(mktemp -d)
trap 'rm -rf "$tmp_dir"' EXIT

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
  ok "fujiwara mumble-server.ini carries all expected base LAN settings"
else
  bad "fujiwara mumble-server.ini missing lines: $missing_lines"
fi

if grep -Eq '^[[:space:]]*host[[:space:]]*=' <<<"$ini_text"; then
  bad "fujiwara mumble-server.ini must omit host= (no wildcard or hardcoded DHCP IP)"
else
  ok "fujiwara mumble-server.ini omits host= (injected at runtime from wlp192s0)"
fi

# ── Case 3: fujiwara systemd.user.services.mumble-server ─────────────────────
svc_json=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.fujiwara.config.systemd.user.services" \
  --apply 's: if s ? "mumble-server" then {
    present = true;
    after = s.mumble-server.Unit.After or [];
    wantedBy = s.mumble-server.Install.WantedBy or [];
    restart = s.mumble-server.Service.Restart or "";
    restartSec = s.mumble-server.Service.RestartSec or null;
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

if jq -e '.after | index("network-online.target") != null' <<<"$svc_json" >/dev/null; then
  ok "fujiwara mumble-server.service is ordered After network-online.target"
else
  bad "fujiwara mumble-server.service After does not include network-online.target"
fi

if jq -e '.wantedBy | index("default.target") != null' <<<"$svc_json" >/dev/null; then
  ok "fujiwara mumble-server.service is WantedBy default.target"
else
  bad "fujiwara mumble-server.service WantedBy does not include default.target"
fi

got_restart=$(jq -r '.restart' <<<"$svc_json")
got_restart_sec=$(jq -r '.restartSec // ""' <<<"$svc_json")
if [ "$got_restart" = "on-failure" ] && [ "$got_restart_sec" = "5" ]; then
  ok "fujiwara mumble-server.service has Restart=on-failure and RestartSec=5"
else
  bad "fujiwara mumble-server.service Restart/RestartSec: want on-failure/5, got ${got_restart:-<empty>}/${got_restart_sec:-<empty>}"
fi

got_pre=$(jq -r '.execStartPre' <<<"$svc_json")
if [[ "$got_pre" == */bin/mkdir\ -p\ "${data_home}/mumble-server" ]]; then
  ok "fujiwara mumble-server.service ExecStartPre creates ${data_home}/mumble-server"
else
  bad "fujiwara mumble-server.service ExecStartPre unexpected: ${got_pre:-<empty>}"
fi

got_start_count=$(jq -r 'if (.execStart | type) == "array" then (.execStart | length) else 1 end' <<<"$svc_json")
got_start=$(jq -r 'if (.execStart | type) == "array" then (.execStart[0] // "") else .execStart end' <<<"$svc_json")
if [ "$got_start_count" -eq 1 ] && [[ "$got_start" == /nix/store/*-mumble-server-start/bin/mumble-server-start ]]; then
  ok "fujiwara mumble-server.service ExecStart invokes mumble-server-start wrapper"
else
  bad "fujiwara mumble-server.service ExecStart unexpected (count=$got_start_count): ${got_start:-<empty>}"
fi

got_triggers=$(jq -r '.triggers' <<<"$svc_json")
if [ "${got_triggers:-0}" -ge 1 ]; then
  ok "fujiwara mumble-server.service sets Unit.X-Restart-Triggers"
else
  bad "fujiwara mumble-server.service missing Unit.X-Restart-Triggers"
fi

# ── Case 3b: inspect mumble-server-start wrapper (eval-only via .drv) ────────
wrapper_drv=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.fujiwara.config.systemd.user.services.mumble-server.Service" \
  --apply 's:
    let
      es = if builtins.isList s.ExecStart then builtins.head s.ExecStart else s.ExecStart;
      drvs = builtins.attrNames (builtins.getContext es);
    in if drvs == [] then "" else builtins.head drvs' 2>/dev/null || true)

wrapper_text=""
if [ -n "$wrapper_drv" ]; then
  wrapper_text=$(nix derivation show "$wrapper_drv" 2>/dev/null \
    | jq -r '(.derivations // .) | to_entries[0].value | (.structuredAttrs.text // .env.text // "")')
fi

if [ -n "$wrapper_text" ]; then
  ok "extracted mumble-server-start wrapper text from derivation ($wrapper_drv)"
else
  bad "could not extract mumble-server-start wrapper text from ${wrapper_drv:-<none>}"
fi

if grep -Eq '^export PATH="[^"]*iproute2-[^"]*/bin' <<<"$wrapper_text"; then
  ok "mumble-server-start wrapper includes pkgs.iproute2 in PATH"
else
  bad "mumble-server-start wrapper missing pkgs.iproute2 in PATH"
fi

if grep -Fq 'iface="wlp192s0"' <<<"$wrapper_text" \
  && grep -Fq 'ip -4 -o addr show dev "$iface" scope global' <<<"$wrapper_text"; then
  ok "mumble-server-start wrapper resolves global IPv4 on wlp192s0 via ip -4 -o addr show"
else
  bad "mumble-server-start wrapper does not query wlp192s0 global IPv4 as expected"
fi

if grep -Eq 'exec /nix/store/[a-z0-9]{32}-murmur-[^/]+/bin/mumble-server -fg -ini "\$runtime_ini"' <<<"$wrapper_text"; then
  ok "mumble-server-start wrapper execs murmur mumble-server -fg -ini \"\$runtime_ini\""
else
  bad "mumble-server-start wrapper does not exec murmur mumble-server -fg -ini \"\$runtime_ini\""
fi

wrapper_file="$tmp_dir/mumble-server-start"
printf '%s\n' "$wrapper_text" > "$wrapper_file"
if bash -n "$wrapper_file" 2>/dev/null; then
  ok "mumble-server-start wrapper passes bash -n syntax check"
else
  bad "mumble-server-start wrapper failed bash -n"
fi

# Behavioral tests on a harnessed copy of the exact wrapper script:
# substitute base_ini, prepend fake bin dir to PATH, and replace exec murmur
# with a stub so we can verify runtime ini generation and fail-closed behavior
# without building or binding any sockets.
harness_bin="$tmp_dir/bin"
mkdir -p "$harness_bin"
base_ini_fixture="$tmp_dir/base.ini"
printf '%s\n' "$ini_text" > "$base_ini_fixture"

cat > "$harness_bin/stub-murmur" <<'EOF'
#!/usr/bin/env bash
printf 'EXEC_ARGS=%s\n' "$*"
EOF
chmod +x "$harness_bin/stub-murmur"

harness_script="$tmp_dir/harness.sh"
sed -E \
  -e "s|^export PATH=\"(.*)\"$|export PATH=\"${harness_bin}:\1\"|" \
  -e "s|^base_ini=.*$|base_ini=\"${base_ini_fixture}\"|" \
  -e "s|exec /nix/store/[a-z0-9]{32}-murmur-[^/]+/bin/mumble-server |exec \"${harness_bin}/stub-murmur\" |" \
  "$wrapper_file" > "$harness_script"
chmod +x "$harness_script"

# Subcase A: wlp192s0 has a global IPv4 -> binds ONLY that IPv4 in runtime ini
cat > "$harness_bin/ip" <<'EOF'
#!/usr/bin/env bash
if [ "$*" != "-4 -o addr show dev wlp192s0 scope global" ]; then
  echo "unexpected ip args: $*" >&2
  exit 2
fi
printf '3: wlp192s0    inet 192.168.1.25/24 brd 192.168.1.255 scope global dynamic noprefixroute wlp192s0\\       valid_lft 76201sec preferred_lft 76201sec\n'
EOF
chmod +x "$harness_bin/ip"

rt_ok="$tmp_dir/rt-ok"
mkdir -p "$rt_ok"
if out_ok=$(XDG_RUNTIME_DIR="$rt_ok" bash "$harness_script" 2>&1) \
  && [ "$out_ok" = "EXEC_ARGS=-fg -ini ${rt_ok}/mumble-server.ini" ] \
  && grep -Fqx "host=192.168.1.25" "${rt_ok}/mumble-server.ini" \
  && [ "$(grep -Ec '^[[:space:]]*host[[:space:]]*=' "${rt_ok}/mumble-server.ini")" -eq 1 ] \
  && grep -Fqx "port=64738" "${rt_ok}/mumble-server.ini"; then
  ok "wrapper binds resolved wlp192s0 IPv4 (host=192.168.1.25) in runtime ini"
else
  bad "wrapper failed valid wlp192s0 IPv4 case (out=${out_ok:-<empty>})"
fi

# Subcase B: wlp192s0 has no IPv4 (empty ip output) -> refuses to start (no wildcard fallback)
cat > "$harness_bin/ip" <<'EOF'
#!/usr/bin/env bash
exit 0
EOF
chmod +x "$harness_bin/ip"

rt_empty="$tmp_dir/rt-empty"
mkdir -p "$rt_empty"
if out_empty=$(XDG_RUNTIME_DIR="$rt_empty" bash "$harness_script" 2>&1); then
  bad "wrapper unexpectedly succeeded when wlp192s0 has no global IPv4 (out=$out_empty)"
elif [ ! -e "${rt_empty}/mumble-server.ini" ] && grep -Fq "wlp192s0" <<<"$out_empty"; then
  ok "wrapper fails cleanly without wildcard fallback when wlp192s0 has no IPv4"
else
  bad "wrapper failure handling unexpected for empty IPv4 (out=$out_empty)"
fi

# Subcase C: wlp192s0 device absent (ip exits non-zero) -> refuses to start
cat > "$harness_bin/ip" <<'EOF'
#!/usr/bin/env bash
echo 'Device "wlp192s0" does not exist.' >&2
exit 1
EOF
chmod +x "$harness_bin/ip"

rt_missing="$tmp_dir/rt-missing"
mkdir -p "$rt_missing"
if out_missing=$(XDG_RUNTIME_DIR="$rt_missing" bash "$harness_script" 2>&1); then
  bad "wrapper unexpectedly succeeded when wlp192s0 device is missing (out=$out_missing)"
elif [ ! -e "${rt_missing}/mumble-server.ini" ] && grep -Fq "wlp192s0" <<<"$out_missing"; then
  ok "wrapper fails cleanly when wlp192s0 device does not exist"
else
  bad "wrapper failure handling unexpected for missing device (out=$out_missing)"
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
