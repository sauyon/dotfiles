#!/usr/bin/env bash
# Cases for declarative Qwen4 llama-server (Vulkan + MTP), app-qwen4.slice,
# and ai.ko.ag Cloudflare Tunnel landing on fujiwara and nowhere else:
#
#   * fujiwara ships `llama-cpp-vulkan` (wrapped with Nix Mesa RADV ICD) and
#     `cloudflared` in `home.packages`.
#   * fujiwara defines `systemd.user.slices.app-qwen4` carrying
#     `ManagedOOMMemoryPressure=kill`, `ManagedOOMMemoryPressureLimit=25%`,
#     and `ManagedOOMSwap=kill` (parent slice so systemd-oomd can kill its
#     descendant `qwen4-server.service`).
#   * fujiwara defines `systemd.user.services.qwen4-server` in
#     `Slice=app-qwen4.slice`, enabled in `default.target`, ordered after
#     `network-online.target` and `sops-nix.service`, guarded by
#     `ConditionPathExists` for both shards, MTP draft, mmproj, and API key files,
#     carrying `OOMScoreAdjust=500`, `OOMPolicy=kill`, `StartLimitBurst=3`,
#     `StartLimitIntervalSec=600`, `RestartPreventExitStatus` containing
#     `78` (WITHOUT `SIGKILL`, enabling OOM auto-recovery), with
#     `TimeoutStartSec=180`, `Restart=on-failure`, `RestartSec=60`, Mesa RADV Vulkan
#     `Environment`, `ExecStartPre` non-empty API key guard, `ExecStartPost`
#     `/health` + `$MAINPID` readiness probe, and exact verified `ExecStart`
#     flags (`127.0.0.1:8080`, `--api-key-file`, `--min-p 0.05`,
#     `--presence-penalty 0.5`, `--dry-multiplier 0.8`).
#   * fujiwara defines `systemd.user.services.cloudflared-ai` coupled to
#     `qwen4-server.service` via `BindsTo`, `PartOf`, `After`, and
#     `Install.WantedBy` (so it comes back automatically after an OOM
#     restart of `qwen4-server.service`), guarded by `ConditionPathExists`
#     on both `/home/sauyon/.cloudflared/ai-config.yml` and its referenced
#     credentials JSON path, running
#     `cloudflared tunnel --config /home/sauyon/.cloudflared/ai-config.yml run`
#     with `Restart=on-failure` and `RestartSec=5`.
#   * Built `llama-server --help` confirms support for `--spec-type`,
#     `draft-mtp`, `--spec-draft-n-max`, `--load-mode`, `--lazy-mode`,
#     `--mmproj`, `-md`, `--api-key-file`, `-fa`, `--cache-type-k`,
#     `--cache-type-v`, `--jinja`, `--alias`, and all sampling and DRY flags.
#   * On a host with a readable AMD `/dev/dri/renderD*` device (vendor 0x1002),
#     `env -i llama-server --list-devices` detects Radeon / RADV cleanly with
#     zero Vulkan Loader errors (skipped gracefully on non-AMD / CI hosts).
#   * Every other host in `homeConfigurations` (including Darwin `mari`) has
#     none of llama-cpp-vulkan, cloudflared, app-qwen4.slice,
#     qwen4-server.service, or cloudflared-ai.service.
#
#   ./tests/qwen4.sh
#   ./tests/qwen4.sh /path/to/flake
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

# ── Case 1: fujiwara packages ────────────────────────────────────────────────
pkg_json=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.fujiwara.config.home.packages" \
  --apply 'ps: {
    hasLlama = builtins.any (p: builtins.substring 0 17 (p.name or "") == "llama-cpp-vulkan-") ps;
    hasCloudflared = builtins.any (p: (p.pname or "") == "cloudflared") ps;
  }' 2>/dev/null) \
  || { echo "could not evaluate fujiwara home.packages" >&2; exit 1; }

if [ "$(jq -r '.hasLlama' <<<"$pkg_json")" = "true" ]; then
  ok "fujiwara home.packages includes llama-cpp-vulkan"
else
  bad "fujiwara home.packages missing llama-cpp-vulkan"
fi

if [ "$(jq -r '.hasCloudflared' <<<"$pkg_json")" = "true" ]; then
  ok "fujiwara home.packages includes cloudflared"
else
  bad "fujiwara home.packages missing cloudflared"
fi

# ── Case 2: fujiwara systemd.user.slices.app-qwen4 ───────────────────────────
slice_json=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.fujiwara.config.systemd.user.slices" \
  --apply 's: if s ? "app-qwen4" then {
    present = true;
    managedOomSwap = s.app-qwen4.Slice.ManagedOOMSwap or "";
    managedOomPressure = s.app-qwen4.Slice.ManagedOOMMemoryPressure or "";
    managedOomPressureLimit = s.app-qwen4.Slice.ManagedOOMMemoryPressureLimit or "";
  } else { present = false; }' 2>/dev/null) \
  || { echo "could not evaluate fujiwara systemd.user.slices.app-qwen4" >&2; exit 1; }

if [ "$(jq -r '.present' <<<"$slice_json")" = "true" ] \
  && [ "$(jq -r '.managedOomSwap' <<<"$slice_json")" = "kill" ] \
  && [ "$(jq -r '.managedOomPressure' <<<"$slice_json")" = "kill" ] \
  && [ "$(jq -r '.managedOomPressureLimit' <<<"$slice_json")" = "25%" ]; then
  ok "fujiwara defines app-qwen4.slice with ManagedOOMMemoryPressure=kill, Limit=25%, ManagedOOMSwap=kill"
else
  bad "fujiwara app-qwen4.slice unexpected: $slice_json"
fi

# ── Case 3: fujiwara systemd.user.services.qwen4-server ──────────────────────
qwen_json=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.fujiwara.config.systemd.user.services" \
  --apply 's: if s ? "qwen4-server" then {
    present = true;
    after = s.qwen4-server.Unit.After or [];
    wants = s.qwen4-server.Unit.Wants or [];
    conditions = s.qwen4-server.Unit.ConditionPathExists or [];
    startLimitBurst = s.qwen4-server.Unit.StartLimitBurst or null;
    startLimitInterval = s.qwen4-server.Unit.StartLimitIntervalSec or null;
    wantedBy = s.qwen4-server.Install.WantedBy or [];
    type = s.qwen4-server.Service.Type or "";
    slice = s.qwen4-server.Service.Slice or "";
    env = s.qwen4-server.Service.Environment or [];
    execStartPre = s.qwen4-server.Service.ExecStartPre or "";
    execStart = s.qwen4-server.Service.ExecStart or "";
    execStartPost = s.qwen4-server.Service.ExecStartPost or "";
    timeoutStart = s.qwen4-server.Service.TimeoutStartSec or null;
    timeoutStop = s.qwen4-server.Service.TimeoutStopSec or null;
    restart = s.qwen4-server.Service.Restart or "";
    restartSec = s.qwen4-server.Service.RestartSec or null;
    restartPrevent = s.qwen4-server.Service.RestartPreventExitStatus or null;
    oomScoreAdjust = s.qwen4-server.Service.OOMScoreAdjust or null;
    oomPolicy = s.qwen4-server.Service.OOMPolicy or "";
  } else { present = false; }' 2>/dev/null) \
  || { echo "could not evaluate fujiwara systemd.user.services.qwen4-server" >&2; exit 1; }

if [ "$(jq -r '.present' <<<"$qwen_json")" = "true" ]; then
  ok "fujiwara defines systemd.user.services.qwen4-server"
else
  bad "fujiwara missing systemd.user.services.qwen4-server"
fi

if jq -e '.after | index("network-online.target") != null' <<<"$qwen_json" >/dev/null \
  && jq -e '.after | index("sops-nix.service") != null' <<<"$qwen_json" >/dev/null \
  && jq -e '.wantedBy | index("default.target") != null' <<<"$qwen_json" >/dev/null; then
  ok "qwen4-server.service is After=network-online.target + sops-nix.service and WantedBy=default.target"
else
  bad "qwen4-server.service After/WantedBy unexpected: $(jq -c '{after,wantedBy}' <<<"$qwen_json")"
fi

cond_ok=1
for req_path in \
  "/home/sauyon/models/qwen4-35b-a3b-unbound-v2/Q4_K_M-Paired/Qwen4-35B-A3B-Unbound-Q4_K_M-Paired-00001-of-00002.gguf" \
  "/home/sauyon/models/qwen4-35b-a3b-unbound-v2/Q4_K_M-Paired/Qwen4-35B-A3B-Unbound-Q4_K_M-Paired-00002-of-00002.gguf" \
  "/home/sauyon/models/qwen4-35b-a3b-unbound-v2/MTP/mtp-Qwen4-35B-A3B-Unbound-Q8_0.gguf" \
  "/home/sauyon/models/qwen4-35b-a3b-unbound-v2/mmproj-Qwen4-35B-A3B-BF16.gguf" \
  "/home/sauyon/.config/llama-qwen4/api-key"; do
  if ! jq -e --arg p "$req_path" '(.conditions | if type == "array" then . else [.] end) | index($p) != null' <<<"$qwen_json" >/dev/null; then
    cond_ok=0
    bad "qwen4-server.service ConditionPathExists missing: $req_path"
  fi
done
if [ "$cond_ok" -eq 1 ]; then
  ok "qwen4-server.service ConditionPathExists guards both shards, MTP, mmproj, and API key files"
fi

if [ "$(jq -r '.slice' <<<"$qwen_json")" = "app-qwen4.slice" ] \
  && [ "$(jq -r '.oomScoreAdjust' <<<"$qwen_json")" = "500" ] \
  && [ "$(jq -r '.oomPolicy' <<<"$qwen_json")" = "kill" ]; then
  ok "qwen4-server.service runs in Slice=app-qwen4.slice with OOMScoreAdjust=500 and OOMPolicy=kill"
else
  bad "qwen4-server.service slice/OOM settings unexpected: $(jq -c '{slice,oomScoreAdjust,oomPolicy}' <<<"$qwen_json")"
fi

if [ "$(jq -r '.restart' <<<"$qwen_json")" = "on-failure" ] \
  && [ "$(jq -r '.restartSec' <<<"$qwen_json")" = "60" ] \
  && [ "$(jq -r '.timeoutStart' <<<"$qwen_json")" -ge 120 ] \
  && [ "$(jq -r '.startLimitBurst' <<<"$qwen_json")" = "3" ] \
  && [ "$(jq -r '.startLimitInterval' <<<"$qwen_json")" = "600" ] \
  && jq -e '(.restartPrevent | if type == "array" then map(tostring) else [tostring] end) | (index("78") != null and index("SIGKILL") == null)' <<<"$qwen_json" >/dev/null; then
  ok "qwen4-server.service sets Restart=on-failure, RestartSec=60, RestartPreventExitStatus=78 (OOM SIGKILL auto-recovers), StartLimitBurst=3/600s, TimeoutStartSec>=120"
else
  bad "qwen4-server.service restart/limit settings unexpected: $(jq -c '{restart,restartSec,timeoutStart,startLimitBurst,startLimitInterval,restartPrevent}' <<<"$qwen_json")"
fi

if jq -e '.env | any(startswith("VK_DRIVER_FILES=") and endswith("/share/vulkan/icd.d/radeon_icd.x86_64.json"))' <<<"$qwen_json" >/dev/null \
  && jq -e '.env | any(startswith("VK_IMPLICIT_LAYER_PATH=") and endswith("/share/vulkan/implicit_layer.d"))' <<<"$qwen_json" >/dev/null; then
  ok "qwen4-server.service pins Nix Mesa RADV VK_DRIVER_FILES and VK_IMPLICIT_LAYER_PATH"
else
  bad "qwen4-server.service missing Nix Mesa Vulkan environment variables: $(jq -c '.env' <<<"$qwen_json")"
fi

if jq -e '.env | all((startswith("PATH=") or contains("/run/current-system/sw/bin")) | not)' <<<"$qwen_json" >/dev/null; then
  ok "qwen4-server.service inherits the systemd user manager PATH"
else
  bad "qwen4-server.service overrides PATH or references a NixOS system profile"
fi

exec_start=$(jq -r '.execStart | if type == "array" then join("\n") else . end' <<<"$qwen_json")
flags_ok=1
for frag in \
  "/bin/llama-server " \
  "-m /home/sauyon/models/qwen4-35b-a3b-unbound-v2/Q4_K_M-Paired/Qwen4-35B-A3B-Unbound-Q4_K_M-Paired-00001-of-00002.gguf" \
  "-md /home/sauyon/models/qwen4-35b-a3b-unbound-v2/MTP/mtp-Qwen4-35B-A3B-Unbound-Q8_0.gguf" \
  "--mmproj /home/sauyon/models/qwen4-35b-a3b-unbound-v2/mmproj-Qwen4-35B-A3B-BF16.gguf" \
  "--spec-type draft-mtp" \
  "--spec-draft-n-max 3" \
  "-ngl 999" \
  "-fa on" \
  "--load-mode mmap" \
  "--lazy-mode on" \
  "-c 262144" \
  "--parallel 1" \
  "--cache-type-k f16" \
  "--cache-type-v f16" \
  "--jinja" \
  "--temp 0.7" \
  "--top-p 0.95" \
  "--top-k 20" \
  "--min-p 0.05" \
  "--presence-penalty 0.5" \
  "--dry-multiplier 0.8" \
  "--alias qwen4-35b-a3b-uncensored" \
  "--api-key-file /home/sauyon/.config/llama-qwen4/api-key" \
  "--host 127.0.0.1" \
  "--port 8080"; do
  if ! grep -Fq -- "$frag" <<<"$exec_start"; then
    flags_ok=0
    bad "qwen4-server.service ExecStart missing expected flag: $frag"
  fi
done
if grep -Fq -- "--host 0.0.0.0" <<<"$exec_start"; then
  flags_ok=0
  bad "qwen4-server.service must never bind 0.0.0.0"
fi
if [ "$flags_ok" -eq 1 ]; then
  ok "qwen4-server.service ExecStart carries all verified Qwen4/MTP/mmproj/security flags (127.0.0.1:8080)"
fi

# Verify ExecStartPre (API key non-empty guard) & ExecStartPost (/health probe)
exec_pre=$(jq -r '.execStartPre | if type == "array" then join("\n") else . end' <<<"$qwen_json")
exec_post=$(jq -r '.execStartPost | if type == "array" then join("\n") else . end' <<<"$qwen_json")
if grep -Fq '/bin/qwen4-check-api-key' <<<"$exec_pre"; then
  ok "qwen4-server.service ExecStartPre invokes qwen4-check-api-key"
else
  bad "qwen4-server.service ExecStartPre unexpected: $exec_pre"
fi

if grep -Fq '/bin/qwen4-wait-ready' <<<"$exec_post" && grep -Fq "\$MAINPID" <<<"$exec_post"; then
  ok "qwen4-server.service ExecStartPost invokes qwen4-wait-ready with \$MAINPID"
else
  bad "qwen4-server.service ExecStartPost unexpected: $exec_post"
fi

# Behavioral checks on qwen4-check-api-key & qwen4-wait-ready scripts
pre_drv=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.fujiwara.config.systemd.user.services.qwen4-server.Service" \
  --apply 's:
    let es = if builtins.isList s.ExecStartPre then builtins.head s.ExecStartPre else s.ExecStartPre;
        drvs = builtins.attrNames (builtins.getContext es);
    in if drvs == [] then "" else builtins.head drvs' 2>/dev/null || true)
pre_out=$([ -n "$pre_drv" ] && nix build --no-link --print-out-paths "${pre_drv}^out" 2>/dev/null || true)
if [ -n "$pre_out" ] && [ -x "$pre_out/bin/qwen4-check-api-key" ]; then
  printf '   \n\t\n' > "$tmp_dir/empty-key"
  printf 'test-secret-token\n' > "$tmp_dir/valid-key"
  set +e
  QWEN4_API_KEY_FILE="$tmp_dir/nonexistent" "$pre_out/bin/qwen4-check-api-key" >/dev/null 2>&1
  rc_missing=$?
  QWEN4_API_KEY_FILE="$tmp_dir/empty-key" "$pre_out/bin/qwen4-check-api-key" >/dev/null 2>&1
  rc_empty=$?
  QWEN4_API_KEY_FILE="$tmp_dir/valid-key" "$pre_out/bin/qwen4-check-api-key" >/dev/null 2>&1
  rc_valid=$?
  set -e
  if [ "$rc_missing" -eq 78 ] && [ "$rc_empty" -eq 78 ] && [ "$rc_valid" -eq 0 ]; then
    ok "qwen4-check-api-key exits 78 on missing/whitespace-only key and 0 on non-empty key"
  else
    bad "qwen4-check-api-key behavior unexpected (missing=$rc_missing empty=$rc_empty valid=$rc_valid)"
  fi
else
  bad "failed to build qwen4-check-api-key (${pre_drv:-<none>})"
fi

post_drv=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.fujiwara.config.systemd.user.services.qwen4-server.Service" \
  --apply 's:
    let es = if builtins.isList s.ExecStartPost then builtins.head s.ExecStartPost else s.ExecStartPost;
        drvs = builtins.attrNames (builtins.getContext es);
    in if drvs == [] then "" else builtins.head drvs' 2>/dev/null || true)
post_out=$([ -n "$post_drv" ] && nix build --no-link --print-out-paths "${post_drv}^out" 2>/dev/null || true)
if [ -n "$post_out" ] && [ -x "$post_out/bin/qwen4-wait-ready" ]; then
  post_src=$(cat "$post_out/bin/qwen4-wait-ready")
  if grep -Fq 'ss -H -tlnp' <<<"$post_src" \
    && grep -Fq 'pid=' <<<"$post_src" \
    && grep -Fq 'kill -0' <<<"$post_src" \
    && grep -Fq '%{http_code}' <<<"$post_src" \
    && grep -Fq '"200"' <<<"$post_src" \
    && grep -Fq 'QWEN4_HEALTH_HOST:-127.0.0.1' <<<"$post_src" \
    && grep -Fq 'QWEN4_HEALTH_PORT:-8080' <<<"$post_src"; then
    ok "qwen4-wait-ready verifies MAINPID socket ownership via ss and requires exact HTTP 200 on 127.0.0.1:8080/health"
  else
    bad "qwen4-wait-ready missing ss ownership check, kill -0, or exact HTTP 200 check"
  fi

  # Dead PID must fail immediately rather than hanging
  (exit 0) &
  dead_pid=$!
  wait "$dead_pid"
  set +e
  "$post_out/bin/qwen4-wait-ready" "$dead_pid" >/dev/null 2>&1
  rc_dead=$?
  "$post_out/bin/qwen4-wait-ready" "" >/dev/null 2>&1
  rc_empty_pid=$?
  set -e
  if [ "$rc_dead" -ne 0 ] && [ "$rc_empty_pid" -ne 0 ]; then
    ok "qwen4-wait-ready exits non-zero immediately on dead or missing MAINPID"
  else
    bad "qwen4-wait-ready dead/missing PID check unexpected (dead=$rc_dead empty=$rc_empty_pid)"
  fi

  # End-to-end loopback behavioral tests: HTTP 200 + owner passes; HTTP 302 fails;
  # unrelated live PID fails even when /health returns HTTP 200.
  if command -v python3 >/dev/null 2>&1; then
    cat > "$tmp_dir/mock-health.py" <<'PYEOF'
import http.server, sys

status = int(sys.argv[1])
port_file = sys.argv[2]

class H(http.server.BaseHTTPRequestHandler):
    def do_GET(self):
        self.send_response(status)
        if status == 302:
            self.send_header("Location", "http://127.0.0.1/redirected")
        self.end_headers()
        self.wfile.write(b'{"status":"ok"}\n')
    def log_message(self, *args):
        pass

srv = http.server.HTTPServer(("127.0.0.1", 0), H)
with open(port_file, "w") as f:
    f.write(str(srv.server_address[1]))
srv.serve_forever()
PYEOF

    # Subcase A: HTTP 200 owned by MAINPID -> succeeds; unrelated live PID -> fails
    port_200_file="$tmp_dir/port-200"
    python3 "$tmp_dir/mock-health.py" 200 "$port_200_file" &
    srv_200_pid=$!
    for _ in $(seq 1 50); do [ -s "$port_200_file" ] && break; sleep 0.05; done
    port_200=$(cat "$port_200_file")

    sleep 30 &
    unrelated_pid=$!

    set +e
    QWEN4_HEALTH_PORT="$port_200" QWEN4_WAIT_MAX_ATTEMPTS=2 QWEN4_WAIT_INTERVAL=0.05 \
      "$post_out/bin/qwen4-wait-ready" "$srv_200_pid" >/dev/null 2>&1
    rc_owner_200=$?
    QWEN4_HEALTH_PORT="$port_200" QWEN4_WAIT_MAX_ATTEMPTS=2 QWEN4_WAIT_INTERVAL=0.05 \
      "$post_out/bin/qwen4-wait-ready" "$unrelated_pid" >/dev/null 2>&1
    rc_unrelated_200=$?
    set -e

    kill "$srv_200_pid" "$unrelated_pid" 2>/dev/null || true
    wait "$srv_200_pid" "$unrelated_pid" 2>/dev/null || true

    if [ "$rc_owner_200" -eq 0 ]; then
      ok "qwen4-wait-ready succeeds when MAINPID owns 127.0.0.1:<port> and /health returns HTTP 200"
    else
      bad "qwen4-wait-ready failed for owning MAINPID + HTTP 200 (rc=$rc_owner_200)"
    fi

    if [ "$rc_unrelated_200" -ne 0 ]; then
      ok "qwen4-wait-ready rejects unrelated live PID even when /health returns HTTP 200"
    else
      bad "qwen4-wait-ready unexpectedly accepted unrelated live PID"
    fi

    # Subcase B: HTTP 302 owned by MAINPID -> fails (no redirect acceptance)
    port_302_file="$tmp_dir/port-302"
    python3 "$tmp_dir/mock-health.py" 302 "$port_302_file" &
    srv_302_pid=$!
    for _ in $(seq 1 50); do [ -s "$port_302_file" ] && break; sleep 0.05; done
    port_302=$(cat "$port_302_file")

    set +e
    QWEN4_HEALTH_PORT="$port_302" QWEN4_WAIT_MAX_ATTEMPTS=2 QWEN4_WAIT_INTERVAL=0.05 \
      "$post_out/bin/qwen4-wait-ready" "$srv_302_pid" >/dev/null 2>&1
    rc_owner_302=$?
    set -e

    kill "$srv_302_pid" 2>/dev/null || true
    wait "$srv_302_pid" 2>/dev/null || true

    if [ "$rc_owner_302" -ne 0 ]; then
      ok "qwen4-wait-ready rejects HTTP 302 on /health even when owned by MAINPID"
    else
      bad "qwen4-wait-ready unexpectedly accepted HTTP 302"
    fi
  else
    # Minimal CI fallback without python3: stub ss + curl in a copy of the script
    harness_bin="$tmp_dir/wait-bin"
    mkdir -p "$harness_bin"
    harness_wait="$tmp_dir/qwen4-wait-ready-harness.sh"
    sed -E "s|^export PATH=\"(.*)\"$|export PATH=\"${harness_bin}:\1\"|" \
      "$post_out/bin/qwen4-wait-ready" > "$harness_wait"
    chmod +x "$harness_wait"

    sleep 30 &
    owner_pid=$!
    sleep 30 &
    unrelated_pid=$!

    cat > "$harness_bin/ss" <<EOF
#!/usr/bin/env bash
printf 'LISTEN 0 128 127.0.0.1:8080 0.0.0.0:* users:(("llama-server",pid=%s,fd=9))\n' "$owner_pid"
EOF
    chmod +x "$harness_bin/ss"

    cat > "$harness_bin/curl" <<'EOF'
#!/usr/bin/env bash
printf '%s' "${STUB_HTTP_CODE:-200}"
EOF
    chmod +x "$harness_bin/curl"

    set +e
    STUB_HTTP_CODE=200 QWEN4_WAIT_MAX_ATTEMPTS=2 QWEN4_WAIT_INTERVAL=0.05 \
      bash "$harness_wait" "$owner_pid" >/dev/null 2>&1
    rc_owner_200=$?
    STUB_HTTP_CODE=200 QWEN4_WAIT_MAX_ATTEMPTS=2 QWEN4_WAIT_INTERVAL=0.05 \
      bash "$harness_wait" "$unrelated_pid" >/dev/null 2>&1
    rc_unrelated_200=$?
    STUB_HTTP_CODE=302 QWEN4_WAIT_MAX_ATTEMPTS=2 QWEN4_WAIT_INTERVAL=0.05 \
      bash "$harness_wait" "$owner_pid" >/dev/null 2>&1
    rc_owner_302=$?
    set -e

    kill "$owner_pid" "$unrelated_pid" 2>/dev/null || true
    wait "$owner_pid" "$unrelated_pid" 2>/dev/null || true

    if [ "$rc_owner_200" -eq 0 ] && [ "$rc_unrelated_200" -ne 0 ] && [ "$rc_owner_302" -ne 0 ]; then
      ok "qwen4-wait-ready stub harness accepts owner+200 and rejects unrelated PID and HTTP 302"
    else
      bad "qwen4-wait-ready stub harness unexpected (owner200=$rc_owner_200 unrelated=$rc_unrelated_200 code302=$rc_owner_302)"
    fi
  fi
else
  bad "failed to build qwen4-wait-ready (${post_drv:-<none>})"
fi

# Verify rendered systemd unit text emits all 5 ConditionPathExists= directives
unit_drv=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.fujiwara.config.xdg.configFile" \
  --apply 'f: builtins.head (builtins.attrNames (builtins.getContext f."systemd/user/qwen4-server.service".source))' 2>/dev/null || true)
unit_text=""
if [ -n "$unit_drv" ]; then
  unit_text=$(nix derivation show "$unit_drv" 2>/dev/null \
    | jq -r '(.derivations // .) | to_entries[0].value | (.structuredAttrs.text // .env.text // "")')
fi
if [ "$(grep -c '^ConditionPathExists=' <<<"$unit_text")" -eq 5 ]; then
  ok "rendered qwen4-server.service unit emits all 5 ConditionPathExists= directives"
else
  bad "rendered qwen4-server.service unit ConditionPathExists= count unexpected"
fi

if awk '
  /^\[Unit\]$/ { sec = "unit"; next }
  /^\[Service\]$/ { sec = "service"; next }
  /^\[/ { sec = "other"; next }
  sec == "unit" && $0 == "StartLimitBurst=3" { u_burst = 1 }
  sec == "unit" && $0 == "StartLimitIntervalSec=600" { u_interval = 1 }
  sec == "service" && $0 == "Restart=on-failure" { s_restart = 1 }
  sec == "service" && $0 == "RestartSec=60" { s_restart_sec = 1 }
  sec == "service" && $0 == "RestartPreventExitStatus=78" { s_prevent = 1 }
  sec == "service" && /^RestartPreventExitStatus=/ && index($0, "SIGKILL") > 0 { s_sigkill = 1 }
  END { exit !(u_burst && u_interval && s_restart && s_restart_sec && s_prevent && !s_sigkill) }
' <<<"$unit_text"; then
  ok "rendered qwen4-server.service places StartLimit* in [Unit] and OOM auto-restart settings in [Service]"
else
  bad "rendered qwen4-server.service [Unit]/[Service] restart directives unexpected"
fi

# ── Case 4: fujiwara systemd.user.services.cloudflared-ai ────────────────────
cf_json=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.fujiwara.config.systemd.user.services" \
  --apply 's: if s ? "cloudflared-ai" then {
    present = true;
    bindsTo = s.cloudflared-ai.Unit.BindsTo or [];
    partOf = s.cloudflared-ai.Unit.PartOf or [];
    after = s.cloudflared-ai.Unit.After or [];
    conditions = s.cloudflared-ai.Unit.ConditionPathExists or [];
    wantedBy = s.cloudflared-ai.Install.WantedBy or [];
    restart = s.cloudflared-ai.Service.Restart or "";
    restartSec = s.cloudflared-ai.Service.RestartSec or null;
    execStart = s.cloudflared-ai.Service.ExecStart or "";
  } else { present = false; }' 2>/dev/null) \
  || { echo "could not evaluate fujiwara systemd.user.services.cloudflared-ai" >&2; exit 1; }

if [ "$(jq -r '.present' <<<"$cf_json")" = "true" ]; then
  ok "fujiwara defines systemd.user.services.cloudflared-ai"
else
  bad "fujiwara missing systemd.user.services.cloudflared-ai"
fi

if jq -e '.bindsTo | index("qwen4-server.service") != null' <<<"$cf_json" >/dev/null \
  && jq -e '.partOf | index("qwen4-server.service") != null' <<<"$cf_json" >/dev/null \
  && jq -e '.after | index("network-online.target") != null' <<<"$cf_json" >/dev/null \
  && jq -e '.after | index("qwen4-server.service") != null' <<<"$cf_json" >/dev/null \
  && jq -e '.wantedBy | index("default.target") != null' <<<"$cf_json" >/dev/null \
  && jq -e '.wantedBy | index("qwen4-server.service") != null' <<<"$cf_json" >/dev/null \
  && [ "$(jq -r '.restart' <<<"$cf_json")" = "on-failure" ] \
  && [ "$(jq -r '.restartSec' <<<"$cf_json")" = "5" ]; then
  ok "cloudflared-ai.service couples to qwen4-server.service via BindsTo, PartOf, After, and WantedBy"
else
  bad "cloudflared-ai.service coupling/unit settings unexpected: $cf_json"
fi

cf_wants_ok=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.fujiwara.config.xdg.configFile" \
  --apply 'f: f ? "systemd/user/qwen4-server.service.wants/cloudflared-ai.service"' 2>/dev/null || echo "false")
if [ "$cf_wants_ok" = "true" ]; then
  ok "fujiwara emits qwen4-server.service.wants/cloudflared-ai.service symlink for OOM auto-restart recovery"
else
  bad "fujiwara missing systemd/user/qwen4-server.service.wants/cloudflared-ai.service symlink"
fi

if jq -e '(.conditions | if type == "array" then . else [.] end) | (index("/home/sauyon/.cloudflared/ai-config.yml") != null and any(startswith("/home/sauyon/.cloudflared/") and endswith(".json")))' <<<"$cf_json" >/dev/null; then
  ok "cloudflared-ai.service ConditionPathExists guards both ai-config.yml and its credentials JSON"
else
  bad "cloudflared-ai.service ConditionPathExists missing config or credentials JSON: $(jq -c '.conditions' <<<"$cf_json")"
fi

cf_exec=$(jq -r '.execStart | if type == "array" then join("\n") else . end' <<<"$cf_json")
if grep -Eq '/bin/cloudflared tunnel --config /home/sauyon/\.cloudflared/ai-config\.yml run$' <<<"$cf_exec"; then
  ok "cloudflared-ai.service ExecStart runs cloudflared tunnel --config /home/sauyon/.cloudflared/ai-config.yml run"
else
  bad "cloudflared-ai.service ExecStart unexpected: $cf_exec"
fi

# ── Case 5: Built llama-server CLI flag & Vulkan device verification ─────────
llama_drv=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.fujiwara.config.home.packages" \
  --apply 'ps:
    let m = builtins.filter (p: builtins.substring 0 17 (p.name or "") == "llama-cpp-vulkan-") ps;
    in if m == [] then "" else (builtins.head m).drvPath' 2>/dev/null || true)

if [ -n "$llama_drv" ]; then
  llama_out=$(nix build --no-link --print-out-paths "${llama_drv}^out" 2>/dev/null || true)
else
  llama_out=""
fi

if [ -n "$llama_out" ] && [ -x "$llama_out/bin/llama-server" ]; then
  ok "built llama-cpp-vulkan derivation ($llama_out)"

  # makeBinaryWrapper embeds its invocation. Check both entry points, then
  # exercise the recorded PATH prefix with a 2x2 lossless WebP on stdin.
  ffmpeg_out=$(nix build --no-link --print-out-paths "$FLAKE#homeConfigurations.fujiwara.pkgs.ffmpeg-headless.bin" 2>/dev/null || true)
  printf '%s' 'UklGRhwAAABXRUJQVlA4TA8AAAAvAUAAAAcQ9Y/+ByKi/wEA' | base64 -d > "$tmp_dir/test.webp"
  if [[ "$exec_start" == "$llama_out/bin/llama-server "* ]] \
    && [[ "$ffmpeg_out" == /nix/store/* ]] \
    && grep -aFq -- "--prefix 'PATH' ':' '$ffmpeg_out/bin'" "$llama_out/bin/llama-server" \
    && grep -aFq -- "--prefix 'PATH' ':' '$ffmpeg_out/bin'" "$llama_out/bin/llama-mtmd-cli" \
    && ! grep -aFq '/run/current-system/sw/bin' "$llama_out/bin/llama-server" "$llama_out/bin/llama-mtmd-cli" \
    && (
      export PATH="$ffmpeg_out/bin:/usr/bin:/bin"
      [ "$(command -v ffprobe)" = "$ffmpeg_out/bin/ffprobe" ] \
        && [ "$(command -v ffmpeg)" = "$ffmpeg_out/bin/ffmpeg" ] \
        && [ "$(ffprobe -v error -show_entries stream=codec_name,width,height -of csv=p=0 -i pipe:0 < "$tmp_dir/test.webp")" = "webp,2,2" ] \
        && ffmpeg -v error -xerror -i pipe:0 -f null - < "$tmp_dir/test.webp"
    ); then
    ok "llama-server and llama-mtmd-cli prefix PATH with Nix ffprobe and ffmpeg supporting WebP"
  else
    bad "llama wrapper PATH or WebP probe/decode failed for $ffmpeg_out"
  fi

  version_out=$("$llama_out/bin/llama-server" --version 2>&1 || true)
  if grep -Fq 'build 13710, commit 5090ef28' <<<"$version_out"; then
    ok "llama-server reports the pinned upstream build and commit"
  else
    bad "unexpected llama-server version: $version_out"
  fi

  help_out=$("$llama_out/bin/llama-server" --help 2>&1 || true)
  help_ok=1
  for pat in \
    "--spec-type" \
    "draft-mtp" \
    "--spec-draft-n-max" \
    "--load-mode" \
    "--lazy-mode" \
    "--mmproj" \
    "-md," \
    "--api-key-file" \
    "-fa," \
    "--cache-type-k" \
    "--cache-type-v" \
    "--jinja" \
    "--temp" \
    "--top-p" \
    "--top-k" \
    "--dry-multiplier" \
    "--min-p" \
    "--presence-penalty" \
    "--alias"; do
    if ! grep -Fq -- "$pat" <<<"$help_out"; then
      help_ok=0
      bad "llama-server --help missing expected support for: $pat"
    fi
  done
  if [ "$help_ok" -eq 1 ]; then
    ok "built llama-server --help confirms --spec-type, draft-mtp, --load-mode, --lazy-mode, --mmproj, -md, --api-key-file, KV/FA, sampling, and DRY flags"
  fi

  # Verify clean-env Vulkan GPU detection only on hosts with readable AMD GPU
  # render nodes (PCI vendor 0x1002); skip cleanly on Intel/CI hosts.
  has_amd_gpu=0
  for render_node in /dev/dri/renderD*; do
    [ -r "$render_node" ] || continue
    dev_name=$(basename "$render_node")
    vendor_file="/sys/class/drm/${dev_name}/device/vendor"
    if [ -r "$vendor_file" ] && [ "$(cat "$vendor_file" 2>/dev/null)" = "0x1002" ]; then
      has_amd_gpu=1
      break
    fi
  done

  if [ "$has_amd_gpu" -eq 1 ]; then
    dev_out=$(env -i PATH=/usr/bin:/bin HOME="${HOME:-/tmp}" \
      VK_LOADER_DEBUG=error,warn \
      "$llama_out/bin/llama-server" --list-devices 2>&1 || true)
    if grep -Fq "Vulkan0:" <<<"$dev_out" && grep -Eqi "Radeon|RADV" <<<"$dev_out"; then
      ok "clean-env llama-server --list-devices detects AMD RADV Vulkan GPU"
    else
      bad "clean-env llama-server --list-devices failed to detect AMD RADV GPU: $dev_out"
    fi
    if grep -Fq "[Vulkan Loader] ERROR" <<<"$dev_out"; then
      bad "clean-env llama-server --list-devices emitted Vulkan Loader ERROR: $dev_out"
    else
      ok "clean-env llama-server --list-devices produces zero Vulkan Loader errors"
    fi
  else
    ok "skipped live AMD Vulkan GPU probe (no readable AMD 0x1002 /dev/dri/renderD* device in this environment)"
  fi
else
  bad "failed to build llama-cpp-vulkan binary (${llama_drv:-<none>})"
fi

# ── Case 6: no leakage onto non-fujiwara hosts (Linux or Darwin) ─────────────
for h in $hosts; do
  [ "$h" = "fujiwara" ] && continue
  leak_json=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.$h.config" \
    --apply 'c: {
      hasLlama = builtins.any (p: builtins.substring 0 17 (p.name or "") == "llama-cpp-vulkan-") c.home.packages;
      hasCloudflared = builtins.any (p: (p.pname or "") == "cloudflared") c.home.packages;
      hasSlice = (c.systemd.user.slices or {}) ? "app-qwen4";
      hasQwenSvc = (c.systemd.user.services or {}) ? "qwen4-server";
      hasCfSvc = (c.systemd.user.services or {}) ? "cloudflared-ai";
    }' 2>/dev/null) \
    || { bad "$h: failed to evaluate leakage check"; continue; }

  leaks=$(jq -r '[
    (if .hasLlama then "llama-cpp-vulkan" else empty end),
    (if .hasCloudflared then "cloudflared" else empty end),
    (if .hasSlice then "app-qwen4.slice" else empty end),
    (if .hasQwenSvc then "qwen4-server.service" else empty end),
    (if .hasCfSvc then "cloudflared-ai.service" else empty end)
  ] | join(", ")' <<<"$leak_json")
  if [ -z "$leaks" ]; then
    ok "$h has no llama-cpp-vulkan, cloudflared, app-qwen4.slice, qwen4-server, or cloudflared-ai"
  else
    bad "$h leaked qwen4 artifacts: $leaks"
  fi
done

echo "$((n-fails))/$n passed"
[ "$fails" -eq 0 ]
