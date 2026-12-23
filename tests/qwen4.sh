#!/usr/bin/env bash
# Cases for declarative Qwen4 llama-server (Vulkan + MTP) and ai.ko.ag
# Cloudflare Tunnel landing on fujiwara and nowhere else:
#
#   * fujiwara ships `llama-cpp-vulkan` (wrapped with Nix Mesa RADV ICD) and
#     `cloudflared` in `home.packages`.
#   * fujiwara defines `systemd.user.services.qwen4-server` enabled in
#     `default.target`, ordered after `network-online.target` and
#     `sops-nix.service`, guarded by `ConditionPathExists` for model, MTP
#     draft, mmproj, and API key files, carrying OOM safety settings
#     (`OOMScoreAdjust=500`, `OOMPolicy=kill`, `ManagedOOMSwap=kill`,
#     `ManagedOOMMemoryPressure=kill`, `ManagedOOMMemoryPressureLimit=25%`),
#     WITHOUT `Conflicts=comfyui.service`, with `TimeoutStartSec=180`,
#     `Restart=on-failure`, Mesa RADV Vulkan `Environment`, and exact
#     verified `ExecStart` flags (including `127.0.0.1:8080` and
#     `--api-key-file`).
#   * fujiwara defines `systemd.user.services.cloudflared-ai` enabled in
#     `default.target`, ordered after `network-online.target`, guarded by
#     `ConditionPathExists=/home/sauyon/.cloudflared/ai-config.yml`, running
#     `cloudflared tunnel --config /home/sauyon/.cloudflared/ai-config.yml run`
#     with `Restart=on-failure` and `RestartSec=5`.
#   * Built `llama-server --help` confirms support for `--spec-type`,
#     `draft-mtp`, `--spec-draft-n-max`, `--load-mode`, `--lazy-mode`,
#     `--mmproj`, `-md`, `--api-key-file`, `-fa`, `--cache-type-k`,
#     `--cache-type-v`, `--jinja`, `--alias`.
#   * On a host with a readable `/dev/dri/renderD128` AMD Vulkan device,
#     `env -i llama-server --list-devices` detects Radeon / RADV cleanly.
#   * Every other host in `homeConfigurations` (including Darwin `mari`) has
#     none of llama-cpp-vulkan, cloudflared, qwen4-server.service, or
#     cloudflared-ai.service.
#
#   ./tests/qwen4.sh
#   ./tests/qwen4.sh /path/to/flake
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

# ── Case 2: fujiwara systemd.user.services.qwen4-server ──────────────────────
qwen_json=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.fujiwara.config.systemd.user.services" \
  --apply 's: if s ? "qwen4-server" then {
    present = true;
    after = s.qwen4-server.Unit.After or [];
    wants = s.qwen4-server.Unit.Wants or [];
    conflicts = s.qwen4-server.Unit.Conflicts or [];
    conditions = s.qwen4-server.Unit.ConditionPathExists or [];
    wantedBy = s.qwen4-server.Install.WantedBy or [];
    type = s.qwen4-server.Service.Type or "";
    env = s.qwen4-server.Service.Environment or [];
    execStart = s.qwen4-server.Service.ExecStart or "";
    timeoutStart = s.qwen4-server.Service.TimeoutStartSec or null;
    timeoutStop = s.qwen4-server.Service.TimeoutStopSec or null;
    restart = s.qwen4-server.Service.Restart or "";
    restartSec = s.qwen4-server.Service.RestartSec or null;
    oomScoreAdjust = s.qwen4-server.Service.OOMScoreAdjust or null;
    oomPolicy = s.qwen4-server.Service.OOMPolicy or "";
    managedOomSwap = s.qwen4-server.Service.ManagedOOMSwap or "";
    managedOomPressure = s.qwen4-server.Service.ManagedOOMMemoryPressure or "";
    managedOomPressureLimit = s.qwen4-server.Service.ManagedOOMMemoryPressureLimit or "";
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

if jq -e '(.conflicts | index("comfyui.service")) == null' <<<"$qwen_json" >/dev/null; then
  ok "qwen4-server.service does not declare Conflicts=comfyui.service"
else
  bad "qwen4-server.service must not declare Conflicts=comfyui.service"
fi

cond_ok=1
for req_path in \
  "/home/sauyon/models/qwen4-35b-a3b-uncensored-dealignai/Qwen4-35B-A3B-Q6_K.gguf" \
  "/home/sauyon/models/qwen4-35b-a3b-uncensored-dealignai/mtp-Qwen4-35B-A3B-Q8_0.gguf" \
  "/home/sauyon/models/qwen4-35b-a3b-uncensored-dealignai/mmproj-Qwen4-35B-A3B-BF16.gguf" \
  "/home/sauyon/.config/llama-qwen4/api-key"; do
  if ! jq -e --arg p "$req_path" '(.conditions | if type == "array" then . else [.] end) | index($p) != null' <<<"$qwen_json" >/dev/null; then
    cond_ok=0
    bad "qwen4-server.service ConditionPathExists missing: $req_path"
  fi
done
if [ "$cond_ok" -eq 1 ]; then
  ok "qwen4-server.service ConditionPathExists guards model, MTP, mmproj, and API key files"
fi

if [ "$(jq -r '.oomScoreAdjust' <<<"$qwen_json")" = "500" ] \
  && [ "$(jq -r '.oomPolicy' <<<"$qwen_json")" = "kill" ] \
  && [ "$(jq -r '.managedOomSwap' <<<"$qwen_json")" = "kill" ] \
  && [ "$(jq -r '.managedOomPressure' <<<"$qwen_json")" = "kill" ] \
  && [ "$(jq -r '.managedOomPressureLimit' <<<"$qwen_json")" = "25%" ]; then
  ok "qwen4-server.service sets OOMScoreAdjust=500, OOMPolicy=kill, and ManagedOOMMemoryPressureLimit=25%"
else
  bad "qwen4-server.service OOM settings unexpected: $(jq -c '{oomScoreAdjust,oomPolicy,managedOomSwap,managedOomPressure,managedOomPressureLimit}' <<<"$qwen_json")"
fi

if [ "$(jq -r '.restart' <<<"$qwen_json")" = "on-failure" ] \
  && [ "$(jq -r '.restartSec' <<<"$qwen_json")" = "5" ] \
  && [ "$(jq -r '.timeoutStart' <<<"$qwen_json")" -ge 120 ]; then
  ok "qwen4-server.service sets Restart=on-failure, RestartSec=5, and TimeoutStartSec>=120"
else
  bad "qwen4-server.service restart/timeout settings unexpected: $(jq -c '{restart,restartSec,timeoutStart}' <<<"$qwen_json")"
fi

if jq -e '.env | any(startswith("VK_DRIVER_FILES=") and endswith("/share/vulkan/icd.d/radeon_icd.x86_64.json"))' <<<"$qwen_json" >/dev/null \
  && jq -e '.env | any(startswith("VK_IMPLICIT_LAYER_PATH=") and endswith("/share/vulkan/implicit_layer.d"))' <<<"$qwen_json" >/dev/null; then
  ok "qwen4-server.service pins Nix Mesa RADV VK_DRIVER_FILES and VK_IMPLICIT_LAYER_PATH"
else
  bad "qwen4-server.service missing Nix Mesa Vulkan environment variables: $(jq -c '.env' <<<"$qwen_json")"
fi

exec_start=$(jq -r '.execStart | if type == "array" then join("\n") else . end' <<<"$qwen_json")
flags_ok=1
for frag in \
  "/bin/llama-server " \
  "-m /home/sauyon/models/qwen4-35b-a3b-uncensored-dealignai/Qwen4-35B-A3B-Q6_K.gguf" \
  "-md /home/sauyon/models/qwen4-35b-a3b-uncensored-dealignai/mtp-Qwen4-35B-A3B-Q8_0.gguf" \
  "--mmproj /home/sauyon/models/qwen4-35b-a3b-uncensored-dealignai/mmproj-Qwen4-35B-A3B-BF16.gguf" \
  "--spec-type draft-mtp" \
  "--spec-draft-n-max 3" \
  "-ngl 999" \
  "-fa on" \
  "--load-mode mmap" \
  "--lazy-mode on" \
  "-c 327680" \
  "--parallel 5" \
  "--cache-type-k q8_0" \
  "--cache-type-v q8_0" \
  "--jinja" \
  "--temp 1.0" \
  "--top-p 0.95" \
  "--top-k 20" \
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

# Verify rendered systemd unit text actually emits multiple ConditionPathExists lines
unit_drv=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.fujiwara.config.xdg.configFile" \
  --apply 'f: builtins.head (builtins.attrNames (builtins.getContext f."systemd/user/qwen4-server.service".source))' 2>/dev/null || true)
unit_text=""
if [ -n "$unit_drv" ]; then
  unit_text=$(nix derivation show "$unit_drv" 2>/dev/null \
    | jq -r '(.derivations // .) | to_entries[0].value | (.structuredAttrs.text // .env.text // "")')
fi
if [ "$(grep -c '^ConditionPathExists=' <<<"$unit_text")" -eq 4 ]; then
  ok "rendered qwen4-server.service unit emits all 4 ConditionPathExists= directives"
else
  bad "rendered qwen4-server.service unit ConditionPathExists= count unexpected"
fi

# ── Case 3: fujiwara systemd.user.services.cloudflared-ai ────────────────────
cf_json=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.fujiwara.config.systemd.user.services" \
  --apply 's: if s ? "cloudflared-ai" then {
    present = true;
    after = s.cloudflared-ai.Unit.After or [];
    condition = s.cloudflared-ai.Unit.ConditionPathExists or "";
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

if jq -e '.after | index("network-online.target") != null' <<<"$cf_json" >/dev/null \
  && jq -e '.wantedBy | index("default.target") != null' <<<"$cf_json" >/dev/null \
  && [ "$(jq -r '.condition' <<<"$cf_json")" = "/home/sauyon/.cloudflared/ai-config.yml" ] \
  && [ "$(jq -r '.restart' <<<"$cf_json")" = "on-failure" ] \
  && [ "$(jq -r '.restartSec' <<<"$cf_json")" = "5" ]; then
  ok "cloudflared-ai.service sets After=network-online.target, ConditionPathExists, Restart=on-failure, RestartSec=5"
else
  bad "cloudflared-ai.service unit settings unexpected: $cf_json"
fi

cf_exec=$(jq -r '.execStart | if type == "array" then join("\n") else . end' <<<"$cf_json")
if grep -Eq '/bin/cloudflared tunnel --config /home/sauyon/\.cloudflared/ai-config\.yml run$' <<<"$cf_exec"; then
  ok "cloudflared-ai.service ExecStart runs cloudflared tunnel --config /home/sauyon/.cloudflared/ai-config.yml run"
else
  bad "cloudflared-ai.service ExecStart unexpected: $cf_exec"
fi

# ── Case 4: Built llama-server CLI flag & Vulkan device verification ─────────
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
    "--alias"; do
    if ! grep -Fq -- "$pat" <<<"$help_out"; then
      help_ok=0
      bad "llama-server --help missing expected support for: $pat"
    fi
  done
  if [ "$help_ok" -eq 1 ]; then
    ok "built llama-server --help confirms --spec-type, draft-mtp, --load-mode, --lazy-mode, --mmproj, -md, --api-key-file, and KV/FA flags"
  fi

  # Verify clean-env Vulkan GPU detection when running on a host with an AMD GPU
  if [ -r /dev/dri/renderD128 ]; then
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
    ok "skipped live Vulkan GPU probe (/dev/dri/renderD128 not readable in this environment)"
  fi
else
  bad "failed to build llama-cpp-vulkan binary (${llama_drv:-<none>})"
fi

# ── Case 5: no leakage onto non-fujiwara hosts (Linux or Darwin) ─────────────
for h in $hosts; do
  [ "$h" = "fujiwara" ] && continue
  leak_json=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.$h.config" \
    --apply 'c: {
      hasLlama = builtins.any (p: builtins.substring 0 17 (p.name or "") == "llama-cpp-vulkan-") c.home.packages;
      hasCloudflared = builtins.any (p: (p.pname or "") == "cloudflared") c.home.packages;
      hasQwenSvc = (c.systemd.user.services or {}) ? "qwen4-server";
      hasCfSvc = (c.systemd.user.services or {}) ? "cloudflared-ai";
    }' 2>/dev/null) \
    || { bad "$h: failed to evaluate leakage check"; continue; }

  leaks=$(jq -r '[
    (if .hasLlama then "llama-cpp-vulkan" else empty end),
    (if .hasCloudflared then "cloudflared" else empty end),
    (if .hasQwenSvc then "qwen4-server.service" else empty end),
    (if .hasCfSvc then "cloudflared-ai.service" else empty end)
  ] | join(", ")' <<<"$leak_json")
  if [ -z "$leaks" ]; then
    ok "$h has no llama-cpp-vulkan, cloudflared, qwen4-server, or cloudflared-ai"
  else
    bad "$h leaked qwen4 artifacts: $leaks"
  fi
done

echo "$((n-fails))/$n passed"
[ "$fails" -eq 0 ]
