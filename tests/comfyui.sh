#!/usr/bin/env bash
# Cases for containerized ComfyUI (rootless Podman + ROCm gfx1151) landing on
# fujiwara and nowhere else:
#
#   * fujiwara ships `podman`, `comfyui-build`, and `comfy-gen` in `home.packages`.
#   * fujiwara manages `~/.config/containers/{policy.json,registries.conf,
#     storage.conf}` for rootless Podman without requiring `/etc/containers`.
#   * fujiwara defines `systemd.user.services.comfyui` enabled in
#     `default.target`, ordered after `network-online.target`, delegating
#     cgroups (`Delegate=true`), pre-creating the persistent ComfyUI data and
#     model directories, carrying OOM safety settings (`OOMScoreAdjust=500`,
#     `OOMPolicy=kill`, `ManagedOOMSwap=kill`, `ManagedOOMMemoryPressure=kill`,
#     `ManagedOOMMemoryPressureLimit=25%`), preventing crash-loops when the
#     image is not built yet (`RestartPreventExitStatus=78`), and carrying
#     `X-Restart-Triggers`.
#   * `comfyui-start` wrapper:
#       - carries `pkgs.podman` and appends `/usr/bin` for Arch's newuidmap,
#       - exits 78 cleanly when the local image does not exist yet,
#       - binds strictly `127.0.0.1:8188:8188` (never `0.0.0.0:8188` or bare `8188:8188`),
#       - runs with `--cgroups=split`, `--oom-score-adj=500`, `--userns=keep-id`,
#         `--device /dev/kfd`, `--device /dev/dri/renderD128`,
#       - mounts all 5 K8s-portable `/opt/comfyui/{models,custom_nodes,output,
#         input,user}` paths from `~/.local/share/comfyui/*`,
#       - launches with `--listen 0.0.0.0 --port 8188 --gpu-only
#         --disable-smart-memory --bf16-vae`.
#   * `comfy-gen` CLI:
#       - packaged declaratively via writePython3Bin with pinned Nix Python 3
#         (zero ambient PATH/pip dependencies),
#       - passes its mock-server unit test suite (`tests/comfy_gen_test.py`)
#         exercising the built Nix binary directly.
#   * `containers/comfyui/Containerfile` targets AMD gfx1151 ROCm 7.x wheels,
#     listens on `0.0.0.0:8188` inside the container, runs as non-root UID 1000,
#     and declares all 5 `/opt/comfyui/*` persistent mount points.
#   * Every other host in `homeConfigurations` (including Darwin `mari`) has
#     none of podman, comfyui-build, comfy-gen, containers/* configs, or
#     comfyui.service.
#
# Host/service checks are evaluation-only (--max-jobs 0); `comfy-gen` is built
# to run its stdlib unit test suite against the wrapped Nix binary.
#
#   ./tests/comfyui.sh
#   ./tests/comfyui.sh /path/to/flake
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
  --apply 'ps:
    let
      gen = builtins.filter (p: (p.name or "") == "comfy-gen" && (p.meta.mainProgram or "") == "comfy-gen") ps;
    in {
      hasPodman = builtins.any (p: (p.pname or "") == "podman" && (p.meta.mainProgram or "") == "podman") ps;
      hasBuilder = builtins.any (p: (p.name or "") == "comfyui-build" && (p.meta.mainProgram or "") == "comfyui-build") ps;
      hasComfyGen = gen != [];
      comfyGenDrv = if gen == [] then "" else (builtins.head gen).drvPath;
    }' 2>/dev/null) \
  || { echo "could not evaluate fujiwara home.packages" >&2; exit 1; }

if [ "$(jq -r '.hasPodman' <<<"$pkg_json")" = "true" ]; then
  ok "fujiwara home.packages includes podman"
else
  bad "fujiwara home.packages missing podman"
fi

if [ "$(jq -r '.hasBuilder' <<<"$pkg_json")" = "true" ]; then
  ok "fujiwara home.packages includes comfyui-build"
else
  bad "fujiwara home.packages missing comfyui-build"
fi

if [ "$(jq -r '.hasComfyGen' <<<"$pkg_json")" = "true" ]; then
  ok "fujiwara home.packages includes comfy-gen"
else
  bad "fujiwara home.packages missing comfy-gen"
fi
comfy_gen_drv=$(jq -r '.comfyGenDrv' <<<"$pkg_json")

# ── Case 2: fujiwara rootless containers config ──────────────────────────────
xdg_json=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.fujiwara.config.xdg" \
  --apply 'x: { inherit (x) configHome dataHome; }' 2>/dev/null) \
  || { echo "could not evaluate fujiwara xdg paths" >&2; exit 1; }
data_home=$(jq -r '.dataHome' <<<"$xdg_json")

for cfg in containers/policy.json containers/registries.conf containers/storage.conf; do
  enabled=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.fujiwara.config.xdg.configFile" \
    --apply "f: if (f ? \"${cfg}\") && (f.\"${cfg}\".enable or false) then \"yes\" else \"no\"" 2>/dev/null || echo no)
  if [ "$enabled" = "yes" ]; then
    ok "fujiwara manages xdg.configFile.\"${cfg}\""
  else
    bad "fujiwara missing or disabled xdg.configFile.\"${cfg}\""
  fi
done

policy_text=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.fujiwara.config.xdg.configFile.\"containers/policy.json\".text" 2>/dev/null || true)
if jq -e '.default[0].type == "insecureAcceptAnything"' <<<"$policy_text" >/dev/null 2>&1; then
  ok "containers/policy.json is valid JSON with default policy"
else
  bad "containers/policy.json unexpected: ${policy_text:-<empty>}"
fi

reg_text=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.fujiwara.config.xdg.configFile.\"containers/registries.conf\".text" 2>/dev/null || true)
if grep -Fq 'unqualified-search-registries' <<<"$reg_text" && grep -Fq 'docker.io' <<<"$reg_text"; then
  ok "containers/registries.conf configures docker.io search registry"
else
  bad "containers/registries.conf unexpected: ${reg_text:-<empty>}"
fi

storage_text=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.fujiwara.config.xdg.configFile.\"containers/storage.conf\".text" 2>/dev/null || true)
if grep -Fq 'driver = "overlay"' <<<"$storage_text"; then
  ok "containers/storage.conf sets native overlay driver"
else
  bad "containers/storage.conf unexpected: ${storage_text:-<empty>}"
fi

# ── Case 3: fujiwara systemd.user.services.comfyui ───────────────────────────
svc_json=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.fujiwara.config.systemd.user.services" \
  --apply 's: if s ? "comfyui" then {
    present = true;
    after = s.comfyui.Unit.After or [];
    wantedBy = s.comfyui.Install.WantedBy or [];
    triggers = builtins.length (s.comfyui.Unit.X-Restart-Triggers or []);
    type = s.comfyui.Service.Type or "";
    delegate = s.comfyui.Service.Delegate or false;
    restart = s.comfyui.Service.Restart or "";
    restartSec = s.comfyui.Service.RestartSec or null;
    restartPrevent = s.comfyui.Service.RestartPreventExitStatus or null;
    oomScoreAdjust = s.comfyui.Service.OOMScoreAdjust or null;
    oomPolicy = s.comfyui.Service.OOMPolicy or "";
    managedOomSwap = s.comfyui.Service.ManagedOOMSwap or "";
    managedOomPressure = s.comfyui.Service.ManagedOOMMemoryPressure or "";
    managedOomPressureLimit = s.comfyui.Service.ManagedOOMMemoryPressureLimit or "";
    execStartPre = s.comfyui.Service.ExecStartPre or "";
    execStart = s.comfyui.Service.ExecStart or "";
  } else { present = false; }' 2>/dev/null) \
  || { echo "could not evaluate fujiwara systemd.user.services" >&2; exit 1; }

if [ "$(jq -r '.present' <<<"$svc_json")" = "true" ]; then
  ok "fujiwara defines systemd.user.services.comfyui"
else
  bad "fujiwara missing systemd.user.services.comfyui"
fi

if jq -e '.after | index("network-online.target") != null' <<<"$svc_json" >/dev/null \
  && jq -e '.wantedBy | index("default.target") != null' <<<"$svc_json" >/dev/null; then
  ok "comfyui.service is After=network-online.target and WantedBy=default.target"
else
  bad "comfyui.service After/WantedBy unexpected"
fi

if [ "$(jq -r '.delegate' <<<"$svc_json")" = "true" ] \
  && [ "$(jq -r '.oomScoreAdjust' <<<"$svc_json")" = "500" ] \
  && [ "$(jq -r '.oomPolicy' <<<"$svc_json")" = "kill" ] \
  && [ "$(jq -r '.managedOomSwap' <<<"$svc_json")" = "kill" ] \
  && [ "$(jq -r '.managedOomPressure' <<<"$svc_json")" = "kill" ] \
  && [ "$(jq -r '.managedOomPressureLimit' <<<"$svc_json")" = "25%" ]; then
  ok "comfyui.service sets Delegate=true, OOMScoreAdjust=500, and ManagedOOMMemoryPressureLimit=25%"
else
  bad "comfyui.service OOM/Delegate settings unexpected: $(jq -c '{delegate,oomScoreAdjust,oomPolicy,managedOomSwap,managedOomPressure,managedOomPressureLimit}' <<<"$svc_json")"
fi

if [ "$(jq -r '.restart' <<<"$svc_json")" = "on-failure" ] \
  && [ "$(jq -r '.restartSec' <<<"$svc_json")" = "5" ] \
  && [ "$(jq -r '.restartPrevent' <<<"$svc_json")" = "78" ] \
  && [ "$(jq -r '.triggers' <<<"$svc_json")" -ge 3 ]; then
  ok "comfyui.service sets Restart=on-failure, RestartPreventExitStatus=78, and X-Restart-Triggers"
else
  bad "comfyui.service restart/trigger settings unexpected"
fi

got_pre=$(jq -r '.execStartPre' <<<"$svc_json")
pre_ok=1
for sub in models custom_nodes output input user models/checkpoints models/diffusion_models models/text_encoders models/vae models/loras; do
  if ! grep -Fq "${data_home}/comfyui/${sub}" <<<"$got_pre"; then
    pre_ok=0
    bad "comfyui.service ExecStartPre missing ${data_home}/comfyui/${sub}"
  fi
done
if [ "$pre_ok" -eq 1 ]; then
  ok "comfyui.service ExecStartPre creates all persistent data and model directories"
fi

# ── Case 4: inspect comfyui-start wrapper (eval-only + behavioral harness) ───
wrapper_drv=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.fujiwara.config.systemd.user.services.comfyui.Service" \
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
  ok "extracted comfyui-start wrapper text from derivation"
else
  bad "could not extract comfyui-start wrapper text from ${wrapper_drv:-<none>}"
fi

wrapper_file="$tmp_dir/comfyui-start"
printf '%s\n' "$wrapper_text" > "$wrapper_file"
if bash -n "$wrapper_file" 2>/dev/null; then
  ok "comfyui-start passes bash -n syntax check"
else
  bad "comfyui-start failed bash -n"
fi

if grep -Fq 'export PATH="$PATH:/usr/bin"' <<<"$wrapper_text"; then
  ok "comfyui-start appends /usr/bin to PATH for host newuidmap/newgidmap"
else
  bad "comfyui-start missing /usr/bin PATH append"
fi

# Behavioral harness on comfyui-start with a stubbed podman
harness_bin="$tmp_dir/bin"
mkdir -p "$harness_bin"
harness_script="$tmp_dir/comfyui-start-harness.sh"
sed -E "s|^export PATH=\"(.*)\"$|export PATH=\"${harness_bin}:\1\"|" \
  "$wrapper_file" > "$harness_script"
chmod +x "$harness_script"

# Subcase A: image absent -> exits 78 without running container
cat > "$harness_bin/podman" <<'EOF'
#!/usr/bin/env bash
if [ "$1" = "image" ] && [ "$2" = "exists" ]; then
  exit 1
fi
printf 'UNEXPECTED_PODMAN=%s\n' "$*"
exit 99
EOF
chmod +x "$harness_bin/podman"

set +e
out_missing=$(bash "$harness_script" 2>&1)
rc_missing=$?
set -e
if [ "$rc_missing" -eq 78 ] && grep -Fq "comfyui-build" <<<"$out_missing"; then
  ok "comfyui-start exits 78 with guidance when image is absent"
else
  bad "comfyui-start missing-image behavior unexpected (rc=$rc_missing, out=$out_missing)"
fi

# Subcase B: image present -> verify exact podman run flags & security invariants
cat > "$harness_bin/podman" <<'EOF'
#!/usr/bin/env bash
if [ "$1" = "image" ] && [ "$2" = "exists" ]; then
  exit 0
fi
if [ "$1" = "rm" ]; then
  exit 0
fi
printf '%s\n' "$@"
EOF
chmod +x "$harness_bin/podman"

run_args=$(bash "$harness_script" 2>&1)
for req in \
  "--cgroups=split" \
  "--oom-score-adj=500" \
  "--userns=keep-id" \
  "/dev/kfd" \
  "/dev/dri/renderD128" \
  "127.0.0.1:8188:8188" \
  "${data_home}/comfyui/models:/opt/comfyui/models:rw" \
  "${data_home}/comfyui/custom_nodes:/opt/comfyui/custom_nodes:rw" \
  "${data_home}/comfyui/output:/opt/comfyui/output:rw" \
  "${data_home}/comfyui/input:/opt/comfyui/input:rw" \
  "${data_home}/comfyui/user:/opt/comfyui/user:rw" \
  "--listen" \
  "0.0.0.0" \
  "--port" \
  "8188" \
  "--gpu-only" \
  "--disable-smart-memory" \
  "--bf16-vae"; do
  if ! grep -Fqx -- "$req" <<<"$run_args"; then
    bad "comfyui-start podman run missing expected arg: $req"
  fi
done
if grep -Eq '^(0\.0\.0\.0:)?8188:8188$' <<<"$run_args"; then
  bad "comfyui-start published port is not restricted to 127.0.0.1"
else
  ok "comfyui-start binds host port strictly to 127.0.0.1:8188 and passes all ROCm/K8s mount flags"
fi

# ── Case 5: Containerfile invariants ─────────────────────────────────────────
cf="$FLAKE/containers/comfyui/Containerfile"
if [ -r "$cf" ]; then
  ok "containers/comfyui/Containerfile exists"
else
  bad "containers/comfyui/Containerfile missing"
fi

cf_ok=1
for pat in \
  'https://repo.amd.com/rocm/whl/gfx1151/' \
  'USER 1000:1000' \
  '/opt/comfyui/models' \
  '/opt/comfyui/custom_nodes' \
  '/opt/comfyui/output' \
  '/opt/comfyui/input' \
  '/opt/comfyui/user' \
  'EXPOSE 8188' \
  '"--listen", "0.0.0.0"' \
  '"--gpu-only"' \
  '"--disable-smart-memory"' \
  '"--bf16-vae"'; do
  if ! grep -Fq -- "$pat" "$cf"; then
    cf_ok=0
    bad "Containerfile missing expected pattern: $pat"
  fi
done
if [ "$cf_ok" -eq 1 ]; then
  ok "Containerfile carries ROCm gfx1151 wheels, non-root user, K8s mounts, and Strix Halo flags"
fi

# ── Case 6: no leakage onto non-fujiwara hosts (Linux or Darwin) ─────────────
for h in $hosts; do
  [ "$h" = "fujiwara" ] && continue
  leak_json=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.$h.config" \
    --apply 'c: {
      hasPodman = builtins.any (p: (p.pname or "") == "podman") c.home.packages;
      hasBuilder = builtins.any (p: (p.name or "") == "comfyui-build") c.home.packages;
      hasComfyGen = builtins.any (p: (p.name or "") == "comfy-gen") c.home.packages;
      hasPolicy = (c.xdg.configFile ? "containers/policy.json")
                  && (c.xdg.configFile."containers/policy.json".enable or false);
      hasReg = (c.xdg.configFile ? "containers/registries.conf")
               && (c.xdg.configFile."containers/registries.conf".enable or false);
      hasStorage = (c.xdg.configFile ? "containers/storage.conf")
                   && (c.xdg.configFile."containers/storage.conf".enable or false);
      hasSvc = (c.systemd.user.services or {}) ? "comfyui";
    }' 2>/dev/null) \
    || { bad "$h: failed to evaluate leakage check"; continue; }

  leaks=$(jq -r '[
    (if .hasPodman then "podman" else empty end),
    (if .hasBuilder then "comfyui-build" else empty end),
    (if .hasComfyGen then "comfy-gen" else empty end),
    (if .hasPolicy then "policy.json" else empty end),
    (if .hasReg then "registries.conf" else empty end),
    (if .hasStorage then "storage.conf" else empty end),
    (if .hasSvc then "comfyui.service" else empty end)
  ] | join(", ")' <<<"$leak_json")
  if [ -z "$leaks" ]; then
    ok "$h has no podman, comfyui-build, comfy-gen, containers config, or comfyui service"
  else
    bad "$h leaked comfyui artifacts: $leaks"
  fi
done

# ── Case 7: build comfy-gen Nix package and run Python unit tests ────────────
if [ -n "$comfy_gen_drv" ] && comfy_gen_out=$(nix build --no-link --print-out-paths "${comfy_gen_drv}^out" 2>/dev/null); then
  comfy_gen_bin="$comfy_gen_out/bin/comfy-gen"
  shebang_python=$(sed -n '1s/^#![[:space:]]*//p' "$comfy_gen_bin")
  if [ -x "$comfy_gen_bin" ] && [[ "$shebang_python" == /nix/store/*/bin/python3* ]] \
    && env -i PATH="" "$comfy_gen_bin" --help >/dev/null 2>&1; then
    ok "comfy-gen builds via Nix with pinned Python interpreter and runs with empty PATH"
  else
    bad "comfy-gen Nix binary check failed (bin=$comfy_gen_bin, shebang=$shebang_python)"
  fi

  if COMFY_GEN_BIN="$comfy_gen_bin" "$shebang_python" "$FLAKE/tests/comfy_gen_test.py" >/dev/null 2>"$tmp_dir/comfy_gen_test.log"; then
    ok "comfy-gen unit test suite passes against built Nix binary"
  else
    cat "$tmp_dir/comfy_gen_test.log" >&2
    bad "comfy-gen unit test suite failed"
  fi
else
  bad "failed to build comfy-gen derivation (${comfy_gen_drv:-<none>})"
fi

echo "$((n-fails))/$n passed"
[ "$fails" -eq 0 ]
