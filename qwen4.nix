{ config, lib, pkgs, machine, ... }:

# Declarative Qwen4-35B-A3B Unbound v2.0 llama-server (Vulkan + MTP) and
# ai.ko.ag Cloudflare Tunnel on fujiwara only.
#
# Design & invariants (pinned by tests/qwen4.sh):
#   - Host scoping: enabled strictly on fujiwara (Linux, AMD Radeon 8060S
#     gfx1151, 125 GiB unified RAM with ttm.pages_limit=25165824 / 96 GiB GTT).
#     Zero packages, slices, or systemd user units leak onto the other 5 hosts.
#   - Declarative Vulkan package: wraps a pinned `pkgs.llama-cpp-vulkan`
#     (supporting qwen4exp, --spec-type draft-mtp,
#     --load-mode mmap, --lazy-mode on, and qwen3vl_merger mmproj) with
#     default `VK_DRIVER_FILES` and `VK_IMPLICIT_LAYER_PATH` pointing at Nix's
#     `pkgs.mesa` RADV ICD + implicit device-select layer. On Arch Linux, a
#     clean systemd user unit has no nixGL `LD_LIBRARY_PATH`, so Nix's
#     `vulkan-loader` cannot resolve host `/usr/share/vulkan/icd.d/radeon_icd.json`'s
#     bare `libvulkan_radeon.so` under Nix's glibc; pinning the Nix Mesa ICD
#     makes RADV work with zero loader errors even under `env -i`.
#   - Security & tunnel coupling:
#       * `qwen4-server` binds strictly to `127.0.0.1:8080` (never 0.0.0.0 /
#         LAN) and requires `--api-key-file ~/.config/llama-qwen4/api-key`
#         (managed via sops-nix in home.nix; never stored in /nix/store).
#       * `ExecStartPre` (`qwen4-check-api-key`) fails fast (exit 78) if the
#         API key file is missing, unreadable, or empty/whitespace-only;
#         `StartLimitBurst=3` / `StartLimitIntervalSec=600` bounds retries.
#       * `ExecStartPost` (`qwen4-wait-ready`) requires BOTH that `$MAINPID`
#         is alive and owns the `127.0.0.1:8080` listening socket (`ss -H -tlnp`)
#         AND that `http://127.0.0.1:8080/health` returns exact HTTP `200` (no
#         redirects, rejecting 302/401/503) so systemd enforces
#         `TimeoutStartSec=180` and never marks `qwen4-server.service` active
#         until Qwen4 itself is loaded and bound on port 8080.
#       * `cloudflared-ai.service` declares `BindsTo=qwen4-server.service`,
#         `PartOf=qwen4-server.service`, `After=qwen4-server.service`, and
#         `Install.WantedBy = [ "default.target" "qwen4-server.service" ]`,
#         plus `ConditionPathExists` on both `~/.cloudflared/ai-config.yml`
#         and its referenced credentials JSON path (out-of-store; no secrets
#         in Nix), so `https://ai.ko.ag` is never open unless `qwen4-server`
#         itself is healthy on port 8080 and comes back automatically when
#         `qwen4-server` recovers from an OOM restart.
#   - OOM safety & coexistence:
#       * Dedicated parent slice `app-qwen4.slice` carries
#         `ManagedOOMMemoryPressure=kill`, `ManagedOOMMemoryPressureLimit=25%`,
#         and `ManagedOOMSwap=kill` (per `systemd-oomd(8)`, `ManagedOOM*` acts
#         on descendant cgroups under the monitored unit; placing it on the
#         parent slice lets systemd-oomd target `qwen4-server.service` before
#         the host 40% default in 50-aggressive.conf fires elsewhere).
#       * `qwen4-server.service` runs in `Slice=app-qwen4.slice` with
#         `OOMScoreAdjust=500`, `OOMPolicy=kill`, `Restart=on-failure`,
#         `RestartSec=60`, `StartLimitBurst=3` / `StartLimitIntervalSec=600`,
#         and `RestartPreventExitStatus=78` (no `SIGKILL`) so an OOM kill
#         backs off 60s and recovers automatically once the burst passes
#         without thrashing 50+ GiB.
let
  isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
  isQwen4Host = !isDarwin && machine.hostname == "fujiwara";

  homeDir = config.home.homeDirectory;
  modelDir = "${homeDir}/models/qwen4-35b-a3b-unbound-v2";
  firstShard = "${modelDir}/Q4_K_M-Paired/Qwen4-35B-A3B-Unbound-Q4_K_M-Paired-00001-of-00002.gguf";
  secondShard = "${modelDir}/Q4_K_M-Paired/Qwen4-35B-A3B-Unbound-Q4_K_M-Paired-00002-of-00002.gguf";
  mtpModelFile = "${modelDir}/MTP/mtp-Qwen4-35B-A3B-Unbound-Q8_0.gguf";
  mmprojFile = "${modelDir}/mmproj-Qwen4-35B-A3B-BF16.gguf";
  apiKeyFile = "${homeDir}/.config/llama-qwen4/api-key";
  cloudflaredConfig = "${homeDir}/.cloudflared/ai-config.yml";
  # Out-of-store credentials JSON referenced by ai-config.yml (UUID is the
  # public tunnel identifier; the TunnelSecret inside the JSON never enters Nix).
  cloudflaredCredentials = "${homeDir}/.cloudflared/e7d6d7d2-c334-4153-8081-976085c4885d.json";

  mesaVulkanIcd = "${pkgs.mesa}/share/vulkan/icd.d/radeon_icd.x86_64.json";
  mesaVulkanImplicitLayerDir = "${pkgs.mesa}/share/vulkan/implicit_layer.d";

  # Pin the Vulkan flash attention and Qwen4 MTP fixes ahead of nixpkgs.
  # Source archives lack .git, so supply the revision to both the UI and CLI.
  llamaBuild = "13710";
  llamaRev = "5090ef2882aa8c665218b633b840ef48afd186c0";

  # Copy ggml/src/ggml-vulkan/cmake/shaderc/sources.json from llamaRev.
  # Follow upstream's .devops/nix/package.nix to keep CMake offline.
  shadercArchives = lib.mapAttrs (_: source: pkgs.fetchurl source) (
    lib.importJSON ./nix/llama-vulkan-shaderc.json
  );
  shadercSources = pkgs.runCommand "ggml-vulkan-shaderc-sources" { } ''
    unpack() {
      mkdir -p "$2"
      tar -xzf "$1" --strip-components=1 -C "$2"
    }
    unpack ${shadercArchives.shaderc} "$out"
    unpack ${shadercArchives.glslang} "$out/third_party/glslang"
    unpack ${shadercArchives.spirv-tools} "$out/third_party/spirv-tools"
    unpack ${shadercArchives.spirv-headers} "$out/third_party/spirv-headers"
  '';

  llamaUnwrapped = pkgs.llama-cpp-vulkan.overrideAttrs (old: {
    version = "1.2.0-unstable-b${llamaBuild}";
    src = pkgs.fetchFromGitHub {
      owner = "ggml-org";
      repo = "llama.cpp";
      rev = llamaRev;
      hash = "sha256-WVrbnrEYhyDDZGGvXl8al/MSjppPl+D3uktcxjEb5TY=";
    };
    npmDepsHash = "sha256-DTRhawes52okfj8z8F5fhrU7KeAOUoxyAcb1xaaRyiw=";
    preConfigure = ''
      pushd ${old.npmRoot}
      LLAMA_BUILD_NUMBER=${llamaBuild} npm run build
      popd
    '';
    cmakeFlags = builtins.filter (flag: !(lib.hasPrefix "-DLLAMA_BUILD_NUMBER" flag
      || lib.hasPrefix "-DLLAMA_BUILD_COMMIT" flag)) old.cmakeFlags ++ [
      (lib.cmakeFeature "GGML_VULKAN_SHADERC_SOURCE_DIR" "${shadercSources}")
      (lib.cmakeFeature "LLAMA_BUILD_NUMBER" llamaBuild)
      (lib.cmakeFeature "LLAMA_BUILD_COMMIT" (builtins.substring 0 8 llamaRev))
    ];
  });

  # Wrap executables in llamaUnwrapped with Nix's Mesa RADV Vulkan ICD
  # and implicit layer paths as defaults (--set-default), keeping backend
  # plugin `.so` files in bin/ untouched so libggml's compiled GGML_BACKEND_DIR
  # continues to dlopen libggml-vulkan.so and libggml-cpu-*.so.
  # Prefix PATH so mtmd can launch ffprobe and ffmpeg for WebP and video
  # without replacing the systemd user manager's or interactive shell's PATH.
  llamaCppVulkan = pkgs.symlinkJoin {
    name = "llama-cpp-vulkan-${llamaUnwrapped.version}";
    paths = [ llamaUnwrapped ];
    meta = (llamaUnwrapped.meta or { }) // {
      outputsToInstall = [ "out" ];
    };
    passthru = {
      unwrapped = llamaUnwrapped;
      inherit mesaVulkanIcd mesaVulkanImplicitLayerDir;
    };
    nativeBuildInputs = [ pkgs.makeBinaryWrapper ];
    postBuild = ''
      for f in "$out/bin"/*; do
        [ -L "$f" ] || continue
        case "$(basename "$f")" in
          *.so|*.so.*) continue ;;
        esac
        tgt=$(readlink -f "$f")
        [ -f "$tgt" ] && [ -x "$tgt" ] || continue
        rm "$f"
        makeWrapper "$tgt" "$f" \
          --prefix PATH : "${lib.makeBinPath [ pkgs.ffmpeg-headless ]}" \
          --set-default VK_DRIVER_FILES "${mesaVulkanIcd}" \
          --set-default VK_IMPLICIT_LAYER_PATH "${mesaVulkanImplicitLayerDir}"
      done
    '';
  };

  # ExecStartPre guard: refuse to start llama-server without a readable,
  # non-empty API key file (exits 78 / EX_CONFIG; retries bounded by
  # Unit.StartLimitBurst=3 / StartLimitIntervalSec=300).
  qwen4CheckApiKey = pkgs.writeShellApplication {
    name = "qwen4-check-api-key";
    runtimeInputs = [ pkgs.gnugrep ];
    text = ''
      key_file="''${QWEN4_API_KEY_FILE:-${apiKeyFile}}"
      if [ ! -f "$key_file" ] || [ ! -r "$key_file" ]; then
        printf 'qwen4-server: API key file missing or unreadable: %s\n' "$key_file" >&2
        exit 78
      fi
      if ! grep -q '[^[:space:]]' "$key_file"; then
        printf 'qwen4-server: API key file is empty or whitespace-only: %s\n' "$key_file" >&2
        exit 78
      fi
    '';
  };

  # ExecStartPost readiness probe: require BOTH that $MAINPID is alive and owns
  # the 127.0.0.1:8080 listening socket (via iproute2 ss) AND that /health
  # returns exact HTTP 200 (no redirects, rejecting 302/401/503).
  qwen4WaitReady = pkgs.writeShellApplication {
    name = "qwen4-wait-ready";
    runtimeInputs = [
      pkgs.curl
      pkgs.coreutils
      pkgs.gawk
      pkgs.iproute2
    ];
    text = ''
      main_pid="''${1:-''${MAINPID:-}}"
      case "$main_pid" in
        ""|*[!0-9]*)
          printf 'qwen4-server: invalid or missing MAINPID: %s\n' "$main_pid" >&2
          exit 1
          ;;
      esac

      host="''${QWEN4_HEALTH_HOST:-127.0.0.1}"
      port="''${QWEN4_HEALTH_PORT:-8080}"
      max_attempts="''${QWEN4_WAIT_MAX_ATTEMPTS:-0}"
      interval="''${QWEN4_WAIT_INTERVAL:-1}"
      attempts=0

      while true; do
        if ! kill -0 "$main_pid" 2>/dev/null; then
          printf 'qwen4-server: main process %s exited before /health became ready\n' "$main_pid" >&2
          exit 1
        fi

        if ss -H -tlnp "sport = :''${port}" 2>/dev/null | awk -v addr="''${host}:''${port}" -v pid="pid=''${main_pid}," '
          $4 == addr && index($0, pid) > 0 { found = 1 }
          END { exit !found }
        '; then
          code=$(curl --noproxy '*' -sS --max-time 2 -o /dev/null -w '%{http_code}' "http://''${host}:''${port}/health" 2>/dev/null || true)
          if [ "$code" = "200" ]; then
            exit 0
          fi
        fi

        attempts=$((attempts + 1))
        if [ "$max_attempts" -gt 0 ] && [ "$attempts" -ge "$max_attempts" ]; then
          printf 'qwen4-server: pid %s not ready with HTTP 200 on %s:%s/health after %s attempts\n' \
            "$main_pid" "$host" "$port" "$attempts" >&2
          exit 1
        fi
        sleep "$interval"
      done
    '';
  };
in
{
  home.packages = lib.optionals isQwen4Host [
    llamaCppVulkan
    pkgs.cloudflared
  ];

  # Dedicated parent slice so systemd-oomd can kill qwen4-server.service
  # (descendant cgroup) at 25% memory pressure before the host 40% default
  # (50-aggressive.conf) impacts orca-serve.service or interactive sessions.
  systemd.user.slices.app-qwen4 = lib.mkIf isQwen4Host {
    Unit = {
      Description = "Slice for Qwen4 llama-server (systemd-oomd pressure boundary)";
    };
    Slice = {
      ManagedOOMSwap = "kill";
      ManagedOOMMemoryPressure = "kill";
      ManagedOOMMemoryPressureLimit = "25%";
    };
  };

  systemd.user.services.qwen4-server = lib.mkIf isQwen4Host {
    Unit = {
      Description = "Qwen4-35B-A3B Unbound v2.0 llama-server (Vulkan + MTP)";
      After = [
        "network-online.target"
        "sops-nix.service"
      ];
      Wants = [ "network-online.target" ];
      ConditionPathExists = [
        firstShard
        secondShard
        mtpModelFile
        mmprojFile
        apiKeyFile
      ];
      StartLimitBurst = 3;
      StartLimitIntervalSec = 600;
    };
    Service = {
      Type = "simple";
      Slice = "app-qwen4.slice";
      Environment = [
        "VK_DRIVER_FILES=${mesaVulkanIcd}"
        "VK_IMPLICIT_LAYER_PATH=${mesaVulkanImplicitLayerDir}"
      ];
      ExecStartPre = lib.getExe qwen4CheckApiKey;
      ExecStart = lib.concatStringsSep " " [
        "${llamaCppVulkan}/bin/llama-server"
        "-m" firstShard
        "-md" mtpModelFile
        "--mmproj" mmprojFile
        "--spec-type" "draft-mtp"
        "--spec-draft-n-max" "3"
        "-ngl" "999"
        "-fa" "on"
        "--load-mode" "mmap"
        "--lazy-mode" "on"
        # 1 concurrent slot * 262144 tokens (matches omp.nix contextWindow).
        "-c" "262144"
        "--parallel" "1"
        "--cache-type-k" "f16"
        "--cache-type-v" "f16"
        "--jinja"
        "--temp" "0.7"
        "--top-p" "0.95"
        "--top-k" "20"
        "--min-p" "0.05"
        "--presence-penalty" "0.5"
        "--dry-multiplier" "0.8"
        "--alias" "qwen4-35b-a3b-uncensored"
        "--api-key-file" apiKeyFile
        "--host" "127.0.0.1"
        "--port" "8080"
      ];
      ExecStartPost = "${lib.getExe qwen4WaitReady} $MAINPID";
      # Loading GGUF weights + Vulkan pipeline compilation takes ~30-60s.
      TimeoutStartSec = 180;
      TimeoutStopSec = 30;
      Restart = "on-failure";
      RestartSec = 60;
      # Applies to the main service process (ExecStart) per systemd.service(5):
      # keep EX_CONFIG (78) from looping, while allowing SIGKILL (OOM) to
      # recover automatically after RestartSec=60 within Unit.StartLimitBurst/IntervalSec.
      RestartPreventExitStatus = [ 78 ];
      # Kernel OOM yields qwen4-server (+500) before default-0 services such as
      # orca-serve.service; systemd-oomd pressure monitoring lives on app-qwen4.slice.
      OOMScoreAdjust = 500;
      OOMPolicy = "kill";
    };
    Install.WantedBy = [ "default.target" ];
  };

  systemd.user.services.cloudflared-ai = lib.mkIf isQwen4Host {
    Unit = {
      Description = "Cloudflare Tunnel for ai.ko.ag (Qwen4 llama-server)";
      BindsTo = [ "qwen4-server.service" ];
      PartOf = [ "qwen4-server.service" ];
      After = [
        "network-online.target"
        "qwen4-server.service"
      ];
      Wants = [ "network-online.target" ];
      ConditionPathExists = [
        cloudflaredConfig
        cloudflaredCredentials
      ];
    };
    Service = {
      Type = "simple";
      ExecStart = "${pkgs.cloudflared}/bin/cloudflared tunnel --config ${cloudflaredConfig} run";
      Restart = "on-failure";
      RestartSec = 5;
    };
    # WantedBy=qwen4-server.service adds a Wants= edge from qwen4-server.service:
    # BindsTo= stops cloudflared-ai when qwen4-server enters auto-restart on OOM,
    # and PartOf= only propagates try-restart (a no-op once stopped), so this
    # symlink brings the tunnel back up once qwen4-server finishes restarting.
    Install.WantedBy = [
      "default.target"
      "qwen4-server.service"
    ];
  };
}
