{ config, lib, pkgs, machine, ... }:

# Declarative Qwen4-35B-A3B Uncensored llama-server (Vulkan + MTP) and
# ai.ko.ag Cloudflare Tunnel on fujiwara only.
#
# Design & invariants (pinned by tests/qwen4.sh):
#   - Host scoping: enabled strictly on fujiwara (Linux, AMD Radeon 8060S
#     gfx1151, 125 GiB unified RAM with ttm.pages_limit=25165824 / 96 GiB GTT).
#     Zero packages or systemd user units leak onto the other 5 hosts.
#   - Declarative Vulkan package: wraps nixpkgs' cached `pkgs.llama-cpp-vulkan`
#     (v1.1.1 / build 12977, supporting qwen4exp, --spec-type draft-mtp,
#     --load-mode mmap, --lazy-mode on, and qwen3vl_merger mmproj) with
#     default `VK_DRIVER_FILES` and `VK_IMPLICIT_LAYER_PATH` pointing at Nix's
#     `pkgs.mesa` RADV ICD + implicit device-select layer. On Arch Linux, a
#     clean systemd user unit has no nixGL `LD_LIBRARY_PATH`, so Nix's
#     `vulkan-loader` cannot resolve host `/usr/share/vulkan/icd.d/radeon_icd.json`'s
#     bare `libvulkan_radeon.so` under Nix's glibc; pinning the Nix Mesa ICD
#     makes RADV work with zero loader errors even under `env -i`.
#   - Security: `qwen4-server` binds strictly to `127.0.0.1:8080` (never
#     0.0.0.0 / LAN) and requires `--api-key-file ~/.config/llama-qwen4/api-key`
#     (managed via sops-nix in home.nix; never stored in /nix/store).
#     `cloudflared-ai` proxies `ai.ko.ag` -> `http://127.0.0.1:8080` using the
#     out-of-store `~/.cloudflared/ai-config.yml` and tunnel credentials.
#   - OOM safety & coexistence: matches `comfyui.nix`'s OOM protection
#     (`OOMScoreAdjust=500`, `OOMPolicy=kill`, `ManagedOOMSwap=kill`,
#     `ManagedOOMMemoryPressure=kill`, `ManagedOOMMemoryPressureLimit=25%`) so
#     `qwen4-server` yields before `orca-serve.service` and interactive
#     sessions under memory pressure. Does NOT declare `Conflicts=comfyui.service`
#     so the two GPU workloads stay independently controllable.
let
  isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
  isQwen4Host = !isDarwin && machine.hostname == "fujiwara";

  homeDir = config.home.homeDirectory;
  modelDir = "${homeDir}/models/qwen4-35b-a3b-uncensored-dealignai";
  modelFile = "${modelDir}/Qwen4-35B-A3B-Q6_K.gguf";
  mtpModelFile = "${modelDir}/mtp-Qwen4-35B-A3B-Q8_0.gguf";
  mmprojFile = "${modelDir}/mmproj-Qwen4-35B-A3B-BF16.gguf";
  apiKeyFile = "${homeDir}/.config/llama-qwen4/api-key";
  cloudflaredConfig = "${homeDir}/.cloudflared/ai-config.yml";

  mesaVulkanIcd = "${pkgs.mesa}/share/vulkan/icd.d/radeon_icd.x86_64.json";
  mesaVulkanImplicitLayerDir = "${pkgs.mesa}/share/vulkan/implicit_layer.d";

  # Wrap executables in pkgs.llama-cpp-vulkan with Nix's Mesa RADV Vulkan ICD
  # and implicit layer paths as defaults (--set-default), keeping backend
  # plugin `.so` files in bin/ untouched so libggml's compiled GGML_BACKEND_DIR
  # continues to dlopen libggml-vulkan.so and libggml-cpu-*.so.
  llamaCppVulkan = pkgs.symlinkJoin {
    name = "llama-cpp-vulkan-${pkgs.llama-cpp-vulkan.version}";
    paths = [ pkgs.llama-cpp-vulkan ];
    meta = (pkgs.llama-cpp-vulkan.meta or { }) // {
      outputsToInstall = [ "out" ];
    };
    passthru = {
      unwrapped = pkgs.llama-cpp-vulkan;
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
          --set-default VK_DRIVER_FILES "${mesaVulkanIcd}" \
          --set-default VK_IMPLICIT_LAYER_PATH "${mesaVulkanImplicitLayerDir}"
      done
    '';
  };
in
{
  home.packages = lib.optionals isQwen4Host [
    llamaCppVulkan
    pkgs.cloudflared
  ];

  systemd.user.services.qwen4-server = lib.mkIf isQwen4Host {
    Unit = {
      Description = "Qwen4-35B-A3B Uncensored llama-server (Vulkan + MTP)";
      After = [
        "network-online.target"
        "sops-nix.service"
      ];
      Wants = [ "network-online.target" ];
      ConditionPathExists = [
        modelFile
        mtpModelFile
        mmprojFile
        apiKeyFile
      ];
    };
    Service = {
      Type = "simple";
      Environment = [
        "VK_DRIVER_FILES=${mesaVulkanIcd}"
        "VK_IMPLICIT_LAYER_PATH=${mesaVulkanImplicitLayerDir}"
      ];
      ExecStart = lib.concatStringsSep " " [
        "${llamaCppVulkan}/bin/llama-server"
        "-m" modelFile
        "-md" mtpModelFile
        "--mmproj" mmprojFile
        "--spec-type" "draft-mtp"
        "--spec-draft-n-max" "3"
        "-ngl" "999"
        "-fa" "on"
        "--load-mode" "mmap"
        "--lazy-mode" "on"
        "-c" "327680"
        "--parallel" "5"
        "--cache-type-k" "q8_0"
        "--cache-type-v" "q8_0"
        "--jinja"
        "--temp" "1.0"
        "--top-p" "0.95"
        "--top-k" "20"
        "--alias" "qwen4-35b-a3b-uncensored"
        "--api-key-file" apiKeyFile
        "--host" "127.0.0.1"
        "--port" "8080"
      ];
      # Loading ~50 GiB of GGUF weights + Vulkan pipeline compilation takes ~30-60s.
      TimeoutStartSec = 180;
      TimeoutStopSec = 30;
      Restart = "on-failure";
      RestartSec = 5;
      # Yield to orca-serve.service and interactive sessions under memory pressure:
      # kernel OOM kills +500 before default 0, and systemd-oomd kills at 25% PSI
      # before the host's 40% threshold (50-aggressive.conf) fires elsewhere.
      OOMScoreAdjust = 500;
      OOMPolicy = "kill";
      ManagedOOMSwap = "kill";
      ManagedOOMMemoryPressure = "kill";
      ManagedOOMMemoryPressureLimit = "25%";
    };
    Install.WantedBy = [ "default.target" ];
  };

  systemd.user.services.cloudflared-ai = lib.mkIf isQwen4Host {
    Unit = {
      Description = "Cloudflare Tunnel for ai.ko.ag (Qwen4 llama-server)";
      After = [ "network-online.target" ];
      Wants = [ "network-online.target" ];
      ConditionPathExists = cloudflaredConfig;
    };
    Service = {
      Type = "simple";
      ExecStart = "${pkgs.cloudflared}/bin/cloudflared tunnel --config ${cloudflaredConfig} run";
      Restart = "on-failure";
      RestartSec = 5;
    };
    Install.WantedBy = [ "default.target" ];
  };
}
