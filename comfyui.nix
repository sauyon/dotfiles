{ config, lib, pkgs, machine, ... }:

# Containerized ComfyUI (rootless Podman + ROCm gfx1151) on fujiwara only.
#
# Design & invariants (pinned by tests/comfyui.sh):
#   - Purely user-level Nix/Home Manager setup: Arch already provides
#     /etc/subuid, /etc/subgid, cap_setuid/cap_setgid on /usr/bin/new{uid,gid}map,
#     user namespaces, and 0666 /dev/kfd + /dev/dri/renderD128, while pkgs.podman
#     bundles crun/conmon/passt/netavark/aardvark-dns/fuse-overlayfs.
#   - Rootless containers config (~/.config/containers/{policy.json,
#     registries.conf,storage.conf}) is managed declaratively because Arch has
#     no /etc/containers without a host pacman podman install.
#   - K8s-portable OCI layout: the image (./containers/comfyui/Containerfile)
#     bundles ROCm 7.x gfx1151 wheels, listens on 0.0.0.0:8188 inside the
#     container, runs as UID 1000, and mounts /opt/comfyui/{models,custom_nodes,
#     output,input,user} from ~/.local/share/comfyui/*.
#   - Security: published host port is strictly 127.0.0.1:8188:8188 (never
#     0.0.0.0 / LAN).
#   - OOM safety: Delegate=true + `podman run --cgroups=split` keeps the
#     container inside comfyui.service's own cgroup (instead of a detached
#     libpod-*.scope), where OOMScoreAdjust=500, --oom-score-adj=500, and
#     ManagedOOMMemoryPressureLimit=25% (tighter than the host 40% default in
#     system/etc/systemd/oomd.conf.d/50-aggressive.conf) ensure ComfyUI yields
#     before orca-serve.service under memory pressure.
let
  isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
  isComfyuiHost = !isDarwin && machine.hostname == "fujiwara";

  imageTag = "localhost/comfyui-rocm:latest";
  dataDir = "${config.xdg.dataHome}/comfyui";
  containerContext = ./containers/comfyui;

  modelSubdirs = [
    "checkpoints"
    "diffusion_models"
    "text_encoders"
    "vae"
    "loras"
  ];
  stateDirs = [
    "${dataDir}/models"
    "${dataDir}/custom_nodes"
    "${dataDir}/output"
    "${dataDir}/input"
    "${dataDir}/user"
  ] ++ map (d: "${dataDir}/models/${d}") modelSubdirs;

  ensureDirsCmd =
    "${pkgs.coreutils}/bin/mkdir -p "
    + lib.concatMapStringsSep " " lib.escapeShellArg stateDirs;

  # Build / rebuild the local ComfyUI ROCm OCI image from the Nix-managed
  # Containerfile (or a custom context dir). Appends /usr/bin to PATH so
  # rootless podman resolves Arch's cap_setuid/cap_setgid newuidmap/newgidmap.
  comfyuiBuild = pkgs.writeShellApplication {
    name = "comfyui-build";
    runtimeInputs = [
      pkgs.podman
      pkgs.coreutils
    ];
    text = ''
      export PATH="$PATH:/usr/bin"

      context="${containerContext}"
      tag="${imageTag}"
      ref=""
      extra_args=()

      while [ "$#" -gt 0 ]; do
        case "$1" in
          --tag)
            [ "$#" -ge 2 ] || { echo "comfyui-build: --tag requires a value" >&2; exit 2; }
            tag="$2"; shift 2 ;;
          --ref)
            [ "$#" -ge 2 ] || { echo "comfyui-build: --ref requires a value" >&2; exit 2; }
            ref="$2"; shift 2 ;;
          --context)
            [ "$#" -ge 2 ] || { echo "comfyui-build: --context requires a value" >&2; exit 2; }
            context="$2"; shift 2 ;;
          --no-cache)
            extra_args+=(--no-cache); shift ;;
          -h|--help)
            cat <<'EOF'
      usage: comfyui-build [--tag <image>] [--ref <comfyui-git-ref>] [--context <dir>] [--no-cache]

      Builds the K8s-portable ComfyUI ROCm (gfx1151) OCI image with rootless Podman
      and ensures ~/.local/share/comfyui persistent directories exist.
      EOF
            exit 0 ;;
          *)
            extra_args+=("$1"); shift ;;
        esac
      done

      ${ensureDirsCmd}

      if [ -n "$ref" ]; then
        extra_args+=(--build-arg "COMFYUI_REF=$ref")
      fi

      exec podman build \
        --file "$context/Containerfile" \
        --tag "$tag" \
        "''${extra_args[@]}" \
        "$context"
    '';
  };

  # Systemd ExecStart wrapper for comfyui.service.
  # Exits 78 (EX_CONFIG, in RestartPreventExitStatus) when the local image has
  # not been built yet so an initial `hms` before `comfyui-build` never flaps.
  comfyuiStart = pkgs.writeShellApplication {
    name = "comfyui-start";
    runtimeInputs = [
      pkgs.podman
      pkgs.coreutils
    ];
    text = ''
      export PATH="$PATH:/usr/bin"

      image="${imageTag}"
      data_dir="${dataDir}"

      if ! podman image exists "$image"; then
        printf 'comfyui: image %s not found; run comfyui-build then systemctl --user start comfyui\n' "$image" >&2
        exit 78
      fi

      podman rm -f --ignore comfyui >/dev/null 2>&1 || true

      exec podman run \
        --rm \
        --replace \
        --name comfyui \
        --cgroups=split \
        --oom-score-adj=500 \
        --userns=keep-id \
        --shm-size=8g \
        --device /dev/kfd \
        --device /dev/dri/renderD128 \
        --security-opt label=disable \
        -p 127.0.0.1:8188:8188 \
        -v "''${data_dir}/models:/opt/comfyui/models:rw" \
        -v "''${data_dir}/custom_nodes:/opt/comfyui/custom_nodes:rw" \
        -v "''${data_dir}/output:/opt/comfyui/output:rw" \
        -v "''${data_dir}/input:/opt/comfyui/input:rw" \
        -v "''${data_dir}/user:/opt/comfyui/user:rw" \
        "$image" \
        --listen 0.0.0.0 \
        --port 8188 \
        --gpu-only \
        --disable-smart-memory \
        --bf16-vae
    '';
  };

  comfyuiCleanup = pkgs.writeShellApplication {
    name = "comfyui-cleanup";
    runtimeInputs = [ pkgs.podman ];
    text = ''
      export PATH="$PATH:/usr/bin"
      podman rm -f --ignore comfyui >/dev/null 2>&1 || true
    '';
  };

  # Declarative CLI wrapper for submitting image generation jobs to ComfyUI.
  # Packaged via writePython3Bin so it uses a pinned Nix Python 3 interpreter
  # with Pillow from nixpkgs for genuine downloaded-image decoding and zero
  # ambient PATH/pip dependencies.
  comfyGen = pkgs.writers.writePython3Bin "comfy-gen" {
    libraries = [ pkgs.python3Packages.pillow ];
    flakeIgnore = [
      "E265"
      "E501"
      "W503"
    ];
  } (builtins.readFile ./home/scripts/comfy-gen);
in
{
  home.packages = lib.optionals isComfyuiHost [
    pkgs.podman
    comfyuiBuild
    comfyGen
  ];

  # Rootless Podman configuration (~/.config/containers/*).
  # Arch hosts do not carry /etc/containers without a root pacman podman install,
  # so provide user-scoped policy, registries, and native overlay storage here.
  xdg.configFile = lib.mkIf isComfyuiHost {
    "containers/policy.json".text = builtins.toJSON {
      default = [
        { type = "insecureAcceptAnything"; }
      ];
      transports = {
        docker-daemon = {
          "" = [
            { type = "insecureAcceptAnything"; }
          ];
        };
      };
    };

    "containers/registries.conf".text = ''
      unqualified-search-registries = ["docker.io", "ghcr.io"]
    '';

    "containers/storage.conf".text = ''
      [storage]
      driver = "overlay"
    '';
  };

  systemd.user.services.comfyui = lib.mkIf isComfyuiHost {
    Unit = {
      Description = "ComfyUI ROCm container (rootless Podman, gfx1151)";
      After = [ "network-online.target" ];
      Wants = [ "network-online.target" ];
      X-Restart-Triggers = [
        config.xdg.configFile."containers/policy.json".source
        config.xdg.configFile."containers/registries.conf".source
        config.xdg.configFile."containers/storage.conf".source
      ];
    };
    Service = {
      Type = "simple";
      # Delegate cgroup v2 control so `podman run --cgroups=split` places the
      # container inside this unit's cgroup rather than a detached sibling scope,
      # allowing ManagedOOM* and OOMScoreAdjust below to govern ComfyUI directly.
      Delegate = true;
      ExecStartPre = ensureDirsCmd;
      ExecStart = lib.getExe comfyuiStart;
      ExecStopPost = "-${lib.getExe comfyuiCleanup}";
      TimeoutStopSec = 30;
      Restart = "on-failure";
      RestartSec = 5;
      # Exit 78 (EX_CONFIG): image not built yet; avoid crash-looping before
      # the user runs `comfyui-build`.
      RestartPreventExitStatus = 78;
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
}
