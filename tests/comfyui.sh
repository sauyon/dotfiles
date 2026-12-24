#!/usr/bin/env bash
# Cases for client-only `comfy-gen` packaging on personal Linux hosts
# (ComfyUI server moved off fujiwara to kujira outside dotfiles):
#
#   * Personal Linux hosts (`shiori`, `fujiwara`, `chiyari`) ship `comfy-gen`
#     in `home.packages`, and carry NO `podman`, `comfyui-build`, rootless
#     `~/.config/containers/*` files, or `systemd.user.services.comfyui`.
#   * Work Linux hosts (`utsuho`, `kyuusaku`) and Darwin (`mari`) carry none
#     of `comfy-gen`, `podman`, `comfyui-build`, `containers/*`, or
#     `comfyui.service`.
#   * `containers/comfyui/Containerfile` has been removed from the repo.
#   * `comfy-gen` CLI:
#       - packaged declaratively via writePython3Bin with pinned Nix Python 3
#         (zero ambient PATH/pip dependencies),
#       - passes its mock-server unit test suite (`tests/comfy_gen_test.py`)
#         exercising the built Nix binary directly.
#
# Host checks are evaluation-only (--max-jobs 0); `comfy-gen` is built to run
# its unit test suite against the wrapped Nix binary.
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

is_personal_linux_host() {
  case "$1" in
    shiori|fujiwara|chiyari) return 0 ;;
    *) return 1 ;;
  esac
}

# ── Case 1: host scoping & zero server/container leakage across all hosts ────
comfy_gen_drv=""
personal_seen=0
other_seen=0

for h in $hosts; do
  host_json=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.$h.config" \
    --apply 'c:
      let
        gen = builtins.filter (p: (p.name or "") == "comfy-gen" && (p.meta.mainProgram or "") == "comfy-gen") c.home.packages;
      in {
        hasComfyGen = gen != [];
        comfyGenDrv = if gen == [] then "" else (builtins.head gen).drvPath;
        hasPodman = builtins.any (p: (p.pname or "") == "podman") c.home.packages;
        hasBuilder = builtins.any (p: (p.name or "") == "comfyui-build") c.home.packages;
        hasPolicy = (c.xdg.configFile ? "containers/policy.json")
                    && (c.xdg.configFile."containers/policy.json".enable or false);
        hasReg = (c.xdg.configFile ? "containers/registries.conf")
                 && (c.xdg.configFile."containers/registries.conf".enable or false);
        hasStorage = (c.xdg.configFile ? "containers/storage.conf")
                     && (c.xdg.configFile."containers/storage.conf".enable or false);
        hasSvc = (c.systemd.user.services or {}) ? "comfyui";
      }' 2>/dev/null) \
    || { bad "$h: failed to evaluate comfyui check"; continue; }

  server_leaks=$(jq -r '[
    (if .hasPodman then "podman" else empty end),
    (if .hasBuilder then "comfyui-build" else empty end),
    (if .hasPolicy then "policy.json" else empty end),
    (if .hasReg then "registries.conf" else empty end),
    (if .hasStorage then "storage.conf" else empty end),
    (if .hasSvc then "comfyui.service" else empty end)
  ] | join(", ")' <<<"$host_json")

  has_gen=$(jq -r '.hasComfyGen' <<<"$host_json")

  if is_personal_linux_host "$h"; then
    personal_seen=$((personal_seen + 1))
    if [ "$has_gen" = "true" ]; then
      ok "$h home.packages includes comfy-gen"
      drv=$(jq -r '.comfyGenDrv' <<<"$host_json")
      if [ -z "$comfy_gen_drv" ]; then
        comfy_gen_drv="$drv"
      fi
    else
      bad "$h home.packages missing comfy-gen"
    fi

    if [ -z "$server_leaks" ]; then
      ok "$h has no podman, comfyui-build, containers config, or comfyui service"
    else
      bad "$h leaked removed comfyui server artifacts: $server_leaks"
    fi
  else
    other_seen=$((other_seen + 1))
    all_leaks=$(jq -r '[
      (if .hasComfyGen then "comfy-gen" else empty end),
      (if .hasPodman then "podman" else empty end),
      (if .hasBuilder then "comfyui-build" else empty end),
      (if .hasPolicy then "policy.json" else empty end),
      (if .hasReg then "registries.conf" else empty end),
      (if .hasStorage then "storage.conf" else empty end),
      (if .hasSvc then "comfyui.service" else empty end)
    ] | join(", ")' <<<"$host_json")
    if [ -z "$all_leaks" ]; then
      ok "$h has no comfy-gen, podman, comfyui-build, containers config, or comfyui service"
    else
      bad "$h leaked comfyui artifacts: $all_leaks"
    fi
  fi
done

if [ "$personal_seen" -eq 3 ] && [ "$other_seen" -ge 1 ]; then
  ok "verified all 3 personal Linux hosts and $other_seen non-personal/Darwin host(s)"
else
  bad "unexpected host split (personal_seen=$personal_seen, other_seen=$other_seen)"
fi

# ── Case 2: Containerfile removed ────────────────────────────────────────────
if [ ! -e "$FLAKE/containers/comfyui/Containerfile" ] && [ ! -d "$FLAKE/containers/comfyui" ]; then
  ok "containers/comfyui/Containerfile removed"
else
  bad "containers/comfyui still present in repo"
fi

# ── Case 3: build comfy-gen Nix package and run Python unit tests ────────────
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
