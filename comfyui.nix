{ lib, pkgs, isWorkHost, ... }:

# Declarative `comfy-gen` CLI for submitting image generation jobs to a remote
# ComfyUI server (now hosted on kujira outside dotfiles) via `--url` /
# `$COMFYUI_URL`.
#
# Design & invariants (pinned by tests/comfyui.sh):
#   - Host scoping: installed on personal Linux hosts only
#     (`!isDarwin && !isWorkHost`: shiori, fujiwara, chiyari). Never lands on
#     work hosts (utsuho, kyuusaku) or Darwin (mari).
#   - Client-only: no Podman, no rootless containers/* XDG config, no image
#     builder, and no local comfyui.service unit on any host.
#   - Packaged via writePython3Bin with a pinned Nix Python 3 interpreter and
#     Pillow from nixpkgs for genuine downloaded-image decoding and zero
#     ambient PATH/pip dependencies.
let
  isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
  isPersonalLinuxHost = !isDarwin && !isWorkHost;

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
  home.packages = lib.optionals isPersonalLinuxHost [
    comfyGen
  ];
}
