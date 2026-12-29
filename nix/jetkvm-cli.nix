# JetKVM CLI (`jetkvm`), unofficial command-line client and MCP server for
# local JetKVM hardware devices (PNG screenshots, keyboard/pointer input,
# bounded multi-step actions, ATX power control, per-device permissions).
#
# Built as a self-contained static Go binary (CGO_ENABLED=0): H.264 video
# frames from JetKVM's WebRTC stream are decoded via the upstream-committed
# WASI decoder (`internal/video/decoder.wasm`) running under wazero, so no
# external ffmpeg or C codec libraries are needed at build or runtime.
{ pkgs }:

pkgs.buildGoModule rec {
  pname = "jetkvm-cli";
  version = "1.0.13";
  commit = "042fac6d6d0035167fbe4aa898247f9f83600221";

  src = pkgs.fetchFromGitHub {
    owner = "kaaanata";
    repo = "jetkvm-cli";
    rev = "v${version}";
    hash = "sha256-iNs+CHesKRh7amzpXQhjMApH4EyMeMhua79ethEKm9g=";
  };

  # Backport dependency security updates while upstream still ships the old
  # module graph in v1.0.13. Remove when a release includes these fixes.
  patches = [ ../patches/jetkvm-cli-go-security.patch ];
  vendorHash = "sha256-xL3/E7VbAe5Jqtem3ILU4WROyRwxjt11Rp+fXSD6hj8=";

  subPackages = [ "cmd/jetkvm" ];

  env.CGO_ENABLED = "0";
  env.GOTOOLCHAIN = "local";

  # Mirrors .goreleaser.yaml so `jetkvm version` reports release metadata
  # rather than "dev"/"unknown".
  ldflags = [
    "-s"
    "-w"
    "-X github.com/kaaanata/jetkvm-cli/internal/buildinfo.version=${version}"
    "-X github.com/kaaanata/jetkvm-cli/internal/buildinfo.commit=${commit}"
    "-X github.com/kaaanata/jetkvm-cli/internal/buildinfo.date=2026-11-23T19:24:19Z"
  ];

  meta = {
    description = "Control JetKVM devices from the CLI or coding agents through MCP";
    homepage = "https://github.com/kaaanata/jetkvm-cli";
    license = pkgs.lib.licenses.asl20;
    mainProgram = "jetkvm";
    platforms = pkgs.lib.platforms.unix;
  };
}
