# Onshape MCP server (`altendky/onshape-mcp`, binary `onshape-mcp`):
# Model Context Protocol server for AI-assisted access to Onshape CAD documents.
#
# Not in nixpkgs yet, so packaged from the official GitHub release tarball
# (static Linux musl binary) with the hash verified against the release
# `SHA256SUMS`. Only referenced under the fujiwara gate in `home.nix`.
#
# API credentials stay out-of-band in `~/.config/onshape-mcp/config.toml`
# (mode 0600) — never put credentials or keys in Nix or git.
#
# To bump:
#   curl -fsSL https://github.com/altendky/onshape-mcp/releases/download/v<ver>/SHA256SUMS
#   nix hash convert --hash-algo sha256 --to sri <hex>
{ pkgs }:

let
  inherit (pkgs) lib;
  version = "0.5.3";
in
pkgs.stdenvNoCC.mkDerivation {
  pname = "onshape-mcp";
  inherit version;

  src = pkgs.fetchurl {
    url = "https://github.com/altendky/onshape-mcp/releases/download/v${version}/onshape-mcp-${version}-x86_64-unknown-linux-musl.tar.gz";
    hash = "sha256-MSoyKbQW2cZYBdRDTrjwQmJ3WB/qXjIPxrsNRCx1sxI=";
  };

  dontConfigure = true;
  dontBuild = true;
  # Static musl ELF; needs no stripping or dynamic loader/RPATH patching.
  dontStrip = true;
  dontPatchELF = true;

  installPhase = ''
    runHook preInstall

    install -Dm755 onshape-mcp "$out/bin/onshape-mcp"
    install -Dm644 LICENSE-APACHE "$out/share/licenses/onshape-mcp/LICENSE-APACHE"
    install -Dm644 LICENSE-MIT "$out/share/licenses/onshape-mcp/LICENSE-MIT"

    runHook postInstall
  '';

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck

    got_version=$(HOME="$TMPDIR" "$out/bin/onshape-mcp" --version)
    echo "$got_version"
    case "$got_version" in
      *"${version}"*) ;;
      *)
        echo "onshape-mcp version mismatch: got '$got_version', want '${version}'" >&2
        exit 1
        ;;
    esac

    HOME="$TMPDIR" "$out/bin/onshape-mcp" --help > /dev/null

    runHook postInstallCheck
  '';

  meta = {
    description = "MCP server for AI-assisted access to Onshape CAD documents";
    homepage = "https://github.com/altendky/onshape-mcp";
    license = with lib.licenses; [
      mit
      asl20
    ];
    mainProgram = "onshape-mcp";
    platforms = [ "x86_64-linux" ];
    sourceProvenance = with lib.sourceTypes; [ binaryNativeCode ];
  };
}
