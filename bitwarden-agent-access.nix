{ lib, pkgs, isCursorHost, ... }:

# Bitwarden Agent Access (`bitwarden/agent-access`, binary `aac`): open protocol,
# CLI, and SDK for delivering scoped credentials to AI agents and remote systems
# over an end-to-end encrypted (Noise) tunnel without exposing the entire vault.
#
# `aac listen` (default `--provider bitwarden`) shells out to Bitwarden CLI
# (`bw`, located via `which bw`) for `bw status` / `bw unlock` / `bw get`, and
# tells unauthenticated users to run `bw login`. Upstream `aac` v0.11.0 also
# defaults `--proxy-url` to `wss://ap.lesspassword.dev` with no native env var.
# So we wrap `aac` to both prepend `bitwarden-cli` and `which` to PATH (making
# `aac listen` self-contained even under a minimal environment) and inject
# `--proxy-url "${AAC_PROXY_URL:-wss://koap.up.railway.app}"` when no `--proxy-url` is
# passed and the invocation is not a help/version query or local-only
# subcommand (`AAC_PROXY_URL=default` or explicit `--proxy-url` opts back into
# upstream). We also install `pkgs.bitwarden-cli` in home.packages so
# `bw login` / `bw config server` work directly.
#
# Not in nixpkgs yet, so packaged from the official GitHub release tarballs
# along with the upstream `agent-access` SKILL.md pinned to the same tag.
# Upstream v0.11.0 ships x86_64-linux, aarch64-darwin, and x86_64-darwin
# binaries (no aarch64-linux asset).
#
# To bump:
#   curl -fsSL https://api.github.com/repos/bitwarden/agent-access/releases/latest \
#     | jq '{tag: .tag_name, assets: [.assets[] | {name, digest}]}'
#   nix hash convert --hash-algo sha256 --to sri <hex>
#   # And refresh the SKILL.md hash for the new tag:
#   curl -fsSL "https://raw.githubusercontent.com/bitwarden/agent-access/<tag>/examples/skills/agent-access/SKILL.md" \
#     | sha256sum | awk '{print $1}' | xargs nix hash convert --hash-algo sha256 --to sri
let
  version = "0.11.0";
  defaultProxyUrl = "wss://koap.up.railway.app";

  platformSpec =
    {
      x86_64-linux = {
        target = "linux-x86_64";
        hash = "sha256-oFs1vMLLnIe8MsL/r4Oh6PKawyWQ5gliH5LouU2G42g=";
      };
      aarch64-darwin = {
        target = "macos-aarch64";
        hash = "sha256-XSCSPku5ZJ713yeY2aoOlbShhAzmY9MJFTQXehGCMcE=";
      };
      x86_64-darwin = {
        target = "macos-x86_64";
        hash = "sha256-E701NaYyhaSL/McAe4AQIj7vqO8dGtc6Se9cv3KQaTg=";
      };
    }.${pkgs.stdenvNoCC.hostPlatform.system}
      or (throw "bitwarden-agent-access: unsupported system ${pkgs.stdenvNoCC.hostPlatform.system}");

  agentAccessSkill = pkgs.fetchurl {
    name = "bitwarden-agent-access-${version}-SKILL.md";
    url = "https://raw.githubusercontent.com/bitwarden/agent-access/v${version}/examples/skills/agent-access/SKILL.md";
    hash = "sha256-KwDMgl4JU7I4o8z+m/2ByVkkMgHWQqUXv8nu/ziIiiU=";
  };

  bitwarden-agent-access = pkgs.stdenvNoCC.mkDerivation {
    pname = "bitwarden-agent-access";
    inherit version;

    src = pkgs.fetchurl {
      url = "https://github.com/bitwarden/agent-access/releases/download/v${version}/aac-${platformSpec.target}.tar.gz";
      inherit (platformSpec) hash;
    };

    # Release tarballs contain a bare `aac` executable with no enclosing dir.
    sourceRoot = ".";
    dontConfigure = true;
    dontBuild = true;
    # Preserve Apple Silicon Mach-O code signatures on Darwin; prebuilt release
    # binary needs no stripping on Linux either.
    dontStrip = true;

    # The Linux release binary dynamically links libssl.so.3, libcrypto.so.3,
    # and libgcc_s.so.1; patch interpreter and RPATH against nixpkgs.
    nativeBuildInputs = lib.optionals pkgs.stdenvNoCC.hostPlatform.isLinux [
      pkgs.autoPatchelfHook
    ];
    buildInputs = lib.optionals pkgs.stdenvNoCC.hostPlatform.isLinux [
      pkgs.openssl
      pkgs.stdenv.cc.cc.lib
    ];

    installPhase = ''
      runHook preInstall

      install -Dm755 aac "$out/bin/.aac-wrapped"
      {
        printf '#!%s\n' "${pkgs.runtimeShell}"
        printf 'set -eu\n\n'
        printf 'export PATH="%s''${PATH:+:$PATH}"\n' "${lib.makeBinPath [ pkgs.bitwarden-cli pkgs.which ]}"
        printf 'real_aac="%s/bin/.aac-wrapped"\n' "$out"
        printf 'relay_url="''${AAC_PROXY_URL:-%s}"\n' "${defaultProxyUrl}"
        cat <<'EOF'

if [ "$#" -eq 0 ] || [ "$relay_url" = "default" ]; then
  exec -a "$0" "$real_aac" "$@"
fi

has_proxy_url=0
skip_inject=0
skip_next=0
subcmd=""

for arg in "$@"; do
  if [ "$skip_next" -eq 1 ]; then
    skip_next=0
    continue
  fi

  case "$arg" in
    --)
      break
      ;;
    --proxy-url)
      has_proxy_url=1
      skip_next=1
      ;;
    --proxy-url=*)
      has_proxy_url=1
      ;;
    -h|--help|-V|--version|-[!-]*[hV]*)
      skip_inject=1
      break
      ;;
    --token|--session|--domain|--id|--output|--timeout|--provider|--env|--client-type)
      skip_next=1
      ;;
    -*)
      ;;
    *)
      if [ -z "$subcmd" ]; then
        subcmd="$arg"
        case "$subcmd" in
          help|connections)
            skip_inject=1
            break
            ;;
        esac
      elif [ "$subcmd" = "run" ]; then
        # First positional argument after `aac run` is `<COMMAND>`;
        # everything from here on belongs to the child command.
        break
      fi
      ;;
  esac
done

if [ "$has_proxy_url" -eq 0 ] && [ "$skip_inject" -eq 0 ]; then
  exec -a "$0" "$real_aac" --proxy-url "$relay_url" "$@"
fi

exec -a "$0" "$real_aac" "$@"
EOF
      } > "$out/bin/aac"
      chmod 0755 "$out/bin/aac"
      install -Dm644 "${agentAccessSkill}" "$out/share/bitwarden-agent-access/skills/agent-access/SKILL.md"

      runHook postInstall
    '';

    doInstallCheck = true;
    installCheckPhase = ''
      runHook preInstallCheck

      "${pkgs.runtimeShell}" -n "$out/bin/aac"
      got_version=$("$out/bin/aac" --version)
      echo "$got_version"
      case "$got_version" in
        *"${version}"*) ;;
        *)
          echo "aac version mismatch: got '$got_version', want '${version}'" >&2
          exit 1
          ;;
      esac
      grep -Fq "${pkgs.bitwarden-cli}/bin" "$out/bin/aac"
      grep -Fq "${pkgs.which}/bin" "$out/bin/aac"
      grep -Fq "${defaultProxyUrl}" "$out/bin/aac"
      test -s "$out/share/bitwarden-agent-access/skills/agent-access/SKILL.md"

      runHook postInstallCheck
    '';

    meta = {
      description = "Bitwarden Agent Access CLI (aac) for scoped credential delivery to AI agents";
      homepage = "https://github.com/bitwarden/agent-access";
      license = lib.licenses.asl20;
      mainProgram = "aac";
      platforms = [
        "x86_64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];
      sourceProvenance = with lib.sourceTypes; [ binaryNativeCode ];
    };
  };

  # Same global agent skill roots as orca.nix, gwscli.nix, and rex.nix:
  #   - .agents/skills: shared root (Codex, OMP, Kimi, etc.)
  #   - .claude/skills: Claude Code
  #   - .gemini/config/skills: Antigravity (`agy`) and Orca native Antigravity chat
  #   - .cursor/skills: Cursor, gated on isCursorHost (tests/agent-clis.sh)
  skillDirs = [
    ".agents/skills"
    ".claude/skills"
    ".gemini/config/skills"
  ] ++ lib.optional isCursorHost ".cursor/skills";
in
{
  home.packages = [
    bitwarden-agent-access
    pkgs.bitwarden-cli
  ];

  home.file = lib.listToAttrs (map (dir: {
    name = "${dir}/agent-access";
    value.source = "${bitwarden-agent-access}/share/bitwarden-agent-access/skills/agent-access";
  }) skillDirs);
}
