{ lib, pkgs, rex, system, hostNssDir, isCursorHost, ... }:

# Rex — persistent terminal multiplexer by Superlogical.
#
# Installed from the official prebuilt flake (`inputs.rex` in flake.nix, stable
# channel) via `rex.homeManagerModules.default`:
#   - `programs.rex` installs `rex` + `rex-open`, writes the `xterm-rex` / `rex`
#     terminfo entries under ~/.terminfo, and adds Rex's SSH guard to
#     ~/.ssh/config on Linux (where programs.ssh is enabled).
#   - `services.rex` runs the personal Rex server as a systemd user service on
#     Linux (on macOS, the Rex app runs the server).
#
# On Linux, `rex` is built with cgo and calls glibc getpwuid_r/getpwnam_r. Under
# Nix's glibc, systemd-homed accounts (not in /etc/passwd) fail to resolve
# without the host's libnss_systemd.so.2. We wrap `bin/rex` with `hostNssDir`
# using `--inherit-argv0` and keep `bin/rex-open` as a symlink to `rex` so that
# `rex-open` preserves argv[0] (the generic `withHostNss` helper wraps every
# symlink directly against the unwrapped target without `--inherit-argv0`, which
# would break `rex-open`). On Darwin, the signed Mach-O binary is left untouched
# so its Apple Silicon signature remains valid.
let
  isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
  rawRex = rex.packages.${system}.rex;

  rexPkg =
    if isDarwin then
      rawRex
    else
      pkgs.symlinkJoin {
        name = "${rawRex.name}-host-nss";
        paths = [ rawRex ];
        passthru = {
          inherit (rawRex) version;
        };
        meta = (rawRex.meta or { }) // {
          outputsToInstall = [ "out" ];
        };
        nativeBuildInputs = [ pkgs.makeBinaryWrapper ];
        postBuild = ''
          rm "$out/bin/rex" "$out/bin/rex-open"
          makeWrapper "${rawRex}/bin/rex" "$out/bin/rex" \
            --inherit-argv0 \
            --prefix LD_LIBRARY_PATH : "${hostNssDir}/lib"
          ln -s rex "$out/bin/rex-open"
        '';
      };

  # Extract the Rex agent skill stub and zsh completion at build time from the
  # packaged binary so they stay in lockstep with flake.lock's pinned Rex
  # version without modifying the macOS binary itself.
  rexAssets = pkgs.runCommand "rex-assets-${rawRex.version}" { } ''
    mkdir -p "$TMPDIR/home" "$out/share/rex/skills" "$out/share/zsh/site-functions"
    HOME="$TMPDIR/home" "${rawRex}/bin/rex" skill setup --agent claude >/dev/null
    cp -r "$TMPDIR/home/.claude/skills/rex" "$out/share/rex/skills/rex"
    HOME="$TMPDIR/home" "${rawRex}/bin/rex" completion zsh > "$out/share/zsh/site-functions/_rex"
    test -s "$out/share/rex/skills/rex/SKILL.md"
    test -s "$out/share/zsh/site-functions/_rex"
  '';

  # Same global agent skill roots as orca.nix and gwscli.nix:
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
  programs.rex = {
    enable = true;
    package = rexPkg;
    # home.nix enables programs.ssh only on Linux (!isDarwin); leaving sshGuard
    # true on mari triggers a home-manager evaluation warning.
    sshGuard = !isDarwin;
  };

  services.rex.enable = !isDarwin;

  home.file = lib.listToAttrs (map (dir: {
    name = "${dir}/rex";
    value.source = "${rexAssets}/share/rex/skills/rex";
  }) skillDirs);

  xdg.dataFile."zsh/site-functions/_rex".source =
    "${rexAssets}/share/zsh/site-functions/_rex";
}
