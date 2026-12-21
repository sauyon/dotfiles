{ lib, pkgs, isCursorHost, ... }:

# RTK — Rust Token Killer (`https://github.com/rtk-ai/rtk`), stock nixpkgs.
#
# CLI proxy that filters and compacts verbose test, build, lint, and git
# outputs (`rtk go test`, `rtk cargo test`, `rtk pytest`, `rtk git diff`, ...)
# before they enter an LLM's context window.
#
# Installed on every host rather than gated by host role: the binary is small,
# self-contained, Apache-2.0, and built without a telemetry endpoint in nixpkgs.
#
# We deliberately do NOT install `rtk init -g` PreToolUse rewrite hooks:
# ~/.claude/settings.json is a read-only store symlink here, Claude Code
# already runs TokenEconomizer, and automatic command rewriting risks breaking
# commands that rely on exact raw output or structured JSON. Instead, agents
# opt in explicitly via ~/.claude/CLAUDE.md and the cross-agent `rtk` skill
# below.
let
  # Same global agent skill roots as orca.nix, gwscli.nix, rex.nix, and
  # bitwarden-agent-access.nix:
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
  home.packages = [ pkgs.rtk ];

  # Whenever ~/.claude/settings.json exists without an rtk PreToolUse hook,
  # rtk prints a per-invocation stderr nudge telling the user to run
  # `rtk init -g`. Suppress that warning globally since ~/.claude/settings.json
  # is Nix-managed and opt-in usage is intentional.
  home.sessionVariables.RTK_SUPPRESS_HOOK_WARNING = "1";

  home.file = lib.listToAttrs (map (dir: {
    name = "${dir}/rtk";
    value.source = ./home/skills/rtk;
  }) skillDirs);
}
