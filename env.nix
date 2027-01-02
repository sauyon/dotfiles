{
  pkgs,
  lib,
  home,
  xdg,
  config,
  # Passed in from home.nix rather than re-derived from `machine`, so the
  # `machine.gui or true` default is defined in exactly one place.
  isDesktop,
  ...
}:
rec {
  # Unclutter home directory
  LESSHISTFILE = "${xdg.dataHome}/less/history";
  CARGO_HOME = "${xdg.dataHome}/cargo";
  RUSTUP_HOME = "${xdg.dataHome}/rustup";
  ASPELL_CONF = "per-conf ${xdg.configHome}/aspell/aspell.conf; personal ${xdg.configHome}/aspell/en.personal; repl ${xdg.configHome}/aspell/en.prepl";
  ZSH_CACHE_DIR = "${xdg.cacheHome}/zsh";
  # Gas City (nix/gascity.nix, gascityHosts): registry, supervisor config and logs,
  # ~/.gc by default. Upstream also moves the socket/lock under any GC_HOME off
  # that default; GC_RUNTIME_DIR (patches/gascity-runtime-dir.patch) keeps them
  # in the runtime dir. The supervisor unit name still gets a hashed suffix.
  GC_HOME = "${xdg.stateHome}/gc";
  GC_RUNTIME_DIR = "$XDG_RUNTIME_DIR/gc";
  # gc sends usage metrics by default; these hosts do work. Compiled off by
  # patches/gascity-no-usage-metrics.patch; this is the second layer.
  GC_DISABLE_USAGE_METRICS = "1";

  GOPATH = "${home}/devel/go";
  # Keep Go compiler/linker build scratch off RAM-backed /tmp tmpfs while
  # leaving TMPDIR untouched so Unix domain sockets stay within the 108-byte
  # sun_path limit. home.activation.ensureGoTmpDir creates this directory.
  GOTMPDIR = "${xdg.cacheHome}/go-tmp";

  # Prepend the home-manager profile bin so it lands in environment.d too. Login
  # shells get it from hm-session-vars.sh, but the systemd user manager (and thus
  # services like walker that spawn `zen-beta` by name) only sees this PATH; its
  # PAM-inherited $PATH is just /usr/local/bin:/usr/bin.
  PATH = "${home}/.nix-profile/bin:$PATH:/snap/bin:$GOPATH/bin:${xdg.dataHome}/cargo/bin:${home}/.local/bin:${home}/.krew/bin";

  GRAVEYARD = "$XDG_RUNTIME_DIR/trash";

  PAGER = "${pkgs.bat}/bin/bat --paging=always --color=always --decorations=never --";
  BAT_PAGER = "${pkgs.less}/bin/less";
  LESS = "-RFx4";

  # gpg for ssh
  GPG_TTY = "$(tty)";

  TG_PROVIDER_CACHE = "1";

  # cursor-agent otherwise dumps verbose debug logs to
  # $TMPDIR/cursor-agent-logs-<uid>; $TMPDIR is /tmp (tmpfs, i.e. RAM). These
  # grow unbounded (observed 11G) and get paged to swap. Disable them.
  CURSOR_AGENT_DISABLE_DEBUG_LOG = "1";

  # `coder config-ssh` (run by IDE integrations / `coder` tooling) rewrites its
  # target SSH config in place, dereferencing and clobbering the read-only store
  # symlink home-manager puts at ~/.ssh/config. Redirect those writes to a
  # throwaway file nothing Includes; the nix-managed *.coder blocks in home.nix's
  # programs.ssh.settings are the real source of truth.
  CODER_SSH_CONFIG_FILE = "${xdg.configHome}/coderv2/ssh-config";
}
// lib.optionalAttrs (!pkgs.stdenv.hostPlatform.isDarwin) {
  SSH_AGENT_PID = "";
  # ssh-tpm-agent is the primary SSH agent (programs.ssh-tpm-agent.enable in
  # home.nix); gpg-agent has SSH support explicitly disabled there. ssh-tpm-agent
  # falls back to gpg's S.gpg-agent.ssh for non-TPM keys via its --fallback arg.
  SSH_AUTH_SOCK = "$XDG_RUNTIME_DIR/ssh-tpm-agent.sock";

  # Nix-built ncurses doesn't search distro paths by default, and home-manager's
  # generic-linux only wires TERMINFO_DIRS for systemd units, not interactive
  # shells. Set it here so Nix-built tools (less, etc.) find both Nix-installed
  # terminfo (e.g. ghostty) and the distro's.
  TERMINFO_DIRS = "${home}/.nix-profile/share/terminfo:/usr/share/terminfo";
}
// lib.optionalAttrs (!pkgs.stdenv.hostPlatform.isDarwin && isDesktop) {
  # Wayland / Linux desktop toolkit settings. Scoped to desktop Linux so
  # headless hosts (e.g. fujiwara running orca-serve under Xvfb :99) do not
  # propagate QT_QPA_PLATFORM=wayland into systemd.user.sessionVariables and
  # force Qt/GUI clients off Xvfb.
  "_JAVA_AWT_WM_NONREPARENTING" = "1";
  QT_QPA_PLATFORM = "wayland";
  QT_WAYLAND_DISABLE_WINDOWDECORATION = "1";
  MOZ_ENABLE_WAYLAND = "1";
  # Load-bearing for no app right now: its one consumer was thunderbird (removed
  # 2026-10-23; 158.0 was missing from cache.nixos.org), the only gecko app here
  # that did not set the var itself. Kept because the zen notes in home.nix
  # assume it in scope, and any future gecko app inherits it session-wide.
  # What the var does is opt gecko out of dedicated
  # (profile-per-install) mode — it does NOT select ~/.thunderbird over an XDG
  # path, which is a separate legacy-home branch — and nixpkgs' thunderbird
  # wrapper is the one gecko wrapper here that does not set it itself (grep its
  # launcher: 0 hits, against 1 in zen's). Without it thunderbird can mint an
  # [Install<HASH>] section and ignore home-manager's Default=1 profile. Zen is
  # indifferent: its wrapper sets the var regardless, and its profile directory
  # is decided by MOZ_LEGACY_HOME or an existing ~/.zen instead (the measured
  # table is on programs.zen-browser in home.nix). No Arch-packaged gecko app
  # exists on these hosts to care either way.
  MOZ_LEGACY_PROFILES = "1";

  # Desktop-only: programs.zen-browser.enable is isDesktop-gated, so on a
  # headless host this would name a binary that isn't installed. Leave BROWSER
  # unset there and let each tool fall back to its own default rather than fail
  # with a bare command-not-found.
  #
  # zen-beta, not zen: the flake names package, wrapper and desktop entry after
  # its variant, and `homeModules.default` is the beta one (it tracks upstream's
  # `<ver>b` release tags), so `zen-beta` is the binary that exists. Set here
  # rather than via the module's setAsDefaultBrowser, which writes this same
  # option without mkDefault and would collide.
  BROWSER = "zen-beta";

  # GTK's file-chooser sidebar (and Nautilus, and anything else built on GIO)
  # enumerates drives through GVolumeMonitor. The only implementation that
  # knows about *unmounted* removable devices is gvfs's udisks2 monitor;
  # without it GIO falls back to GUnixVolumeMonitor, which reads just fstab and
  # /proc/mounts, so a USB stick that is plugged in but not yet mounted never
  # appears and there is nothing to click to mount it. wrapGAppsHook wraps this
  # var with `--prefix`, so each app's own dconf entry still lands ahead of
  # this one rather than being clobbered by it. Needs pkgs.gvfs on PATH too --
  # see the comment on it in home.nix for why a bare store path is not enough.
  GIO_EXTRA_MODULES = "${pkgs.gvfs}/lib/gio/modules";
}
