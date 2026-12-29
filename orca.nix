{ config, lib, pkgs, machine, patchedNodejs_24, dotfiles-private, isCursorHost, ... }:

let
  isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
  isServeHost = !isDarwin && (machine.orca-serve or false);
  isDesktop = machine.gui or true;
  isDesktopServeHost = isDesktop && isServeHost;
  hasOrca = !isDarwin && (isDesktop || isServeHost);

  # The address Orca advertises to pairing clients, per serve host, from
  # dotfiles-private (endpoints.nix: serveHosts.<hostname>). The address is
  # topology this public repo does not carry, imported here directly because a
  # home-manager module gets no `private.*` from home.nix's let (the same trade
  # flake.nix's darwin config makes for wifAudience). orcad itself binds
  # 0.0.0.0, so reachable networks can already attempt pairing, which needs the
  # pairing code and issues revocable grants.
  serveHosts = (import "${dotfiles-private}/endpoints.nix").serveHosts;
  pairingAddress =
    if isServeHost then
      serveHosts.${machine.hostname}
        or (throw "orca.nix: missing endpoints.serveHosts.${machine.hostname} in dotfiles-private")
    else
      null;

  # Orca (onorca.dev) — packaged via `orcaOverlay` in flake.nix (./nix/orca.nix)
  # as `pkgs.orca-ide`, keeping nixpkgs' GNOME screen reader `pkgs.orca`
  # untouched. Overridden here to inject `patchedNodejs_24` (CVE-2026-111497),
  # `pkgs.asar` (bound to that node in home.nix), and declarative `orcaSettings`.
  # A bump also regenerates nix/orca-{claude,cursor}-hooks.json (recipe in
  # nix/orca-agent-hooks-gen.ts); tests/orca-agent-hooks.sh holds it to this.
  #
  # Declarative Orca profile settings enforced on profile load
  # (nix/orca-menu-accelerators.js). Applied inside loadInternal right after
  # Orca's own migrations (including carryChatUiChoices), setting
  # loadNeedsSave only when a value changes so Orca persists it through its
  # own SQLite authority -- avoiding races or revision conflicts with a
  # running desktop Orca or headless orca-serve, and covering existing
  # profiles, headless hosts with no desktop Settings UI, and fresh profiles
  # alike.
  #
  # - artifactsEnabled / artifactSharingEnabled / showArtifactsButton: enable
  #   Orca artifact publishing (`orca artifacts`, Settings -> Artifacts) and
  #   show the Artifacts shortcut in the sidebar.
  # - agentDefaultSurface / agentDefaultSurfaceChosen: launch agents in native
  #   chat mode by default (Settings -> Agents -> "Open agents as: Chat");
  #   explicit per-agent overrides in nativeChatProviders are left alone.
  orcaSettings = {
    artifactsEnabled = true;
    artifactSharingEnabled = true;
    showArtifactsButton = true;
    agentDefaultSurface = "chat";
    agentDefaultSurfaceChosen = true;
  };
  orcaPkgSet = pkgs.orca-ide.override {
    nodejs = patchedNodejs_24;
    asar = pkgs.asar;
    inherit orcaSettings;
  };
  orca = orcaPkgSet.package;
  appimageContents = orcaPkgSet.appimageContents;

  # nixGL wrap: without it GBM/DRI resolve via the NixOS-only
  # /run/opengl-driver path and fall back to software rendering — the
  # same reason parsec gets it.
  orcaGui = config.lib.nixGL.wrap orca;

  # The CLI, as `orca-ide` (what the skills run outside an Orca terminal on
  # Linux) and `orca`. Plain node exec via `patchedNodejs_24` with
  # ORCA_APP_EXECUTABLE pointing at the nixGL-wrapped GUI.
  # tests/orca-cli-skills.sh.
  orcaCli = orcaPkgSet.mkCli {
    appExecutable = "${orcaGui}/bin/orca-ide-app";
  };

  # Expose only bin/Xvfb into home.packages on desktop serve hosts (utsuho) so
  # it never collides with xwayland's lib/xorg/protocol.txt in
  # home-manager-path's buildEnv (Hyprland already pulls in xwayland). Keeps
  # Xvfb on PATH for manual `orca-ide serve` runs (e.g. pairing), while
  # orcaServeBin also prepends `${pkgs.xvfb}/bin` explicitly.
  xvfbBin = pkgs.runCommand "xvfb-bin-${pkgs.xvfb.version}" {
    pname = "xvfb";
    version = pkgs.xvfb.version;
    meta.mainProgram = "Xvfb";
  } ''
    mkdir -p $out/bin
    ln -s ${pkgs.xvfb}/bin/Xvfb $out/bin/Xvfb
  '';

  # On desktop serve hosts (utsuho), Xvfb comes from Nix (`pkgs.xvfb`) rather
  # than a host pacman package so `hms` alone deploys it without requiring root
  # `system/deploy`. Prepending `${pkgs.xvfb}/bin` to PATH inside a plain `exec`
  # wrapper guarantees `orca-ide serve` finds `Xvfb` immediately even before
  # `environment.d` is reloaded, while keeping signals and PID ownership
  # identical (`KillMode=process`) and leaving headless `fujiwara` byte-identical.
  # Appending `${pkgs.glib.bin}/bin` guarantees `gdbus` is on PATH for Orca's
  # Linux secret-service probe without shadowing host or profile binaries.
  orcaServeBin =
    if isDesktopServeHost then
      pkgs.writeShellScript "orca-ide-serve" ''
        export PATH="${pkgs.xvfb}/bin:$PATH:${pkgs.glib.bin}/bin"
        exec ${lib.getExe orcaCli} "$@"
      ''
    else
      lib.getExe orcaCli;

  # Polling body for `orcaServeWaitKeyring`, executed directly via `exec timeout
  # -k 1s 6s` so `timeout` itself IS the `ExecStartPre` PID under
  # `KillMode=process`:
  #   - When systemd sends SIGTERM only to the `ExecStartPre` PID, GNU
  #     coreutils `timeout` forwards SIGTERM to its whole child process group
  #     (and reaps it before exiting), leaving zero orphaned `poll`/`gdbus`
  #     descendants.
  #   - Inner `timeout --foreground -k 1s 2s` stays in the same process group
  #     so both the 6s deadline and external SIGTERM terminate any stalled
  #     `gdbus` child immediately.
  #   - Polls `NameHasOwner org.freedesktop.secrets` passively first (no
  #     competing D-Bus activation while `gnome-keyring.service` runs TPM2
  #     unseal), then checks `/org/freedesktop/secrets/aliases/default`
  #     `org.freedesktop.Secret.Collection` `Locked` and exits 0 ONLY on
  #     `(<false>,)`.
  orcaServeWaitKeyringPoll = pkgs.writeShellScript "orca-serve-wait-keyring-poll" ''
    set -eu
    last_logged=""
    log_once() {
      if [ "$1" != "$last_logged" ]; then
        echo "orca-serve-wait-keyring: $1" >&2
        last_logged="$1"
      fi
    }

    while :; do
      owned="$(${pkgs.coreutils}/bin/timeout --foreground -k 1s 2s \
        ${pkgs.glib.bin}/bin/gdbus call --session --timeout 1 \
          --dest org.freedesktop.DBus \
          --object-path /org/freedesktop/DBus \
          --method org.freedesktop.DBus.NameHasOwner \
          org.freedesktop.secrets 2>/dev/null || true)"
      case "$owned" in
        *true*)
          locked="$(${pkgs.coreutils}/bin/timeout --foreground -k 1s 2s \
            ${pkgs.glib.bin}/bin/gdbus call --session --timeout 1 \
              --dest org.freedesktop.secrets \
              --object-path /org/freedesktop/secrets/aliases/default \
              --method org.freedesktop.DBus.Properties.Get \
              org.freedesktop.Secret.Collection \
              Locked 2>/dev/null || true)"
          case "$locked" in
            "(<false>,)") exit 0 ;;
            "(<true>,)") log_once "default Secret Service collection is locked" ;;
            "") log_once "default Secret Service collection probe failed or timed out" ;;
            *) log_once "unexpected Locked property response: $locked" ;;
          esac
          ;;
        "")
          log_once "D-Bus session bus probe failed or timed out"
          ;;
        *)
          log_once "waiting for org.freedesktop.secrets owner"
          ;;
      esac
      ${pkgs.coreutils}/bin/sleep 0.2
    done
  '';

  # On desktop serve hosts running `gnome-keyring-tpm` (utsuho), `orca-serve`
  # starts at `default.target` before Hyprland (`graphical-session-pre.target`).
  # Orca's Linux serve startup probes `org.freedesktop.secrets` via `gdbus` with
  # a 1-second timeout and selects `--password-store=gnome-libsecret` only when
  # the default collection is already unlocked (`Locked == (<false>,)`).
  #
  # Fails fast (exit 1) when `DBUS_SESSION_BUS_ADDRESS` is unset, then `exec`s
  # `timeout -k 1s 6s` directly so `timeout` itself is the `ExecStartPre` PID
  # (preserving clean cancellation under `KillMode=process`). On deadline
  # expiry `timeout` exits 124 (or 137 after `-k 1s`; never 3, which
  # `RestartPreventExitStatus=3` leaves stopped), so systemd's
  # `Restart=on-failure` (`RestartSec=10`) retries cleanly instead of launching
  # Orca against a locked keyring.
  orcaServeWaitKeyring = pkgs.writeShellScript "orca-serve-wait-keyring" ''
    set -eu
    if [ -z "''${DBUS_SESSION_BUS_ADDRESS:-}" ]; then
      echo "orca-serve-wait-keyring: DBUS_SESSION_BUS_ADDRESS is unset" >&2
      exit 1
    fi
    exec ${pkgs.coreutils}/bin/timeout -k 1s 6s ${orcaServeWaitKeyringPoll}
  '';

  # Orca's agent skills, pinned alongside the release spec in flake.nix.
  # Installed on every Orca host (hasOrca: desktop Linux and headless
  # orca-serve hosts) into the same global roots Orca's own `orca skills
  # install` targets. Each entry is a read-only store symlink.
  orcaSkillsSrc = orcaPkgSet.skillsSrc;
  orcaSkills = [
    "orca-cli" "orchestration" "orca-computer-use" "orca-per-workspace-env"
    "orca-linear" "linear-tickets"
  ];
  orcaSkillDirs = [
    ".agents/skills"
    ".claude/skills"
    ".gemini/config/skills"
  ] ++ lib.optional isCursorHost ".cursor/skills";

  # Mac-style shortcuts, the same Super-for-Cmd scheme as gtk's mac-bindings
  # and ghostty's super+c/v in home.nix: Orca's own macOS defaults, with Cmd
  # spelled out, which Orca binds to Super (event.metaKey) on Linux. The point
  # is that Ctrl and Meta stay the terminal's -- emacs keys reach the shell --
  # so no Ctrl- or Alt-only chord is left: not the Mac table's own
  # (Ctrl+1..9 tab select, Alt+Z word wrap, Ctrl+PageUp/Down), not a Linux
  # default. Only Ctrl+Tab stays, which the terminal receives as a bare Tab,
  # and the few orcaPinned below puts back on purpose.
  #
  # Generated from the app's own keybinding definitions at build time
  # (nix/orca-mac-keybindings.js), so a version bump picks up new actions.
  # Chords Hyprland binds would be dead keys, so those actions are unbound --
  # on shiori 19 of them, Super+F (find) and Super+P (go to file) among them,
  # plus Super+B/N/E, the digits, and their Shift forms. orcaPinned below
  # rebinds the ones worth having elsewhere. The build log lists every one.
  #
  # A running Orca reads the file once; after a switch, restart it (or run its
  # keybindings reload) for the new table to apply. Resetting a generated
  # shortcut in Orca's settings re-applies the Mac chord at the next switch:
  # Orca stores a reset, and a pick of its own Linux default, as the same
  # deletion, so neither sticks -- set some other chord, or unbind, instead.
  #
  # Find goes on Ctrl+S, emacs' isearch, everywhere but the terminal; there
  # C-s is the shell's own search, so terminal search is left unbound.
  #
  # Previous/next worktree, in list order, on Alt+Up/Down: the Mac chord,
  # Super+Shift+Up/Down, is Hyprland's. Orca catches it before any widget, so
  # this takes M-<up>/<down> from the terminal and the editor's move-line too,
  # deliberately.
  orcaPinned = {
    "editor.find" = [ "Ctrl+S" ];
    "browser.find" = [ "Ctrl+S" ];
    "chat.find" = [ "Ctrl+S" ];
    "settings.search" = [ "Ctrl+S" ];
    "worktree.navigateUp" = [ "Alt+ArrowUp" ];
    "worktree.navigateDown" = [ "Alt+ArrowDown" ];
  };
  hyprlandChords = let s = config.wayland.windowManager.hyprland.settings; in
    lib.concatMap
      (k: map (b: if builtins.isAttrs b && b ? _args then builtins.head b._args else b) s.${k})
      # bind, bindl, binde, ...: the lists. `binds` is a config section, a set.
      (builtins.filter (k: lib.hasPrefix "bind" k && builtins.isList s.${k}) (builtins.attrNames s));
  macKeybindings = pkgs.runCommand "orca-mac-keybindings" {
    nativeBuildInputs = [ patchedNodejs_24 pkgs.esbuild pkgs.makeWrapper pkgs.jq ];
  } ''
    # 1.4.284's afterPack (`prunePackagedUnusedSharedFiles`) deletes ~3,285
    # unused out/shared/*.js files from app.asar.unpacked (leaving dangling
    # header entries that break `asar extract`), including keybindings/
    # {effective,formatting}.js. Copy the surviving unpacked keybindings +
    # catalog trees directly, compile those two modules from the exact
    # sourceCommit tree (orcaSkillsSrc), and drop in nix/orca-keybindings-facade.js.
    mkdir -p $out/share $out/bin $out/lib/shared/agent-launch
    cp -r ${appimageContents}/resources/app.asar.unpacked/out/shared/keybindings $out/lib/shared/
    chmod -R u+w $out/lib/shared/keybindings
    esbuild \
      ${orcaSkillsSrc}/src/shared/keybindings/effective.ts \
      ${orcaSkillsSrc}/src/shared/keybindings/formatting.ts \
      --format=cjs --platform=node --outdir=$out/lib/shared/keybindings
    cp ${./nix/orca-keybindings-facade.js} $out/lib/shared/keybindings.js
    cp -r ${appimageContents}/resources/app.asar.unpacked/out/shared/agent-launch/catalog $out/lib/shared/agent-launch/
    node ${./nix/orca-mac-keybindings.js} $out/lib/shared \
      ${pkgs.writeText "hyprland-chords.json" (builtins.toJSON hyprlandChords)} \
      ${pkgs.writeText "orca-pinned.json" (builtins.toJSON orcaPinned)} \
      > $out/share/orca-mac-keybindings.json
    makeWrapper ${patchedNodejs_24}/bin/node $out/bin/orca-mac-keybindings \
      --add-flags "${./nix/orca-mac-keybindings-merge.js} $out/lib/shared $out/share/orca-mac-keybindings.json"
    # One real merge, so an Orca bump that moves an import or an export the
    # merge uses fails here, not as a warning at every activation. The seed
    # is a string (comma-list) value, so the shorthand parser runs too; it
    # sits on a New-agent-tab action, unbound on every platform, so the
    # table never claims it whatever Hyprland binds. The check is that every
    # generated entry landed as generated, and the seed survived.
    mkdir -p $TMPDIR/home/.orca
    echo '{"version":1,"keybindings":{},"platforms":{"linux":{"tab.newAgent.claude":"Alt+F12, Alt+Shift+F12"}}}' \
      > $TMPDIR/home/.orca/keybindings.json
    HOME=$TMPDIR/home $out/bin/orca-mac-keybindings 2> merge.err
    if [ -s merge.err ] \
       || ! jq -e --slurpfile o $out/share/orca-mac-keybindings.json '
            .platforms.linux as $l
            | ($o[0] | to_entries | all(.value == $l[.key]))
              and $l["tab.newAgent.claude"] == "Alt+F12, Alt+Shift+F12"' \
            $TMPDIR/home/.orca/keybindings.json >/dev/null \
       || [ ! -s $TMPDIR/home/.orca/keybindings.nix-owned.json ]; then
      cat merge.err >&2; echo "orca: build-time merge did not apply the table" >&2; exit 1
    fi
  '';
  # ~/.orca/keybindings.json is Orca's read-write state: its settings UI saves
  # into the same platforms.linux section, by atomic rename, so a home.file
  # symlink would be replaced on the first edit. So the generated keys are
  # merged into whatever Orca last wrote, owning only what the last merge
  # wrote (a sidecar records it), and a UI edit outranks them -- the rules
  # are at the top of nix/orca-mac-keybindings-merge.js.
  # tests/orca-mac-keybindings.sh.
in
{
  # The desktop app is GUI-host only. A serve host (machine.orca-serve) gets
  # the CLI alone: the runtime `serve` launches is the same nix-built Electron
  # via ORCA_APP_EXECUTABLE, but nothing here starts a desktop session —
  # serve runs it under its own Xvfb with no DISPLAY.
  #
  # Linux Computer Use (`orca-ide computer`, computer-use-linux/runtime.py)
  # bundles its PyGObject + GI typelib runtime inside `orca` via
  # ORCA_COMPUTER_DESKTOP_SCRIPT_PROVIDER_PATH, and shells out to
  # session-specific CLI tools on PATH:
  #   - Desktop Wayland (Hyprland): `grim` for window screenshots (`hyprshot`
  #     only references it by store path, same as `wl-clipboard` in home.nix,
  #     which already supplies `wl-copy`/`wl-paste`).
  #   - Headless serve (Xvfb X11): `xdotool` (hotkeys, modified clicks,
  #     synthetic Unicode typing, X11 window search/focus) and `xclip`
  #     (`pasteText`, since `wl-clipboard` is Wayland-only).
  home.packages =
    lib.optionals (!isDarwin && isDesktop) [ orcaGui pkgs.grim ]
    ++ lib.optionals isServeHost [ pkgs.xdotool pkgs.xclip ]
    ++ lib.optionals isDesktopServeHost [ xvfbBin ]
    ++ lib.optionals hasOrca [ orcaCli ];

  home.file = lib.mkIf hasOrca (
    (lib.listToAttrs (lib.concatMap (dir:
      map (name: {
        name = "${dir}/${name}";
        value.source = "${orcaSkillsSrc}/skills/${name}";
      }) orcaSkills
    ) orcaSkillDirs))
    // {
      # User-session AT-SPI bus activation (same XDG_DATA_HOME pattern as
      # gcr_3's prompters in home.nix), so Computer Use needs no host
      # `at-spi2-core` pacman package even on a minimal headless box.
      ".local/share/dbus-1/services/org.a11y.Bus.service".source =
        "${pkgs.at-spi2-core}/share/dbus-1/services/org.a11y.Bus.service";
    }
  );

  home.activation.orcaMacKeybindings = lib.mkIf (!isDarwin && isDesktop)
    (lib.hm.dag.entryAfter [ "writeBoundary" ] ''
      $DRY_RUN_CMD ${macKeybindings}/bin/orca-mac-keybindings
    '');

  # Companion user unit for `org.a11y.Bus.service` above (D-Bus activation asks
  # systemd for `at-spi-dbus-bus.service`). `keep-old` leaves an active bus
  # alone across switches so live GTK/Electron clients do not lose their bus.
  systemd.user.services.at-spi-dbus-bus = lib.mkIf hasOrca {
    Unit = {
      Description = "Accessibility services bus";
      PartOf = [ "graphical-session.target" ];
      X-SwitchMethod = "keep-old";
    };
    Service = {
      Type = "dbus";
      BusName = "org.a11y.Bus";
      ExecStart = "${pkgs.at-spi2-core}/libexec/at-spi-bus-launcher";
      Slice = "session.slice";
      TimeoutStopSec = 5;
    };
  };

  # The headless serve host's unit. The flags mirror `orca serve service
  # install`'s own unit (`--supervise --no-pairing`, Restart=on-failure): the
  # supervisor restarts with growing delays, and pairing is off in the service
  # because the pairing URL only prints to stdout — pair from a terminal run
  # (stop the service first; it owns the port). KillMode=process, not mixed:
  # orcad slots its terminal daemon out of the unit's cgroup, and systemd's
  # mixed kill would tear down those PTYs on every stop; orca-ide's plain exec
  # forwards signals, and the supervisor exits 3 when another process owns the
  # profile, which RestartPreventExitStatus=3 leaves stopped.
  systemd.user.services.orca-serve = lib.mkIf isServeHost {
    Unit = {
      Description = "Orca headless serve runtime (orca serve --supervise)";
      # network-online is not needed for the listener, but pairing checks
      # reachability at start and restarts read better ordered after it.
      # Desktop serve hosts (utsuho) also pull in gnome-keyring.service so the
      # TPM-unlocked keyring owns org.freedesktop.secrets before Orca probes it.
      After = [ "network-online.target" ] ++ lib.optional isDesktopServeHost "gnome-keyring.service";
      Wants = [ "network-online.target" ] ++ lib.optional isDesktopServeHost "gnome-keyring.service";
      # Leave a running orca-serve untouched across switches: sd-switch's
      # default stop-start stops the unit before daemon-reload and before
      # updating current-home, which kills Electron and evicts active agent
      # sessions. When hms itself runs inside an Orca session, sd-switch dies
      # mid-stop, leaving orca-serve down and current-home stuck on the old
      # generation so every subsequent hms repeats the stop. Fresh installs
      # (or a stopped unit) still start via WantedBy=default.target; restart
      # manually (`systemctl --user restart orca-serve`) when ready to pick
      # up a new Orca build.
      X-SwitchMethod = "keep-old";
    };
    Service = {
      Type = "simple";
      ExecStart = "${orcaServeBin} serve --port 6768 --pairing-address ${pairingAddress} --supervise --no-pairing";
      # Self-hosted relay director and push gateway (ko.ag) replace Orca's
      # default onorca.dev endpoints for headless serve; pairing invites carry
      # directorUrl to connecting clients automatically.
      Environment = [
        "LIBGL_ALWAYS_SOFTWARE=1"
        "ORCA_RELAY_URL=https://orca-relay.ko.ag"
        "ORCA_PUSH_GATEWAY_URL=https://orca-push.ko.ag"
      ];
      KillMode = "process";
      Restart = "on-failure";
      RestartSec = 10;
      RestartPreventExitStatus = 3;
    } // lib.optionalAttrs isDesktopServeHost {
      # Hyprland imports DISPLAY (XWayland) and Wayland session vars into
      # `systemd --user`, and env.nix exports Wayland toolkit vars into
      # `systemd.user.sessionVariables`. Clear them here so Orca always spawns
      # its own Xvfb instead of attaching to an ephemeral XWayland display.
      UnsetEnvironment = [
        "DISPLAY"
        "WAYLAND_DISPLAY"
        "WAYLAND_SOCKET"
        "HYPRLAND_INSTANCE_SIGNATURE"
        "XDG_CURRENT_DESKTOP"
        "XDG_SESSION_TYPE"
        "QT_QPA_PLATFORM"
        "QT_WAYLAND_DISABLE_WINDOWDECORATION"
        "MOZ_ENABLE_WAYLAND"
        "GDK_BACKEND"
      ];
      TimeoutStartSec = 20;
      ExecStartPre = "${orcaServeWaitKeyring}";
    };
    Install.WantedBy = [ "default.target" ];
  };
}
