{ config, lib, pkgs, machine, patchedNodejs_24, dotfiles-private, isCursorHost, isWorkHost, ... }:

let
  isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
  isServeHost = !isDarwin && (machine.orca-serve or false);
  # The address Orca advertises to pairing clients: the LAN address drovr's
  # serve_host uses on this box (home.nix) — the phone client is not on the
  # tailnet, and the address is topology this public repo does not carry, so
  # it reads from dotfiles-private (endpoints.nix: serveHosts.fujiwara, the
  # same value home.nix's drovr block emits; imported here directly because
  # a home-manager module gets no `private.*` from home.nix's let, the same
  # trade flake.nix's darwin config makes for wifAudience). orcad itself
  # binds 0.0.0.0, so the LAN can already attempt pairing; unlike drovr,
  # pairing needs the code and every grant is revocable, which is the
  # exposure drovr's no-auth note there accepts and this has more defense
  # against. A tailnet-only advertisement is the stricter posture if every
  # client is on the overlay.
  pairingAddress = (import "${dotfiles-private}/endpoints.nix").serveHosts.fujiwara;

  isDesktop = machine.gui or true;
  hasOrca = !isDarwin && (isDesktop || isServeHost);
  hasKolideRelay = hasOrca && isWorkHost;

  # Orca (onorca.dev) — the agent IDE: parallel CLI agents, each in its own
  # worktree. Closed-source Electron app, not in nixpkgs (nixpkgs' `orca` is
  # the GNOME screen reader), so this packages the official Linux AppImage.
  # The electron-updater feed in each GitHub release, latest-linux.yml, is
  # the source of truth for version + sha512 when bumping: the yml's sha512
  # is the AppImage's, checked against
  # the download with `nix hash to-sri --type sha512 <sha512sum>`.
  # https://github.com/stablyai/orca/releases/latest/download/latest-linux.yml
  # A bump also regenerates nix/orca-{claude,cursor}-hooks.json (recipe in
  # nix/orca-agent-hooks-gen.ts); tests/orca-agent-hooks.sh holds it to this.
  pname = "orca";
  version = "1.4.284";
  src = pkgs.fetchurl {
    url = "https://github.com/stablyai/orca/releases/download/v${version}/orca-linux.AppImage";
    hash = "sha512-mh3/bElX0qVESvv1YBcGdi9g4TVSl8PegGLtgzNswCCMdTWPRfCoMIiWnxnycc7QhhVBC1cX6dJ9++5sINFG2A==";
  };

  # The AppImage's own tree, unsandboxed: its ELFs patched to store paths with
  # autoPatchelf and the binary wrapped with makeWrapper, the way nixpkgs
  # packages slack or vscode -- minus wrapGAppsHook3, whose XDG_DATA_DIRS,
  # GIO and pixbuf variables every process Orca spawns would inherit: GTK's
  # GSettings schemas (the file chooser's, when no portal provides one) come
  # from the host's XDG_DATA_DIRS instead, as they do for the host's own apps.
  # A patched binary runs on Arch as well as NixOS.
  # This replaced appimageTools.wrapType2, whose bwrap FHS env everything Orca
  # spawns (its terminals, the agents in them) inherited: no /etc/hostname,
  # `date` in UTC (/etc/localtime points into a /usr the env replaced), fonts
  # dangling, and bwrap between every caller and Electron, forwarding no
  # signals. tests/orca-gui-unsandboxed.sh.
  #
  # Three trees stay byte-identical: what orcad slots are built from, each
  # file sha256-pinned in resources/orcad-template/orcad-template.json and
  # checked when a slot is installed -- patched or stripped, the check fails
  # and Orca downloads stock copies instead. resources/node-runtime's node is
  # the slot's runtime (pinned by the template's .runtime-node);
  # resources/orcad-template holds per-target builds (arm64, musl) that Orca
  # ships to remote hosts; resources/ripgrep is the slots' rg
  # (packagedRipgrep). All run unpatched on a glibc host with an FHS loader,
  # which Arch is. The AppImage's own usr/lib (libnotify, libappindicator,
  # ...) is left out for nixpkgs' copies, below.
  #
  # chrome-sandbox ships without the setuid bit (the store cannot hold one);
  # with unprivileged user namespaces, which Arch has, Chromium uses its
  # namespace sandbox and never needs it.
  orcaRuntimeDeps = with pkgs; [
    libGL systemd libpulseaudio pipewire libva libsecret libnotify wayland
    gtk3
  ];
  # Self-contained Python + GObject Introspection runtime for Orca's Linux
  # Computer Use sidecar (computer-sidecar.js -> computer-use-linux/runtime.py).
  # computer-sidecar.js spawns `python3 <provider_script> <req.json>` and honors
  # ORCA_COMPUTER_DESKTOP_SCRIPT_PROVIDER_PATH. Instead of requiring host pacman
  # packages (`python-gobject`, `gtk3`, `gdk-pixbuf2`, `at-spi2-core`) or
  # putting a Nix python3 on global PATH (which would shadow mise's python),
  # orca-ide-app points that env var at `$out/libexec/orca-computer-use-runtime.py`:
  # a tiny stdlib-only shim that re-execs under computerUsePython, loads the Nix
  # GI typelibs + Atspi override + libXtst.so.6, restores GI_TYPELIB_PATH so no
  # Nix env vars leak to apps spawned by `launch_app`, and runs the stock
  # `resources/computer-use-linux/runtime.py` via runpy.
  computerUsePython = pkgs.python3.withPackages (ps: [ ps.pygobject3 ]);
  computerUseTypelibPath = lib.makeSearchPath "lib/girepository-1.0" (map lib.getLib [
    pkgs.at-spi2-core
    pkgs.gtk3
    pkgs.gdk-pixbuf
    pkgs.glib
    pkgs.pango
    pkgs.harfbuzz
    pkgs.gobject-introspection
  ]);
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
  orcaSettingsJson = pkgs.writeText "orca-settings.json" (builtins.toJSON orcaSettings);
  orca = pkgs.stdenv.mkDerivation {
    inherit pname version;
    src = appimageContents;
    nativeBuildInputs = [ pkgs.autoPatchelfHook pkgs.makeWrapper pkgs.asar ];
    buildInputs = with pkgs; [
      alsa-lib at-spi2-atk cairo cups dbus expat glib gtk3 libdrm libgbm
      libxkbcommon nspr nss pango stdenv.cc.cc.lib systemd
      libx11 libxcomposite libxdamage libxext libxfixes libxrandr libxcb
    ];
    # dlopened, so autoPatchelf cannot see them, and nix's loader has no
    # /usr/lib to fall back on: GL and udev for the GPU process, pulse and
    # pipewire for audio and screen capture, libva for video decode,
    # libsecret for Electron's safeStorage, notify for notifications;
    # wayland-client and gtk3 for
    # resources/bin/orca-wayland-clipboard, which links only libc.
    runtimeDependencies = map lib.getLib orcaRuntimeDeps;
    dontConfigure = true;
    dontBuild = true;
    # Kept off the pinned trees: autoPatchelf by running it by hand below,
    # strip by not running it at all -- it rewrites the pinned node as surely
    # as patchelf. installCheckPhase holds the trees to that.
    dontAutoPatchelf = true;
    dontStrip = true;
    installPhase = ''
      runHook preInstall
      mkdir -p $out/lib/orca $out/share/applications
      cp -r --no-preserve=ownership . $out/lib/orca
      chmod -R u+w $out/lib/orca
      # Super, not Ctrl, as the accelerator key: the app menu's registered
      # accelerators (quit, paste, the cut role, devtools, fullscreen's
      # F11) fired in the main process before the terminal saw the key, and
      # Copy/Select All had none at all off macOS. The repacked app.asar
      # gives every item its Mac chord on Super, registers none, and
      # dispatches them page first (nix/orca-menu-accelerators.js, which
      # fails the build on a bundle that drifted, or that sets a menu any way
      # but the one Menu.setApplicationMenu call its runtime unregistering
      # wraps). tests/orca-menu-accelerators.sh.
      ${patchedNodejs_24}/bin/node ${./nix/orca-menu-accelerators.js} \
        $out/lib/orca/resources/app.asar $out/lib/orca/resources/app.asar.patched \
        ${orcaSettingsJson}
      mv $out/lib/orca/resources/app.asar.patched $out/lib/orca/resources/app.asar
      # AppRun must stay out: Orca's CLI adds --no-sandbox whenever it finds
      # AppRun beside the Electron it launches and `unshare -Ur true` fails
      # (or it runs as root) -- out/cli/runtime/electron-sandbox-switch.js.
      # orcaCli launches bin/orca-ide-app, so this guards the raw
      # lib/orca/orca-ide: what Orca's self-installed CLI and process.execPath
      # launch.
      rm -r $out/lib/orca/{AppRun,.DirIcon,usr,orca-ide.desktop,orca-ide.png}
      install -Dm444 orca-ide.desktop $out/share/applications/orca-ide.desktop
      for size in 16 24 32 48 64 128 256 512; do
        install -Dm444 usr/share/icons/hicolor/''${size}x''${size}/apps/orca-ide.png \
          $out/share/icons/hicolor/''${size}x''${size}/apps/orca-ide.png
      done
      # The AppImage ships its binary as orca-ide, with an AppRun and an
      # orca-ide.desktop that runs AppRun. Upstream's .deb puts the CLI on
      # PATH as `orca-ide` and leaves the GUI off it, and Orca's skills tell
      # agents to run `orca-ide` outside an Orca terminal -- so `orca-ide` is
      # orcaCli below, and the GUI is `orca-ide-app`, which the desktop Exec
      # and meta.mainProgram use.
      substituteInPlace $out/share/applications/orca-ide.desktop \
        --replace-fail 'Exec=AppRun' 'Exec=orca-ide-app'
      runHook postInstall
    '';
    postFixup = ''
      targets=()
      for p in $out/lib/orca/* $out/lib/orca/resources/*; do
        case $p in
          */resources|*/resources/node-runtime|*/resources/orcad-template|*/resources/ripgrep) ;;
          *) targets+=("$p") ;;
        esac
      done
      # 1.4.262 ships @koromix/koffi with a musl_x64/ prebuild beside the
      # glibc one; koffi picks by the running node's loader, and Orca's
      # bundled node-runtime is glibc, so the musl copy is dead weight that
      # autoPatchelf cannot satisfy (libc.musl-x86_64.so.1). Drop it from the
      # tree entirely rather than from just the patch set: nothing on a
      # glibc host can load it.
      rm -rf $out/lib/orca/resources/node_modules/@koromix/koffi-linux-x64/musl_x64
      autoPatchelf -- "''${targets[@]}"
      # runtimeDependencies only reach executables, but Chromium's bundled
      # SwiftShader dlopens libEGL/libGL itself, and a dlopen searches the
      # calling library's RUNPATH. Without this it finds GL only through
      # nixGL's LD_LIBRARY_PATH -- as nixpkgs' electron-bin does. (Electron 45
      # in Orca 1.4.284 statically links ANGLE into orca-ide, so standalone
      # libEGL.so and libGLESv2.so are no longer shipped; orca-ide itself
      # already gets orcaRuntimeDeps via runtimeDependencies.)
      patchelf --add-rpath ${lib.makeLibraryPath orcaRuntimeDeps} \
        $out/lib/orca/libvk_swiftshader.so

      mkdir -p $out/libexec
      cat > $out/libexec/orca-computer-use-runtime.py <<EOF
      #!/usr/bin/env python3
      import os
      import sys

      NIX_PYTHON = "${computerUsePython}/bin/python3"
      if sys.prefix != "${computerUsePython}":
          os.execv(NIX_PYTHON, [NIX_PYTHON, __file__, *sys.argv[1:]])

      import ctypes
      import runpy

      prev_typelib = os.environ.get("GI_TYPELIB_PATH")
      os.environ["GI_TYPELIB_PATH"] = "${computerUseTypelibPath}"

      import gi
      import gi.overrides
      gi.overrides.__path__.append("${pkgs.at-spi2-core}/${pkgs.python3.sitePackages}/gi/overrides")
      gi.require_version("Atspi", "2.0")
      gi.require_version("Gdk", "3.0")
      gi.require_version("GdkPixbuf", "2.0")
      gi.require_version("GdkX11", "3.0")
      from gi.repository import Atspi, Gdk, GdkPixbuf, GdkX11, Gio, GLib  # noqa: F401

      if prev_typelib is None:
          os.environ.pop("GI_TYPELIB_PATH", None)
      else:
          os.environ["GI_TYPELIB_PATH"] = prev_typelib

      ctypes.CDLL("${lib.getLib pkgs.libxtst}/lib/libXtst.so.6", mode=ctypes.RTLD_GLOBAL)

      REAL_RUNTIME = "$out/lib/orca/resources/computer-use-linux/runtime.py"
      sys.argv = [REAL_RUNTIME, *sys.argv[1:]]
      runpy.run_path(REAL_RUNTIME, run_name="__main__")
      EOF
      chmod 755 $out/libexec/orca-computer-use-runtime.py

      # --ozone-platform=wayland: Orca's startup gate picks X11 when neither
      # --ozone-platform nor ELECTRON_OZONE_PLATFORM_HINT says otherwise, and
      # on a Hyprland-only session there is no X server -- a bare launch exits
      # 1 with "needs a usable display server". A flag, not an env var, so a
      # desktop-file launch gets it too -- except in node mode: the CLI's
      # `serve` probes ORCA_APP_EXECUTABLE with ELECTRON_RUN_AS_NODE=1 and a
      # script as argv, and Node rejects the flag ("bad option", exit 9). Nor
      # when the caller names a platform itself (the CLI's serve appends
      # --ozone-platform=x11): `--ozone-platform` or `--ozone-platform=...`
      # before any `--`, the rule of Orca's own hasExplicitOzonePlatform; a
      # -hint does not count. (The flag also counts as explicit to Orca's
      # serve-mode X11 restart, so a hand-run `orca-ide-app --serve` stays on
      # wayland; the CLI's serve passes x11 itself.)
      #
      # --password-store=gnome-libsecret: on Hyprland Chromium cannot tell
      # which keyring the desktop has, so Orca probes the default collection
      # at startup and names libsecret only if it is already unlocked --
      # otherwise basic_text. The account session is sealed with that run's
      # key, so a launch that beat gnome-keyring-tpm's unlock could not read
      # the last run's v11 blob and signed the account out (utsuho,
      # 2026-11-05). Named outright, a still-locked keyring prompts instead.
      # Every host here runs gnome-keyring or pass-secret-service, both
      # libsecret. Same rules as the ozone flag: not in node mode, and not
      # over a caller's own before `--`. Nor in serve mode (`orca-ide
      # serve`, fujiwara's orca-serve unit): headless, nobody answers an
      # unlock prompt, so serve keeps Orca's own probe, which never names a
      # locked store. Serve mode by Orca's own rule: `--serve` anywhere, even
      # past `--`, or a first positional `serve` before it (Orca also skips
      # known flags' values when finding that positional; this does not).
      # Cases: tests/orca-cli-skills.sh.
      #
      # FONTCONFIG_FILE: Orca's Linux terminalFontFamily default is exactly
      # "DejaVu Sans Mono", which the host's fontconfig lacks; see fontsConf.
      #
      # ORCA_COMPUTER_DESKTOP_SCRIPT_PROVIDER_PATH: points computer-sidecar.js
      # at our self-contained Nix PyGObject/GI shim above so Computer Use
      # needs no host python-gobject/gtk3/gdk-pixbuf2 packages.
      #
      # A plain exec: signals and exit codes reach Electron directly, so
      # `orca-ide serve`'s Electron server is the CLI's own child, which the
      # CLI takes down on a signal it can catch (TERM, tested by
      # tests/orca-gui-unsandboxed.sh case 6; a SIGKILLed CLI forwards
      # nothing), and
      # `orca-ide open`'s detached GUI outlives it, with no --die-with-parent
      # to trade.
      makeWrapper $out/lib/orca/orca-ide $out/bin/orca-ide-app \
        --set FONTCONFIG_FILE ${fontsConf} \
        --set ORCA_COMPUTER_DESKTOP_SCRIPT_PROVIDER_PATH $out/libexec/orca-computer-use-runtime.py \
        --run 'explicit= store= pos= past=
      for a in "$@"; do
        case $a in --serve) store=1 ;; esac
        [ -z "$past" ] || continue
        case $a in
          --) past=1 ;;
          --ozone-platform|--ozone-platform=*) explicit=1 ;;
          --password-store|--password-store=*) store=1 ;;
          -*) ;;
          *) [ -n "$pos" ] || [ "$a" != serve ] || store=1; pos=1 ;;
        esac
      done
      if [ -z "''${ELECTRON_RUN_AS_NODE:-}" ]; then
        [ -n "$store" ] || set -- --password-store=gnome-libsecret "$@"
        [ -n "$explicit" ] || set -- --ozone-platform=wayland "$@"
      fi'
    '';
    # Checked where it gates the build. The pinned trees: byte for byte, and
    # exec bit for exec bit, the AppImage's (fixup's patchShebangs and
    # patchELF still walk them; today they change nothing), and every pin in
    # orcad's manifest holding -- ripgrep/* there is resources/ripgrep
    # (packagedRipgrep). And no way to an unsandboxed Chromium: AppRun gone
    # (see installPhase), and the desktop Exec exactly the wrapper, guarding
    # against a --no-sandbox in some future upstream line; orca:// still
    # handled.
    doInstallCheck = true;
    nativeInstallCheckInputs = [ pkgs.jq patchedNodejs_24 pkgs.python3 ];
    installCheckPhase = ''
      runHook preInstallCheck
      res=$out/lib/orca/resources
      # Exec bits and file types; write bits differ by design (chmod u+w).
      lsx() { cd $1 && find . \( -perm -u+x -printf 'x %y %p\n' \) -o -printf '- %y %p\n' | sort; }
      for d in node-runtime orcad-template ripgrep; do
        diff -r --no-dereference $src/resources/$d $res/$d
        (lsx $src/resources/$d) > src.lsx
        (lsx $res/$d) > out.lsx
        diff src.lsx out.lsx
      done
      t=$res/orcad-template
      jq -r '(.commonSha256 | to_entries[] | "\(.value)  \(.key)"),
             (.targets | to_entries[] | .key as $t | .value.files | to_entries[]
               | "\(.value)  targets/\($t)/\(.key)")' $t/orcad-template.json \
        | while read -r sha p; do
            f=$t/$p
            case $p in
              targets/*/ripgrep/*) [ -e "$f" ] || f=$res/''${p#targets/*/} ;;
            esac
            echo "$sha  $f"
          done | sha256sum -c --quiet --strict
      pin=$(tr -d '[:space:]' < $t/targets/linux-x64-glibc/.runtime-node)
      echo "$pin  $res/node-runtime/bin/node" | sha256sum -c
      [ ! -e $out/lib/orca/AppRun ]
      [ "$(grep '^Exec=' $out/share/applications/orca-ide.desktop)" = 'Exec=orca-ide-app %U' ]
      grep -q '^MimeType=.*x-scheme-handler/orca;' $out/share/applications/orca-ide.desktop
      # The Computer Use shim: invoked with plain pkgs.python3 (no pygobject3,
      # simulating /usr/bin/python3 or mise python) in an empty sandbox env, it
      # must re-exec under computerUsePython, load Atspi/Gdk/GdkPixbuf/GdkX11/
      # Gio/GLib + libXtst, and reach runtime.py's ensure_desktop_bus() check
      # (no session bus in the build sandbox, so it reports missing session env
      # cleanly instead of crashing on PyGObject/GI imports).
      printf '{"tool":"handshake"}\n' > $TMPDIR/cu-handshake.json
      cu_out=$(env -i ${pkgs.python3}/bin/python3 $out/libexec/orca-computer-use-runtime.py $TMPDIR/cu-handshake.json)
      jq -e '.ok == false and (.error | contains("missing XDG_RUNTIME_DIR, DBUS_SESSION_BUS_ADDRESS"))' <<<"$cu_out" >/dev/null || {
        echo "orca: computer-use shim failed sandbox check: $cu_out" >&2; exit 1; }
      # The repacked app.asar: no CmdOrCtrl accelerator left in the menu
      # bundle (role defaults are unregistered at runtime -- see the script),
      # and the same files outside the archive as the stock one kept there
      # (the spawned entries -- daemon-entry.js, computer-sidecar.js, ... --
      # load from app.asar.unpacked by path). Sizes are in the comparison
      # too, so a repack that dropped or truncated a file fails here.
      grep -q 'CmdOrCtrl' $res/app.asar && {
        echo "orca: app.asar still names a CmdOrCtrl accelerator" >&2; exit 1; }
      grep -q 'CmdOrCtrl' $res/app.asar.unpacked/out/main/chunks/app-menu-quit-item-*.js && {
        echo "orca: app-menu-quit-item chunk still names a CmdOrCtrl accelerator" >&2; exit 1; }
      ${patchedNodejs_24}/bin/node ${./nix/orca-asar-header.js} $res/app.asar | sort > out.hdr
      ${patchedNodejs_24}/bin/node ${./nix/orca-asar-header.js} $src/resources/app.asar | sort > src.hdr
      # out/main/main-runtime.js (menu accelerators, declarative settings),
      # out/main/chunks/app-menu-quit-item-*.js (quit accelerator), and
      # out/main/browser-system-dialogs-preload.js (passkeys disabled) are the
      # three files the patch changes, by design.
      diff src.hdr out.hdr | grep -Ev '/out/main/(main-runtime|browser-system-dialogs-preload|chunks/app-menu-quit-item-[^/]+)\.js' | grep -q '^[<>]' && {
        echo "orca: repacked app.asar differs from the stock layout beyond the patched files" >&2; exit 1; }
      # Verify the declarative settings helper in out/main/main-runtime.js
      # applies all declared keys, marks loadNeedsSave only when changed, and
      # preserves unrelated settings (including per-agent nativeChatProviders
      # overrides).
      asar extract-file $res/app.asar out/main/main-runtime.js
      ${patchedNodejs_24}/bin/node - ${orcaSettingsJson} <<'NODE'
      const fs = require('fs');
      const vm = require('vm');
      const desired = JSON.parse(fs.readFileSync(process.argv[2], 'utf8'));
      const src = fs.readFileSync('main-runtime.js', 'utf8');
      if (!src.includes('g=__applyNixOrcaSettings({...this.cohorts.carryChatUiChoices(')) {
        throw new Error('loadInternal is not wired to __applyNixOrcaSettings');
      }
      const marker = '/* orca: declarative profile settings (nix/orca-menu-accelerators.js) */';
      const idx = src.indexOf(marker);
      if (idx < 0) throw new Error('missing __applyNixOrcaSettings block');
      const sandbox = {};
      vm.runInNewContext(src.slice(idx), sandbox);
      const apply = sandbox.__applyNixOrcaSettings;
      if (typeof apply !== 'function') throw new Error('__applyNixOrcaSettings is not a function');
      const rt1 = { loadNeedsSave: false };
      const initial = {
        settings: {
          artifactsEnabled: true,
          artifactSharingEnabled: false,
          showArtifactsButton: false,
          agentDefaultSurface: 'terminal',
          theme: 'dark',
          nativeChatProviders: { claude: false },
        },
      };
      const out1 = apply(initial, rt1);
      if (!rt1.loadNeedsSave) throw new Error('expected loadNeedsSave=true on mismatch');
      for (const [k, v] of Object.entries(desired)) {
        if (JSON.stringify(out1.settings[k]) !== JSON.stringify(v)) {
          throw new Error('expected ' + k + '=' + JSON.stringify(v) + ', got ' + JSON.stringify(out1.settings[k]));
        }
      }
      if (out1.settings.theme !== 'dark' || out1.settings.nativeChatProviders?.claude !== false) {
        throw new Error('unrelated settings were not preserved');
      }
      const rt2 = { loadNeedsSave: false };
      const out2 = apply(out1, rt2);
      if (rt2.loadNeedsSave) throw new Error('expected loadNeedsSave=false when already matching');
      if (out2 !== out1) throw new Error('expected same state reference when unchanged');
      NODE
      rm -f main-runtime.js
      # Verify the passkey-disable preload removes window.PublicKeyCredential,
      # rejects publicKey get/create without invoking Chromium, and passes
      # non-publicKey credential calls through.
      asar extract-file $res/app.asar out/main/browser-system-dialogs-preload.js
      ${patchedNodejs_24}/bin/node - <<'NODE'
      const fs = require('fs');
      const vm = require('vm');
      const src = fs.readFileSync('browser-system-dialogs-preload.js', 'utf8');
      let captured;
      const sandbox = {
        require: (id) => {
          if (id !== 'electron') throw new Error('unexpected require: ' + id);
          return {
            contextBridge: {
              executeInMainWorld: ({ func }) => {
                if (func.name === 'installBrowserPasskeyRequestWatch') captured = func;
                return () => {};
              },
            },
            ipcRenderer: { on: () => {}, send: () => {} },
          };
        },
        process: { platform: 'linux' },
      };
      vm.runInNewContext(src, sandbox);
      if (typeof captured !== 'function') throw new Error('installBrowserPasskeyRequestWatch not captured');
      let origCalls = 0;
      function CredentialsContainer() {}
      CredentialsContainer.prototype.get = function(opts) { origCalls++; return Promise.resolve(opts); };
      CredentialsContainer.prototype.create = function(opts) { origCalls++; return Promise.resolve(opts); };
      const mainWorld = {
        PublicKeyCredential: function() {},
        CredentialsContainer,
        DOMException,
        Promise,
      };
      mainWorld.window = mainWorld;
      let reported = 0;
      const cancel = vm.runInNewContext('(' + captured.toString() + ')', mainWorld)(() => { reported++; }, () => true);
      if ('PublicKeyCredential' in mainWorld) throw new Error('PublicKeyCredential was not removed');
      const cc = new CredentialsContainer();
      (async () => {
        for (const method of ['get', 'create']) {
          let err;
          try { await cc[method]({ publicKey: { challenge: new Uint8Array(1) } }); } catch (e) { err = e; }
          if (!err || err.name !== 'NotSupportedError') throw new Error(method + ' did not reject with NotSupportedError');
        }
        const pass = await cc.get({ password: true });
        if (!pass || !pass.password || origCalls !== 1) throw new Error('non-publicKey call broken');
        if (reported !== 0) throw new Error('report callback should not fire');
        cancel();
      })().catch((e) => { console.error(e); process.exit(1); });
      NODE
      rm -f browser-system-dialogs-preload.js
      runHook postInstallCheck
    '';
    meta.mainProgram = "orca-ide-app";
  };
  # The app's fontconfig: the host's own, plus DejaVu Sans Mono. Orca's
  # Linux terminalFontFamily default is exactly "DejaVu Sans Mono" with no
  # fallback, and Chromium refuses fontconfig's alias to another mono font,
  # so without it the terminal lays a proportional fallback out on a mono
  # grid; the host does not have it. Scoped to orca rather than the profile
  # because only orca hardcodes it.
  #
  # The host's, not a hermetic nixpkgs conf.d: FONTCONFIG_FILE is inherited
  # by everything Orca spawns, which, unsandboxed, is the host's own programs,
  # and they must keep seeing the host's fonts (pacman's included). The
  # host's conf.d links into /usr/share/fontconfig resolve now; under bwrap
  # they dangled, which is why this used to be nixpkgs' conf.d. Its
  # 50-user.conf still pulls in ~/.config/fontconfig, home-manager's fonts.
  #
  # The mono faces only: all of DejaVu, which ranks early in conf.d's
  # language and math lists, took Arabic, Hebrew, Persian, Armenian and math
  # fallback from the host's fonts (Noto Nastaliq Urdu, Open Sans, Noto Sans
  # Math...). Sans Mono alone leaves all of those to the host; measured, it
  # still takes a bare :lang=ka (Georgian) request, and monospace Arabic,
  # which the host's mono font has none of. tests/orca-gui-unsandboxed.sh.
  dejavuSansMono = pkgs.runCommand "dejavu-sans-mono-${pkgs.dejavu_fonts.version}" { } ''
    mkdir -p $out/share/fonts
    cp ${pkgs.dejavu_fonts}/share/fonts/truetype/DejaVuSansMono*.ttf $out/share/fonts/
  '';
  fontsConf = pkgs.writeText "orca-fonts.conf" ''
    <?xml version="1.0"?>
    <!DOCTYPE fontconfig SYSTEM "urn:fontconfig:fonts.dtd">
    <fontconfig>
      <include ignore_missing="no">/etc/fonts/fonts.conf</include>
      <dir>${dejavuSansMono}/share/fonts</dir>
    </fontconfig>
  '';
  # Extracted once, shared by orca, orcaCli and macKeybindings; let bindings
  # are recursive, so position in the block does not matter.
  appimageContents = pkgs.appimageTools.extract { inherit pname version src; };

  # nixGL wrap: without it GBM/DRI resolve via the NixOS-only
  # /run/opengl-driver path and fall back to software rendering — the
  # same reason parsec gets it.
  orcaGui = config.lib.nixGL.wrap orca;

  # The CLI, as `orca-ide` (what the skills run outside an Orca terminal on
  # Linux) and `orca`. Upstream avoids bare `orca` on Linux because it is
  # usually the GNOME screen reader; it is not installed here, so `orca` is
  # the CLI too. (Were it installed, the profile comes first on PATH --
  # env.nix -- so `orca` would still be this CLI.) The skills say `orca-ide`.
  #
  # It is plain JavaScript: upstream's resources/bin/orca-ide runs it on the
  # bundled Electron in node mode, but nothing in it needs Electron, so it
  # runs on nixpkgs' node of the same major (Electron 43 bundles node 24)
  # with no sandbox -- a plain exec, so signals and exit codes are the CLI's
  # own. Orca's own installer puts a shim dir on PATH only in Orca
  # terminals, and a ~/.local/bin symlink to a raw store path that goes
  # stale on the next bump.
  #
  # ORCA_APP_EXECUTABLE: the Orca binary for `orca-ide open` and `serve` to
  # launch; under plain node there is no other, and without it `open` fails
  # and `serve` refuses to start. NODE_OPTIONS is handed over as
  # ORCA_NODE_OPTIONS and cleared, as upstream's shim does.
  # tests/orca-cli-skills.sh.
  orcaCli = pkgs.runCommand "orca-cli-${version}" {
    pname = "orca-cli";
    inherit version;
    meta.mainProgram = "orca-ide";
  } ''
    mkdir -p $out/bin
    cat > $out/bin/orca-ide <<'EOF'
    #!${pkgs.runtimeShell}
    export ORCA_APP_EXECUTABLE="''${ORCA_APP_EXECUTABLE:-${orcaGui}/bin/orca-ide-app}"
    export ORCA_NODE_OPTIONS="''${NODE_OPTIONS-}"
    export ORCA_NODE_REPL_EXTERNAL_MODULE="''${NODE_REPL_EXTERNAL_MODULE-}"
    unset NODE_OPTIONS NODE_REPL_EXTERNAL_MODULE
    exec ${patchedNodejs_24}/bin/node ${appimageContents}/resources/app.asar.unpacked/out/cli/index.js "$@"
    EOF
    chmod +x $out/bin/orca-ide
    ln -s orca-ide $out/bin/orca
  '';

  # Orca's agent skills, from the repo at the commit this AppImage was built
  # from: `orca skills install` pins `npx skills add` to it, and the bundled
  # resources/skills/current-manifest.json holds their sha256s. Bump this rev
  # with the version — it is the `sourceCommit` embedded in app.asar, and
  # the test holds it to that. A fetch in this module rather
  # than a flake input, because the rev tracks `version` above, not the
  # repo's head; `nix flake update` does not touch it. The rev is in the
  # store name so a rev bump without a hash bump fails to fetch instead of
  # reusing the old tree. The skills are stubs that call
  # `orca-ide skills get <name>`, so they need orcaCli above.
  #
  # A subset of the bundled eleven: no Jira, no emulator, no plugin authoring
  # (nothing here writes Orca plugins). Installed on every Orca host (hasOrca:
  # desktop Linux and headless orca-serve hosts) into the same global roots
  # Orca's own `orca skills install` targets (SKILL_INSTALL_PROVIDERS in
  # out/shared/skills/installation/skill-install-providers.js):
  #   - .agents/skills: shared root read directly by Codex, OMP, Kimi, etc.
  #   - .claude/skills: Claude Code
  #   - .gemini/config/skills: Antigravity (`agy`), and Orca's native
  #     Antigravity chat automatically symlinks $GEMINI_HOME/config/skills ->
  #     ~/.gemini/config/skills when that directory exists
  #   - .cursor/skills: Cursor, gated on isCursorHost (tests/agent-clis.sh
  #     pins ~/.cursor/* to isCursorHost only)
  # Each entry is a read-only store symlink, so Orca's own Settings > Skills
  # "update" will skip or replace them, and home-manager then refuses to
  # clobber; update by bumping here instead.
  orcaSkillsSrc = pkgs.fetchFromGitHub rec {
    name = "orca-skills-${rev}";
    owner = "stablyai";
    repo = "orca";
    rev = "d02f63665294434d86853308bdff93e484b43ca2";
    hash = "sha256-JDXEMtHIdprVbyfME1+z7qfKbVMsi+yHtQHxSRzqQLY=";
  };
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
      After = [ "network-online.target" ];
      Wants = [ "network-online.target" ];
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
      ExecStart = "${lib.getExe orcaCli} serve --port 6768 --pairing-address ${pairingAddress} --supervise --no-pairing";
      Environment = [ "LIBGL_ALWAYS_SOFTWARE=1" ];
      KillMode = "process";
      Restart = "on-failure";
      RestartSec = 10;
      RestartPreventExitStatus = 3;
    };
    Install.WantedBy = [ "default.target" ];
  };

  # Buffered loopback relay for Kolide Launcher (`launcher.kolide-k2.service`),
  # which listens on 127.0.0.1:12519 with a hardcoded 50 ms HTTP read timeout.
  # Orca's paired remote browser opens the loopback TCP socket on SOCKS5
  # CONNECT and delivers the HTTP request one RTT later — on a >50 ms link
  # (e.g. shiori -> utsuho over WireGuard at ~140 ms RTT), Kolide closes the
  # idle socket before the request arrives. auth.kolide.com probes
  # [12519, 40978, 52115, 22287, 60685, 22322] in order, so local browsers keep
  # hitting 12519 directly while high-RTT paired clients fall back to 40978,
  # where this relay buffers the full HTTP request before opening 127.0.0.1:12519.
  # tests/kolide-localserver-relay.sh.
  systemd.user.services.kolide-localserver-relay = lib.mkIf hasKolideRelay {
    Unit = {
      Description = "Buffered loopback relay for Kolide localserver (paired Orca browser)";
      ConditionPathExists = "/usr/local/kolide-k2/bin/launcher";
    };
    Service = {
      Type = "simple";
      ExecStart = "${pkgs.python3}/bin/python3 ${./nix/kolide-localserver-relay.py}";
      Restart = "on-failure";
      RestartSec = 5;
    };
    Install.WantedBy = [ "default.target" ];
  };
}
