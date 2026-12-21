# Orca (onorca.dev) — the agent IDE: parallel CLI agents, each in its own
# worktree. Closed-source Electron app, not in nixpkgs (nixpkgs' `orca` is the
# GNOME screen reader), so this packages a Linux AppImage via `orcaOverlay` in
# flake.nix without shadowing `pkgs.orca`.
#
# Supports two release source shapes in `release`:
#   1. Single AppImage (upstream stablyai/orca GitHub release):
#        release = {
#          version = "1.4.301";
#          src = {
#            url = "https://github.com/stablyai/orca/releases/download/v1.4.301/orca-linux.AppImage";
#            hash = "sha512-...";
#          };
#          skills = { owner = "stablyai"; repo = "orca"; rev = "..."; hash = "sha256-..."; };
#        };
#   2. Chunked Forgejo Generic Package parts (for >100 MiB fork AppImages behind
#      Cloudflare's single-POST limit):
#        release = {
#          version = "1.4.302-local.698d52d3fcc";
#          parts = {
#            baseUrl = "https://forge.ko.ag/api/packages/sauyon/generic/orca/1.4.302-local.698d52d3fcc";
#            sha256Hex = "...";
#            size = 578500912;
#            files = [ { name = "orca-linux.AppImage.part00"; hash = "sha256-..."; } ... ];
#          };
#          skills = { owner = "stablyai"; repo = "orca"; rev = "..."; hash = "sha256-..."; };
#        };
#
# Wrapped in `lib.makeOverridable` so orca.nix (Home Manager module) can inject
# `patchedNodejs_24` (CVE-2026-111497), `pkgs.asar` (bound to that node), and
# declarative `orcaSettings`. Remains lazy on non-Linux hosts so evaluating
# `pkgs.orca-ide` as an overlay attr never forces `appimageTools` on Darwin.
{ pkgs
, release
, nodejs ? pkgs.nodejs_24
, asar ? pkgs.asar
, orcaSettings ? null
}:

let
  lib = pkgs.lib;

  mkPackageSet =
    { pkgs
    , release
    , nodejs ? pkgs.nodejs_24
    , asar ? pkgs.asar
    , orcaSettings ? null
    }:
    let
      pname = "orca";
      version = release.version;

      appimageSrc =
        if release ? src then
          pkgs.fetchurl {
            inherit (release.src) url hash;
          }
        else if release ? parts then
          let
            fetchedParts = map (p:
              pkgs.fetchurl {
                url = "${release.parts.baseUrl}/${p.name}";
                inherit (p) hash;
              }
            ) release.parts.files;
          in
          pkgs.runCommand "orca-${version}-linux.AppImage" { } ''
            cat ${lib.escapeShellArgs fetchedParts} > "$out"
            actual_size=$(stat -c%s "$out")
            if [ "$actual_size" != "${toString release.parts.size}" ]; then
              echo "orca: reassembled AppImage size mismatch: got $actual_size, want ${toString release.parts.size}" >&2
              exit 1
            fi
            printf '%s  %s\n' "${release.parts.sha256Hex}" "$out" | sha256sum -c --quiet --strict
          ''
        else
          throw "nix/orca.nix: release must define either `src` or `parts`";

      # Extracted once, shared by package, cli and macKeybindings.
      appimageContents = pkgs.appimageTools.extract {
        inherit pname version;
        src = appimageSrc;
      };

      orcaRuntimeDeps = with pkgs; [
        libGL systemd libpulseaudio pipewire libva libsecret libnotify wayland
        gtk3
      ];

      # Self-contained Python + GObject Introspection runtime for Orca's Linux
      # Computer Use sidecar (computer-sidecar.js -> computer-use-linux/runtime.py).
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

      orcaSettingsJson =
        if orcaSettings == null then null
        else pkgs.writeText "orca-settings.json" (builtins.toJSON orcaSettings);

      # The app's fontconfig: the host's own, plus DejaVu Sans Mono. Orca's
      # Linux terminalFontFamily default is exactly "DejaVu Sans Mono" with no
      # fallback, and Chromium refuses fontconfig's alias to another mono font,
      # so without it the terminal lays a proportional fallback out on a mono
      # grid; the host does not have it. Scoped to orca rather than the profile
      # because only orca hardcodes it.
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

      # The AppImage's own tree, unsandboxed: its ELFs patched to store paths
      # with autoPatchelf and the binary wrapped with makeWrapper, the way
      # nixpkgs packages slack or vscode -- minus wrapGAppsHook3, whose
      # XDG_DATA_DIRS, GIO and pixbuf variables every process Orca spawns would
      # inherit. Three trees stay byte-identical (node-runtime, ripgrep, and
      # orcad-template when present). tests/orca-gui-unsandboxed.sh.
      package = pkgs.stdenv.mkDerivation {
        inherit pname version;
        src = appimageContents;
        nativeBuildInputs = [ pkgs.autoPatchelfHook pkgs.makeWrapper asar ];
        buildInputs = with pkgs; [
          alsa-lib at-spi2-atk cairo cups dbus expat glib gtk3 libdrm libgbm
          libxkbcommon nspr nss pango stdenv.cc.cc.lib systemd
          libx11 libxcomposite libxdamage libxext libxfixes libxrandr libxcb
        ];
        # dlopened, so autoPatchelf cannot see them, and nix's loader has no
        # /usr/lib to fall back on: GL and udev for the GPU process, pulse and
        # pipewire for audio and screen capture, libva for video decode,
        # libsecret for Electron's safeStorage, notify for notifications;
        # wayland-client and gtk3 for resources/bin/orca-wayland-clipboard.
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
          # Super, not Ctrl, as the accelerator key; plus declarative profile
          # settings when orcaSettings is supplied (nix/orca-menu-accelerators.js).
          # tests/orca-menu-accelerators.sh.
          ${nodejs}/bin/node ${./orca-menu-accelerators.js} \
            $out/lib/orca/resources/app.asar $out/lib/orca/resources/app.asar.patched \
            ${lib.optionalString (orcaSettingsJson != null) "${orcaSettingsJson}"}
          mv $out/lib/orca/resources/app.asar.patched $out/lib/orca/resources/app.asar
          # AppRun must stay out: Orca's CLI adds --no-sandbox whenever it finds
          # AppRun beside the Electron it launches and `unshare -Ur true` fails.
          rm -r $out/lib/orca/{AppRun,.DirIcon,usr,orca-ide.desktop,orca-ide.png}
          install -Dm444 orca-ide.desktop $out/share/applications/orca-ide.desktop
          for size in 16 24 32 48 64 128 256 512; do
            install -Dm444 usr/share/icons/hicolor/''${size}x''${size}/apps/orca-ide.png \
              $out/share/icons/hicolor/''${size}x''${size}/apps/orca-ide.png
          done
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
          # Drop @koromix/koffi's musl_x64 prebuild: dead weight on glibc that
          # autoPatchelf cannot satisfy (libc.musl-x86_64.so.1).
          rm -rf $out/lib/orca/resources/node_modules/@koromix/koffi-linux-x64/musl_x64
          autoPatchelf -- "''${targets[@]}"
          # SwiftShader dlopens libEGL/libGL itself, and a dlopen searches the
          # calling library's RUNPATH.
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
        doInstallCheck = true;
        nativeInstallCheckInputs = [ pkgs.jq nodejs pkgs.python3 ];
        installCheckPhase = ''
          runHook preInstallCheck
          res=$out/lib/orca/resources
          # Exec bits and file types; write bits differ by design (chmod u+w).
          lsx() { cd $1 && find . \( -perm -u+x -printf 'x %y %p\n' \) -o -printf '- %y %p\n' | sort; }
          # node-runtime and ripgrep are unconditional on every build.
          for d in node-runtime ripgrep; do
            diff -r --no-dereference $src/resources/$d $res/$d
            (lsx $src/resources/$d) > src.lsx
            (lsx $res/$d) > out.lsx
            diff src.lsx out.lsx
          done
          # Local single-host AppImage builds omit resources/orcad-template
          # (upstream requires all 8 cross-OS slots to package it); when present
          # (official multi-arch releases), enforce full byte-equality and
          # manifest/node-runtime sha256 pins.
          if [ -d "$src/resources/orcad-template" ]; then
            diff -r --no-dereference $src/resources/orcad-template $res/orcad-template
            (lsx $src/resources/orcad-template) > src.lsx
            (lsx $res/orcad-template) > out.lsx
            diff src.lsx out.lsx
            t=$res/orcad-template
            jq -r '(.packagedCommonPaths // {}) as $pkg
                   | (.commonSha256 | to_entries[] | "\(.value)  \($pkg[.key] // ("orcad-template/" + .key))"),
                     (.targets | to_entries[] | .key as $t | .value.files | to_entries[]
                       | "\(.value)  orcad-template/targets/\($t)/\(.key)")' $t/orcad-template.json \
              | while read -r sha p; do
                  f=$res/$p
                  case $p in
                    orcad-template/targets/*/ripgrep/*) [ -e "$f" ] || f=$res/''${p#orcad-template/targets/*/} ;;
                  esac
                  echo "$sha  $f"
                done | sha256sum -c --quiet --strict
            pin=$(tr -d '[:space:]' < $t/targets/linux-x64-glibc/.runtime-node)
            echo "$pin  $res/node-runtime/bin/node" | sha256sum -c
          fi
          [ ! -e $out/lib/orca/AppRun ]
          [ "$(grep '^Exec=' $out/share/applications/orca-ide.desktop)" = 'Exec=orca-ide-app %U' ]
          grep -q '^MimeType=.*x-scheme-handler/orca;' $out/share/applications/orca-ide.desktop
          # The Computer Use shim: invoked with plain pkgs.python3 in an empty
          # sandbox env, it must re-exec under computerUsePython, load the GI
          # typelibs + libXtst, and reach runtime.py's ensure_desktop_bus() check.
          printf '{"tool":"handshake"}\n' > $TMPDIR/cu-handshake.json
          cu_out=$(env -i ${pkgs.python3}/bin/python3 $out/libexec/orca-computer-use-runtime.py $TMPDIR/cu-handshake.json)
          jq -e '.ok == false and (.error | contains("missing XDG_RUNTIME_DIR, DBUS_SESSION_BUS_ADDRESS"))' <<<"$cu_out" >/dev/null || {
            echo "orca: computer-use shim failed sandbox check: $cu_out" >&2; exit 1; }
          # The repacked app.asar: no CmdOrCtrl accelerator left in the menu
          # bundle, and only the patched main chunks may differ from stock.
          grep -q 'CmdOrCtrl' $res/app.asar && {
            echo "orca: app.asar still names a CmdOrCtrl accelerator" >&2; exit 1; }
          ${nodejs}/bin/node ${./orca-asar-header.js} $res/app.asar | sort > out.hdr
          ${nodejs}/bin/node ${./orca-asar-header.js} $src/resources/app.asar | sort > src.hdr
          # out/main/chunks/main-startup-*.js (quit + runtime dispatch),
          # out/main/chunks/main-lazy-backend-ready-*.js (Edit/View menu chords),
          # and out/main/chunks/packed-backend-*.js (declarative settings) are
          # the only files the patch changes, by design.
          diff src.hdr out.hdr > hdr.diff || true
          grep -Ev '/out/main/chunks/(main-startup|main-lazy-backend-ready|packed-backend)-[^/]+\.js' hdr.diff | grep -q '^[<>]' && {
            echo "orca: repacked app.asar differs from the stock layout beyond the patched files" >&2
            grep -Ev '/out/main/chunks/(main-startup|main-lazy-backend-ready|packed-backend)-[^/]+\.js' hdr.diff | grep '^[<>]' >&2
            exit 1; }
          ${lib.optionalString (orcaSettingsJson != null) ''
            # Verify the declarative settings helper in out/main/chunks/packed-backend-*.js
            # applies all declared keys, marks loadNeedsSave only when changed,
            # and preserves unrelated settings (including per-agent
            # nativeChatProviders overrides).
            packed_backend_rel=$(grep -oE 'out/main/chunks/packed-backend-[^/[:space:]]+\.js' hdr.diff | sort -u)
            [ "$(printf '%s\n' "$packed_backend_rel" | grep -c .)" -eq 1 ] || {
              echo "orca: expected 1 patched packed-backend chunk, found: $packed_backend_rel" >&2; exit 1; }
            packed_backend_base=$(basename "$packed_backend_rel")
            asar extract-file "$res/app.asar" "$packed_backend_rel"
            ${nodejs}/bin/node - ${orcaSettingsJson} "$packed_backend_base" <<'NODE'
            const fs = require('fs');
            const vm = require('vm');
            const desired = JSON.parse(fs.readFileSync(process.argv[2], 'utf8'));
            const src = fs.readFileSync(process.argv[3], 'utf8');
            if (!src.includes('=__applyNixOrcaSettings({...this.cohorts.carryChatUiChoices(')) {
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
            rm -f "$packed_backend_base"
          ''}
          runHook postInstallCheck
        '';
        meta.mainProgram = "orca-ide-app";
      };

      mkCli = { appExecutable ? "${package}/bin/orca-ide-app" }:
        pkgs.runCommand "orca-cli-${version}" {
          pname = "orca-cli";
          inherit version;
          meta.mainProgram = "orca-ide";
        } ''
          mkdir -p $out/bin
          cat > $out/bin/orca-ide <<'EOF'
          #!${pkgs.runtimeShell}
          export ORCA_APP_EXECUTABLE="''${ORCA_APP_EXECUTABLE:-${appExecutable}}"
          export ORCA_NODE_OPTIONS="''${NODE_OPTIONS-}"
          export ORCA_NODE_REPL_EXTERNAL_MODULE="''${NODE_REPL_EXTERNAL_MODULE-}"
          unset NODE_OPTIONS NODE_REPL_EXTERNAL_MODULE
          exec ${nodejs}/bin/node ${appimageContents}/resources/app.asar.unpacked/out/cli/index.js "$@"
          EOF
          chmod +x $out/bin/orca-ide
          ln -s orca-ide $out/bin/orca
        '';

      skillsSrc = pkgs.fetchFromGitHub {
        name = "orca-skills-${release.skills.rev}";
        inherit (release.skills) owner repo rev hash;
      };
    in
    {
      inherit version release appimageSrc appimageContents package mkCli skillsSrc;
      cli = mkCli { };
    };
in
lib.makeOverridable mkPackageSet {
  inherit pkgs release nodejs asar orcaSettings;
}
