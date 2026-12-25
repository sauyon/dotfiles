{ lib, pkgs, ... }:

# Discord Phoenix — Discord's native Rust/GPUI desktop client replacing the
# Electron app. Not yet in nixpkgs-unstable (tracked upstream in
# NixOS/nixpkgs#600743), so we package the upstream `.distro` payload here via
# an overlay, following `delta.nix`. Drop this file and switch home.nix to
# `pkgs.discord-phoenix.override { useFHSEnv = false; }` (or the upstream attr)
# once PR #600743 lands in nixpkgs-unstable.
#
# Packaged natively (`autoPatchelfHook` + `wrapGAppsHook3` + `makeShellWrapper`)
# rather than via `buildFHSEnv`: every desktop Linux host here is Arch with
# Home Manager, where GUI apps use `config.lib.nixGL.wrap` for mesa EGL/GL and
# our wrapper supplies nixpkgs' Vulkan ICDs when `/run/opengl-driver` is absent.
#
# To bump: query the Phoenix manifest API for the latest stable x86_64-linux
# release — the response includes the version, immutable URL, and hex SHA-256:
#
#   curl -fsSL "https://updates.discord.com/distributions/phoenix/manifests/latest?channel=stable&platform=linux&arch=x64" | jq .full
#
# Linux x86_64 only: Discord is installed only on desktop Linux hosts in
# home.nix (`!isDarwin && isDesktop`).
let
  version = "2.0.102204";
  channel = "stable";
  appId = "com.discord.libdiscord";

  platformSpec = system:
    {
      x86_64-linux = {
        arch = "x64";
        hash = "sha256:5c07dec9a82f8b5510b1d90e95fb71ce053b2c0067a0a7b23f3b4768f601a46b";
      };
    }.${system} or null;
in
{
  nixpkgs.overlays = [
    (final: prev:
      let
        inherit (prev.stdenvNoCC.hostPlatform) system;
        spec = platformSpec system;
        inherit (prev.addDriverRunpath) driverLink;

        # Shared libraries linked directly by the host binary and helpers.
        linked = with prev; [
          alsa-lib
          at-spi2-core
          cairo
          cups.lib
          dbus.lib
          expat
          glib
          libgbm
          libx11
          libxcb
          libxcomposite
          libxdamage
          libxext
          libxfixes
          libxkbcommon
          libxrandr
          nspr
          nss
          pango
          systemdLibs
        ];

        # Loaded at runtime via dlopen by GPUI, the media engine, and CEF
        # helpers (so autoPatchelf cannot discover them from DT_NEEDED).
        dlopen = with prev; [
          curl.out
          fontconfig
          gdk-pixbuf
          # Phoenix opens libgstva and libgstapp by name during video playback.
          gst_all_1.gst-plugins-bad
          gst_all_1.gst-plugins-base
          gst_all_1.gstreamer
          gtk3
          krb5.lib
          libglvnd
          libpulseaudio
          libva
          libxcursor
          pciutils
          pipewire
          speechd-minimal
          vulkan-loader
          wayland
        ];

        plugins = with prev; [
          glib-networking
          gst_all_1.gst-libav
          gst_all_1.gst-plugins-good
        ];

        tools = with prev; [
          pciutils
          xdg-utils
          zenity
        ];

        desktopItem = prev.makeDesktopItem {
          name = appId;
          desktopName = "Discord Phoenix";
          genericName = "Instant Messenger";
          exec = "discord-phoenix %u";
          icon = "internet-chat";
          mimeTypes = [ "x-scheme-handler/discord" ];
          startupWMClass = appId;
          categories = [
            "Network"
            "InstantMessaging"
          ];
        };
      in
      {
        discord-phoenix = prev.stdenv.mkDerivation {
          pname = "discord-phoenix";
          inherit version;

          src =
            if spec == null then
              throw "discord-phoenix: unsupported system ${system}"
            else
              prev.fetchurl {
                url = "https://${channel}.dl2.discordapp.net/distro/phoenix/${channel}/linux/${spec.arch}/${version}/full.distro";
                inherit (spec) hash;
                name = "discord-phoenix-${channel}-${version}-${system}.distro";
              };

          strictDeps = true;
          dontUnpack = true;
          dontStrip = true;
          dontWrapGApps = true;

          nativeBuildInputs = [
            prev.autoPatchelfHook
            prev.brotli
            prev.makeShellWrapper
            prev.patchelf
            prev.wrapGAppsHook3
          ];

          buildInputs = linked ++ dlopen ++ plugins ++ [ prev.stdenv.cc.cc.lib ];

          autoPatchelfFlags = [ "--preserve-origin" ];
          appendRunpaths = map (pkg: "${lib.getLib pkg}/lib") dlopen ++ [
            "${driverLink}/lib"
          ];

          installPhase = ''
            runHook preInstall

            app="$out/opt/discord-phoenix"
            mkdir -p "$app"
            brotli -dc "$src" | tar -xf - --strip-components=1 -C "$app" files

            # Some channel builds name the host binary after the launcher.
            if [[ ! -x "$app/bin/discord-phoenix" ]]; then
              test -x "$app/bin/Discord"
              ln -s Discord "$app/bin/discord-phoenix"
            fi

            # The sandboxed helper loads OpenH264 from a memfd without a runpath.
            helper="$app/lib/discord-phoenix/discord-openh264-helper"
            if [[ -x "$helper" ]]; then
              patchelf --add-needed libstdc++.so.6 "$helper"
            fi

            mkdir -p "$out/share"
            ln -s ${desktopItem}/share/applications "$out/share/applications"
            if [[ -d "$app/share/doc" ]]; then
              ln -s "$app/share/doc" "$out/share/doc"
            fi
            if [[ -d "$app/share/icons" ]]; then
              ln -s "$app/share/icons" "$out/share/icons"
            fi

            runHook postInstall
          '';

          preFixup = ''
            mkdir -p "$out/bin"
            # On non-NixOS (Arch), /run/opengl-driver does not exist and
            # nixGLIntel only exports EGL/GL/VAAPI vars, not Vulkan ICD paths.
            # Fall back to nixpkgs' mesa Vulkan/EGL/VAAPI dirs when unset so
            # GPUI's Vulkan backend and media decode find matching drivers.
            makeShellWrapper "$out/opt/discord-phoenix/bin/discord-phoenix" "$out/bin/discord-phoenix" \
              --run '
                if [[ ! -d ${driverLink}/share/vulkan/icd.d &&
                      ! -v VK_DRIVER_FILES && ! -v VK_ICD_FILENAMES && ! -v VK_ADD_DRIVER_FILES ]]; then
                  export VK_DRIVER_FILES=${prev.mesa}/share/vulkan/icd.d
                  if [[ ! -v VK_IMPLICIT_LAYER_PATH && ! -v VK_ADD_IMPLICIT_LAYER_PATH ]]; then
                    export VK_ADD_IMPLICIT_LAYER_PATH=${prev.mesa}/share/vulkan/implicit_layer.d
                  fi
                fi
                if [[ ! -d ${driverLink}/share/glvnd/egl_vendor.d &&
                      ! -v __EGL_VENDOR_LIBRARY_DIRS && ! -v __EGL_VENDOR_LIBRARY_FILENAMES ]]; then
                  export __EGL_VENDOR_LIBRARY_DIRS=${prev.mesa}/share/glvnd/egl_vendor.d
                fi
                if [[ ! -d ${driverLink}/lib/dri && ! -v LIBVA_DRIVERS_PATH ]]; then
                  export LIBVA_DRIVERS_PATH=${prev.mesa}/lib/dri
                fi
              ' \
              "''${gappsWrapperArgs[@]}" \
              --suffix PATH : ${lib.makeBinPath tools}
          '';

          meta = {
            description = "Discord's native Rust desktop client (${channel} channel)";
            homepage = "https://discord.com/";
            license = lib.licenses.unfree;
            sourceProvenance = [ lib.sourceTypes.binaryNativeCode ];
            platforms = [ "x86_64-linux" ];
            mainProgram = "discord-phoenix";
          };
        };
      })
  ];
}
