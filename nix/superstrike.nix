# Linux Superstrike (`superstrike`), native Linux HID++ 2.0 control app for the
# Logitech PRO X 2/3 Superstrike mouse (DPI, polling rate, haptics, button
# remapping, onboard profiles).
#
# Upstream commits the built Vite/React frontend under `frontend/dist`, which
# `desktop.go` embeds via `//go:embed all:frontend/dist`, so building from this
# pinned revision needs only the Go/CGO + GTK3 + WebKitGTK 4.1 toolchain.
#
# Runtime access to `/dev/hidraw*` for non-root users requires the udev rule in
# `system/etc/udev/rules.d/70-logitech-superstrike.rules` (numbered < 73 so
# systemd's `73-seat-late.rules` turns `TAG+="uaccess"` into a per-user ACL).
#
# In `home.nix`, desktop Linux hosts wrap this package with `config.lib.nixGL.wrap`
# so WebKitGTK's WebGL/EGL path (the 3D mouse viewer) finds the host's mesa
# drivers on Arch instead of looking under NixOS's `/run/opengl-driver`.
{ pkgs }:

pkgs.buildGoModule rec {
  pname = "superstrike";
  version = "0-unstable-2026-11-01";
  commit = "b62b7601c36cd19053ca86709eedcbec8c26e13d";

  src = pkgs.fetchFromGitHub {
    owner = "mclol0";
    repo = "linux-superstrike";
    rev = commit;
    hash = "sha256-jtzinO9OUzDuPqPpO69+Ley/6fPlE7vtL9PMdkC2zig=";
  };

  vendorHash = "sha256-rDTniURHvzbqB6TvTHu/7Nyn6R1ce5Z4aEYfjQhMG4Q=";

  subPackages = [ "." ];
  tags = [
    "desktop"
    "production"
    "webkit2_41"
  ];

  nativeBuildInputs = [
    pkgs.pkg-config
    pkgs.wrapGAppsHook3
  ];

  buildInputs = [
    pkgs.gtk3
    pkgs.webkitgtk_4_1
  ];

  env.CGO_ENABLED = "1";
  env.GOTOOLCHAIN = "local";

  ldflags = [
    "-s"
    "-w"
  ];

  postInstall = ''
    mkdir -p "$out/share/icons/hicolor/512x512/apps"
    base64 --decode packaging/superstrike-icon.b64 \
      > "$out/share/icons/hicolor/512x512/apps/superstrike.png"
    install -Dm644 packaging/superstrike.desktop \
      "$out/share/applications/superstrike.desktop"
  '';

  meta = {
    description = "Native Linux control app for the Logitech PRO X 2/3 Superstrike mouse";
    homepage = "https://github.com/mclol0/linux-superstrike";
    license = pkgs.lib.licenses.mit;
    mainProgram = "superstrike";
    platforms = pkgs.lib.platforms.linux;
  };
}
