{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nix-darwin = {
      url = "github:LnL7/nix-darwin";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    sops-nix = {
      url = "github:Mic92/sops-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    walker.url = "github:abenz1267/walker";
    # PR #227 (pcre2grep switch) merged 2026-11-04; the pin that held the PR
    # head is gone. Follows our nixpkgs still: nixGL's own mesa (25.0)
    # predates Panther Lake / Xe3 and deadlocked Hyprland on shiori.
    nixgl.url = "github:nix-community/nixGL";
    nixgl.inputs.nixpkgs.follows = "nixpkgs";
    # Matt Pocock's agent skills. Not a flake — a plain tree of SKILL.md
    # bundles under skills/<category>/<name>/, consumed by path below.
    mattpocock-skills.url = "github:mattpocock/skills";
    mattpocock-skills.flake = false;
    cloudflare-security-audit-skill.url = "github:cloudflare/security-audit-skill";
    cloudflare-security-audit-skill.flake = false;
    # Microsoft's TokenEconomizer Claude Code plugin. Not a flake -- its repo
    # root is a plugin marketplace, registered by path in home.nix.
    token-economizer.url = "github:microsoft/TokenEconomizer";
    token-economizer.flake = false;
    # Seamless OIDC SSH gate (gate binary + nixos/darwin modules).
    # forge.ko.ag is the canonical remote (anon-readable over the CF tunnel);
    # codeberg is a stale mirror. Pin here so the lock tracks forge, not codeberg.
    ssh-oidc.url = "git+https://forge.ko.ag/sauyon/ssh-oidc";
    # Private companion to this repo: the git identity, internal endpoints,
    # the new-tab links and the per-host posture home.nix hands the Claude
    # auto-mode classifier. Not a flake -- a plain tree of nix values, like
    # mattpocock-skills above. It is private because a public repo is the
    # wrong place to MAINTAIN values that are of no use to anyone else;
    # credentials are a different problem and stay in secrets.yaml under KMS.
    # Needed at eval time, so a host must be able to read it: locally that is
    # git-credential-fj (home.nix), in CI a netrc line from FORGE_TOKEN.
    dotfiles-private.url = "git+https://forge.ko.ag/sauyon/dotfiles-private.git";
    dotfiles-private.flake = false;
    # Homelab Kubernetes / infrastructure repo (private on forge.ko.ag; fetched
    # via git-credential-fj locally and FORGE_TOKEN in CI, matching
    # dotfiles-private above). Pinned strictly to the commit carrying
    # images/secguard/cmd/ko-auth, images/mail-gateway/cmd/ko-mail,
    # images/mail-gateway/cmd/archive-receipt-gateway, and ops/mail-archive so
    # `nix flake update` does not silently drift it out of sync with
    # nix/ko-auth.nix's and nix/ko-mail.nix's vendorHashes; shallow=1 pulls only
    # the pinned commit instead of full repo history.
    kube.url = "git+https://forge.ko.ag/sauyon/kube.git?rev=e9b8b1d2554ead2739d9f6de68d3fb3d0630a15f&shallow=1";
    kube.flake = false;
    # Zen browser. Not in nixpkgs (checked against this lock), so it comes from
    # the community flake, which ships the `zen-beta` package plus a
    # home-manager module built on home-manager's own mkFirefoxModule — so
    # `programs.zen-browser` takes the same policies/profiles/extensions/
    # nativeMessagingHosts options `programs.firefox` did. home-manager follows
    # ours so that module generator is the one our lock pins, not a second copy.
    zen-browser.url = "github:0xc000022070/zen-browser-flake";
    zen-browser.inputs.nixpkgs.follows = "nixpkgs";
    zen-browser.inputs.home-manager.follows = "home-manager";
    # Rex — persistent terminal multiplexer by Superlogical. The channel URL
    # redirects via `Link: rel="immutable"` to a versioned tarball, so
    # flake.lock pins the immutable release URL; `nix flake update rex` moves
    # to the newest stable release. Follows our nixpkgs so flake.lock does not
    # pin a second copy.
    rex.url = "https://pkgs.superlogical.com/rex/nix/stable.tar.gz";
    rex.inputs.nixpkgs.follows = "nixpkgs";
    # Prebuilt weekly nix-index database for nixpkgs-unstable (plus wrapped
    # nix-locate / command-not-found.sh and comma-with-db). Replaces Arch's
    # host-side pkgfile handler so command-not-found suggests Nix packages
    # across every Linux and macOS host without generating the index locally.
    # Follows our nixpkgs so flake.lock does not pin a second copy.
    nix-index-database.url = "github:nix-community/nix-index-database";
    nix-index-database.inputs.nixpkgs.follows = "nixpkgs";
  };

  outputs = { nixpkgs, home-manager, nix-darwin, sops-nix, walker, nixgl, mattpocock-skills, cloudflare-security-audit-skill, token-economizer, zen-browser, rex, nix-index-database, ssh-oidc, dotfiles-private, kube, ... }:
  let
    # Single overlay applied to every host's `pkgs`: `fj` (forgejo-cli) gets the
    # cross-process flock patch so a bare `fj whoami` can never race the
    # `git-credential-fj` shim and burn a refresh_token the helper is about to
    # use.  See ./nix/forgejo-cli.nix for the full reasoning.
    # `prev.forgejo-cli` is the base, not `final.forgejo-cli`: this overlay
    # *defines* the latter, so feeding it back in is an eval-time self-reference.
    # Build inputs still come from `final`.
    fjOverlay = final: prev: {
      forgejo-cli = import ./nix/forgejo-cli.nix {
        pkgs = final;
        base = prev.forgejo-cli;
      };
    };
    # Declarative Orca Linux release spec, exposed as `pkgs.orca-ide` (keeping
    # nixpkgs' GNOME screen reader `pkgs.orca` untouched). Supports either a
    # single AppImage `src = { url; hash; }` (upstream stablyai/orca GitHub
    # releases) or chunked Forgejo Generic Package `parts` reassembled with
    # size + sha256 verification. Reverting to an upstream release is a single
    # replacement of this `orcaRelease` block. See ./nix/orca.nix.
    orcaRelease = {
      version = "1.4.328-local.d0abc1e8cdc";
      parts = {
        baseUrl = "https://forge.ko.ag/api/packages/sauyon/generic/orca/1.4.328-local.d0abc1e8cdc";
        sha256Hex = "17d0af344a637730895ab5074ba606c31804b03889aac511d643cbfab0a3c201";
        size = 268052123;
        files = [
          { name = "orca-linux.AppImage.part00"; hash = "sha256-MN4eMh1gjJARlwBEWFZ/RN+23flZIPqthkewv2y+nfM="; }
          { name = "orca-linux.AppImage.part01"; hash = "sha256-uBdLwtK0zx5UAQpBpYJUK0NmsHUevfqN9JUi3oUoHqc="; }
          { name = "orca-linux.AppImage.part02"; hash = "sha256-EBlm88mVdoB7JRpkDRLzaR+RB+rhhm4AKpbr4B2ioW4="; }
          { name = "orca-linux.AppImage.part03"; hash = "sha256-uOcVeWQEZ+jzizmqD8YXS9O4kXic+f8SZRGhKvgqRHU="; }
          { name = "orca-linux.AppImage.part04"; hash = "sha256-wF2J6OzKcu2ElDigMDnsdnr26uR4AXvwrPCaS68SK94="; }
          { name = "orca-linux.AppImage.part05"; hash = "sha256-1X1rRlWAd4N1imf4kJwcJUmvGDJHEsr7EQukhF8yChg="; }
          { name = "orca-linux.AppImage.part06"; hash = "sha256-qkl3MxrTd52ltXV+UdbJJN0Pvu53iMxeuaPMFezl5bI="; }
        ];
      };
      # Upstream stablyai/orca base commit for skills/ and src/shared/keybindings/
      # (neither fork patch touches skills/ or src/shared/keybindings/).
      skills = {
        owner = "stablyai";
        repo = "orca";
        rev = "4f816346f01766765b7f5898dac160e3fed0160a";
        hash = "sha256-sBiBb4gPDW58WsD6Vep9qEnDUcWHJpQInWBqW9iDifI=";
      };
    };
    orcaOverlay = final: prev: {
      orca-ide = import ./nix/orca.nix {
        pkgs = final;
        release = orcaRelease;
      };
    };
    # Workaround for nixpkgs' xorg package-set deprecation: nix-community/nixGL
    # main still takes `xorg` and references `xorg.{libX11,libxcb,libxshmfence}`
    # in nixVulkanMesa (upstream PRs #223/#226 fix it, but predate PR #227's
    # pcre -> pcre2 switch and aren't merged yet). Calling nixGL's default.nix
    # with a callPackage scope that supplies those three attrs from top-level
    # pkgs silences the eval warnings, survives eventual removal of pkgs.xorg,
    # produces bit-identical derivations, and stops passing `xorg` automatically
    # once upstream drops it from nixGL.nix's signature.
    mkNixglPackages = system:
      let
        basePkgs = nixpkgs.legacyPackages.${system};
        isIntelX86Platform = system == "x86_64-linux";
        ng = import "${nixgl}/default.nix" {
          pkgs = basePkgs // {
            callPackage = basePkgs.lib.callPackageWith (basePkgs // {
              xorg = {
                libX11 = basePkgs.libx11;
                libxcb = basePkgs.libxcb;
                libxshmfence = basePkgs.libxshmfence;
              };
            });
          };
          enable32bits = isIntelX86Platform;
          enableIntelX86Extensions = isIntelX86Platform;
        };
      in {
        default = ng.auto.nixGLDefault;
        nixGLDefault = ng.auto.nixGLDefault;
        nixGLNvidia = ng.auto.nixGLNvidia;
        nixGLNvidiaBumblebee = ng.auto.nixGLNvidiaBumblebee;
        nixGLIntel = ng.nixGLIntel;
        nixVulkanNvidia = ng.auto.nixVulkanNvidia;
        nixVulkanIntel = ng.nixVulkanIntel;
      };
    mkHome = system: machine: home-manager.lib.homeManagerConfiguration {
      pkgs = (nixpkgs.legacyPackages.${system}.appendOverlays [ fjOverlay orcaOverlay ]);
      extraSpecialArgs = {
        inherit sops-nix walker mattpocock-skills cloudflare-security-audit-skill token-economizer zen-browser rex nix-index-database machine;
        inherit dotfiles-private kube;
        inherit system;
        nixgl = nixgl // {
          packages = (nixgl.packages or { }) // {
            ${system} = mkNixglPackages system;
          };
        };
      };
      modules = [ ./home.nix ];
    };
    linuxHome = mkHome "x86_64-linux";
  in {
    overlays.orca = orcaOverlay;

    homeConfigurations.utsuho = linuxHome {
      hostname = "utsuho";
      gui = true;
      gpu = "amd";
      # Always-on headless `orca serve` runtime alongside the Hyprland desktop
      # stack (orca.nix): advertises the Kon WireGuard overlay address
      # (dotfiles-private: endpoints.serveHosts.utsuho), clears Hyprland/Wayland
      # env so Orca spawns its own Nix Xvfb, and preserves gnome-keyring-tpm.
      orca-serve = true;
    };
    homeConfigurations.kyuusaku = linuxHome {
      hostname = "kyuusaku";
      gui = false;
      homeDir = "/local/mnt/workspace/kyuusaku";
    };
    homeConfigurations.shiori = linuxHome {
      hostname = "shiori";
      gui = true;
    };
    homeConfigurations.fujiwara = linuxHome {
      hostname = "fujiwara";
      # Headless server: drop the desktop GUI stack (hyprland, waybar, walker,
      # kanshi, portals, GUI apps) while keeping gpu = "amd" (btop-rocm; qwen4
      # uses Nix Mesa RADV independently) and orca-serve = true.
      gui = false;
      gpu = "amd";
      # `orca serve` host (orca.nix): headless serve runtime + CLI (under Xvfb),
      # no desktop app. Pairing is advertised on the LAN address
      # (dotfiles-private: endpoints.serveHosts.fujiwara) for phone clients
      # that are not on the tailnet — orca.nix's pairingAddress.
      orca-serve = true;
    };
    homeConfigurations.chiyari = linuxHome {
      hostname = "chiyari";
      # Headless: no graphical session is planned, so isDesktop stays false and
      # home.nix hands chiyari the headless stack (emacs-nox, no hyprland/waybar,
      # pass-secret-service instead of gnome-keyring).
      gui = false;
      # Carried from the runbook's recommended profile; only matters for the btop
      # build choice. Drop if chiyari has no AMD graphics hardware at all.
      gpu = "amd";
    };
    homeConfigurations.mari = mkHome "aarch64-darwin" {
      hostname = "mari";
      gui = true;
    };

    darwinConfigurations.mari = nix-darwin.lib.darwinSystem {
      system = "aarch64-darwin";
      modules = [
        sops-nix.darwinModules.sops
        ssh-oidc.darwinModules.default
        ({ config, pkgs, lib, ... }: {
          programs.zsh.enable = true;
          nix.enable = true;
          nix.settings.experimental-features = [ "nix-command" "flakes" ];

          # Self-hosted attic binary cache (kube cluster); signing key is public.
          # Same as the Linux boxes (system/etc/nix/nix.custom.conf): pull from the
          # in-cluster Service over WireGuard so Cloudflare's 601 s response ceiling
          # is out of the path. http, not https — the Service is cluster-internal.
          # Assumes nix-darwin manages nix (nix.enable = true). If mari moves to
          # Determinate Nix, relocate this to /etc/determinate like the Linux boxes.
          nix.settings.extra-substituters = [ "http://attic.attic.svc.cluster.local/kube" ];
          nix.settings.extra-trusted-public-keys = [ "kube:YLRejBKnIVKqvZRXBvFR4KmosPZPg9phiM+pRlhbQ+c=" ];
          # Private cache → read token via netrc, rendered as root by sops-nix.
          # The machine name MUST match `extra-substituters' host — netrc matches on
          # host, and a stale `attic.ko.ag` would silently auth the wrong URL.
          sops.secrets.atticPullToken = { };
          sops.templates."attic-netrc".content = "machine attic.attic.svc.cluster.local password ${config.sops.placeholder.atticPullToken}";
          nix.settings.netrc-file = config.sops.templates."attic-netrc".path;

          # Remote builder: Linux boxes delegate aarch64-darwin builds here.
          # The gate's ForceCommand would hijack the non-interactive
          # `nix-store --serve` path if it shared the human `sauyon` login, so
          # the builder connects as the dedicated `nixremote` user, carved out
          # by the ssh-oidc-gate Match block below. Both users must be nix
          # trusted-users. The builders line itself -- address, user, host-key
          # pin -- lives in dotfiles-private (endpoints.nix: nixBuildersLine)
          # and is spliced by system/deploy; the topology is documented in
          # dotfiles-private/docs/darwin-remote-builder.md. Ensure the
          # builder pubkey is in /run/secrets/ssh-oidc-builder-key.pub here.
          nix.settings.trusted-users = [ "sauyon" "nixremote" ];
          system.stateVersion = 6;
          nixpkgs.hostPlatform = "aarch64-darwin";

          environment.etc."sops/age-unused.txt".text = "";
          sops.defaultSopsFile = ./secrets.yaml;
          sops.age.keyFile = "/etc/sops/age-unused.txt";
          sops.age.sshKeyPaths = [ ];
          sops.gnupg.sshKeyPaths = [ ];
          # The device WIF identity, the same one homeConfigurations.mari signs
          # with -- nix/wif-credentials.nix's header says why mari has one
          # identity and not two. What forces this is dropping nix-key from
          # .sops.yaml: the cluster service-account key this used to point at is
          # no longer a recipient of secrets.yaml, so a configuration still
          # aimed at it has nothing left that it can decrypt.
          #
          # The signing key stays in the human's home (0600), and this
          # activation runs as root, which can read it. That is the arrangement
          # gcp-key.json already had, so no new ordering constraint arrives with
          # the switch: both want /Users mounted, neither wants a login session.
          sops.environment = {
            GOOGLE_APPLICATION_CREDENTIALS = "${import ./nix/wif-credentials.nix {
              inherit pkgs lib;
              hostname = "mari";
              keyFile = "/Users/sauyon/.config/ko/wif.pem";
              # Darwin has no TPM at all, which is why home.nix keeps wifTpmHosts
              # as a list separate from wifHosts.
              useTpm = false;
              audience = (import "${dotfiles-private}/endpoints.nix").wifAudience;
            }}";
            # Required by Google's auth library for executable-sourced credentials.
            # The config above is a read-only store path, so this is a constraint,
            # not a risk.
            GOOGLE_EXTERNAL_ACCOUNT_ALLOW_EXECUTABLES = "1";
          };
          # Human key(s). With the OIDC gate active, its always-accept
          # AuthorizedKeysCommand (not this file) decides the publickey stage for
          # the `sauyon` login; the builder carve-out is handled separately
          # (sshOidcBuilderKey, below).
          sops.secrets."ssh-authorized-keys-sauyon" = {
            mode = "0644";
          };

          # ssh-oidc gate. Shared bearer token for the enrollment service;
          # rendered by sops-nix, read by the gate at runtime (never in the store).
          # NOTE: add an `sshOidcToken` key to secrets.yaml (the gate's service token).
          sops.secrets.sshOidcToken = {
            # This is THIS node's signing secret; anyone who can read it can
            # impersonate mari to the enrollment service. The gate runs under
            # ForceCommand as the login user, so restrict it to that user
            # (owner-only 0400) rather than the world-readable 0444 the gate
            # warns about (F6). mari has a single human login (sauyon).
            owner = "sauyon";
            mode = "0400";
          };
          # The remote-builder's PUBLIC key, in its own authorized_keys file, used by
          # the gate's Match-block carve-out for the `nixremote` builder user.
          # NOTE: add an `sshOidcBuilderKey` key to secrets.yaml (the builder pubkey,
          # the same value currently in `mariBuilderKey`'s public half).
          sops.secrets.sshOidcBuilderKey = {
            mode = "0444";
          };

          services.ssh-oidc-gate = {
            enable = true;
            serviceUrl = "https://ssh-oidc.ko.ag";
            tokenFile = config.sops.secrets.sshOidcToken.path;
            # Remote-build carve-out (MANDATORY): the nix daemon connects as `nixremote`
            # and bypasses the ForceCommand gate via this Match block.
            builderMatchUser = "nixremote";
            builderAuthorizedKeysFile = config.sops.secrets.sshOidcBuilderKey.path;
          };

          # Dedicated, no-login builder account the nix daemon SSHes in as;
          # nix-darwin creates it (knownUsers drives dscl). Must be a trusted-user
          # (above) to run builds; the gate carve-out lets its key skip the OIDC
          # ForceCommand.
          users.knownUsers = [ "nixremote" ];
          users.users.nixremote = {
            uid = 541;
            gid = 541;
            home = "/var/empty";
            shell = "/usr/bin/false";
            description = "nix remote builder";
            isHidden = true;
          };
          users.knownGroups = [ "nixremote" ];
          users.groups.nixremote = {
            gid = 541;
            description = "nix remote builder";
          };

          services.openssh = {
            enable = true;
            # The gate module appends AuthenticationMethods/AuthorizedKeysCommand/
            # ForceCommand/ExposeAuthInfo (+ the nixremote Match carve-out) via mkAfter.
            # Keep only host-level policy here; do NOT set AuthorizedKeysFile (the gate
            # sets it to `none` globally and to the builder key inside the Match block).
            extraConfig = ''
              PermitRootLogin no
              PasswordAuthentication no
            '';
          };
        })
      ];
    };

    # Patched tailscaled for the Linux boxes. Tailscale SSH creates a logind
    # session before the user's shell runs, which for a systemd-homed user whose
    # LUKS home is still locked makes logind start user@<uid>.service against
    # homed's fallback home ("/") -- permanently breaking that user manager's
    # unit search path for the rest of the boot. See the patch header.
    #
    # Only `patches` is overridden, deliberately: buildGoModule builds its
    # goModules derivation from src + go.mod/go.sum, and this patch touches a
    # single .go file, so vendoring is unaffected and no vendorHash change is
    # needed. Overriding `src` to a different tailscale release would NOT be
    # safe this way -- goModules would still be built from the original source.
    #
    # Not deployed: system/deploy uses the root-owned distro binaries. A future
    # root-managed package needs a committed content pin before this output may
    # cross that boundary again; tailscaled.service must not name a user build.
    packages.x86_64-linux.tailscale-patched =
      let
        pkgs = nixpkgs.legacyPackages.x86_64-linux;
      in
      pkgs.tailscale.overrideAttrs (old: {
        patches = (old.patches or [ ]) ++ [
          ./patches/tailscale-ssh-skip-logind-session-for-locked-homed-user.patch
        ];
      });
    # cryptomator-cli with liburing and libnuma pulled in as LD_LIBRARY_PATH
    # entries (see ./nix/cryptomator-cli.nix for why). Same wrapper home.nix
    # installs, exposed separately so the wrapper can be built and inspected
    # without evaluating a whole home-manager configuration. Its own
    # installCheckPhase is what asserts the wrap is intact.
    packages.x86_64-linux.cryptomator-cli-wrapped =
      import ./nix/cryptomator-cli.nix {
        pkgs = nixpkgs.legacyPackages.x86_64-linux;
      };
    # Patched forgejo-cli.  Same source as upstream v0.6.0 plus the cross-process
    # refresh-lock patch; the overlay above is the production path, this is for
    # `nix build .#fj` / tests that want the binary in isolation.
    packages.x86_64-linux.fj = import ./nix/forgejo-cli.nix {
      pkgs = nixpkgs.legacyPackages.x86_64-linux;
    };
    packages.aarch64-darwin.fj = import ./nix/forgejo-cli.nix {
      pkgs = nixpkgs.legacyPackages.aarch64-darwin;
    };
    # Native Linux control app for the Logitech PRO X 2/3 Superstrike mouse
    # (see ./nix/superstrike.nix). Also installed (nixGL-wrapped) on desktop
    # Linux hosts in home.nix; exposed here so `nix build .#superstrike` works
    # without evaluating a whole home-manager configuration.
    packages.x86_64-linux.superstrike = import ./nix/superstrike.nix {
      pkgs = nixpkgs.legacyPackages.x86_64-linux;
    };
    # JetKVM CLI & MCP server (binary: jetkvm; see ./nix/jetkvm-cli.nix).
    # Installed across Linux and macOS hosts in home.nix; exposed here so
    # `nix build .#jetkvm-cli` works without evaluating a whole home-manager
    # configuration.
    packages.x86_64-linux.jetkvm-cli = import ./nix/jetkvm-cli.nix {
      pkgs = nixpkgs.legacyPackages.x86_64-linux;
    };
    packages.aarch64-darwin.jetkvm-cli = import ./nix/jetkvm-cli.nix {
      pkgs = nixpkgs.legacyPackages.aarch64-darwin;
    };
    # ko-auth JIT credential broker CLI from kube (images/secguard/cmd/ko-auth;
    # see ./nix/ko-auth.nix). Installed across Linux and macOS hosts in
    # home.nix; exposed here so `nix build .#ko-auth` works without evaluating
    # a whole home-manager configuration.
    packages.x86_64-linux.ko-auth = import ./nix/ko-auth.nix {
      pkgs = nixpkgs.legacyPackages.x86_64-linux;
      inherit kube;
    };
    packages.aarch64-darwin.ko-auth = import ./nix/ko-auth.nix {
      pkgs = nixpkgs.legacyPackages.aarch64-darwin;
      inherit kube;
    };
    # ko-sudo-approve, the PAM step behind phone-approved sudo on fujiwara
    # (./nix/ko-sudo-approve.nix). Not in home.packages: system/deploy builds
    # it and copies it root-owned into /usr/local/libexec.
    packages.x86_64-linux.ko-sudo-approve = import ./nix/ko-sudo-approve.nix {
      pkgs = nixpkgs.legacyPackages.x86_64-linux;
      inherit kube;
    };
    # shiori only needs the workstation keygen subcommand.
    packages.aarch64-darwin.ko-sudo-keygen = import ./nix/ko-sudo-keygen.nix {
      pkgs = nixpkgs.legacyPackages.aarch64-darwin;
      inherit kube;
    };
    # ko-mail JIT-authorized mail CLI from kube (images/mail-gateway/cmd/ko-mail;
    # see ./nix/ko-mail.nix). Installed across Linux and macOS hosts in
    # home.nix; exposed here so `nix build .#ko-mail` works without evaluating
    # a whole home-manager configuration.
    packages.x86_64-linux.ko-mail = import ./nix/ko-mail.nix {
      pkgs = nixpkgs.legacyPackages.x86_64-linux;
      inherit kube;
    };
    packages.aarch64-darwin.ko-mail = import ./nix/ko-mail.nix {
      pkgs = nixpkgs.legacyPackages.aarch64-darwin;
      inherit kube;
    };
    # archive-receipt-gateway + pinned ops/mail-archive supervisor scripts
    # from kube (images/mail-gateway/cmd/archive-receipt-gateway; see
    # ./nix/archive-receipt-gateway.nix). Not in home.packages: installed
    # root-owned on fujiwara by system/deploy for the isolated ko-mail-archive
    # systemd service (disabled by default).
    packages.x86_64-linux.archive-receipt-gateway = import ./nix/archive-receipt-gateway.nix {
      pkgs = nixpkgs.legacyPackages.x86_64-linux;
      inherit kube;
    };
    # `nix develop .#phone`: adb and friends for debugging an Android phone
    # over USB (see ./nix/phone-shell.nix for what is in it and why it is a
    # shell and not part of home.packages). Linux only: the phone gets plugged
    # into the Linux boxes, not mari.
    devShells.x86_64-linux.phone = import ./nix/phone-shell.nix {
      pkgs = nixpkgs.legacyPackages.x86_64-linux;
    };
  };
}
