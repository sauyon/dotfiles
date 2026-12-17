# ko-mail: JIT-authorized mail CLI from kube (images/mail-gateway/cmd/ko-mail).
#
# Talks to mail-gateway over HTTPS using short-lived RS256 OIDC JWTs minted by
# ko-auth, without touching mail credentials or KO_AUTH_SECRET_FILE directly.
# Built as a static zero-CGO Go binary from the pinned `kube` flake input
# (private repo on forge.ko.ag, fetched via the same git credential path as
# dotfiles-private).
{ pkgs, kube }:

pkgs.buildGoModule {
  pname = "ko-mail";
  version = "0.1.0";

  # Scope the derivation's source strictly to images/mail-gateway so only the
  # Go module tree (and not the rest of kube) enters the build input closure.
  src = "${kube}/images/mail-gateway";

  vendorHash = "sha256-9lMQHbaI8xx6FanfHc7NlOEjdshJ58D8d4Xw8f6A8EU=";

  subPackages = [ "cmd/ko-mail" ];

  env.CGO_ENABLED = "0";
  env.GOTOOLCHAIN = "local";

  # pkgs.buildGoModule sets GOFLAGS="-mod=vendor -trimpath" by default;
  # installCheckPhase verifies -trimpath=true is recorded in build info.
  ldflags = [
    "-s"
    "-w"
  ];

  # Full unit/integration test suite runs in the kube repo CI;
  # installCheckPhase below verifies the built CLI itself.
  doCheck = false;

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck

    build_info=$(go version -m "$out/bin/ko-mail")
    case "$build_info" in
      *"-trimpath=true"*) ;;
      *)
        echo "ko-mail binary was not built with -trimpath" >&2
        echo "$build_info" >&2
        exit 1
        ;;
    esac

    help_out=$("$out/bin/ko-mail" --help 2>&1)
    for sub in mailboxes list search read thread send revoke; do
      case "$help_out" in
        *"$sub"*) ;;
        *)
          echo "ko-mail --help missing expected subcommand '$sub'" >&2
          echo "$help_out" >&2
          exit 1
          ;;
      esac
    done

    runHook postInstallCheck
  '';

  meta = {
    description = "JIT-authorized mail CLI for mail-gateway via ko-auth";
    homepage = "https://forge.ko.ag/sauyon/kube";
    license = pkgs.lib.licenses.mit;
    mainProgram = "ko-mail";
    platforms = pkgs.lib.platforms.unix;
  };
}
