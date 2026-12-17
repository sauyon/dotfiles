# ko-auth: JIT credential broker CLI from kube (images/secguard/cmd/ko-auth).
#
# Replaces static long-lived workstation cloud/cluster keys with 1-tap
# phone-approved, time-bounded sessions backed by short-lived RS256 OIDC JWTs
# minted by ko-secguard. Built as a static zero-CGO Go binary from the pinned
# `kube` flake input (private repo on forge.ko.ag, fetched via the same git
# credential path as dotfiles-private).
{ pkgs, kube }:

pkgs.buildGoModule {
  pname = "ko-auth";
  version = "0.1.0";

  # Scope the derivation's source strictly to images/secguard so only the Go
  # module tree (and not the rest of kube) enters the build input closure.
  src = "${kube}/images/secguard";

  vendorHash = "sha256-W/+5x98CxnFzanDvfBoB6ZCKqV5yUe/ZXTypEycPWEY=";

  subPackages = [ "cmd/ko-auth" ];

  env.CGO_ENABLED = "0";
  env.GOTOOLCHAIN = "local";

  # pkgs.buildGoModule sets GOFLAGS="-mod=vendor -trimpath" by default;
  # installCheckPhase verifies -trimpath=true is recorded in build info.
  ldflags = [
    "-s"
    "-w"
  ];

  # Full integration test suite (including httptest loopback harnesses) runs in
  # the kube repo CI; installCheckPhase below verifies the built CLI itself.
  doCheck = false;

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck

    build_info=$(go version -m "$out/bin/ko-auth")
    case "$build_info" in
      *"-trimpath=true"*) ;;
      *)
        echo "ko-auth binary was not built with -trimpath" >&2
        echo "$build_info" >&2
        exit 1
        ;;
    esac

    help_out=$("$out/bin/ko-auth" --help 2>&1)
    for sub in request gcp-exec kube-exec mail-exec token status revoke; do
      case "$help_out" in
        *"$sub"*) ;;
        *)
          echo "ko-auth --help missing expected subcommand '$sub'" >&2
          echo "$help_out" >&2
          exit 1
          ;;
      esac
    done

    runHook postInstallCheck
  '';

  meta = {
    description = "JIT credential broker CLI for phone-approved GCP WIF and Kubernetes OIDC sessions";
    homepage = "https://forge.ko.ag/sauyon/kube";
    license = pkgs.lib.licenses.mit;
    mainProgram = "ko-auth";
    platforms = pkgs.lib.platforms.unix;
  };
}
