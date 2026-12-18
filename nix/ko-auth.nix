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

  vendorHash = "sha256-GrMrkUay8Zsv8H6n8cp/MlVOPm1nmmBqnUTgGlHlSA0=";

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
    for tok in request gcp-exec kube-exec mail-exec token status revoke kube:secrets kube:breakglass --namespace; do
      case "$help_out" in
        *"$tok"*) ;;
        *)
          echo "ko-auth --help missing expected token '$tok'" >&2
          echo "$help_out" >&2
          exit 1
          ;;
      esac
    done

    for sub in request kube-exec token; do
      sub_out=$("$out/bin/ko-auth" "$sub" --help 2>&1 || true)
      for tok in -namespace kube:secrets kube:breakglass; do
        case "$sub_out" in
          *"$tok"*) ;;
          *)
            echo "ko-auth $sub --help missing expected token '$tok'" >&2
            echo "$sub_out" >&2
            exit 1
            ;;
        esac
      done
    done

    check_tmp=$(mktemp -d)
    # On Linux the CLI refuses a session cache that is not RAM-backed
    # (tmpfs/ramfs), so point it at a fresh subdirectory of the sandbox's
    # /dev/shm (never /dev/shm itself: the CLI would chmod it to 0700, or
    # refuse it as root-owned). macOS has no tmpfs check and no /dev/shm.
    if [ -d /dev/shm ] && [ -w /dev/shm ]; then
      cache_dir=$(mktemp -d /dev/shm/ko-auth-installcheck.XXXXXX)
    else
      cache_dir="$check_tmp/cache"
    fi
    trap 'rm -rf "$check_tmp" "$cache_dir"' EXIT
    printf 'installcheck-dummy-secret\n' > "$check_tmp/secret"
    chmod 0600 "$check_tmp/secret"

    assert_fail_contains() {
      local desc="$1"
      local expected="$2"
      shift 2
      local cmd_out=""
      local rc=0
      cmd_out=$(HOME="$check_tmp" XDG_RUNTIME_DIR="$check_tmp" KO_AUTH_CACHE_DIR="$cache_dir" KO_AUTH_SECRET_FILE="$check_tmp/secret" "$out/bin/ko-auth" "$@" 2>&1) || rc=$?
      if [ "$rc" -eq 0 ]; then
        echo "ko-auth installCheck failed ($desc): expected non-zero exit, got 0" >&2
        echo "$cmd_out" >&2
        exit 1
      fi
      case "$cmd_out" in
        *"$expected"*) ;;
        *)
          echo "ko-auth installCheck failed ($desc): output missing '$expected'" >&2
          echo "$cmd_out" >&2
          exit 1
          ;;
      esac
    }

    # kube:secrets + --namespace and kube:breakglass validation
    assert_fail_contains "request kube:secrets missing namespace" \
      "--namespace is required for scope kube:secrets" \
      request --target kube --scope kube:secrets --reason "installCheck"
    assert_fail_contains "request kube:secrets invalid namespace" \
      "invalid --namespace" \
      request --target kube --scope kube:secrets --namespace Bad_NS --reason "installCheck"
    assert_fail_contains "request kube:breakglass rejects namespace" \
      "--namespace is only permitted for scope kube:secrets" \
      request --target kube --scope kube:breakglass --namespace default --reason "installCheck"
    assert_fail_contains "kube-exec kube:secrets missing namespace" \
      "--namespace is required for scope kube:secrets" \
      kube-exec --scope kube:secrets
    assert_fail_contains "kube-exec kube:breakglass rejects namespace" \
      "--namespace is only permitted for scope kube:secrets" \
      kube-exec --scope kube:breakglass --namespace default

    # explicit non-empty --reason enforcement
    assert_fail_contains "request missing reason" \
      "--reason is required" \
      request --target kube --scope kube:view
    assert_fail_contains "request blank reason" \
      "--reason is required" \
      request --target kube --scope kube:view --reason "   "
    assert_fail_contains "mail-exec missing reason" \
      "--reason is required" \
      mail-exec --scope mail:read
    assert_fail_contains "mail-exec blank reason" \
      "--reason is required" \
      mail-exec --scope mail:read --reason "   "

    # fail-closed gcp-exec / kube-exec with no cached session
    assert_fail_contains "gcp-exec fails closed without cached session" \
      "ko-auth request --target gcp --scope tf:plan --reason" \
      gcp-exec --scope tf:plan
    assert_fail_contains "kube-exec kube:view fails closed without cached session" \
      "ko-auth request --target kube --scope kube:view --reason" \
      kube-exec --scope kube:view
    assert_fail_contains "kube-exec kube:secrets fails closed without cached session" \
      "ko-auth request --target kube --scope kube:secrets --namespace default --reason" \
      kube-exec --scope kube:secrets --namespace default
    assert_fail_contains "kube-exec kube:breakglass fails closed without cached session" \
      "ko-auth request --target kube --scope kube:breakglass --reason" \
      kube-exec --scope kube:breakglass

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
