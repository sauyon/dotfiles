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

  vendorHash = "sha256-q9w3/7PTWz3BdrMcuwIDphdctokpmUCyq+NpOwXrMko=";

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
    for tok in request gcp-config gcp-exec device-jwks-changed kube-exec mail-exec token status revoke "node-deploy request" "node-deploy dispatch" "node-deploy status" kube:secrets kube:breakglass gcp:admin kms:decrypt --namespace "kube:read|kube:view auto-approve silently" "ML-DSA-65 host proof"; do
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

    for sub in gcp-config gcp-exec device-jwks-changed; do
      sub_out=$("$out/bin/ko-auth" "$sub" --help 2>&1 || true)
      case "$sub_out" in
        *"Usage of $sub:"*) ;;
        *)
          echo "ko-auth $sub --help missing usage" >&2
          echo "$sub_out" >&2
          exit 1
          ;;
      esac
    done

    gcp_exec_help=$("$out/bin/ko-auth" gcp-exec --help 2>&1 || true)
    for tok in -scope gcp:admin kms:decrypt; do
      case "$gcp_exec_help" in
        *"$tok"*) ;;
        *)
          echo "ko-auth gcp-exec --help missing expected token '$tok'" >&2
          echo "$gcp_exec_help" >&2
          exit 1
          ;;
      esac
    done

    gcp_config_help=$("$out/bin/ko-auth" gcp-config --help 2>&1 || true)
    for tok in -scope -audience gcp:admin kms:decrypt; do
      case "$gcp_config_help" in
        *"$tok"*) ;;
        *)
          echo "ko-auth gcp-config --help missing expected token '$tok'" >&2
          echo "$gcp_config_help" >&2
          exit 1
          ;;
      esac
    done

    device_jwks_help=$("$out/bin/ko-auth" device-jwks-changed --help 2>&1 || true)
    for tok in -before-sha256 -before-kids -mode -reason; do
      case "$device_jwks_help" in
        *"$tok"*) ;;
        *)
          echo "ko-auth device-jwks-changed --help missing expected token '$tok'" >&2
          echo "$device_jwks_help" >&2
          exit 1
          ;;
      esac
    done

    for nd_sub in request dispatch status; do
      nd_out=$("$out/bin/ko-auth" node-deploy "$nd_sub" --help 2>&1 || true)
      case "$nd_out" in
        *"Usage of node-deploy $nd_sub:"*) ;;
        *)
          echo "ko-auth node-deploy $nd_sub --help missing usage" >&2
          echo "$nd_out" >&2
          exit 1
          ;;
      esac
    done

    nd_req_help=$("$out/bin/ko-auth" node-deploy request --help 2>&1 || true)
    for tok in -commit -nodes -action -allow-reboot -modifies-deploy-verifier -reason -ttl; do
      case "$nd_req_help" in
        *"$tok"*) ;;
        *)
          echo "ko-auth node-deploy request --help missing expected token '$tok'" >&2
          echo "$nd_req_help" >&2
          exit 1
          ;;
      esac
    done

    nd_disp_help=$("$out/bin/ko-auth" node-deploy dispatch --help 2>&1 || true)
    for tok in -rollout -node; do
      case "$nd_disp_help" in
        *"$tok"*) ;;
        *)
          echo "ko-auth node-deploy dispatch --help missing expected token '$tok'" >&2
          echo "$nd_disp_help" >&2
          exit 1
          ;;
      esac
    done

    nd_stat_help=$("$out/bin/ko-auth" node-deploy status --help 2>&1 || true)
    case "$nd_stat_help" in
      *"-rollout"*) ;;
      *)
        echo "ko-auth node-deploy status --help missing expected token '-rollout'" >&2
        echo "$nd_stat_help" >&2
        exit 1
        ;;
    esac

    for scope in gcp:admin kms:decrypt; do
      config_out=$("$out/bin/ko-auth" gcp-config --scope "$scope" \
        --audience //iam.googleapis.com/projects/123456789/locations/global/workloadIdentityPools/ko-auth/providers/secguard 2>&1) || {
        echo "ko-auth gcp-config --scope $scope failed offline" >&2
        echo "$config_out" >&2
        exit 1
      }
      for tok in external_account "ko-auth gcp-exec --scope $scope" /v1/gcp/token token_info_url /v1/gcp/introspect; do
        case "$config_out" in
          *"$tok"*) ;;
          *)
            echo "ko-auth gcp-config --scope $scope output missing '$tok'" >&2
            echo "$config_out" >&2
            exit 1
            ;;
        esac
      done
      case "$config_out" in
        *service_account_impersonation_url*)
          echo "ko-auth gcp-config --scope $scope unexpectedly enabled client-side service account impersonation" >&2
          echo "$config_out" >&2
          exit 1
          ;;
      esac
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

    # gcp-config accepts only a canonical HTTPS origin, before any network access
    for broker_url in 'HTTPS://broker.example' 'https://broker.example?q=1'; do
      assert_fail_contains "gcp-config rejects malformed broker URL $broker_url" \
        "invalid --broker-url" \
        gcp-config --scope gcp:admin \
        --audience //iam.googleapis.com/projects/123456789/locations/global/workloadIdentityPools/ko-auth/providers/secguard \
        --broker-url "$broker_url"
    done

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
    assert_fail_contains "gcp-exec gcp:admin fails closed without cached session" \
      "ko-auth request --target gcp --scope gcp:admin --reason" \
      gcp-exec --scope gcp:admin
    assert_fail_contains "gcp-exec kms:decrypt fails closed without cached session" \
      "ko-auth request --target gcp --scope kms:decrypt --reason" \
      gcp-exec --scope kms:decrypt
    assert_fail_contains "device-jwks-changed requires reason before network access" \
      "--reason is required" \
      device-jwks-changed --before-sha256 deadbeef --mode gcp-admin
    assert_fail_contains "device-jwks-changed rejects invalid mode before network access" \
      "invalid --mode" \
      device-jwks-changed --before-sha256 deadbeef --mode invalid --reason installCheck

    assert_fail_contains "kube-exec kube:view fails closed without cached session" \
      "ko-auth request --target kube --scope kube:view --reason" \
      kube-exec --scope kube:view
    assert_fail_contains "kube-exec kube:secrets fails closed without cached session" \
      "ko-auth request --target kube --scope kube:secrets --namespace default --reason" \
      kube-exec --scope kube:secrets --namespace default
    assert_fail_contains "kube-exec kube:breakglass fails closed without cached session" \
      "ko-auth request --target kube --scope kube:breakglass --reason" \
      kube-exec --scope kube:breakglass

    # node-deploy offline fail-closed validation
    assert_fail_contains "node-deploy requires subcommand" \
      "subcommand required: request, dispatch, or status" \
      node-deploy
    assert_fail_contains "node-deploy request rejects unknown node before network access" \
      "unknown cluster node" \
      node-deploy request --commit 0000000000000000000000000000000000000000 --nodes bogus-node --reason installCheck
    assert_fail_contains "node-deploy request rejects bad commit SHA before network access" \
      "40 lowercase hex characters" \
      node-deploy request --commit deadbeef --nodes keine --reason installCheck
    assert_fail_contains "node-deploy request requires reason before network access" \
      "--reason is required" \
      node-deploy request --commit 0000000000000000000000000000000000000000 --nodes keine
    assert_fail_contains "node-deploy dispatch requires rollout and node" \
      "--rollout and --node are required" \
      node-deploy dispatch
    assert_fail_contains "node-deploy status requires rollout" \
      "--rollout is required" \
      node-deploy status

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
