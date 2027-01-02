# archive-receipt-gateway: isolated loopback mTLS mail-archive receipt gateway
# and its disabled-by-default pipe supervisor from kube
# (images/mail-gateway/cmd/archive-receipt-gateway + ops/mail-archive/*.py).
#
# Built as a static zero-CGO Go binary from the pinned `kube` flake input,
# sharing the exact images/mail-gateway module tree and vendorHash with
# ./ko-mail.nix. Not in home.packages: system/deploy copies the static binary
# and supervisor scripts root-owned into /usr/local/libexec/ko-mail-archive/ on
# fujiwara for the disabled-by-default ko-mail-archive-gateway.service.
{ pkgs, kube }:

let
  koMail = import ./ko-mail.nix { inherit pkgs kube; };
in
pkgs.buildGoModule {
  pname = "archive-receipt-gateway";
  version = "0.1.0";

  src = koMail.src;
  modRoot = "mail-gateway";
  vendorHash = koMail.vendorHash;

  subPackages = [ "cmd/archive-receipt-gateway" ];

  env.CGO_ENABLED = "0";
  env.GOTOOLCHAIN = "local";

  ldflags = [
    "-s"
    "-w"
  ];

  # Full unit and E2E suites run in the kube repo CI; installCheckPhase below
  # verifies the static binary and bundled supervisor fail closed by default.
  doCheck = false;

  postInstall = ''
    install -Dm755 ${kube}/ops/mail-archive/archive_gateway_supervisor.py \
      "$out/libexec/ko-mail-archive/archive_gateway_supervisor.py"
    install -Dm755 ${kube}/ops/mail-archive/keiki_principal.py \
      "$out/libexec/ko-mail-archive/keiki_principal.py"
  '';

  nativeInstallCheckInputs = [ pkgs.python3 ];
  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck

    build_info=$(go version -m "$out/bin/archive-receipt-gateway")
    case "$build_info" in
      *"-trimpath=true"*) ;;
      *)
        echo "archive-receipt-gateway binary was not built with -trimpath" >&2
        echo "$build_info" >&2
        exit 1
        ;;
    esac

    if ldd "$out/bin/archive-receipt-gateway" >/dev/null 2>&1; then
      echo "archive-receipt-gateway is dynamically linked; isolated service binary must be static" >&2
      exit 1
    fi

    # Gateway refuses empty or disabled stdin configuration fail-closed.
    for payload in "" '{"Enabled":false}'; do
      rc=0
      gw_out=$(printf '%s' "$payload" | "$out/bin/archive-receipt-gateway" 2>&1) || rc=$?
      if [ "$rc" -ne 1 ]; then
        echo "archive-receipt-gateway failed to refuse payload '$payload' with rc=1 (got rc=$rc)" >&2
        echo "$gw_out" >&2
        exit 1
      fi
      case "$gw_out" in
        *"archive receipt gateway refused startup or stopped"*) ;;
        *)
          echo "archive-receipt-gateway unexpected output for '$payload': $gw_out" >&2
          exit 1
          ;;
      esac
    done

    # Supervisor stays disabled by default (rc=2 without --enable or enabled:true).
    sup="$out/libexec/ko-mail-archive/archive_gateway_supervisor.py"
    rc=0
    sup_out=$(printf '{"enabled":false}' | python3 -B "$sup" 2>&1) || rc=$?
    if [ "$rc" -ne 2 ]; then
      echo "archive_gateway_supervisor.py expected rc=2 when disabled, got rc=$rc" >&2
      echo "$sup_out" >&2
      exit 1
    fi

    rc=0
    sup_out=$(printf '{"enabled":true}' | python3 -B "$sup" 2>&1) || rc=$?
    if [ "$rc" -ne 2 ]; then
      echo "archive_gateway_supervisor.py expected rc=2 without --enable, got rc=$rc" >&2
      echo "$sup_out" >&2
      exit 1
    fi

    python3 -B "$out/libexec/ko-mail-archive/keiki_principal.py" --help >/dev/null

    runHook postInstallCheck
  '';

  meta = {
    description = "Isolated loopback mTLS mail-archive receipt gateway and pipe supervisor";
    homepage = "https://forge.ko.ag/sauyon/kube";
    license = pkgs.lib.licenses.mit;
    mainProgram = "archive-receipt-gateway";
    platforms = pkgs.lib.platforms.linux;
  };
}
