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

  # Scope the derivation's source to the two Go trees it needs, so the rest
  # of kube stays out of the build input closure: images/mail-gateway, and
  # images/secguard/pqjose, which its go.mod replaces in as ../secguard/pqjose.
  src = pkgs.runCommand "ko-mail-src" { } ''
    mkdir -p $out/secguard
    cp -r ${kube}/images/mail-gateway $out/mail-gateway
    cp -r ${kube}/images/secguard/pqjose $out/secguard/pqjose
  '';
  modRoot = "mail-gateway";

  vendorHash = "sha256-zQO6S8cTjViyJ+ROlYKCrBkmXZZVSjTbxJ/YFkf9zBk=";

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
    for tok in mailboxes list search read thread send revoke "archive-receipts (inspect | read)" --from --reason KO_MAIL_DRAFT_TOKEN_FILE KO_MAIL_ARCHIVE_DIR; do
      case "$help_out" in
        *"$tok"*) ;;
        *)
          echo "ko-mail --help missing expected token '$tok'" >&2
          echo "$help_out" >&2
          exit 1
          ;;
      esac
    done

    send_help=$("$out/bin/ko-mail" send --help 2>&1 || true)
    for tok in -from -reason -body-file -body-stdin -to -subject -in-reply-to; do
      case "$send_help" in
        *"$tok"*) ;;
        *)
          echo "ko-mail send --help missing expected token '$tok'" >&2
          echo "$send_help" >&2
          exit 1
          ;;
      esac
    done

    check_tmp=$(mktemp -d)
    trap 'rm -rf "$check_tmp"' EXIT
    printf 'hello world\n' > "$check_tmp/body.txt"
    printf '#!/bin/sh\ntouch "%s/ko-auth-called"\nexit 99\n' "$check_tmp" > "$check_tmp/ko-auth-spy"
    chmod 0700 "$check_tmp/ko-auth-spy"

    assert_fail_contains() {
      local desc="$1"
      local expected_rc="$2"
      local expected="$3"
      shift 3
      local cmd_out=""
      local rc=0
      cmd_out=$(HOME="$check_tmp" XDG_RUNTIME_DIR="$check_tmp" XDG_CONFIG_HOME="$check_tmp/xdg" KO_AUTH_BIN="$check_tmp/ko-auth-spy" KO_MAIL_URL="http://non-loopback.invalid" "$out/bin/ko-mail" "$@" 2>&1) || rc=$?
      if [ "$rc" -ne "$expected_rc" ]; then
        echo "ko-mail installCheck failed ($desc): expected exit $expected_rc, got $rc" >&2
        echo "$cmd_out" >&2
        exit 1
      fi
      case "$cmd_out" in
        *"$expected"*) ;;
        *)
          echo "ko-mail installCheck failed ($desc): output missing '$expected'" >&2
          echo "$cmd_out" >&2
          exit 1
          ;;
      esac
    }

    # required non-empty --reason enforcement (zero network/auth calls)
    assert_fail_contains "send missing reason" 2 "--reason is required" \
      send --to recipient@example.com --subject "Check" --body-file "$check_tmp/body.txt"
    assert_fail_contains "send empty reason" 2 "--reason is required" \
      send --to recipient@example.com --subject "Check" --reason "" --body-file "$check_tmp/body.txt"
    assert_fail_contains "send blank reason" 2 "--reason is required" \
      send --to recipient@example.com --subject "Check" --reason "   " --body-file "$check_tmp/body.txt"
    assert_fail_contains "mailboxes missing reason" 2 "--reason is required" \
      mailboxes

    # --from addr-spec fail-closed validation
    assert_fail_contains "send blank from" 1 "from:" \
      send --from "   " --to recipient@example.com --subject "Check" --reason "installCheck" --body-file "$check_tmp/body.txt"
    assert_fail_contains "send invalid from" 1 "from:" \
      send --from "not-an-email" --to recipient@example.com --subject "Check" --reason "installCheck" --body-file "$check_tmp/body.txt"
    assert_fail_contains "send whitespace from" 1 "from:" \
      send --from "bad addr@example.com" --to recipient@example.com --subject "Check" --reason "installCheck" --body-file "$check_tmp/body.txt"

    # sensitive argv rejection (including --draft-token)
    assert_fail_contains "reject --draft-token on argv" 2 "refusing sensitive value on argv" \
      --draft-token=dummy

    # draft-token file fail-closed checks
    assert_fail_contains "missing draft token file" 1 "open draft token file" \
      send --from alias@example.com --to recipient@example.com --subject "Check" --reason "installCheck" --body-file "$check_tmp/body.txt"

    printf 'dummy-draft-token\n' > "$check_tmp/loose-token"
    chmod 0644 "$check_tmp/loose-token"
    KO_MAIL_DRAFT_TOKEN_FILE="$check_tmp/loose-token" \
      assert_fail_contains "permissive 0644 draft token file" 1 "overly permissive mode" \
      send --from alias@example.com --to recipient@example.com --subject "Check" --reason "installCheck" --body-file "$check_tmp/body.txt"

    printf 'dummy-draft-token\n' > "$check_tmp/valid-token"
    chmod 0600 "$check_tmp/valid-token"
    ln -s "$check_tmp/valid-token" "$check_tmp/link-token"
    KO_MAIL_DRAFT_TOKEN_FILE="$check_tmp/link-token" \
      assert_fail_contains "symlink draft token file" 1 "open draft token file" \
      send --from alias@example.com --to recipient@example.com --subject "Check" --reason "installCheck" --body-file "$check_tmp/body.txt"

    KO_MAIL_DRAFT_TOKEN_FILE="$check_tmp/valid-token" \
      assert_fail_contains "valid 0600 draft token reaches gateway URL guard" 1 "refusing plaintext http:// KO_MAIL_URL" \
      send --from alias@example.com --to recipient@example.com --subject "Check" --reason "installCheck" --body-file "$check_tmp/body.txt"

    # archive-receipts --help exits 0 offline without reading identity files or contacting Secguard
    ar_help=$(HOME="$check_tmp" XDG_RUNTIME_DIR="$check_tmp" XDG_CONFIG_HOME="$check_tmp/xdg" KO_AUTH_BIN="$check_tmp/ko-auth-spy" "$out/bin/ko-mail" archive-receipts --help 2>&1)
    for tok in "Usage: ko-mail archive-receipts (inspect | read) --reason" "inspect" "read" "127.0.0.1:19443" "secguard.up.railway.app"; do
      case "$ar_help" in
        *"$tok"*) ;;
        *)
          echo "ko-mail archive-receipts --help missing expected token '$tok'" >&2
          echo "$ar_help" >&2
          exit 1
          ;;
      esac
    done

    # archive-receipts fails closed offline on bad usage/reason or missing/permissive ~/.config/ko/archive identity files
    assert_fail_contains "archive-receipts missing args" 2 "usage: ko-mail archive-receipts inspect|read --reason" \
      archive-receipts
    assert_fail_contains "archive-receipts short reason" 2 "archive reason must be at least 10 characters" \
      archive-receipts inspect --reason "too short"
    assert_fail_contains "archive-receipts missing archive identity dir" 1 "archive identity directory unavailable" \
      archive-receipts inspect --reason "installCheck offline archive probe"

    mkdir -p "$check_tmp/archive-perm"
    chmod 0755 "$check_tmp/archive-perm"
    KO_MAIL_ARCHIVE_DIR="$check_tmp/archive-perm" \
      assert_fail_contains "archive-receipts permissive 0755 archive dir" 1 "overly permissive mode" \
      archive-receipts inspect --reason "installCheck offline archive probe"

    mkdir -p "$check_tmp/archive-empty"
    chmod 0700 "$check_tmp/archive-empty"
    KO_MAIL_ARCHIVE_DIR="$check_tmp/archive-empty" \
      assert_fail_contains "archive-receipts missing client cert in 0700 dir" 1 "open archive client certificate" \
      archive-receipts inspect --reason "installCheck offline archive probe"

    mkdir -p "$check_tmp/archive-loose-cert"
    chmod 0700 "$check_tmp/archive-loose-cert"
    printf 'dummy\n' > "$check_tmp/archive-loose-cert/keiki-client.crt"
    chmod 0666 "$check_tmp/archive-loose-cert/keiki-client.crt"
    KO_MAIL_ARCHIVE_DIR="$check_tmp/archive-loose-cert" \
      assert_fail_contains "archive-receipts world-writable client cert refused" 1 "overly permissive mode" \
      archive-receipts inspect --reason "installCheck offline archive probe"

    if [ -e "$check_tmp/ko-auth-called" ]; then
      echo "ko-mail installCheck failed: ko-auth spy was invoked during offline fail-closed checks" >&2
      exit 1
    fi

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
