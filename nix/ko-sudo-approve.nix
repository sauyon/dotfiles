# ko-sudo-approve: the PAM step behind phone-approved sudo on fujiwara
# (kube images/secguard/cmd/ko-sudo-approve; protocol in kube docs/ko-auth.md
# "host:sudo", runbook in ../docs/phone-approved-sudo.md).
#
# Static, zero-CGO, from the same pinned `kube` input and module as ko-auth, so
# the vendorHash is shared. system/deploy COPIES the binary to
# /usr/local/libexec/ko-sudo-approve (root:root 0755) rather than linking into
# the store: the PAM stack must keep working if this store path is GC'd, and
# the copy is what /etc/pam.d/sudo names.
{ pkgs, kube }:

pkgs.buildGoModule {
  pname = "ko-sudo-approve";
  version = "0.1.0";
  src = "${kube}/images/secguard";
  vendorHash = (import ./ko-auth.nix { inherit pkgs kube; }).vendorHash;
  subPackages = [ "cmd/ko-sudo-approve" ];
  env.CGO_ENABLED = "0";
  env.GOTOOLCHAIN = "local";
  ldflags = [ "-s" "-w" ];
  patches = [ ../patches/ko-sudo-password-fallback.patch ];
  # Exercise the patched gate against stub secguard and fake /proc.
  doCheck = true;
  # The upstream prompt fixtures assume an FHS root home and executable.
  preCheck = ''
    substituteInPlace cmd/ko-sudo-approve/main_test.go \
      --replace-fail '::/root:' '::/etc:' \
      --replace-fail 'Cwd: "/root"' 'Cwd: "/etc"' \
      --replace-fail 'os.Symlink("/usr/bin/true",' 'os.Symlink("${pkgs.coreutils}/bin/true",'
  '';

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    if ldd "$out/bin/ko-sudo-approve" >/dev/null 2>&1; then
      echo "ko-sudo-approve is dynamically linked; PAM must not depend on /nix libs" >&2
      exit 1
    fi
    help_out=$("$out/bin/ko-sudo-approve" --help 2>&1)
    case "$help_out" in *keygen*check*|*check*keygen*) ;; *) echo "$help_out" >&2; exit 1 ;; esac
    # Outside pam_exec (not root, no PAM_TYPE) it must refuse, never approve.
    if "$out/bin/ko-sudo-approve" >/dev/null 2>&1; then
      echo "ko-sudo-approve exited 0 outside PAM" >&2
      exit 1
    fi
    runHook postInstallCheck
  '';
}
