# Darwin workstation build. Keep the Linux PAM derivation and its pin separate.
{ pkgs, kube }:

pkgs.buildGoModule {
  pname = "ko-sudo-keygen";
  version = "0.1.0";
  src = "${kube}/images/secguard";
  vendorHash = (import ./ko-auth.nix { inherit pkgs kube; }).vendorHash;
  subPackages = [ "cmd/ko-sudo-approve" ];
  env.CGO_ENABLED = "0";
  env.GOTOOLCHAIN = "local";
  # Darwin's stat mode is uint16. The Linux policy check expects uint32.
  postPatch = ''
    substituteInPlace internal/hostsudo/hostsudo.go \
      --replace-fail 'validDeviceKeysRawMode(st.Mode)' 'validDeviceKeysRawMode(uint32(st.Mode))'
  '';
  # PAM fixtures depend on Linux /proc. Only expose keygen on Darwin.
  doCheck = false;
  nativeBuildInputs = [ pkgs.makeWrapper ];
  postInstall = ''
    mkdir -p "$out/libexec"
    mv "$out/bin/ko-sudo-approve" "$out/libexec/"
    makeWrapper "$out/libexec/ko-sudo-approve" "$out/bin/ko-sudo-keygen" --add-flags keygen
  '';
}
