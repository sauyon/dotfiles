{ pkgs, ... }:

let
  rules = pkgs.writeText "ko-panic-host.nft" (builtins.readFile ./panic_host_lockdown.nft);

  common = ''
    set -euo pipefail
    ${pkgs.systemd}/bin/loginctl --no-ask-password lock-sessions
    ${pkgs.nftables}/bin/nft -f ${rules}
  '';

  poweroffScript = pkgs.writeShellScript "ko-panic-host" ''
    ${common}
    ${pkgs.systemd}/bin/systemctl --no-ask-password poweroff
  '';
  noPoweroffScript = pkgs.writeShellScript "ko-panic-host-nopoweroff" common;

  unit = description: script: pkgs.writeText description ''
    [Unit]
    Description=${description}
    After=local-fs.target

    [Service]
    Type=oneshot
    User=root
    ExecStart=${script}
    NoNewPrivileges=true
    ProtectHome=tmpfs
    PrivateTmp=true
    PrivateDevices=true
    ProtectSystem=strict
    ProtectKernelTunables=true
    ProtectControlGroups=true
    RestrictAddressFamilies=AF_UNIX AF_NETLINK
  '';

  poweroffUnit = unit "ko-panic-host" poweroffScript;
  noPoweroffUnit = unit "ko-panic-host-nopoweroff" noPoweroffScript;

  polkitRule = pkgs.writeText "50-ko-panic-host.rules" ''
    polkit.addRule(function(action, subject) {
      if (action.id == "org.freedesktop.systemd1.manage-units" &&
          subject.user == "sauyon" &&
          action.lookup("verb") == "start" &&
          (action.lookup("unit") == "ko-panic-host.service" ||
           action.lookup("unit") == "ko-panic-host-nopoweroff.service")) {
        return polkit.Result.YES;
      }
    });
  '';

  package = pkgs.linkFarm "ko-panic-host" [
    { name = "ko-panic-host.service"; path = poweroffUnit; }
    { name = "ko-panic-host-nopoweroff.service"; path = noPoweroffUnit; }
    { name = "50-ko-panic-host.rules"; path = polkitRule; }
    { name = "panic_host_lockdown.nft"; path = rules; }
  ];
in {
  inherit package polkitRule poweroffUnit noPoweroffUnit;
}
