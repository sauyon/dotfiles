{ pkgs, ... }:

let
  rules = pkgs.writeText "ko-panic-host.nft" (builtins.readFile ./panic_host_lockdown.nft);

  common = ''
    set -uo pipefail
    rc=0
    ${pkgs.systemd}/bin/loginctl --no-ask-password lock-sessions || rc=1
    ${pkgs.nftables}/bin/nft -f ${rules} || rc=1
  '';

  poweroffScriptText = ''
    ${common}
    ${pkgs.systemd}/bin/systemctl --no-ask-password poweroff || rc=1
    exit "$rc"
  '';
  noPoweroffScriptText = ''
    ${common}
    exit "$rc"
  '';

  poweroffScript = pkgs.writeShellScript "ko-panic-host" poweroffScriptText;
  noPoweroffScript = pkgs.writeShellScript "ko-panic-host-nopoweroff" noPoweroffScriptText;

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
    ProtectKernelModules=true
    ProtectControlGroups=true
    CapabilityBoundingSet=CAP_NET_ADMIN
    RestrictAddressFamilies=AF_UNIX AF_NETLINK
    SystemCallFilter=@system-service
    SystemCallErrorNumber=EPERM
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
  inherit package polkitRule poweroffUnit noPoweroffUnit poweroffScriptText noPoweroffScriptText;
}
