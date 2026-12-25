{ pkgs, deadlineSeconds ? 120, finishedFile ? "/run/user/1000/ko-panic-host-finished", ... }:

let
  rules = pkgs.writeText "ko-panic-host.nft" (builtins.readFile ./panic_host_lockdown.nft);

  common = ''
    set -uo pipefail
    rc=0
    ${pkgs.nftables}/bin/nft -f ${rules} || rc=1
    vm_state=$(${pkgs.systemd}/bin/systemctl --no-ask-password is-active ko-vm-keine.service 2>/dev/null || true)
    case "$vm_state" in
      inactive | failed | unknown) ;;
      *)
        ${pkgs.systemd}/bin/systemctl --no-ask-password kill --signal=SIGKILL ko-vm-keine.service || rc=1
        ${pkgs.systemd}/bin/systemctl --no-ask-password --no-block stop ko-vm-keine.service || rc=1
        ;;
    esac
    if ${pkgs.iproute2}/bin/ip link show dev macvtap-keine >/dev/null 2>&1; then
      ${pkgs.iproute2}/bin/ip link del dev macvtap-keine || rc=1
    fi
    if ${pkgs.iproute2}/bin/ip link show dev macvtap-keine >/dev/null 2>&1; then
      rc=1
    fi
    ${pkgs.systemd}/bin/loginctl --no-ask-password lock-sessions || rc=1
  '';
  poweroffAction = ''
    ${pkgs.systemd}/bin/systemctl --no-ask-password --no-block --job-mode=replace-irreversibly start poweroff.target || rc=1
  '';

  poweroffScriptText = ''
    ${common}
    ${poweroffAction}
    exit "$rc"
  '';
  noPoweroffScriptText = ''
    ${common}
    exit "$rc"
  '';
  deadlineScriptText = ''
    ${common}
    deadline=$((SECONDS + ${toString deadlineSeconds}))
    while [ "$SECONDS" -lt "$deadline" ]; do
      [ -d ${finishedFile} ] && [ ! -L ${finishedFile} ] && break
      ${pkgs.coreutils}/bin/sleep 1
    done
    ${poweroffAction}
    exit "$rc"
  '';
  noPoweroffDeadlineScriptText = noPoweroffScriptText;

  poweroffScript = pkgs.writeShellScript "ko-panic-host" poweroffScriptText;
  noPoweroffScript = pkgs.writeShellScript "ko-panic-host-nopoweroff" noPoweroffScriptText;
  deadlineScript = pkgs.writeShellScript "ko-panic-host-deadline" deadlineScriptText;
  noPoweroffDeadlineScript = pkgs.writeShellScript "ko-panic-host-deadline-nopoweroff" noPoweroffDeadlineScriptText;

  unit = description: script: pkgs.writeText description ''
    [Unit]
    Description=${description}
    After=local-fs.target

    [Service]
    Type=oneshot
    User=root
    ExecStart=${script}
    TimeoutStartSec=${toString (deadlineSeconds + 15)}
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
    StandardOutput=journal
    StandardError=journal
  '';

  poweroffUnit = unit "ko-panic-host" poweroffScript;
  noPoweroffUnit = unit "ko-panic-host-nopoweroff" noPoweroffScript;
  deadlineUnit = unit "ko-panic-host-deadline" deadlineScript;
  noPoweroffDeadlineUnit = unit "ko-panic-host-deadline-nopoweroff" noPoweroffDeadlineScript;

  polkitRule = pkgs.writeText "50-ko-panic-host.rules" ''
    polkit.addRule(function(action, subject) {
      if (action.id == "org.freedesktop.systemd1.manage-units" &&
          subject.user == "sauyon" &&
          action.lookup("verb") == "start" &&
          (action.lookup("unit") == "ko-panic-host.service" ||
           action.lookup("unit") == "ko-panic-host-nopoweroff.service" ||
           action.lookup("unit") == "ko-panic-host-deadline.service" ||
           action.lookup("unit") == "ko-panic-host-deadline-nopoweroff.service")) {
        return polkit.Result.YES;
      }
    });
  '';

  package = pkgs.linkFarm "ko-panic-host" [
    { name = "ko-panic-host.service"; path = poweroffUnit; }
    { name = "ko-panic-host-nopoweroff.service"; path = noPoweroffUnit; }
    { name = "ko-panic-host-deadline.service"; path = deadlineUnit; }
    { name = "ko-panic-host-deadline-nopoweroff.service"; path = noPoweroffDeadlineUnit; }
    { name = "50-ko-panic-host.rules"; path = polkitRule; }
    { name = "panic_host_lockdown.nft"; path = rules; }
  ];
in {
  inherit package polkitRule poweroffUnit noPoweroffUnit deadlineUnit noPoweroffDeadlineUnit;
  inherit poweroffScriptText noPoweroffScriptText deadlineScriptText noPoweroffDeadlineScriptText;
}
