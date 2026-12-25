{ pkgs, deadlineSeconds ? 120, finishedFile ? "/run/user/1000/ko-panic-host-finished", lockdownFile ? "/run/ko-panic-host.lockdown", runtimeSystemdDir ? "/run/systemd/system", cmdTimeoutSeconds ? 5, cmdKillAfterSeconds ? 2, ... }:

let
  rules = pkgs.writeText "ko-panic-host.nft" (builtins.readFile ./panic_host_lockdown.nft);
  bounded = "${pkgs.coreutils}/bin/timeout -k ${toString cmdKillAfterSeconds}s ${toString cmdTimeoutSeconds}s";
  # Worst-case runtime budget before systemd TimeoutStartSec (every external
  # command in `common` and `poweroffAction` runs under `timeout -k`):
  #   - 15 bounded calls max in `common`:
  #       1 install (lockdownFile)
  #     + 1 mkdir (runtimeSystemdDir)
  #     + 1 ln (runtime mask symlink)
  #     + 1 nft (panic_host_lockdown.nft)
  #     + 3 ip (pre-kill cut_macvtap: show + del + verify show)
  #     + 4 systemctl (mask --runtime, is-enabled, stop, kill)
  #     + 3 ip (post-kill cut_macvtap: show + del + verify show)
  #     + 1 loginctl (lock-sessions)
  #   - anchored deadline loop (`deadlineSeconds` + up to 1s `sleep 1` overshoot)
  #   - 2 bounded poweroff calls (`start poweroff.target` + `--force --force poweroff`)
  #   - +15s explicit overhead margin for shell/fork and scheduling jitter
  # Defaults (120, 5, 2): max(120 + 1, 15 * 7) + 2 * 7 + 15 = 121 + 14 + 15 = 150s.
  cmdBudgetSeconds = cmdTimeoutSeconds + cmdKillAfterSeconds;
  maxSetupCalls = 15;
  commonMaxSeconds = maxSetupCalls * cmdBudgetSeconds;
  waitMaxSeconds =
    if deadlineSeconds + 1 > commonMaxSeconds then deadlineSeconds + 1 else commonMaxSeconds;
  poweroffMaxSeconds = 2 * cmdBudgetSeconds;
  overheadMarginSeconds = 15;
  timeoutStartSec = builtins.ceil (waitMaxSeconds + poweroffMaxSeconds + overheadMarginSeconds);

  common = ''
    set -uo pipefail
    rc=0
    cut_macvtap() {
      local show_err show_rc=0 del_err del_rc=0 verify_err verify_rc=0
      show_err=$(${bounded} ${pkgs.iproute2}/bin/ip link show dev macvtap-keine 2>&1) || show_rc=$?
      if [ "$show_rc" -eq 0 ]; then
        del_err=$(${bounded} ${pkgs.iproute2}/bin/ip link del dev macvtap-keine 2>&1) || del_rc=$?
        if [ "$del_rc" -ne 0 ]; then
          case "$del_err" in
            *"does not exist"*|*"Cannot find device"*) ;;
            *) rc=1 ;;
          esac
        fi
        verify_err=$(${bounded} ${pkgs.iproute2}/bin/ip link show dev macvtap-keine 2>&1) || verify_rc=$?
        if [ "$verify_rc" -eq 0 ]; then
          rc=1
        else
          case "$verify_err" in
            *"does not exist"*|*"Cannot find device"*) ;;
            *) rc=1 ;;
          esac
        fi
      else
        case "$show_err" in
          *"does not exist"*|*"Cannot find device"*) ;;
          *) rc=1 ;;
        esac
      fi
    }
    ${bounded} ${pkgs.coreutils}/bin/install -m 0600 /dev/null ${lockdownFile} || rc=1
    ${bounded} ${pkgs.coreutils}/bin/mkdir -p ${runtimeSystemdDir} || rc=1
    ${bounded} ${pkgs.coreutils}/bin/ln -sfn /dev/null ${runtimeSystemdDir}/ko-vm-keine.service || rc=1
    ${bounded} ${pkgs.nftables}/bin/nft -f ${rules} || rc=1
    cut_macvtap
    ${bounded} ${pkgs.systemd}/bin/systemctl --no-ask-password mask --runtime ko-vm-keine.service || rc=1
    mask_state=$(${bounded} ${pkgs.systemd}/bin/systemctl --no-ask-password is-enabled ko-vm-keine.service 2>/dev/null || true)
    case "$mask_state" in
      masked | masked-runtime) ;;
      *) rc=1 ;;
    esac
    ${bounded} ${pkgs.systemd}/bin/systemctl --no-ask-password --no-block --job-mode=replace-irreversibly stop ko-vm-keine.service || rc=1
    kill_rc=0
    kill_err=$(${bounded} ${pkgs.systemd}/bin/systemctl --no-ask-password kill --kill-who=all --signal=SIGKILL ko-vm-keine.service 2>&1) || kill_rc=$?
    if [ "$kill_rc" -ne 0 ]; then
      case "$kill_err" in
        *"not active"*|*"not loaded"*|*"not running"*|*"No such process"*) ;;
        *) rc=1 ;;
      esac
    fi
    cut_macvtap
    ${bounded} ${pkgs.systemd}/bin/loginctl --no-ask-password lock-sessions || rc=1
  '';
  poweroffAction = ''
    if ! ${bounded} ${pkgs.systemd}/bin/systemctl --no-ask-password --no-block --job-mode=replace-irreversibly start poweroff.target; then
      rc=1
      ${bounded} ${pkgs.systemd}/bin/systemctl --no-ask-password --force --force poweroff || rc=1
    fi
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
    deadline=$((SECONDS + ${toString deadlineSeconds}))
    ${common}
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
    TimeoutStartSec=${toString timeoutStartSec}
    NoNewPrivileges=true
    ProtectHome=tmpfs
    PrivateTmp=true
    PrivateDevices=true
    ProtectSystem=strict
    ReadWritePaths=/run
    ProtectKernelTunables=true
    ProtectKernelModules=true
    ProtectControlGroups=true
    CapabilityBoundingSet=CAP_NET_ADMIN CAP_SYS_BOOT
    RestrictAddressFamilies=AF_UNIX AF_NETLINK
    SystemCallFilter=@system-service @reboot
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
  inherit timeoutStartSec;
}
