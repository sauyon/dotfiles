#!/usr/bin/env bash
# Cases for P1 /tmp usrquota prevention in home.nix and env.nix:
#
#   * `fujiwara` includes `pkgs.quota`, `tmp-quota-watch`,
#     `systemd.user.services.tmp-quota-watch` (Type=oneshot,
#     SyslogIdentifier=tmp-quota-watch), and
#     `systemd.user.timers.tmp-quota-watch` (OnBootSec=5min,
#     OnUnitActiveSec=15min, WantedBy=[timers.target]).
#   * Non-`fujiwara` hosts omit `pkgs.quota`, `tmp-quota-watch`, and both
#     systemd user units.
#   * All hosts set `GOTMPDIR` to `${xdg.cacheHome}/go-tmp` (off `/tmp`),
#     leave `TMPDIR` untouched, and define `home.activation.ensureGoTmpDir`.
#   * `tmp-quota-watch` builds via Nix with a pinned Python interpreter, runs
#     with an empty PATH, and passes `tests/tmp_quota_watch_test.py`.
#
#   ./tests/tmp-quota-watch.sh
#   ./tests/tmp-quota-watch.sh /path/to/flake
set -u
set -o pipefail

FLAKE="${1:-$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)}"
[ -f "$FLAKE/flake.nix" ] || { echo "no flake.nix in: $FLAKE" >&2; exit 1; }
echo "testing $FLAKE"

tmp_dir=$(mktemp -d)
trap 'rm -rf "$tmp_dir"' EXIT

fails=0; n=0
ok()  { n=$((n+1)); printf 'ok %d - %s\n' "$n" "$1"; }
bad() { n=$((n+1)); fails=$((fails+1)); printf 'FAIL %d - %s\n' "$n" "$1"; }

hosts=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations" \
  --apply builtins.attrNames 2>/dev/null | jq -r '.[]') \
  || { echo "could not list homeConfigurations" >&2; exit 1; }
[ -n "$hosts" ] || { echo "this flake has no homeConfigurations" >&2; exit 1; }

watch_drv=""
fujiwara_seen=0
other_seen=0

for h in $hosts; do
  host_json=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.$h.config" \
    --apply 'c:
      let
        watchPkgs = builtins.filter (p: (p.name or "") == "tmp-quota-watch") c.home.packages;
        quotaPkgs = builtins.filter (p: (p.pname or "") == "quota") c.home.packages;
        svcs = c.systemd.user.services or {};
        tmrs = c.systemd.user.timers or {};
        svc = svcs."tmp-quota-watch" or null;
        tmr = tmrs."tmp-quota-watch" or null;
      in {
        hasWatch = watchPkgs != [];
        watchDrv = if watchPkgs == [] then "" else (builtins.head watchPkgs).drvPath;
        hasQuota = quotaPkgs != [];
        hasSvc = svc != null;
        svcType = if svc == null then "" else (svc.Service.Type or "");
        svcSyslogId = if svc == null then "" else (svc.Service.SyslogIdentifier or "");
        svcExecStart = if svc == null then "" else (
          let e = svc.Service.ExecStart or "";
          in if builtins.isList e then (if builtins.length e == 1 then builtins.head e else "") else e
        );
        hasTimer = tmr != null;
        timerBoot = if tmr == null then "" else (tmr.Timer.OnBootSec or "");
        timerActive = if tmr == null then "" else (tmr.Timer.OnUnitActiveSec or "");
        timerWantedBy = if tmr == null then [] else (tmr.Install.WantedBy or []);
        goTmpDir = c.home.sessionVariables.GOTMPDIR or "";
        hasTmpDir = c.home.sessionVariables ? "TMPDIR";
        hasEnsureGoTmpDir = c.home.activation ? "ensureGoTmpDir";
        expectedGoTmpDir = "${c.xdg.cacheHome}/go-tmp";
      }' 2>/dev/null) \
    || { bad "$h: failed to evaluate tmp-quota-watch / GOTMPDIR config"; continue; }

  gotmp=$(jq -r '.goTmpDir' <<<"$host_json")
  want_gotmp=$(jq -r '.expectedGoTmpDir' <<<"$host_json")
  has_tmpdir=$(jq -r '.hasTmpDir' <<<"$host_json")
  has_act=$(jq -r '.hasEnsureGoTmpDir' <<<"$host_json")

  if [ "$gotmp" = "$want_gotmp" ] && [[ "$gotmp" != /tmp* ]] \
    && [ "$has_tmpdir" = "false" ] && [ "$has_act" = "true" ]; then
    ok "$h sets GOTMPDIR=$want_gotmp (off /tmp), leaves TMPDIR untouched, and ensures dir via activation"
  else
    bad "$h GOTMPDIR/TMPDIR check failed (GOTMPDIR=$gotmp want=$want_gotmp hasTMPDIR=$has_tmpdir activation=$has_act)"
  fi

  if [ "$h" = "fujiwara" ]; then
    fujiwara_seen=$((fujiwara_seen + 1))
    has_watch=$(jq -r '.hasWatch' <<<"$host_json")
    has_quota=$(jq -r '.hasQuota' <<<"$host_json")
    has_svc=$(jq -r '.hasSvc' <<<"$host_json")
    svc_type=$(jq -r '.svcType' <<<"$host_json")
    svc_id=$(jq -r '.svcSyslogId' <<<"$host_json")
    svc_exec=$(jq -r '.svcExecStart' <<<"$host_json")
    has_tmr=$(jq -r '.hasTimer' <<<"$host_json")
    tmr_boot=$(jq -r '.timerBoot' <<<"$host_json")
    tmr_active=$(jq -r '.timerActive' <<<"$host_json")
    tmr_wanted=$(jq -r '.timerWantedBy | join(",")' <<<"$host_json")

    if [ "$has_quota" = "true" ] && [ "$has_watch" = "true" ]; then
      ok "fujiwara home.packages includes quota and tmp-quota-watch"
      watch_drv=$(jq -r '.watchDrv' <<<"$host_json")
    else
      bad "fujiwara home.packages missing quota ($has_quota) or tmp-quota-watch ($has_watch)"
    fi

    if [ "$has_svc" = "true" ] && [ "$svc_type" = "oneshot" ] \
      && [ "$svc_id" = "tmp-quota-watch" ] && [[ "$svc_exec" == */bin/tmp-quota-watch ]]; then
      ok "fujiwara defines systemd.user.services.tmp-quota-watch (oneshot, SYSLOG_IDENTIFIER=tmp-quota-watch)"
    else
      bad "fujiwara service config mismatch (has=$has_svc type=$svc_type id=$svc_id exec=$svc_exec)"
    fi

    if [ "$has_tmr" = "true" ] && [ "$tmr_boot" = "5min" ] \
      && [ "$tmr_active" = "15min" ] && [ "$tmr_wanted" = "timers.target" ]; then
      ok "fujiwara defines systemd.user.timers.tmp-quota-watch (5min boot, 15min active, timers.target)"
    else
      bad "fujiwara timer config mismatch (has=$has_tmr boot=$tmr_boot active=$tmr_active wanted=$tmr_wanted)"
    fi
  else
    other_seen=$((other_seen + 1))
    leaks=$(jq -r '[
      (if .hasQuota then "quota" else empty end),
      (if .hasWatch then "tmp-quota-watch" else empty end),
      (if .hasSvc then "tmp-quota-watch.service" else empty end),
      (if .hasTimer then "tmp-quota-watch.timer" else empty end)
    ] | join(", ")' <<<"$host_json")
    if [ -z "$leaks" ]; then
      ok "$h omits fujiwara-only quota package and tmp-quota-watch units"
    else
      bad "$h leaked fujiwara-only artifacts: $leaks"
    fi
  fi
done

if [ "$fujiwara_seen" -eq 1 ] && [ "$other_seen" -ge 1 ]; then
  ok "verified fujiwara plus $other_seen non-fujiwara host(s)"
else
  bad "unexpected host coverage (fujiwara=$fujiwara_seen other=$other_seen)"
fi

# Build tmp-quota-watch via Nix and run its Python unit tests using the
# derivation's own pinned Python interpreter.
if [ -n "$watch_drv" ] && watch_out=$(nix build --no-link --print-out-paths "${watch_drv}^out" 2>"$tmp_dir/build.log"); then
  watch_bin="$watch_out/bin/tmp-quota-watch"
  shebang_python=$(sed -n '1s/^#![[:space:]]*//p' "$watch_bin")
  if [ -x "$watch_bin" ] && [[ "$shebang_python" == /nix/store/*/bin/python3* ]]; then
    ok "tmp-quota-watch builds via Nix with pinned Python interpreter"
  else
    bad "tmp-quota-watch Nix binary check failed (bin=$watch_bin, shebang=$shebang_python)"
  fi

  if PYTHONDONTWRITEBYTECODE=1 TMP_QUOTA_WATCH_BIN="$watch_bin" "$shebang_python" "$FLAKE/tests/tmp_quota_watch_test.py" >/dev/null 2>"$tmp_dir/py_test.log"; then
    ok "tmp-quota-watch Python unit test suite passes against built Nix binary"
  else
    cat "$tmp_dir/py_test.log" >&2
    bad "tmp-quota-watch Python unit test suite failed"
  fi
else
  cat "$tmp_dir/build.log" >&2 || true
  bad "failed to build tmp-quota-watch derivation (${watch_drv:-<none>})"
fi

echo "$((n-fails))/$n passed"
[ "$fails" -eq 0 ]
