#!/usr/bin/env bash
# Cases for the claims orca.nix makes about the Orca CLI and its agent skills:
# that `orca-ide` and `orca` are the CLI and run from any shell, not only an
# Orca terminal; that the GUI is `orca-ide-app` and the CLI can launch it; and
# that the skills in the agent skill roots are the bytes this Orca build expects
# and land on every Orca host (desktop Linux and headless orca-serve).
#
# Why this needs a test. Orca's own installer only reaches an Orca terminal: it
# puts a shim dir on PATH there (ORCA_CLI_BIN_DIR) and symlinks
# ~/.local/bin/orca-ide at a raw /nix/store path, a script that runs Electron
# against the host's libraries. The skills are stubs that tell the agent to
# run `orca-ide skills get <name>` outside an Orca terminal, so a skill without
# a working CLI under that name is a dead end. And the skills are pinned to a
# commit separately from the AppImage version; bumping one without the other
# silently installs guides for a different CLI. Orca ships the expected hashes
# in resources/skills/current-manifest.json, so that is what the files are
# held to.
#
# Usage:
#   tests/orca-cli-skills.sh    eval + build this host's config and test it

set -u
set -o pipefail

fails=0; n=0
pass() { n=$((n+1)); echo "ok   $1"; }
fail() { n=$((n+1)); echo "FAIL $1: $2"; fails=$((fails+1)); }
T=$(mktemp -d); trap 'rm -rf "$T"' EXIT

FLAKE=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
# /etc/hostname is what CI writes to say which host it is; a bwrap-era Orca
# terminal has none, so fall back to uname -n there.
host=$(cat /etc/hostname 2>/dev/null); host=${host:-$(uname -n)}; HM="$FLAKE#homeConfigurations.$host.config"
SKILLS="orca-cli orchestration orca-computer-use orca-per-workspace-env orca-linear linear-tickets"

pkg_attr() { # pkg_attr <pname> <attr>
  nix eval --raw "$HM.home.packages" \
    --apply "ps: (builtins.head (builtins.filter (p: (p.pname or \"\") == \"$1\") ps)).$2"
}
drv=$(pkg_attr orca-cli drvPath) || { echo "no orca-cli in home.packages here" >&2; exit 1; }
want_version=$(pkg_attr orca-cli version) && [ -n "$want_version" ] \
  || { echo "orca-cli has no version" >&2; exit 1; }
CLI=$(nix-store --realise "$drv" | tail -1) || { echo "could not build orca-cli" >&2; exit 1; }
gui_in_profile=1
if gui_drv=$(pkg_attr orca drvPath 2>/dev/null); then
  GUI=$(nix-store --realise "$gui_drv" | tail -1) || { echo "could not build orca" >&2; exit 1; }
else
  # Serve-only host (machine.orca-serve without gui): orcaGui is referenced by
  # orcaCli's ORCA_APP_EXECUTABLE rather than placed on PATH directly.
  gui_in_profile=0
  app=$(sed -nE 's|.*ORCA_APP_EXECUTABLE:-([^}]*)\}.*|\1|p' "$CLI/bin/orca-ide")
  GUI=${app%/bin/orca-ide-app}
  [ -n "$GUI" ] && [ -x "$GUI/bin/orca-ide-app" ] \
    || { echo "no orca in home.packages and ORCA_APP_EXECUTABLE unusable: ${app:-unset}" >&2; exit 1; }
fi
echo "testing $CLI and $GUI"

# The skills' own rule: outside an Orca terminal, on Linux, the CLI is
# `orca-ide`; elsewhere it is `orca`. Both names must be the CLI, and the GUI
# must not also claim `orca-ide` or `orca` -- they would collide in the
# profile.
for b in orca orca-ide; do
  if [ -x "$CLI/bin/$b" ]; then pass "orca-cli provides bin/$b"
  else fail "bin/$b" "missing from $CLI"; fi
done
gone() { [ ! -e "$1" ] && [ ! -L "$1" ]; }
if [ -x "$GUI/bin/orca-ide-app" ] && gone "$GUI/bin/orca-ide" && gone "$GUI/bin/orca"; then
  pass "the GUI is orca-ide-app and leaves orca-ide and orca to the CLI"
else fail "GUI bin names" "$(ls "$GUI/bin" | paste -sd' ')"; fi

# No sandbox between the caller and the CLI: a plain exec of node, so
# signals and exit codes are the CLI's own.
if grep -q 'exec .*/bin/node ' "$CLI/bin/orca-ide" && ! grep -q bwrap "$CLI/bin/orca-ide"; then
  pass "the CLI is a plain exec of node"
else fail "CLI launcher" "$CLI/bin/orca-ide is not a plain node exec"; fi

# Under plain node, `orca-ide open` has no Orca binary to spawn but
# ORCA_APP_EXECUTABLE (without it, it fails, and `serve` refuses to start).
# On a desktop host this is the profile's nixGL-wrapped GUI; on a serve-only
# host it is the unwrapped runtime.
app=$(sed -nE 's|.*ORCA_APP_EXECUTABLE:-([^}]*)\}.*|\1|p' "$CLI/bin/orca-ide")
if [ "$app" = "$GUI/bin/orca-ide-app" ]; then
  if [ "$gui_in_profile" -eq 1 ]; then
    pass "orca open launches the profile's nixGL-wrapped GUI"
  else
    pass "orca serve/open launches the unwrapped Orca runtime"
  fi
else fail "ORCA_APP_EXECUTABLE" "'${app:-unset}', want $GUI/bin/orca-ide-app"; fi

# The GUI wrapper's argv decision, on the real generated script with its
# final exec swapped for a printf, so nothing launches: --ozone-platform=
# wayland first, except in node mode or when the caller names a platform
# itself -- `--ozone-platform` or `--ozone-platform=...` before any `--`,
# the rule of Orca's own hasExplicitOzonePlatform; a -hint does not count.
# Likewise --password-store=gnome-libsecret, unless the caller names a store
# before any `--`, or it is serve mode by Orca's rule (`--serve` anywhere, or
# a first positional `serve` before `--`): Orca's own probe picks libsecret only if
# the keyring is already unlocked, and a launch that loses that race cannot
# read the last run's v11 account session (utsuho, 2026-11-05: signed out).
# bash -e: the wrapper's own shebang flag.
inner=$(grep -o '/nix/store/[^ ]*/bin/orca-ide-app' "$GUI/bin/orca-ide-app" | tail -1)
[ -n "$inner" ] || inner="$GUI/bin/orca-ide-app"  # no nixGL layer
sed -E 's|^exec .*/lib/orca/orca-ide" +"\$@" *$|printf "%s\\n" "$@"|' "$inner" > "$T/argv"
grep -q '^printf' "$T/argv" && ! grep -q '^exec ' "$T/argv" \
  || { echo "could not swap the one exec line in $inner" >&2; exit 1; }
argv() { env -u ELECTRON_RUN_AS_NODE bash -e "$T/argv" "$@" | paste -sd' '; }
ls=--password-store=gnome-libsecret
for c in "open|--ozone-platform=wayland $ls open" \
         "--serve --ozone-platform=x11|--serve --ozone-platform=x11" \
         "--serve|--ozone-platform=wayland --serve" \
         "--ozone-platform x11|$ls --ozone-platform x11" \
         "--ozone-platform=|$ls --ozone-platform=" \
         "--ozone-platform-hint=auto|--ozone-platform=wayland $ls --ozone-platform-hint=auto" \
         "-- --ozone-platform=x11|--ozone-platform=wayland $ls -- --ozone-platform=x11" \
         "--password-store=basic|--ozone-platform=wayland --password-store=basic" \
         "--password-store basic|--ozone-platform=wayland --password-store basic" \
         "-- --password-store=basic|--ozone-platform=wayland $ls -- --password-store=basic" \
         "--ozone-platform=x11 --password-store=basic|--ozone-platform=x11 --password-store=basic" \
         "-- --serve|--ozone-platform=wayland -- --serve" \
         "serve|--ozone-platform=wayland serve" \
         "--no-sandbox serve|--ozone-platform=wayland --no-sandbox serve" \
         "open serve|--ozone-platform=wayland $ls open serve" \
         "-- serve|--ozone-platform=wayland $ls -- serve" \
         "--serve=1|--ozone-platform=wayland $ls --serve=1"; do
  in=${c%%|*}; want=${c#*|}
  # shellcheck disable=SC2086
  got=$(argv $in)
  if [ "$got" = "$want" ]; then pass "GUI argv: '$in' -> '$want'"
  else fail "GUI argv '$in'" "got '$got', want '$want'"; fi
done
got=$(ELECTRON_RUN_AS_NODE=1 bash -e "$T/argv" -e 1 | paste -sd' ')
if [ "$got" = "-e 1" ]; then pass "GUI argv: node mode gets no flag"
else fail "GUI argv node mode" "got '$got'"; fi

# And for real: the CLI's `serve` probes ORCA_APP_EXECUTABLE with
# ELECTRON_RUN_AS_NODE=1 and a script as argv, and Node rejects the flag
# ("bad option", exit 9). With no display, and stdout to a file, not a pipe:
# were node mode lost, this would be a GUI launch -- without a display it
# exits before any window opens, and a file has no writer to wait on.
# And no way to the live session at all: a runtime dir with no socket in it
# (unset, Wayland falls back to wayland-0 there) and no session bus.
mkdir -p -m700 "$T/nodisplay"
nodisplay() { env -u WAYLAND_DISPLAY -u WAYLAND_SOCKET -u DISPLAY -u DBUS_SESSION_BUS_ADDRESS \
  XDG_RUNTIME_DIR="$T/nodisplay" "$@"; }
ELECTRON_RUN_AS_NODE=1 nodisplay timeout 60 "$GUI/bin/orca-ide-app" -p '"node-ok"' >"$T/node-out" 2>"$T/node-err"
node_ok=
if [ "$(cat "$T/node-out")" = node-ok ]; then
  node_ok=1; pass "orca-ide-app runs in node mode (serve's runtime probe)"
else fail "orca-ide-app node mode" "$(cat "$T/node-out")$(tail -1 "$T/node-err")"; fi

# `orca-ide open` spawns the GUI detached, waits for it (up to 15s), then
# exits. Each GUI wrapper layer execs the next, so Electron is the CLI's own
# child, and must not go when `open` returns -- what bwrap's
# --die-with-parent did, back when the GUI was sandboxed. The parent stays
# up a while first, as `open` does.
if [ -z "$node_ok" ]; then
  fail "GUI lifetime" "skipped: node mode failed above, so this would launch a real GUI"
else
ELECTRON_RUN_AS_NODE=1 nodisplay bash -c '"$1" -e "
  setTimeout(() => require(\"fs\").writeFileSync(process.argv[1], \"alive\"), 6000);
  setTimeout(() => process.exit(0), 7000);" "$2" >/dev/null 2>&1 & sleep 4' _ "$GUI/bin/orca-ide-app" "$T/alive"
for _ in $(seq 75); do [ -s "$T/alive" ] && break; sleep 0.2; done
if [ -s "$T/alive" ]; then pass "the GUI outlives the parent that spawned it (orca-ide open)"
else fail "GUI lifetime" "no alive marker within 15s (died with its parent, or never started)"; fi
fi

# The manifest travels with the extracted AppImage, which the CLI's script
# references, so it is in the CLI's closure.
contents=$(nix-store -qR "$CLI" | while read -r p; do
  [ -f "$p/resources/skills/current-manifest.json" ] && echo "$p"; done | head -1)
[ -n "$contents" ] || { echo "no extracted AppImage in the closure of $CLI" >&2; exit 1; }
manifest="$contents/resources/skills/current-manifest.json"

# Outside an Orca terminal: none of its env, none of its shim dir on PATH.
# ${!ORCA_@}, not compgen: it works in a bash built without programmable
# completion too.
clean_path=$(printf '%s' "$PATH" | tr ':' '\n' | grep -v 'linux-orca-cli-shim' | paste -sd:)
outside() {
  local u=() v
  for v in ${!ORCA_@}; do u+=(-u "$v"); done
  env "${u[@]}" PATH="$clean_path" "$@"
}

got=$(outside "$CLI/bin/orca" --version 2>&1)
if grep -qwF "$want_version" <<<"$got"; then pass "orca --version reports $want_version outside Orca"
else fail "orca --version" "got '$got', want $want_version"; fi

# What every skill stub runs, under both names the stubs choose between.
# Here-string, not a pipe: `grep -q` exits on the first match, which SIGPIPEs
# `printf` on a 43 KiB guide and fails the pipeline under `set -o pipefail`.
for b in orca-ide orca; do
  got=$(outside "$CLI/bin/$b" skills get orca-cli 2>&1)
  if grep -q '^# Orca CLI' <<<"$got"; then pass "$b skills get orca-cli prints the guide outside Orca"
  else fail "$b skills get" "$(head -3 <<<"$got")"; fi
done

# A CLI failure is the CLI's exit status, not swallowed by a wrapper.
outside "$CLI/bin/orca-ide" no-such-command >/dev/null 2>&1; rc=$?
if [ "$rc" -eq 1 ]; then pass "an unknown command exits 1"
else fail "exit status" "unknown command exited $rc"; fi

# The rev is pinned by hand next to the version; the app knows its own. Read
# directly from app.asar.unpacked (1.4.284's afterPack prunes unused shared JS
# from app.asar.unpacked after packing, so full `asar extract` hits ENOENT);
# fall back to `asar extract-file` for the packed main bundle if needed.
# For local fork builds (`<ver>-local.<shortsha>`), `orcaSkillsSrc` pins the
# upstream base commit (skills/ untouched) while the build stamps its own fork
# commit as `sourceCommit`; exact skill bytes are still verified below against
# `current-manifest.json`.
rev=$(nix eval --raw "$HM.home.file" --apply 'f: f.".claude/skills/orca-cli".source' 2>/dev/null | sed -nE 's|.*-orca-skills-([0-9a-f]{40})/.*|\1|p')
if [ -n "$rev" ] && grep -a -q -F "sourceCommit:\`$rev\`" \
  "$contents"/resources/app.asar.unpacked/out/renderer/assets/use-bundled-skill-install-action-*.js 2>/dev/null; then
  pass "skills rev ${rev:0:8} is this build's sourceCommit"
elif [ -n "$rev" ] && [[ "$want_version" == *-local.* ]] \
  && grep -a -q -F "sourceCommit:\`${want_version##*-local.}" \
    "$contents"/resources/app.asar.unpacked/out/renderer/assets/use-bundled-skill-install-action-*.js 2>/dev/null; then
  pass "fork build ${want_version} stamps matching sourceCommit (skills pinned to base ${rev:0:8})"
else fail "skills rev" "'${rev:-unparsed}' is not the sourceCommit in app.asar.unpacked"; fi

for s in $SKILLS; do
  src=$(nix eval --raw "$HM.home.file" --apply "f: toString f.\".claude/skills/$s\".source" 2>/dev/null) \
    || { fail "$s" "no home.file .claude/skills/$s"; continue; }
  # The source is a subpath of a fetch; realise the fetch's derivation itself.
  srcdrv=$(nix eval --raw "$HM.home.file" --apply \
    "f: builtins.head (builtins.attrNames (builtins.getContext f.\".claude/skills/$s\".source))" 2>/dev/null)
  nix-store --realise "$srcdrv" >/dev/null
  # Every file the manifest lists for the skill, as "<sha256>  <path>" lines.
  want=$(jq -r --arg n "$s" '.skills[] | select(.name == $n) | .files[] | "\(.exactSha256)  \(.path)"' "$manifest")
  [ -n "$want" ] || { fail "$s" "no entry in the manifest"; continue; }
  if out=$(cd "$src" 2>/dev/null && printf '%s\n' "$want" | sha256sum --quiet -c - 2>&1); then
    pass "$s matches this build's manifest ($(printf '%s\n' "$want" | wc -l) files)"
  else fail "$s" "${out:-$src is missing}"; fi
done

# Fleet-wide skill root placement (eval-only, --max-jobs 0): every Orca host
# (desktop Linux + headless orca-serve) gets all skills across the shared,
# Claude, and Antigravity roots, plus Cursor on isCursorHost (utsuho) only;
# non-Orca hosts get none.
all_roots='[ ".agents/skills" ".claude/skills" ".gemini/config/skills" ".cursor/skills" ]'
skills_nix='[ "orca-cli" "orchestration" "orca-computer-use" "orca-per-workspace-env" "orca-linear" "linear-tickets" ]'
for spec in \
  "utsuho|.agents/skills .claude/skills .gemini/config/skills .cursor/skills" \
  "shiori|.agents/skills .claude/skills .gemini/config/skills" \
  "fujiwara|.agents/skills .claude/skills .gemini/config/skills" \
  "chiyari|" \
  "kyuusaku|" \
  "mari|"; do
  h=${spec%%|*}; want_dirs=${spec#*|}
  got=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$h.config.home.file" --apply "
    f: let
      roots = $all_roots;
      skills = $skills_nix;
      present = d: builtins.filter (s: f ? \"\${d}/\${s}\") skills;
      okRoot = d:
        let p = present d; in
        if p == skills then d
        else if p == [] then \"\"
        else \"partial:\${d}\" + \"(\" + toString (builtins.length p) + \")\";
    in builtins.concatStringsSep \" \" (builtins.filter (x: x != \"\") (map okRoot roots))
  " 2>/dev/null) || { fail "$h skill roots" "eval failed"; continue; }
  if [ "$got" = "$want_dirs" ]; then
    pass "$h skill roots: ${got:-none}"
  else
    fail "$h skill roots" "got '${got:-none}', want '${want_dirs:-none}'"
  fi
done

# Fleet-wide orca-serve unit invariants (eval-only, --max-jobs 0):
#   - Exactly utsuho and fujiwara define systemd.user.services.orca-serve.
#   - Every serve host sets X-SwitchMethod=keep-old (so hms/sd-switch does not
#     stop a running Orca server and kill active sessions or itself),
#     Restart=on-failure, RestartSec=10, RestartPreventExitStatus=3,
#     KillMode=process, After/Wants=network-online.target, and advertises its
#     own dotfiles-private endpoints.serveHosts.<host> pairing address.
#   - Desktop serve hosts (utsuho) additionally unset Hyprland/Wayland/XWayland
#     vars (so Orca spawns its own Xvfb), pull in gnome-keyring.service +
#     ExecStartPre keyring wait, and ship Nix pkgs.xvfb; headless fujiwara does
#     not, keeping fujiwara's derivation untouched.
serve_hosts_got=""
want_serve_hosts="utsuho fujiwara"
want_unset_env='[ "DISPLAY" "WAYLAND_DISPLAY" "WAYLAND_SOCKET" "HYPRLAND_INSTANCE_SIGNATURE" "XDG_CURRENT_DESKTOP" "XDG_SESSION_TYPE" "QT_QPA_PLATFORM" "QT_WAYLAND_DISABLE_WINDOWDECORATION" "MOZ_ENABLE_WAYLAND" "GDK_BACKEND" ]'
utsuho_pair=""
fujiwara_pair=""
for h in utsuho shiori fujiwara chiyari kyuusaku mari; do
  info=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations.$h" --apply "
    cfg: let
      s = cfg.config.systemd.user.services;
      pkgs = cfg.config.home.packages;
      hasXvfbPkg = builtins.any (p: (p.pname or \"\") == \"xvfb\") pkgs;
    in if !(s ? orca-serve) then {
      present = false;
      inherit hasXvfbPkg;
    } else let
      u = s.orca-serve.Unit;
      svc = s.orca-serve.Service;
      toList = v: if v == null then [] else if builtins.isList v then v else [ v ];
      ep = import \"\${cfg._module.specialArgs.dotfiles-private}/endpoints.nix\";
      wantAddr = ep.serveHosts.${h} or \"\";
      execList = toList (svc.ExecStart or null);
      execStart = if execList == [] then \"\" else builtins.head execList;
      wantFlag = \" serve --port 6768 --pairing-address \${wantAddr} --supervise --no-pairing\";
      hasAddr = wantAddr != \"\" && cfg.pkgs.lib.hasSuffix wantFlag execStart;
      unset = toList (svc.UnsetEnvironment or null);
      wantUnset = $want_unset_env;
      missingUnset = builtins.filter (x: !(builtins.elem x unset)) wantUnset;
      after = toList (u.After or null);
      wants = toList (u.Wants or null);
      preList = toList (svc.ExecStartPre or null);
    in {
      present = true;
      inherit hasXvfbPkg wantAddr hasAddr;
      switchMethod = u.\"X-SwitchMethod\" or \"unset\";
      restart = svc.Restart or \"unset\";
      restartSec = svc.RestartSec or null;
      preventExit = svc.RestartPreventExitStatus or null;
      killMode = svc.KillMode or \"unset\";
      hasNetOnline = (builtins.elem \"network-online.target\" after) && (builtins.elem \"network-online.target\" wants);
      hasKeyringDep = (builtins.elem \"gnome-keyring.service\" after) && (builtins.elem \"gnome-keyring.service\" wants);
      hasExecStartPre = preList != [];
      timeoutStartSec = svc.TimeoutStartSec or null;
      unsetCount = builtins.length unset;
      missingUnset = missingUnset;
    }
  " 2>/dev/null) || { fail "$h orca-serve eval" "eval failed"; continue; }

  present=$(jq -r '.present' <<<"$info")
  has_xvfb_pkg=$(jq -r '.hasXvfbPkg' <<<"$info")
  if [ "$h" = "utsuho" ]; then
    if [ "$has_xvfb_pkg" = "true" ]; then
      pass "utsuho installs Nix xvfb wrapper in home.packages"
      xvfb_drv=$(nix eval --raw "$FLAKE#homeConfigurations.utsuho.config.home.packages" \
        --apply 'ps: (builtins.head (builtins.filter (p: (p.pname or "") == "xvfb") ps)).drvPath' 2>/dev/null || true)
      xvfb_pkg=""
      [ -n "$xvfb_drv" ] && xvfb_pkg=$(nix-store --realise "$xvfb_drv" 2>/dev/null | tail -1 || true)
      if [ -n "$xvfb_pkg" ] && [ -x "$xvfb_pkg/bin/Xvfb" ] && [ ! -e "$xvfb_pkg/lib/xorg/protocol.txt" ] && [ ! -L "$xvfb_pkg/lib/xorg/protocol.txt" ]; then
        pass "utsuho xvfb package provides bin/Xvfb without lib/xorg/protocol.txt (no xwayland buildEnv collision)"
      else
        fail "utsuho xvfb package layout" "pkg='${xvfb_pkg:-missing}' bin/Xvfb=$([ -x "${xvfb_pkg:-}/bin/Xvfb" ] && echo yes || echo no) protocol.txt=$([ -e "${xvfb_pkg:-}/lib/xorg/protocol.txt" ] || [ -L "${xvfb_pkg:-}/lib/xorg/protocol.txt" ] && echo present || echo absent)"
      fi
    else
      fail "utsuho pkgs.xvfb" "missing xvfb in home.packages"
    fi
  else
    if [ "$has_xvfb_pkg" = "false" ]; then pass "$h omits Nix pkgs.xvfb from home.packages"
    else fail "$h pkgs.xvfb" "unexpected xvfb in home.packages"; fi
  fi

  [ "$present" = "true" ] || continue
  serve_hosts_got="${serve_hosts_got:+$serve_hosts_got }$h"

  method=$(jq -r '.switchMethod' <<<"$info")
  if [ "$method" = "keep-old" ]; then pass "$h orca-serve uses X-SwitchMethod=keep-old"
  else fail "$h orca-serve X-SwitchMethod" "got '$method', want 'keep-old'"; fi

  if jq -e '.restart == "on-failure" and .restartSec == 10 and .preventExit == 3 and .killMode == "process" and .hasNetOnline == true' <<<"$info" >/dev/null; then
    pass "$h orca-serve pins Restart=on-failure, RestartSec=10, RestartPreventExitStatus=3, KillMode=process, network-online"
  else
    fail "$h orca-serve lifecycle" "$(jq -c '{restart,restartSec,preventExit,killMode,hasNetOnline}' <<<"$info")"
  fi

  addr=$(jq -r '.wantAddr' <<<"$info")
  if [ "$(jq -r '.hasAddr' <<<"$info")" = "true" ]; then
    pass "$h orca-serve ExecStart uses dotfiles-private serveHosts.$h pairing address"
  else
    fail "$h orca-serve pairing-address" "ExecStart did not match serveHosts.$h"
  fi
  [ "$h" = "utsuho" ] && utsuho_pair="$addr"
  [ "$h" = "fujiwara" ] && fujiwara_pair="$addr"

  if [ "$h" = "utsuho" ]; then
    missing_unset=$(jq -r '.missingUnset | join(",")' <<<"$info")
    if [ -z "$missing_unset" ]; then
      pass "utsuho orca-serve UnsetEnvironment clears Hyprland/Wayland/XWayland vars"
    else
      fail "utsuho orca-serve UnsetEnvironment" "missing: $missing_unset"
    fi
    if jq -e '.hasKeyringDep == true and .hasExecStartPre == true and .timeoutStartSec == 20' <<<"$info" >/dev/null; then
      pass "utsuho orca-serve orders after gnome-keyring.service with ExecStartPre keyring wait and TimeoutStartSec=20"
    else
      fail "utsuho orca-serve keyring ordering" "$(jq -c '{hasKeyringDep,hasExecStartPre,timeoutStartSec}' <<<"$info")"
    fi
  else
    if jq -e '.unsetCount == 0 and .hasKeyringDep == false and .hasExecStartPre == false and .timeoutStartSec == null' <<<"$info" >/dev/null; then
      pass "$h orca-serve omits desktop-only UnsetEnvironment, TimeoutStartSec, and keyring hooks"
    else
      fail "$h orca-serve desktop leakage" "$(jq -c '{unsetCount,hasKeyringDep,hasExecStartPre,timeoutStartSec}' <<<"$info")"
    fi
  fi
done
if [ "$serve_hosts_got" = "$want_serve_hosts" ]; then
  pass "exact orca-serve host set: $serve_hosts_got"
else
  fail "orca-serve host set" "got '${serve_hosts_got:-none}', want '$want_serve_hosts'"
fi
if [ -n "$utsuho_pair" ] && [ -n "$fujiwara_pair" ] && [ "$utsuho_pair" != "$fujiwara_pair" ]; then
  pass "utsuho and fujiwara advertise distinct per-host pairing addresses"
else
  fail "per-host pairing addresses" "utsuho='${utsuho_pair:-empty}' fujiwara='${fujiwara_pair:-empty}'"
fi

# Fleet-wide Secret Service invariant (eval-only, --max-jobs 0): desktop Linux
# hosts (shiori, utsuho — even with orca-serve = true) keep gnome-keyring-tpm
# and never flip to pass-secret-service; headless Linux hosts (fujiwara,
# chiyari, kyuusaku) use pass-secret-service; darwin (mari) defines neither.
for spec in \
  "utsuho|gnome-keyring" \
  "shiori|gnome-keyring" \
  "fujiwara|pass-secret-service" \
  "chiyari|pass-secret-service" \
  "kyuusaku|pass-secret-service" \
  "mari|none"; do
  h=${spec%%|*}; want_ss=${spec#*|}
  got_ss=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$h.config" --apply '
    c: let
      gk = c.systemd.user.services ? gnome-keyring;
      pss = c.services.pass-secret-service.enable or false;
    in if gk && pss then "both"
       else if gk then "gnome-keyring"
       else if pss then "pass-secret-service"
       else "none"
  ' 2>/dev/null) || { fail "$h secret service" "eval failed"; continue; }
  if [ "$got_ss" = "$want_ss" ]; then
    pass "$h secret service: $got_ss"
  else
    fail "$h secret service" "got '$got_ss', want '$want_ss'"
  fi
done

# Fleet-wide orca-serve relay/push environment (eval-only, --max-jobs 0): every
# host defining systemd.user.services.orca-serve must point at the self-hosted
# relay director and push gateway while preserving LIBGL_ALWAYS_SOFTWARE=1.
want_serve_env='[ "LIBGL_ALWAYS_SOFTWARE=1" "ORCA_RELAY_URL=https://orca-relay.ko.ag" "ORCA_PUSH_GATEWAY_URL=https://orca-push.ko.ag" ]'
for h in utsuho shiori fujiwara chiyari kyuusaku mari; do
  env_check=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$h.config.systemd.user.services" --apply "
    s: if !(s ? orca-serve) then \"none\" else
      let
        raw = s.orca-serve.Service.Environment or [];
        env = if builtins.isList raw then raw else [ raw ];
        want = $want_serve_env;
        missing = builtins.filter (x: !(builtins.elem x env)) want;
      in if missing == [] then \"ok\" else \"missing:\" + builtins.concatStringsSep \",\" missing
  " 2>/dev/null) || { fail "$h orca-serve Environment" "eval failed"; continue; }
  case "$env_check" in
    none) ;;
    ok) pass "$h orca-serve sets self-hosted relay and push gateway env vars" ;;
    *)  fail "$h orca-serve Environment" "$env_check" ;;
  esac
done

# Fleet-wide Computer Use CLI helpers (eval-only, --max-jobs 0): desktop Linux
# Orca hosts need grim (Wayland screenshots) and wl-clipboard (pasteText);
# orca-serve hosts (fujiwara, utsuho) run under Xvfb (X11) and need xdotool
# (hotkeys, modified clicks, Unicode typing, window focus) and xclip
# (pasteText); hosts with both (utsuho) get both sets; non-Orca hosts get none.
cu_pkgs='[ "grim" "wl-clipboard" "xdotool" "xclip" ]'
for spec in \
  "utsuho|grim wl-clipboard xdotool xclip" \
  "shiori|grim wl-clipboard" \
  "fujiwara|xdotool xclip" \
  "chiyari|" \
  "kyuusaku|" \
  "mari|"; do
  h=${spec%%|*}; want_pkgs=${spec#*|}
  got=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$h.config.home.packages" --apply "
    ps: let
      want = $cu_pkgs;
      names = map (p: p.pname or \"\") ps;
      present = builtins.filter (n: builtins.elem n names) want;
    in builtins.concatStringsSep \" \" present
  " 2>/dev/null) || { fail "$h computer-use CLI helpers" "eval failed"; continue; }
  if [ "$got" = "$want_pkgs" ]; then
    pass "$h computer-use CLI helpers: ${got:-none}"
  else
    fail "$h computer-use CLI helpers" "got '${got:-none}', want '${want_pkgs:-none}'"
  fi
done

# Self-contained Computer Use Python shim: orca-ide-app exports
# ORCA_COMPUTER_DESKTOP_SCRIPT_PROVIDER_PATH, and running that shim under the
# host's /usr/bin/python3 (which needs no python-gobject) re-execs into Nix's
# PyGObject + GI typelib runtime and answers a handshake with screenshot=true
# (or, with no session bus, reaches ensure_desktop_bus cleanly).
cu_shim=$(sed -nE "s|^export ORCA_COMPUTER_DESKTOP_SCRIPT_PROVIDER_PATH='([^']*)'$|\1|p" "$inner" | head -1)
if [ -n "$cu_shim" ] && [ -x "$cu_shim" ]; then
  pass "orca-ide-app exports executable ORCA_COMPUTER_DESKTOP_SCRIPT_PROVIDER_PATH"
  printf '{"tool":"handshake"}\n' > "$T/cu-handshake.json"
  py_host=$(command -v /usr/bin/python3 || command -v python3 || true)
  if [ -z "$py_host" ]; then
    py_host="$(nix build --no-link --print-out-paths "$FLAKE#homeConfigurations.${host}.pkgs.python3")/bin/python3"
  fi
  cu_out=$(env -u GI_TYPELIB_PATH "$py_host" "$cu_shim" "$T/cu-handshake.json" 2>&1)
  if [ -n "${DBUS_SESSION_BUS_ADDRESS:-}" ] && [ -n "${XDG_RUNTIME_DIR:-}" ]; then
    if jq -e '.ok == true and .capabilities.provider == "orca-computer-use-linux" and .capabilities.supports.observation.screenshot == true' <<<"$cu_out" >/dev/null 2>&1; then
      pass "Computer Use shim answers live handshake via $py_host with screenshot=true"
    else
      fail "Computer Use shim live handshake" "$cu_out"
    fi
  else
    if jq -e '.ok == false and (.error | contains("missing XDG_RUNTIME_DIR"))' <<<"$cu_out" >/dev/null 2>&1; then
      pass "Computer Use shim loads PyGObject/GI via $py_host (no session bus here)"
    else
      fail "Computer Use shim headless handshake" "$cu_out"
    fi
  fi
else
  fail "ORCA_COMPUTER_DESKTOP_SCRIPT_PROVIDER_PATH" "missing or not executable in $inner (got '${cu_shim:-unset}')"
fi

# Fleet-wide AT-SPI user bus wiring (eval-only, --max-jobs 0): every Orca host
# gets Nix's org.a11y.Bus D-Bus activation + at-spi-dbus-bus user unit with
# X-SwitchMethod=keep-old; non-Orca hosts get neither.
for spec in \
  "utsuho|yes:keep-old" \
  "shiori|yes:keep-old" \
  "fujiwara|yes:keep-old" \
  "chiyari|no:none" \
  "kyuusaku|no:none" \
  "mari|no:none"; do
  h=${spec%%|*}; want_a11y=${spec#*|}
  got=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$h.config" --apply '
    c: let
      dbus = if c.home.file ? ".local/share/dbus-1/services/org.a11y.Bus.service" then "yes" else "no";
      svc = if c.systemd.user.services ? at-spi-dbus-bus
            then (c.systemd.user.services.at-spi-dbus-bus.Unit."X-SwitchMethod" or "unset")
            else "none";
    in "${dbus}:${svc}"
  ' 2>/dev/null) || { fail "$h AT-SPI user bus" "eval failed"; continue; }
  if [ "$got" = "$want_a11y" ]; then
    pass "$h AT-SPI user bus: $got"
  else
    fail "$h AT-SPI user bus" "got '$got', want '$want_a11y'"
  fi
done

# Isolated regression tests for utsuho's ExecStartPre keyring-wait script
# (orca-serve-wait-keyring): runs against an isolated dbus-run-session +
# gnome-keyring-daemon and a stalled mock Unix socket (never touches the host
# keyring or session bus).
wait_keyring_drv=$(nix eval --raw "$FLAKE#homeConfigurations.utsuho.config.systemd.user.services.orca-serve.Service.ExecStartPre" --apply '
  pre: let
    p = if builtins.isList pre then builtins.head pre else pre;
  in builtins.head (builtins.attrNames (builtins.getContext p))
' 2>/dev/null || true)
wait_keyring=""
if [ -n "$wait_keyring_drv" ]; then
  wait_keyring=$(nix-store --realise "$wait_keyring_drv" 2>/dev/null | tail -1 || true)
fi
if [ -n "$wait_keyring" ] && [ -x "$wait_keyring" ]; then
  pass "utsuho orca-serve-wait-keyring builds and is executable"

  # Helper to time a command with sub-second monotonic precision (prints
  # "<rc> <elapsed_s>" on stdout; command output in "$out_file"). An outer
  # safety timeout reports rc=999 so it never aliases coreutils timeout's 124.
  cat > "$T/run-timed.py" <<'EOF'
import subprocess, sys, time
out_file = sys.argv[1]
max_wait = float(sys.argv[2])
cmd = sys.argv[3:]
t0 = time.monotonic()
try:
    proc = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=max_wait)
    rc = proc.returncode
    out = proc.stdout
except subprocess.TimeoutExpired as exc:
    rc = 999
    out = (exc.stdout or b"") + b"\n<outer test timeout>"
dt = time.monotonic() - t0
with open(out_file, "wb") as f:
    f.write(out)
print(f"{rc} {dt:.3f}")
EOF
  within_budget() { # within_budget <elapsed_s> <max_s>
    "$py_host" -c 'import sys; sys.exit(0 if float(sys.argv[1]) <= float(sys.argv[2]) else 1)' "$1" "$2"
  }

  # (a) Unset DBUS_SESSION_BUS_ADDRESS fails fast with exit 1 (not 3).
  read -r rc dt < <("$py_host" "$T/run-timed.py" "$T/unset.out" 5 env -u DBUS_SESSION_BUS_ADDRESS "$wait_keyring")
  unset_err=$(cat "$T/unset.out")
  if [ "$rc" -eq 1 ] && within_budget "$dt" 1.0; then
    pass "orca-serve-wait-keyring fails fast (exit $rc in ${dt}s) when DBUS_SESSION_BUS_ADDRESS is unset"
  else
    fail "orca-serve-wait-keyring unset bus" "exit=$rc dt=${dt}s err='$unset_err'"
  fi

  # (b), (c), & (d) Isolated gnome-keyring-daemon: unlocked succeeds promptly,
  # locked fails (non-zero, not 3) within the 6s budget, and an unlock delayed
  # past 6s (6.15s) fails the first preflight at ~6.0s and then succeeds on a
  # subsequent preflight once unlocked.
  dbus_out=$(nix build --no-link --print-out-paths "$FLAKE#homeConfigurations.utsuho.pkgs.dbus^out" 2>/dev/null | tail -1 || true)
  gkd_out=$(nix build --no-link --print-out-paths "$FLAKE#homeConfigurations.utsuho.pkgs.gnome-keyring^out" 2>/dev/null | tail -1 || true)
  if [ -x "$dbus_out/bin/dbus-run-session" ] && [ -x "$gkd_out/bin/gnome-keyring-daemon" ]; then
    mkdir -p "$T/kr-home" "$T/kr-data" "$T/kr-run"
    chmod 700 "$T/kr-run"

    cat > "$T/run-unlocked.sh" <<'EOF'
#!/usr/bin/env bash
set -u
gkd=$1; wait_script=$2
printf '%s' "test-passphrase-1234" | "$gkd" --unlock --foreground --components=secrets >/dev/null 2>&1 &
gkd_pid=$!
trap 'kill "$gkd_pid" 2>/dev/null || true; wait "$gkd_pid" 2>/dev/null || true' EXIT
"$wait_script"
EOF
    chmod +x "$T/run-unlocked.sh"
    read -r rc dt < <("$py_host" "$T/run-timed.py" "$T/unlocked.out" 12 \
      env -i HOME="$T/kr-home" XDG_DATA_HOME="$T/kr-data" XDG_RUNTIME_DIR="$T/kr-run" PATH="$dbus_out/bin:/usr/bin:/bin" \
      "$dbus_out/bin/dbus-run-session" --config-file="$dbus_out/share/dbus-1/session.conf" -- "$BASH" "$T/run-unlocked.sh" "$gkd_out/bin/gnome-keyring-daemon" "$wait_keyring")
    unlocked_err=$(cat "$T/unlocked.out")
    if [ "$rc" -eq 0 ] && within_budget "$dt" 3.0; then
      pass "orca-serve-wait-keyring exits 0 promptly (${dt}s) when default collection is unlocked"
    else
      fail "orca-serve-wait-keyring unlocked collection" "exit=$rc dt=${dt}s err='$unlocked_err'"
    fi

    cat > "$T/run-locked.sh" <<'EOF'
#!/usr/bin/env bash
set -u
gkd=$1; wait_script=$2
"$gkd" --start --foreground --components=secrets >/dev/null 2>&1 &
gkd_pid=$!
trap 'kill "$gkd_pid" 2>/dev/null || true; wait "$gkd_pid" 2>/dev/null || true' EXIT
"$wait_script"
EOF
    chmod +x "$T/run-locked.sh"
    read -r rc dt < <("$py_host" "$T/run-timed.py" "$T/locked.out" 12 \
      env -i HOME="$T/kr-home" XDG_DATA_HOME="$T/kr-data" XDG_RUNTIME_DIR="$T/kr-run" PATH="$dbus_out/bin:/usr/bin:/bin" \
      "$dbus_out/bin/dbus-run-session" --config-file="$dbus_out/share/dbus-1/session.conf" -- "$BASH" "$T/run-locked.sh" "$gkd_out/bin/gnome-keyring-daemon" "$wait_keyring")
    locked_err=$(cat "$T/locked.out")
    if [ "$rc" -ne 0 ] && [ "$rc" -ne 3 ] && [ "$rc" -ne 999 ] && within_budget "$dt" 6.3 && grep -q 'default Secret Service collection is locked' <<<"$locked_err"; then
      pass "orca-serve-wait-keyring fails within 6s budget (exit $rc in ${dt}s) when default collection is locked"
    else
      fail "orca-serve-wait-keyring locked collection" "exit=$rc dt=${dt}s err='$locked_err'"
    fi

    cat > "$T/late-unlock.py" <<'EOF'
import signal, subprocess, sys, time
gkd = sys.argv[1]
delay = float(sys.argv[2])
wait_script = sys.argv[3]
result_file = sys.argv[4]

# Spawn delayed unlock in a child that sleeps `delay` seconds before starting
# gnome-keyring-daemon --unlock. Do not kill it until after the second preflight.
unlocker = subprocess.Popen([
    sys.executable, "-c",
    "import subprocess, sys, time; "
    "time.sleep(float(sys.argv[2])); "
    "p = subprocess.Popen([sys.argv[1], '--unlock', '--foreground', '--components=secrets'], "
    "stdin=subprocess.PIPE, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL); "
    "p.stdin.write(b'test-passphrase-1234'); p.stdin.close(); p.wait()",
    gkd, str(delay),
], start_new_session=True)

try:
    t0 = time.monotonic()
    p1 = subprocess.run([wait_script], stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=12)
    dt1 = time.monotonic() - t0

    # Let the delayed unlock arrive past 6.15s, then confirm a retry succeeds.
    t1 = time.monotonic()
    p2 = subprocess.run([wait_script], stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=12)
    dt2 = time.monotonic() - t1

    with open(result_file, "w") as f:
        f.write(f"{p1.returncode} {dt1:.3f} {p2.returncode} {dt2:.3f}\n")
finally:
    try:
        import os
        os.killpg(unlocker.pid, signal.SIGTERM)
    except ProcessLookupError:
        pass
    try:
        unlocker.wait(timeout=3)
    except subprocess.TimeoutExpired:
        try:
            import os
            os.killpg(unlocker.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
EOF
    env -i HOME="$T/kr-home" XDG_DATA_HOME="$T/kr-data" XDG_RUNTIME_DIR="$T/kr-run" PATH="$dbus_out/bin:/usr/bin:/bin" \
      "$dbus_out/bin/dbus-run-session" --config-file="$dbus_out/share/dbus-1/session.conf" -- "$py_host" "$T/late-unlock.py" "$gkd_out/bin/gnome-keyring-daemon" 6.15 "$wait_keyring" "$T/late.res" >/dev/null 2>&1
    if [ -s "$T/late.res" ]; then
      read -r rc1 dt1 rc2 dt2 < "$T/late.res"
      if [ "$rc1" -ne 0 ] && [ "$rc1" -ne 3 ] && within_budget "$dt1" 6.3 && [ "$rc2" -eq 0 ] && within_budget "$dt2" 3.0; then
        pass "orca-serve-wait-keyring fails first preflight (exit $rc1 in ${dt1}s) on 6.15s late unlock and succeeds on retry (exit $rc2 in ${dt2}s)"
      else
        fail "orca-serve-wait-keyring late unlock" "first=(exit=$rc1 dt=${dt1}s) retry=(exit=$rc2 dt=${dt2}s)"
      fi
    else
      fail "orca-serve-wait-keyring late unlock" "fixture produced no result"
    fi
  else
    fail "isolated keyring test deps" "missing dbus-run-session or gnome-keyring-daemon"
  fi

  # (e) Stalled D-Bus Unix socket (accepts connections and never completes auth)
  # must exit non-zero (not 3) strictly within the hard 6s wall-clock budget.
  cat > "$T/stalled-dbus.py" <<'EOF'
import os, socket, sys
path = sys.argv[1]
if os.path.exists(path):
    os.unlink(path)
srv = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
srv.bind(path)
srv.listen(16)
open(path + ".ready", "w").close()
conns = []
while True:
    c, _ = srv.accept()
    conns.append(c)
EOF
  stalled_sock="$T/stalled-dbus.sock"
  "$py_host" "$T/stalled-dbus.py" "$stalled_sock" >/dev/null 2>&1 &
  stalled_pid=$!
  for _ in $(seq 50); do [ -e "${stalled_sock}.ready" ] && break; sleep 0.1; done
  if [ -e "${stalled_sock}.ready" ]; then
    read -r rc dt < <("$py_host" "$T/run-timed.py" "$T/stalled.out" 12 \
      env DBUS_SESSION_BUS_ADDRESS="unix:path=$stalled_sock" "$wait_keyring")
    stalled_err=$(cat "$T/stalled.out")
    if [ "$rc" -ne 0 ] && [ "$rc" -ne 3 ] && [ "$rc" -ne 999 ] && within_budget "$dt" 6.3; then
      pass "orca-serve-wait-keyring exits within 6s budget (exit $rc in ${dt}s) on a stalled D-Bus socket"
    else
      fail "orca-serve-wait-keyring stalled D-Bus socket" "exit=$rc dt=${dt}s err='$stalled_err'"
    fi
  else
    fail "stalled D-Bus socket fixture" "socket did not become ready"
  fi
  kill "$stalled_pid" 2>/dev/null || true
  wait "$stalled_pid" 2>/dev/null || true

  # (f) KillMode=process cancellation test: send SIGTERM ONLY to the
  # ExecStartPre PID while gdbus is stalled mid-handshake, and assert it exits
  # promptly, the stalled connection closes promptly, and ZERO descendant
  # processes (timeout/poll/gdbus) survive.
  cat > "$T/cancel-test.py" <<'EOF'
import os, select, signal, socket, subprocess, sys, time

wait_script = sys.argv[1]
sock_path = sys.argv[2]
token = f"ORCA_CANCEL_TOKEN_{os.getpid()}_{time.monotonic_ns()}"

if os.path.exists(sock_path):
    os.unlink(sock_path)
srv = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
srv.bind(sock_path)
srv.listen(4)
srv.settimeout(3.0)

env = os.environ.copy()
env["DBUS_SESSION_BUS_ADDRESS"] = f"unix:path={sock_path}"
env["ORCA_CANCEL_TEST_TOKEN"] = token

proc = subprocess.Popen([wait_script], env=env, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
conn = None
try:
    # Wait until gdbus actually connects to our stalled D-Bus socket.
    conn, _ = srv.accept()
    # Give exec'd timeout a brief moment if needed; connection already proves
    # timeout -> poll -> inner timeout -> gdbus are all running.
    t0 = time.monotonic()
    # Send SIGTERM ONLY to the ExecStartPre PID (KillMode=process semantics).
    os.kill(proc.pid, signal.SIGTERM)
    rc = proc.wait(timeout=3.0)
    exit_dt = time.monotonic() - t0

    # Verify the stalled client socket sees EOF promptly.
    conn.setblocking(False)
    eof = False
    eof_dt = None
    deadline = t0 + 2.0
    while time.monotonic() < deadline:
        r, _, _ = select.select([conn], [], [], 0.05)
        if r:
            data = conn.recv(4096)
            if data == b"":
                eof = True
                eof_dt = time.monotonic() - t0
                break
    if eof_dt is None:
        eof_dt = time.monotonic() - t0

    # Scan /proc for any surviving process carrying our unique token.
    survivors = []
    for entry in os.listdir("/proc"):
        if not entry.isdigit():
            continue
        pid = int(entry)
        if pid == os.getpid():
            continue
        try:
            with open(f"/proc/{pid}/environ", "rb") as f:
                if token.encode() in f.read():
                    with open(f"/proc/{pid}/cmdline", "rb") as cf:
                        cmd = cf.read().replace(b"\x00", b" ").decode("utf-8", "replace").strip()
                    survivors.append(f"{pid}:{cmd}")
        except OSError:
            pass

    print(f"rc={rc} exit_dt={exit_dt:.3f} eof={int(eof)} eof_dt={eof_dt:.3f} survivors={len(survivors)}")
    if survivors:
        print("SURVIVORS:" + ";".join(survivors))
finally:
    if conn is not None:
        conn.close()
    srv.close()
    try:
        os.unlink(sock_path)
    except OSError:
        pass
    if proc.poll() is None:
        proc.kill()
        proc.wait()
EOF
  cancel_out=$("$py_host" "$T/cancel-test.py" "$wait_keyring" "$T/cancel-dbus.sock" 2>&1)
  cancel_line=$(head -1 <<<"$cancel_out")
  c_rc=$(sed -nE 's/.*rc=([^ ]+).*/\1/p' <<<"$cancel_line")
  c_exit_dt=$(sed -nE 's/.*exit_dt=([^ ]+).*/\1/p' <<<"$cancel_line")
  c_eof=$(sed -nE 's/.*eof=([^ ]+).*/\1/p' <<<"$cancel_line")
  c_eof_dt=$(sed -nE 's/.*eof_dt=([^ ]+).*/\1/p' <<<"$cancel_line")
  c_surv=$(sed -nE 's/.*survivors=([^ ]+).*/\1/p' <<<"$cancel_line")
  if [ -n "$c_rc" ] && [ "$c_rc" -ne 0 ] && [ "$c_rc" -ne 3 ] \
     && within_budget "$c_exit_dt" 1.0 \
     && [ "$c_eof" = "1" ] && within_budget "$c_eof_dt" 1.0 \
     && [ "$c_surv" = "0" ]; then
    pass "orca-serve-wait-keyring KillMode=process SIGTERM exits promptly (${c_exit_dt}s), closes stalled socket (${c_eof_dt}s), leaves 0 descendants"
  else
    fail "orca-serve-wait-keyring KillMode=process SIGTERM" "$cancel_out"
  fi
else
  fail "utsuho orca-serve-wait-keyring" "could not build ExecStartPre script"
fi

printf '\n%d/%d passed\n' "$((n-fails))" "$n"
[ "$fails" -eq 0 ]
