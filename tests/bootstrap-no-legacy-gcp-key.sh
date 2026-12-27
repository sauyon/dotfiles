#!/usr/bin/env bash
# Static and behavioral contracts for mise.toml [tasks.bootstrap],
# [tasks.gcp-setup], and docs/new-host.md after Step 6 of kube/docs/gcp-admin.md.
#
# New dotfiles hosts enroll a per-host WIF device identity against KMS host-key
# (pool ko-hosts) and never fetch the legacy cluster Secret
# bootstrap/sops-gcp-key or materialize ~/.config/sops/gcp-key.json.
#
#   ./tests/bootstrap-no-legacy-gcp-key.sh
#
# No network, no python required (pure bash/awk/grep so it runs in nix-eval CI),
# and never reads or writes the caller's $HOME.
set -u

repo="$(cd "$(dirname "$0")/.." && pwd)"
mise_toml="${BOOTSTRAP_TEST_MISE_TOML:-$repo/mise.toml}"
new_host_doc="$repo/docs/new-host.md"

fails=0; n=0
ok()  { n=$((n + 1)); printf 'ok %d - %s\n' "$n" "$1"; }
bad() { n=$((n + 1)); fails=$((fails + 1)); printf 'FAIL %d - %s\n' "$n" "$1"; }

if [ ! -r "$mise_toml" ]; then
  echo "FAIL 0 - $mise_toml missing or unreadable" >&2
  echo; echo "0 checks, 1 failed"; exit 1
fi

work="$(mktemp -d)"
if [ -z "$work" ] || [ ! -d "$work" ]; then
  echo "FAIL 0 - mktemp -d failed" >&2
  echo; echo "0 checks, 1 failed"; exit 1
fi
trap 'rm -rf -- "$work"' EXIT

# Extract a TOML table section from its header until the next [section] header.
toml_section() { # toml_section <file> <exact header line>
  awk -v hdr="$2" '
    $0 == hdr { in_sec = 1; print; next }
    in_sec && /^\[/ { exit }
    in_sec { print }
  ' "$1"
}

# Extract the body of a triple-single-quoted run = ''' ... ''' block inside a section.
task_run_body() { # stdin: section text
  awk '
    /^run = '\'''\'''\''$/ { in_run = 1; next }
    in_run && /^'\'''\'''\''$/ { exit }
    in_run { print }
  '
}

bootstrap_sec="$(toml_section "$mise_toml" '[tasks.bootstrap]')"
gcp_setup_sec="$(toml_section "$mise_toml" '[tasks.gcp-setup]')"
bootstrap_run="$(printf '%s\n' "$bootstrap_sec" | task_run_body)"
gcp_setup_run="$(printf '%s\n' "$gcp_setup_sec" | task_run_body)"

# ── 1. Sections exist and are non-empty (prevents vacuous passes) ────────────
if [ -n "$bootstrap_sec" ] && [ -n "$bootstrap_run" ]; then
  ok "mise.toml defines [tasks.bootstrap] with a non-empty run script"
else
  bad "mise.toml defines [tasks.bootstrap] with a non-empty run script"
fi

if [ -n "$gcp_setup_sec" ] && [ -n "$gcp_setup_run" ]; then
  ok "mise.toml defines [tasks.gcp-setup] with a non-empty run script"
else
  bad "mise.toml defines [tasks.gcp-setup] with a non-empty run script"
fi

# ── 2. [tasks.bootstrap] has no legacy bootstrap/sops-gcp-key fetch ──────────
if ! printf '%s\n' "$bootstrap_sec" | grep -qE 'bootstrap/sops-gcp-key|namespaces/bootstrap/secrets/sops-gcp-key|sops-gcp-key'; then
  ok "[tasks.bootstrap] does not reference bootstrap/sops-gcp-key"
else
  bad "[tasks.bootstrap] does not reference bootstrap/sops-gcp-key"
fi

if ! printf '%s\n' "$bootstrap_sec" | grep -q 'gcp-key\.json'; then
  ok "[tasks.bootstrap] does not reference or create gcp-key.json"
else
  bad "[tasks.bootstrap] does not reference or create gcp-key.json"
fi

if ! printf '%s\n' "$bootstrap_sec" | grep -qE 'keycloak\.ko\.ag|device_code|verification_uri_complete|qrencode'; then
  ok "[tasks.bootstrap] does not run the legacy Keycloak device-code fetch"
else
  bad "[tasks.bootstrap] does not run the legacy Keycloak device-code fetch"
fi

if ! grep -q 'sops-gcp-key' "$mise_toml"; then
  ok "mise.toml contains no sops-gcp-key references anywhere"
else
  bad "mise.toml contains no sops-gcp-key references anywhere"
fi

# ── 3. [tasks.bootstrap] retains active EXIT trap, essential steps, sops pin ─
if printf '%s\n' "$bootstrap_run" | grep -qE '^[[:space:]]*trap .*finalize-ssh\.sh.*/etc/sudoers\.d/99-bootstrap.*EXIT' \
   && printf '%s\n' "$bootstrap_run" | grep -q 'install\.determinate\.systems/nix' \
   && printf '%s\n' "$bootstrap_run" | grep -q 'system/deploy' \
   && printf '%s\n' "$bootstrap_run" | grep -q 'home-manager'; then
  ok "[tasks.bootstrap] has an active SSH/sudoers EXIT trap, Nix install, system/deploy, and home-manager switch"
else
  bad "[tasks.bootstrap] has an active SSH/sudoers EXIT trap, Nix install, system/deploy, and home-manager switch"
fi

tools_sops="$(toml_section "$mise_toml" '[tools]' | awk -F'"' '/^sops *=/{print $2; exit}')"
boot_sops="$(printf '%s\n' "$bootstrap_sec" | sed -n 's/^tools = { sops = "\([^"]*\)" }$/\1/p')"
if [ -n "$tools_sops" ] && [ "$boot_sops" = "$tools_sops" ]; then
  ok "[tasks.bootstrap].tools.sops stays in sync with [tools].sops ($tools_sops)"
else
  bad "[tasks.bootstrap].tools.sops stays in sync with [tools].sops (tools=${tools_sops:-<empty>}, bootstrap=${boot_sops:-<empty>})"
fi

# ── 4. [tasks.gcp-setup] does not create static SA keys or gcp-key.json ──────
if ! printf '%s\n' "$gcp_setup_sec" | grep -qE 'service-accounts keys create|gcp-key\.json'; then
  ok "[tasks.gcp-setup] does not create static service-account keys or gcp-key.json"
else
  bad "[tasks.gcp-setup] does not create static service-account keys or gcp-key.json"
fi

# ── 5. Embedded bash scripts parse cleanly and avoid Tera comment openers ────
if printf '%s\n' "$bootstrap_run" | sed 's/{{config_root}}/\/tmp\/repo/g' | bash -n; then
  ok "[tasks.bootstrap] embedded script passes bash -n"
else
  bad "[tasks.bootstrap] embedded script passes bash -n"
fi

if printf '%s\n' "$gcp_setup_run" | bash -n; then
  ok "[tasks.gcp-setup] embedded script passes bash -n"
else
  bad "[tasks.gcp-setup] embedded script passes bash -n"
fi

tera_open='{''#'
if ! printf '%s\n%s\n' "$bootstrap_run" "$gcp_setup_run" | grep -qF "$tera_open"; then
  ok "[tasks.bootstrap] and [tasks.gcp-setup] contain no Tera comment opener"
else
  bad "[tasks.bootstrap] and [tasks.gcp-setup] contain no Tera comment opener"
fi

# ── 6. docs/new-host.md orders WIF enrollment before running bootstrap ───────
enroll_line="$(grep -n 'install/wif/tpm-keygen\.sh' "$new_host_doc" 2>/dev/null | head -1 | cut -d: -f1)"
run_boot_line="$(grep -n '^bootstrap$' "$new_host_doc" 2>/dev/null | head -1 | cut -d: -f1)"
if [ -r "$new_host_doc" ] \
   && ! grep -q 'bootstrap/sops-gcp-key' "$new_host_doc" \
   && ! grep -q 'create secret generic sops-gcp-key' "$new_host_doc" \
   && grep -q 'ko-hosts' "$new_host_doc" \
   && grep -q 'host-key' "$new_host_doc" \
   && [ -n "$enroll_line" ] && [ -n "$run_boot_line" ] && [ "$enroll_line" -lt "$run_boot_line" ]; then
  ok "docs/new-host.md drops bootstrap/sops-gcp-key and documents WIF enrollment before bootstrap (line $enroll_line < $run_boot_line)"
else
  bad "docs/new-host.md drops bootstrap/sops-gcp-key and documents WIF enrollment before bootstrap (enroll=${enroll_line:-none}, bootstrap=${run_boot_line:-none})"
fi

# ── 7. Sandboxed behavioral execution of the extracted [tasks.bootstrap] ─────
# Runs the real extracted script inside an isolated mktemp dir with a disposable
# HOME, stubbed nix/curl/sudo/home-manager/tailscale/system-deploy, and a path
# containing a space (verifying quoting). Never touches the caller's $HOME.
sys_bash="$(command -v bash)"
sys_uname="$(command -v uname)"
sys_cat="$(command -v cat)"
sys_mkdir="$(command -v mkdir)"

run_bootstrap_case() {
  # Usage: run_bootstrap_case <case_name> <nix_present:0|1> <cred_present:0|1>
  #        <hm_present:0|1> <nix_eval_rc> <nix_build_rc> <nix_build_skip_create:0|1>
  #        <deploy_rc> <tailscale_status_rc> <want_rc:0|nonzero> <want_trace_csv>
  local cname="$1" nix_present="$2" cred_present="$3" hm_present="$4"
  local eval_rc="$5" build_rc="$6" build_skip_create="$7"
  local deploy_rc="$8" ts_status_rc="$9" want_rc="${10}" want_trace="${11}"

  local cdir="$work/$cname"
  local fake_home="$cdir/home"
  local fake_repo="$cdir/repo dir"
  local fake_store="$cdir/nix-store"
  local fake_profile="$cdir/nix-profile"
  local fake_cred="$fake_store/00000000000000000000000000000000-wif-hosts.json"
  local trace_file="$cdir/trace.log"
  local out_file="$cdir/output.log"
  local script_file="$cdir/bootstrap.sh"

  mkdir -p "$fake_home" "$fake_repo/system" "$fake_repo/install" "$fake_store" "$cdir/bin" "$cdir/sysbin"
  : > "$trace_file"

  ln -s "$sys_bash" "$cdir/sysbin/bash"
  ln -s "$sys_bash" "$cdir/sysbin/sh"
  ln -s "$sys_uname" "$cdir/sysbin/uname"
  ln -s "$sys_cat" "$cdir/sysbin/cat"
  ln -s "$sys_mkdir" "$cdir/sysbin/mkdir"

  if [ "$nix_present" = 1 ]; then
    mkdir -p "$fake_profile/etc/profile.d"
    printf '# stub nix-daemon.sh\n' > "$fake_profile/etc/profile.d/nix-daemon.sh"
  fi

  if [ "$cred_present" = 1 ]; then
    printf '{"type":"external_account"}\n' > "$fake_cred"
  fi

  # Render {{config_root}} into the extracted bootstrap script.
  awk -v rep="$fake_repo" '{ gsub(/\{\{config_root\}\}/, rep); print }' \
    <<<"$bootstrap_run" > "$script_file"
  chmod +x "$script_file"

  # Stub system/deploy: mirrors system/deploy:631 by requiring readable $fake_cred.
  cat > "$fake_repo/system/deploy" <<'STUB'
#!/usr/bin/env bash
printf 'deploy\n' >> "$TEST_TRACE"
if [ ! -r "$TEST_FAKE_CRED" ]; then
  printf 'deploy-missing-cred\n' >> "$TEST_TRACE"
  echo "stub deploy: credential config unreadable: $TEST_FAKE_CRED" >&2
  exit 1
fi
exit "${TEST_DEPLOY_RC:-0}"
STUB
  chmod +x "$fake_repo/system/deploy"

  cat > "$fake_repo/install/finalize-ssh.sh" <<'STUB'
#!/usr/bin/env bash
exit 0
STUB
  chmod +x "$fake_repo/install/finalize-ssh.sh"

  # Stub curl: only allows the Determinate Nix installer; rejects any legacy URL.
  cat > "$cdir/bin/curl" <<'STUB'
#!/usr/bin/env bash
case "$*" in
  *keycloak*|*sops-gcp-key*|*k8s.ko.ag*|*device_code*)
    printf 'LEGACY_CURL:%s\n' "$*" >> "$TEST_TRACE"
    exit 99
    ;;
  *https://install.determinate.systems/nix*)
    printf 'curl-nix-installer\n' >> "$TEST_TRACE"
    printf '#!/bin/sh\nexit 0\n'
    exit 0
    ;;
  *)
    printf 'UNEXPECTED_CURL:%s\n' "$*" >> "$TEST_TRACE"
    exit 99
    ;;
esac
STUB
  chmod +x "$cdir/bin/curl"

  # Stub sudo: records exact actions without touching host state.
  cat > "$cdir/bin/sudo" <<'STUB'
#!/usr/bin/env bash
if [ "$#" -ge 4 ] && [ "$1" = "sh" ] && [ "$2" = "-s" ] && [ "$3" = "--" ] && [ "$4" = "install" ]; then
  # Drain stdin first so pipe causality puts curl-nix-installer before sudo-nix-install.
  cat >/dev/null
  mkdir -p "$BOOTSTRAP_NIX_PROFILE/etc/profile.d"
  printf '# stub nix-daemon.sh\n' > "$BOOTSTRAP_NIX_PROFILE/etc/profile.d/nix-daemon.sh"
  printf 'sudo-nix-install\n' >> "$TEST_TRACE"
  exit 0
fi
if [ "$#" -eq 2 ] && [ "$1" = "-n" ] && [ "$2" = "$TEST_FAKE_REPO/install/finalize-ssh.sh" ]; then
  printf 'finalize-ssh\n' >> "$TEST_TRACE"
  exit 0
fi
if [ "$#" -eq 4 ] && [ "$1" = "-n" ] && [ "$2" = "rm" ] && [ "$3" = "-f" ] && [ "$4" = "/etc/sudoers.d/99-bootstrap" ]; then
  printf 'rm-99-bootstrap\n' >> "$TEST_TRACE"
  exit 0
fi
if [ "$#" -eq 2 ] && [ "$1" = "tailscale" ] && [ "$2" = "status" ]; then
  printf 'tailscale-status\n' >> "$TEST_TRACE"
  exit "${TEST_TS_STATUS_RC:-0}"
fi
if [ "$#" -eq 2 ] && [ "$1" = "tailscale" ] && [ "$2" = "up" ]; then
  printf 'tailscale-up\n' >> "$TEST_TRACE"
  exit 0
fi
printf 'UNEXPECTED_SUDO:%s\n' "$*" >> "$TEST_TRACE"
exit 99
STUB
  chmod +x "$cdir/bin/sudo"

  # Stub nix: supports eval (credential path), build (materializing WIF config),
  # and nix run github:nix-community/home-manager.
  cat > "$cdir/bin/nix" <<'STUB'
#!/usr/bin/env bash
case "$1" in
  eval)
    if [ "${2:-}" != "--raw" ] \
       || [[ "${3:-}" != "${TEST_FAKE_REPO}#homeConfigurations."*.config.sops.environment.GOOGLE_APPLICATION_CREDENTIALS ]]; then
      printf 'UNEXPECTED_NIX_EVAL:%s\n' "$*" >> "$TEST_TRACE"
      exit 99
    fi
    printf 'nix-eval\n' >> "$TEST_TRACE"
    if [ "${TEST_EVAL_RC:-0}" -ne 0 ]; then
      echo "error: attribute GOOGLE_APPLICATION_CREDENTIALS missing" >&2
      exit "$TEST_EVAL_RC"
    fi
    printf '%s' "$TEST_FAKE_CRED"
    exit 0
    ;;
  build)
    if [ "${2:-}" != "--no-link" ] \
       || [[ "${3:-}" != "${TEST_FAKE_REPO}#homeConfigurations."*.config.sops.environment.GOOGLE_APPLICATION_CREDENTIALS ]]; then
      printf 'UNEXPECTED_NIX_BUILD:%s\n' "$*" >> "$TEST_TRACE"
      exit 99
    fi
    printf 'nix-build\n' >> "$TEST_TRACE"
    if [ "${TEST_BUILD_RC:-0}" -ne 0 ]; then
      echo "error: build failed" >&2
      exit "$TEST_BUILD_RC"
    fi
    if [ "${TEST_BUILD_SKIP_CREATE:-0}" != 1 ]; then
      printf '{"type":"external_account"}\n' > "$TEST_FAKE_CRED"
    fi
    exit 0
    ;;
  run)
    if [ "${2:-}" = "github:nix-community/home-manager" ]; then
      printf 'nix-run-hm\n' >> "$TEST_TRACE"
      exit 0
    fi
    printf 'UNEXPECTED_NIX_RUN:%s\n' "$*" >> "$TEST_TRACE"
    exit 99
    ;;
  *)
    printf 'UNEXPECTED_NIX:%s\n' "$*" >> "$TEST_TRACE"
    exit 99
    ;;
esac
STUB
  chmod +x "$cdir/bin/nix"

  if [ "$hm_present" = 1 ]; then
    cat > "$cdir/bin/home-manager" <<'STUB'
#!/usr/bin/env bash
printf 'home-manager-switch\n' >> "$TEST_TRACE"
exit 0
STUB
    chmod +x "$cdir/bin/home-manager"
  fi

  local rc=0
  env -i \
    HOME="$fake_home" \
    PATH="$cdir/bin:$cdir/sysbin" \
    BOOTSTRAP_NIX_PROFILE="$fake_profile" \
    NIX_STORE_DIR="$fake_store" \
    TEST_TRACE="$trace_file" \
    TEST_FAKE_REPO="$fake_repo" \
    TEST_FAKE_CRED="$fake_cred" \
    TEST_EVAL_RC="$eval_rc" \
    TEST_BUILD_RC="$build_rc" \
    TEST_BUILD_SKIP_CREATE="$build_skip_create" \
    TEST_DEPLOY_RC="$deploy_rc" \
    TEST_TS_STATUS_RC="$ts_status_rc" \
    "$sys_bash" "$script_file" >"$out_file" 2>&1 || rc=$?

  local got_trace
  got_trace="$(paste -sd, "$trace_file")"

  # Check exit status
  local rc_ok=0
  if [ "$want_rc" = "0" ] && [ "$rc" -eq 0 ]; then
    rc_ok=1
  elif [ "$want_rc" = "nonzero" ] && [ "$rc" -ne 0 ]; then
    rc_ok=1
  fi
  if [ "$rc_ok" = 1 ]; then
    ok "$cname: exit status ($rc, expected $want_rc)"
  else
    bad "$cname: exit status ($rc, expected $want_rc); output: $(tr '\n' ' ' < "$out_file")"
  fi

  # Check exact invocation order (this also proves finalize-ssh precedes rm-99-bootstrap)
  if [ "$got_trace" = "$want_trace" ]; then
    ok "$cname: exact invocation order ($got_trace)"
  else
    bad "$cname: exact invocation order"$'\n'"      want: $want_trace"$'\n'"      got:  $got_trace"
  fi

  # Check zero legacy key file creation in disposable $HOME and zero legacy requests
  if [ ! -e "$fake_home/.config/sops/gcp-key.json" ] \
     && [ ! -e "$fake_home/.config/sops" ] \
     && ! grep -q 'LEGACY_' "$trace_file"; then
    ok "$cname: zero gcp-key.json created and zero legacy requests"
  else
    bad "$cname: found legacy key artifact or legacy request in $fake_home / $trace_file"
  fi
}

# Case A: Clean store + Nix absent + no home-manager (fresh host) -> builds WIF
# credential config BEFORE system/deploy, then runs HM switch + tailscale up,
# and finalizes SSH before removing 99-bootstrap.
run_bootstrap_case \
  "fresh-clean-store" \
  0 0 0 0 0 0 0 1 0 \
  "curl-nix-installer,sudo-nix-install,nix-eval,nix-build,deploy,nix-run-hm,tailscale-status,tailscale-up,finalize-ssh,rm-99-bootstrap"

# Case B: Populated store + Nix present + home-manager present -> skips curl and
# nix build, runs deploy -> home-manager switch -> tailscale status, then cleans up.
run_bootstrap_case \
  "populated-store" \
  1 1 1 0 0 0 0 0 0 \
  "nix-eval,deploy,home-manager-switch,tailscale-status,finalize-ssh,rm-99-bootstrap"

# Case C: Clean store + nix build fails -> fatal before deploy/HM/tailscale,
# still runs finalize-ssh before removing 99-bootstrap.
run_bootstrap_case \
  "clean-store-build-fails" \
  1 0 1 0 1 0 0 0 nonzero \
  "nix-eval,nix-build,finalize-ssh,rm-99-bootstrap"

# Case D: Unenrolled host (nix eval fails) -> fatal before build/deploy/HM,
# still runs finalize-ssh before removing 99-bootstrap.
run_bootstrap_case \
  "unenrolled-eval-fails" \
  1 0 1 1 0 0 0 0 nonzero \
  "nix-eval,finalize-ssh,rm-99-bootstrap"

# Case E: system/deploy fails -> fatal before HM/tailscale, still runs
# finalize-ssh before removing 99-bootstrap.
run_bootstrap_case \
  "deploy-fails" \
  1 1 1 0 0 0 1 0 nonzero \
  "nix-eval,deploy,finalize-ssh,rm-99-bootstrap"

# Case F: Clean store where nix build exits 0 without materializing cred path ->
# fail-closed before deploy, still runs finalize-ssh before removing 99-bootstrap.
run_bootstrap_case \
  "build-unreadable-cred-fails" \
  1 0 1 0 0 1 0 0 nonzero \
  "nix-eval,nix-build,finalize-ssh,rm-99-bootstrap"

echo
if [ "$fails" -eq 0 ]; then
  echo "$n checks, 0 failed"
else
  echo "$n checks, $fails failed"
  exit 1
fi
