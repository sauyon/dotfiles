#!/usr/bin/env bash
# Static contracts for mise.toml [tasks.bootstrap], [tasks.gcp-setup], and
# docs/new-host.md after Step 6 of kube/docs/gcp-admin.md.
#
# New dotfiles hosts enroll a per-host WIF device identity against KMS host-key
# (pool ko-hosts) and never fetch the legacy cluster Secret
# bootstrap/sops-gcp-key or materialize ~/.config/sops/gcp-key.json.
#
#   ./tests/bootstrap-no-legacy-gcp-key.sh
#
# No network, no python required (pure bash/awk/grep so it runs in nix-eval CI).
set -u

repo="$(cd "$(dirname "$0")/.." && pwd)"
mise_toml="$repo/mise.toml"
new_host_doc="$repo/docs/new-host.md"

fails=0; n=0
ok()  { n=$((n + 1)); printf 'ok %d - %s\n' "$n" "$1"; }
bad() { n=$((n + 1)); fails=$((fails + 1)); printf 'FAIL %d - %s\n' "$n" "$1"; }

if [ ! -r "$mise_toml" ]; then
  echo "FAIL 0 - $mise_toml missing or unreadable" >&2
  echo; echo "0 checks, 1 failed"; exit 1
fi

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

# ── 3. [tasks.bootstrap] retains its essential steps and sops tool pin ───────
if printf '%s\n' "$bootstrap_run" | grep -q 'finalize-ssh\.sh' \
   && printf '%s\n' "$bootstrap_run" | grep -q '/etc/sudoers\.d/99-bootstrap' \
   && printf '%s\n' "$bootstrap_run" | grep -q 'install\.determinate\.systems/nix' \
   && printf '%s\n' "$bootstrap_run" | grep -q 'system/deploy' \
   && printf '%s\n' "$bootstrap_run" | grep -q 'home-manager'; then
  ok "[tasks.bootstrap] preserves SSH/sudoers trap, Nix install, system/deploy, and home-manager switch"
else
  bad "[tasks.bootstrap] preserves SSH/sudoers trap, Nix install, system/deploy, and home-manager switch"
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

# ── 6. docs/new-host.md reflects WIF enrollment, not bootstrap/sops-gcp-key ──
if [ -r "$new_host_doc" ] \
   && ! grep -q 'bootstrap/sops-gcp-key' "$new_host_doc" \
   && ! grep -q 'create secret generic sops-gcp-key' "$new_host_doc" \
   && grep -q 'ko-hosts' "$new_host_doc" \
   && grep -q 'host-key' "$new_host_doc" \
   && grep -q 'install/wif/' "$new_host_doc"; then
  ok "docs/new-host.md drops bootstrap/sops-gcp-key and documents WIF enrollment"
else
  bad "docs/new-host.md drops bootstrap/sops-gcp-key and documents WIF enrollment"
fi

echo
if [ "$fails" -eq 0 ]; then
  echo "$n checks, 0 failed"
else
  echo "$n checks, $fails failed"
  exit 1
fi
