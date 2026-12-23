#!/usr/bin/env bash
# Cases for Modular model & API key host scoping across omp.nix and home.nix:
#
#   * Work hosts (`utsuho`, `kyuusaku`):
#       - omp-models.yml includes providers.modular (https://api.modular.com/v1
#         with zai-org/glm-5.3, minimax/minimax-m3, google/gemma-4-31b-it,
#         qwen/qwen3.8-27b) alongside providers.ko-ag.
#       - ompSettings sets .modelRoles.default = "modular/zai-org/glm-5.3".
#   * Personal hosts (`shiori`, `fujiwara`, `chiyari`, `mari`):
#       - omp-models.yml has zero Modular references and defines providers.ko-ag
#         (https://ai.ko.ag/v1, qwen4-35b-a3b-uncensored).
#       - ompSettings sets .modelRoles.default = "ko-ag/qwen4-35b-a3b-uncensored"
#         and has zero Modular references.
#   * sops.secrets.modularApiKey:
#       - Provisioned ONLY on work secrets hosts (`utsuho`).
#       - Absent on all personal hosts (`shiori`, `fujiwara`, `chiyari`, `mari`)
#         and on non-secrets host `kyuusaku`.
#
#   ./tests/omp-modular.sh
set -u
set -o pipefail

repo="$(cd "$(dirname "$0")/.." && pwd)"
flake="${1:-$repo}"

fails=0; n=0
ok()  { n=$((n+1)); printf 'ok %d - %s\n' "$n" "$1"; }
bad() { n=$((n+1)); fails=$((fails+1)); printf 'FAIL %d - %s\n' "$n" "$1"; }

hosts=$(nix eval --max-jobs 0 --json "$flake#homeConfigurations" \
  --apply builtins.attrNames 2>/dev/null | jq -r '.[]') \
  || { echo "could not list homeConfigurations" >&2; exit 1; }

is_work_host() {
  case "$1" in
    utsuho|kyuusaku) return 0 ;;
    *) return 1 ;;
  esac
}

for host in $hosts; do
  models_data=$(nix eval --max-jobs 0 --raw "$flake#homeConfigurations.$host.config.home.activation.ompModelsConfig.data" 2>/dev/null) \
    || { bad "$host: could not evaluate ompModelsConfig"; continue; }
  settings_data=$(nix eval --max-jobs 0 --raw "$flake#homeConfigurations.$host.config.home.activation.ompSettings.data" 2>/dev/null) \
    || { bad "$host: could not evaluate ompSettings"; continue; }

  # Extract the omp-models.yml store path referenced by install in ompModelsConfig
  models_path=$(grep -oE '/nix/store/[^"]+omp-models\.yml' <<<"$models_data" | head -n1)
  if [ -z "$models_path" ]; then
    bad "$host: could not find omp-models.yml store path in ompModelsConfig"
    continue
  fi

  # Realise the trivial writeText file (platform-independent text file) or read
  # via nix eval if on a different host system (e.g. aarch64-darwin mari).
  models_drv=$(nix eval --max-jobs 0 --raw "$flake#homeConfigurations.$host.config.home.activation.ompModelsConfig.data" \
    --apply 's:
      let drvs = builtins.filter (p: builtins.match ".*-omp-models\\.yml\\.drv" p != null)
        (builtins.attrNames (builtins.getContext s));
      in if drvs == [] then "" else builtins.head drvs' 2>/dev/null || true)

  if [ -n "$models_drv" ]; then
    # Read the derivation's text directly (zero builds, works cross-arch for mari too!)
    models_json=$(nix derivation show "$models_drv" 2>/dev/null \
      | jq -r '(.derivations // .) | to_entries[0].value | (.structuredAttrs.text // .env.text // "")')
  else
    models_json=""
  fi

  if [ -z "$models_json" ] || ! jq -e '.providers | type == "object"' <<<"$models_json" >/dev/null 2>&1; then
    bad "$host: could not read valid JSON from omp-models.yml derivation"
    continue
  fi

  # Always verify ko-ag provider is intact
  if jq -e '.providers["ko-ag"].baseUrl == "https://ai.ko.ag/v1" and (.providers["ko-ag"].models | any(.id == "qwen4-35b-a3b-uncensored"))' <<<"$models_json" >/dev/null; then
    ok "$host: omp-models.yml defines providers.ko-ag (qwen4-35b-a3b-uncensored)"
  else
    bad "$host: omp-models.yml missing or malformed providers.ko-ag"
  fi

  if is_work_host "$host"; then
    if jq -e '
      .providers.modular.baseUrl == "https://api.modular.com/v1"
      and ([.providers.modular.models[].id] | sort == [
        "google/gemma-4-31b-it",
        "minimax/minimax-m3",
        "qwen/qwen3.8-27b",
        "zai-org/glm-5.3"
      ])
    ' <<<"$models_json" >/dev/null; then
      ok "$host: work host omp-models.yml keeps providers.modular with all 4 models"
    else
      bad "$host: work host omp-models.yml missing expected providers.modular models"
    fi

    if grep -Fq '.modelRoles.default = "modular/zai-org/glm-5.3"' <<<"$settings_data"; then
      ok "$host: work host ompSettings defaults to modular/zai-org/glm-5.3"
    else
      bad "$host: work host ompSettings missing modular/zai-org/glm-5.3 default"
    fi
  else
    if ! grep -iEq 'modular|glm-5\.3|minimax-m3|gemma-4-31b-it|qwen3\.8-27b' <<<"$models_json"; then
      ok "$host: personal host omp-models.yml has zero Modular references"
    else
      bad "$host: personal host omp-models.yml leaked Modular references: $models_json"
    fi

    if grep -Fq '.modelRoles.default = "ko-ag/qwen4-35b-a3b-uncensored"' <<<"$settings_data" \
      && ! grep -iq 'modular' <<<"$settings_data"; then
      ok "$host: personal host ompSettings defaults to ko-ag/qwen4-35b-a3b-uncensored with zero Modular references"
    else
      bad "$host: personal host ompSettings unexpected: $settings_data"
    fi
  fi

  # sops.secrets.modularApiKey scoping
  has_key=$(nix eval --max-jobs 0 --json "$flake#homeConfigurations.$host.config.sops.secrets" \
    --apply 'ss: ss ? modularApiKey' 2>/dev/null || echo "error")
  want_key=false
  [ "$host" = "utsuho" ] && want_key=true
  if [ "$has_key" = "$want_key" ]; then
    ok "$host: sops.secrets.modularApiKey present=$has_key (expected $want_key)"
  else
    bad "$host: sops.secrets.modularApiKey present=$has_key (expected $want_key)"
  fi
done

echo
if [ "$fails" = 0 ]; then echo "$n checks, all good"; else echo "$n checks, $fails failed"; fi
[ "$fails" = 0 ]
