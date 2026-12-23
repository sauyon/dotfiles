#!/usr/bin/env bash
# Cases for zed.nix: Modular provider + MODULAR_API_KEY scoped strictly to
# work desktop hosts (`utsuho`), removed cleanly from personal desktop hosts
# (`shiori`, `fujiwara`) while keeping the nixVulkan + nixGL wrapper everywhere.
#
#   * On work desktop hosts (`utsuho`):
#       - agent.default_model names Modular / zai-org/glm-5.3, matching
#         language_models.openai_compatible.Modular.
#       - The zeditor wrapper exports MODULAR_API_KEY read at launch (not
#         embedded) and runs under both nixVulkan and nixGL.
#       - No zedPruneModular activation hook is emitted.
#   * On personal desktop hosts (`shiori`, `fujiwara`):
#       - userSettings defines no Modular provider and no Modular default_model.
#       - The zeditor wrapper references neither MODULAR_API_KEY nor
#         .config/modular/api-key, while still running under nixVulkan + nixGL.
#       - home.activation.zedPruneModular is emitted and strips previously-merged
#         Modular keys from settings.json without touching user settings or
#         non-Modular providers/models.
#
#   ./tests/zed-modular.sh            # all Linux desktop hosts (utsuho, shiori, fujiwara)
#   ./tests/zed-modular.sh utsuho     # single host
set -u
cd "$(dirname "$0")/.."

if [ "$#" -ge 1 ]; then
  hosts="$*"
else
  hosts="utsuho shiori fujiwara"
fi

fail=0
check() { if eval "$2"; then echo "ok   $1"; else echo "FAIL $1"; fail=1; fi; }

is_work_host() {
  case "$1" in
    utsuho|kyuusaku) return 0 ;;
    *) return 1 ;;
  esac
}

tested_prune=0

for host in $hosts; do
  cfg=".#homeConfigurations.$host.config.programs.zed-editor"
  settings=$(nix eval --max-jobs 0 --json "$cfg.userSettings" 2>/dev/null) \
    || { echo "could not evaluate zed settings for $host" >&2; exit 1; }
  pkg=$(nix build --cores 4 --max-jobs 2 --no-link --print-out-paths "$cfg.package" 2>/dev/null) \
    || { echo "could not build zed package for $host" >&2; exit 1; }
  wrapper="$pkg/bin/zeditor"

  check "$host: wrapper runs under nixVulkan" "grep -q '/bin/nixVulkan' '$wrapper'"
  check "$host: wrapper runs under nixGL" "grep -q '/bin/nixGL' '$wrapper'"

  if is_work_host "$host"; then
    provider=$(jq -r '.agent.default_model.provider // ""' <<<"$settings")
    model=$(jq -r '.agent.default_model.model // ""' <<<"$settings")

    check "$host: default provider '$provider' is defined" \
      "jq -e --arg p '$provider' '.language_models.openai_compatible[\$p]' <<<'$settings' >/dev/null"
    check "$host: default model '$model' is listed under it" \
      "jq -e --arg p '$provider' --arg m '$model' '.language_models.openai_compatible[\$p].available_models | any(.name == \$m)' <<<'$settings' >/dev/null"
    check "$host: default model is GLM 5.3" "[ '$model' = zai-org/glm-5.3 ]"

    envvar="$(tr '[:lower:]-' '[:upper:]_' <<<"$provider")_API_KEY"
    check "$host: wrapper exports $envvar" "grep -q 'export $envvar' '$wrapper'"
    check "$host: wrapper reads the key at launch" "grep -q '$envvar=\"\$(cat ' '$wrapper'"

    has_prune=$(nix eval --max-jobs 0 --json ".#homeConfigurations.$host.config.home.activation" \
      --apply 'a: a ? zedPruneModular' 2>/dev/null)
    check "$host: no zedPruneModular activation hook on work host" "[ '$has_prune' = false ]"
  else
    check "$host: userSettings has no Modular references" \
      "! grep -iq 'modular\|glm-5\.3' <<<'$settings'"
    check "$host: wrapper does not export MODULAR_API_KEY" \
      "! grep -q 'MODULAR_API_KEY' '$wrapper'"
    check "$host: wrapper does not read modular api-key" \
      "! grep -q 'modular/api-key' '$wrapper'"

    has_prune=$(nix eval --max-jobs 0 --json ".#homeConfigurations.$host.config.home.activation" \
      --apply 'a: a ? zedPruneModular' 2>/dev/null)
    check "$host: emits zedPruneModular activation hook" "[ '$has_prune' = true ]"

    if [ "$tested_prune" -eq 0 ] && [ "$has_prune" = true ]; then
      tested_prune=1
      prune_drv=$(nix eval --max-jobs 0 --raw ".#homeConfigurations.$host.config.home.activation.zedPruneModular.data" \
        --apply 's: builtins.head (builtins.attrNames (builtins.getContext s))' 2>/dev/null || true)
      prune_bin=$([ -n "$prune_drv" ] && nix build --cores 4 --max-jobs 2 --no-link --print-out-paths "${prune_drv}^out" 2>/dev/null || true)
      if [ -n "$prune_bin" ] && [ -x "$prune_bin" ]; then
        tmp_dir=$(mktemp -d)
        trap 'rm -rf "$tmp_dir"' EXIT

        # Case A: legacy shiori-shaped settings.json (Modular only)
        cat > "$tmp_dir/legacy.json" <<'EOF'
{
  "disable_ai": true,
  "base_keymap": "Emacs",
  "agent": {
    "default_model": {
      "model": "zai-org/glm-5.3",
      "provider": "Modular"
    }
  },
  "language_models": {
    "openai_compatible": {
      "Modular": {
        "api_url": "https://api.modular.com/v1",
        "available_models": [{ "name": "zai-org/glm-5.3" }]
      }
    }
  }
}
EOF
        chmod 0600 "$tmp_dir/legacy.json"
        "$prune_bin" "$tmp_dir/legacy.json"
        check "zed-prune-modular strips Modular and empty parents while preserving user settings" \
          "jq -e '. == {disable_ai: true, base_keymap: \"Emacs\"}' '$tmp_dir/legacy.json' >/dev/null"
        check "zed-prune-modular preserves file mode" \
          "[ '$(stat -c '%a' "$tmp_dir/legacy.json")' = 600 ]"

        # Case B: mixed providers/models — keeps non-Modular provider & default_model
        cat > "$tmp_dir/mixed.json" <<'EOF'
{
  "agent": {
    "default_model": {
      "model": "qwen4-35b-a3b-uncensored",
      "provider": "Local"
    }
  },
  "language_models": {
    "openai_compatible": {
      "Modular": { "api_url": "https://api.modular.com/v1" },
      "Local": { "api_url": "https://ai.ko.ag/v1" }
    }
  }
}
EOF
        "$prune_bin" "$tmp_dir/mixed.json"
        check "zed-prune-modular preserves non-Modular provider and default_model" \
          "jq -e '(.language_models.openai_compatible | has(\"Modular\") | not) and (.language_models.openai_compatible | has(\"Local\")) and (.agent.default_model.provider == \"Local\")' '$tmp_dir/mixed.json' >/dev/null"
      else
        echo "FAIL could not build zed-prune-modular script"
        fail=1
      fi
    fi
  fi
done

exit $fail
