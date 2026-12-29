#!/usr/bin/env bash
# ai-usage-report: declarative installation, real Nix-wrapped execution, both
# output formats, subscription proration, model aliases, and log deduplication.
#
#   ./tests/ai-usage-report.sh
#   ./tests/ai-usage-report.sh /path/to/flake
set -u
set -o pipefail

FLAKE="${1:-$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)}"
[ -f "$FLAKE/flake.nix" ] || { echo "no flake.nix in: $FLAKE" >&2; exit 1; }
echo "testing $FLAKE"

fails=0; n=0
pass() { n=$((n+1)); echo "ok   $1"; }
fail() { n=$((n+1)); echo "FAIL $1: $2"; fails=$((fails+1)); }

hosts=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations" \
  --apply builtins.attrNames 2>/dev/null | jq -r '.[]') \
  || { echo "could not list homeConfigurations" >&2; exit 1; }

drv=
for h in $hosts; do
  found=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$h.config.home.packages" \
    --apply 'ps: let m = builtins.filter (p: (p.meta.mainProgram or "") == "ai-usage-report") ps;
             in if m == [] then "" else (builtins.head m).drvPath' 2>/dev/null) \
    || { fail "$h" "home.packages did not evaluate"; continue; }
  if [ -n "$found" ]; then
    pass "$h: ai-usage-report in home.packages"
    [ "$h" = fujiwara ] && drv=$found
  else
    fail "$h" "ai-usage-report is missing"
  fi
  config=$(nix eval --max-jobs 0 --raw "$FLAKE#homeConfigurations.$h.config.home.file" \
    --apply 'fs: if builtins.any (n: builtins.match ".*ai-usage-report/config.json" n != null) (builtins.attrNames fs) then "yes" else "no"' 2>/dev/null)
  if [ "$config" = yes ]; then
    pass "$h: declarative JSON config"
  else
    fail "$h" "declarative JSON config is missing"
  fi
done

[ -n "$drv" ] || { echo "could not locate fujiwara ai-usage-report drvPath" >&2; exit 1; }
out=$(nix build --no-link --print-out-paths "${drv}^out") \
  || { echo "could not build ai-usage-report" >&2; exit 1; }
bin="$out/bin/ai-usage-report"
if [ -x "$bin" ] && "$bin" --help | grep -q -- '--month-to-date'; then
  pass "Nix package runs with its wrapped Python"
else
  fail "Nix package" "binary or --help failed"
fi

T=$(mktemp -d); trap 'rm -rf "$T"' EXIT
mkdir -p "$T/claude/project" \
  "$T/kimi/session_k1/agents/main" "$T/kimi/session_k1/logs" \
  "$T/agy/brain/a1/.system_generated/logs" "$T/agy/log" \
  "$T/agy-unpriced/brain/a2/.system_generated/logs" \
  "$T/codex/sessions/2026/12/17" \
  "$T/orca-codex/home/sessions/2026/12/17" \
  "$T/orca-codex/home/archived_sessions" \
  "$T/codex-unpriced/sessions/2026/12/17"

cat > "$T/claude/project/c1.jsonl" <<'EOF'
{"timestamp":"2026-12-17T18:00:00Z","sessionId":"c1","type":"assistant","message":{"id":"m1","model":"claude-opus-5-5","usage":{"input_tokens":1000000,"output_tokens":500000,"cache_read_input_tokens":1000000,"cache_creation_input_tokens":1000000,"cache_creation":{"ephemeral_1h_input_tokens":200000}}}}
{"timestamp":"2026-12-17T18:00:01Z","sessionId":"c1","type":"assistant","message":{"id":"m1","model":"claude-opus-5-5","usage":{"input_tokens":1000000,"output_tokens":1000000,"cache_read_input_tokens":1000000,"cache_creation_input_tokens":1000000,"cache_creation":{"ephemeral_1h_input_tokens":200000}}}}
{"timestamp":"2026-12-17T18:00:02Z","sessionId":"c1","type":"assistant","message":{"id":"synthetic","model":"<synthetic>","usage":{"input_tokens":0,"output_tokens":0,"cache_read_input_tokens":0,"cache_creation_input_tokens":0}}}
{"timestamp":"2026-12-17T18:01:00Z","sessionId":"c1","uuid":"limit1","type":"system","error":"rate_limit"}
EOF

kimi_time=$(date -u -d '2026-12-17 19:00:00' +%s)000
cat > "$T/kimi/session_k1/agents/main/wire.jsonl" <<EOF
{"type":"usage.record","time":$kimi_time,"model":"kimi-code/k3.1-pro","usage":{"inputOther":1000000,"output":5000000,"inputCacheRead":1000000,"inputCacheCreation":0}}
{"type":"step.end","time":$kimi_time,"model":"kimi-code/k3.1-pro","usage":{"inputOther":999999,"output":999999,"inputCacheRead":999999,"inputCacheCreation":0}}
EOF
cat > "$T/kimi/session_k1/logs/kimi-code.log" <<'EOF'
2026-12-17T19:45:00Z request failed with HTTP 429
EOF

cat > "$T/agy/brain/a1/.system_generated/logs/transcript_full.jsonl" <<'EOF'
{"step_index":1,"type":"PLANNER_RESPONSE","status":"DONE","created_at":"2026-12-17T19:30:00Z","model":"gemini-4-neon-high","input_tokens":1000000,"output_tokens":1000000,"cache_read_tokens":1000000}
{"step_index":2,"type":"CHECKPOINT","status":"DONE","created_at":"2026-12-17T19:31:00Z","input_tokens":999999,"output_tokens":999999,"cache_read_tokens":999999}
{"step_index":3,"type":"PLANNER_RESPONSE","status":"ERROR","created_at":"2026-12-17T19:32:00Z","error":"RESOURCE_EXHAUSTED: rate limit"}
{"step_index":4,"type":"PLANNER_RESPONSE","status":"DONE","created_at":"2026-12-17T19:33:00Z","model":"gemini-helium-high","input_tokens":1000000,"output_tokens":1000000,"cache_read_tokens":2000000}
EOF
cat > "$T/agy-unpriced/brain/a2/.system_generated/logs/transcript_full.jsonl" <<'EOF'
{"step_index":1,"type":"PLANNER_RESPONSE","status":"DONE","created_at":"2026-12-17T19:35:00Z","model":"gemini-internal-exp","input_tokens":50000,"output_tokens":10000,"cache_read_tokens":200000}
EOF
cat > "$T/agy/log/cli-20261217_193230.log" <<'EOF'
E1217 11:32:30.000000 1 errorreport.go:282] agent executor error: transport error (ResourceExhausted, HTTP 429): Individual quota reached. Resets in 46h1m35s.
E1217 11:32:30.000001 1 errorreport.go:282] generating and executing: transport error (ResourceExhausted, HTTP 429): Individual quota reached. Resets in 46h1m35s.
E1217 11:32:30.000002 1 session.go:289] Print mode: run ended with error and no response: Individual quota reached. Resets in 46h1m35s.
EOF

cat > "$T/codex/sessions/2026/12/17/rollout-2026-12-17T19-00-00-x1.jsonl" <<'EOF'
{"timestamp":"2026-12-17T19:00:00Z","type":"session_meta","payload":{"id":"x1","originator":"orca_desktop","cli_version":"0.174.0"}}
{"timestamp":"2026-12-17T19:00:01Z","type":"turn_context","payload":{"turn_id":"t1","model":"gpt-5.5"}}
{"timestamp":"2026-12-17T19:00:02Z","type":"event_msg","payload":{"type":"token_count","info":null,"rate_limits":{"primary":{"used_percent":0.0}}}}
{"timestamp":"2026-12-17T19:00:10Z","type":"event_msg","payload":{"type":"token_count","info":{"total_token_usage":{"input_tokens":200000,"cached_input_tokens":160000,"output_tokens":100000,"reasoning_output_tokens":25000,"total_tokens":300000},"last_token_usage":{"input_tokens":200000,"cached_input_tokens":160000,"output_tokens":100000,"reasoning_output_tokens":25000,"total_tokens":300000}}}}
{"timestamp":"2026-12-17T19:00:11Z","type":"event_msg","payload":{"type":"token_count","info":{"total_token_usage":{"input_tokens":200000,"cached_input_tokens":160000,"output_tokens":100000,"reasoning_output_tokens":25000,"total_tokens":300000},"last_token_usage":{"input_tokens":200000,"cached_input_tokens":160000,"output_tokens":100000,"reasoning_output_tokens":25000,"total_tokens":300000}}}}
{"timestamp":"2026-12-17T19:00:15Z","type":"event_msg","payload":{"type":"error","message":"You've hit your usage limit.","codex_error_info":"usage_limit_exceeded"}}
{"timestamp":"2026-12-17T19:00:16Z","type":"event_msg","payload":{"type":"task_complete","turn_id":"t1","error":{"message":"You've hit your usage limit.","codex_error_info":"usage_limit_exceeded"}}}
{"timestamp":"2026-12-17T19:05:00Z","type":"turn_context","payload":{"turn_id":"t2","model":"gpt-6.3-astra"}}
{"timestamp":"2026-12-17T19:05:10Z","type":"token_usage_record","payload":{"session_id":"x1","turn_id":"t2","model":"gpt-6.3-astra","usage":{"input_tokens":300000,"cached_input_tokens":200000,"cache_write_input_tokens":50000,"output_tokens":100000,"reasoning_output_tokens":40000,"total_tokens":400000},"thread_token_usage":{"input_tokens":500000,"cached_input_tokens":360000,"cache_write_input_tokens":50000,"output_tokens":200000,"reasoning_output_tokens":65000,"total_tokens":700000}}}
{"timestamp":"2026-12-17T19:05:11Z","type":"event_msg","payload":{"type":"token_count","info":{"total_token_usage":{"input_tokens":500000,"cached_input_tokens":360000,"cache_write_input_tokens":50000,"output_tokens":200000,"reasoning_output_tokens":65000,"total_tokens":700000},"last_token_usage":{"input_tokens":300000,"cached_input_tokens":200000,"cache_write_input_tokens":50000,"output_tokens":100000,"reasoning_output_tokens":40000,"total_tokens":400000}}}}
{"timestamp":"2026-12-17T19:05:20Z","type":"event_msg","payload":{"type":"task_complete","turn_id":"t2","error":{"message":"429 Too Many Requests","codex_error_info":"rate_limit_exceeded"}}}
{"timestamp":"2026-12-17T19:06:00Z","type":"turn_context","payload":{"turn_id":"t3","model":"gpt-6.3-astra"}}
{"timestamp":"2026-12-17T19:06:01Z","type":"event_msg","payload":{"type":"task_complete","turn_id":"t3","error":{"message":"Your access token could not be refreshed.","codex_error_info":"unauthorized"}}}
EOF
ln "$T/codex/sessions/2026/12/17/rollout-2026-12-17T19-00-00-x1.jsonl" \
  "$T/orca-codex/home/sessions/2026/12/17/rollout-2026-12-17T19-00-00-x1.jsonl"
cp "$T/codex/sessions/2026/12/17/rollout-2026-12-17T19-00-00-x1.jsonl" \
  "$T/orca-codex/home/archived_sessions/rollout-2026-12-17T19-00-00-x1-copy.jsonl"
cat > "$T/orca-codex/home/history.jsonl" <<'EOF'
{"timestamp":"2026-12-17T19:00:10Z","type":"event_msg","payload":{"type":"token_count","info":{"last_token_usage":{"input_tokens":999999,"cached_input_tokens":0,"output_tokens":999999}}}}
EOF

cat > "$T/codex-unpriced/sessions/2026/12/17/rollout-2026-12-17T19-10-00-g1.jsonl" <<'EOF'
{"timestamp":"2026-12-17T19:10:00Z","type":"session_meta","payload":{"id":"g1","originator":"codex-tui","cli_version":"0.174.0"}}
{"timestamp":"2026-12-17T19:10:01Z","type":"turn_context","payload":{"turn_id":"gt1","model":"codex-auto-review"}}
{"timestamp":"2026-12-17T19:10:05Z","type":"event_msg","payload":{"type":"token_count","info":{"total_token_usage":{"input_tokens":10000,"cached_input_tokens":6000,"output_tokens":500,"reasoning_output_tokens":200,"total_tokens":10500},"last_token_usage":{"input_tokens":10000,"cached_input_tokens":6000,"output_tokens":500,"reasoning_output_tokens":200,"total_tokens":10500}}}}
EOF

cat > "$T/config.json" <<EOF
{
  "rates_verified_on": "2026-12-21",
  "verdict_thresholds": {"keep": 1.0, "downgrade": 0.25},
  "subscriptions": {
    "claude": {"name":"Claude Max","price":200,"period":"month","cancelled":true,"ends_on":"2026-12-21","collector":"claude","roots":["$T/claude"]},
    "google": {"name":"Google AI Ultra","price":200,"period":"month","collector":"antigravity","roots":["$T/agy"]},
    "kimi": {"name":"Kimi Ultra","price":159,"period":"month","billed":"yearly","collector":"kimi","roots":["$T/kimi"]},
    "openai": {"name":"ChatGPT/Codex (\$100/mo)","billed_price":16800.0,"billed_currency":"JPY","fx_rate_per_usd":161.57,"fx_verified_on":"2026-12-21","period":"month","collector":"codex","roots":["$T/codex/sessions","$T/orca-codex"]}
  },
  "model_aliases": {
    "gemini-4-neon-high":"gemini-4-neon",
    "gemini-helium-high":"gemini-helium",
    "kimi-code/k3.1-pro":"kimi-k3.1-pro"
  },
  "rates": {
    "claude-opus-5-5": {"verified_on":"2026-12-17","source":"https://platform.claude.com/docs/en/about-claude/pricing","per_million_tokens":{"input":4,"output":20,"cache_read":0.2,"cache_write_5m":5,"cache_write_1h":8}},
    "gemini-4-neon": {"verified_on":"2026-12-17","source":"https://ai.google.dev/gemini-api/docs/pricing#gemini-4-neon","per_million_tokens":{"input":3,"output":15,"cache_read":0.15}},
    "gemini-helium": {"verified_on":"2026-12-21","source":"https://ai.google.dev/gemini-api/docs/pricing#gemini-helium","per_million_tokens":{"input":1.5,"output":7.5,"cache_read":0.075}},
    "kimi-k3.1-pro": {"verified_on":"2026-12-17","source":"https://platform.moonshot.ai/docs/pricing/chat","per_million_tokens":{"input":2,"output":10,"cache_read":0.2,"cache_write_5m":2,"cache_write_1h":4}},
    "gpt-5.5": {"verified_on":"2026-12-21","source":"https://developers.openai.com/api/docs/pricing","per_million_tokens":{"input":5,"output":30,"cache_read":0.5},"long_context":{"threshold":272000,"per_million_tokens":{"input":10,"output":45,"cache_read":1}}},
    "gpt-6.3-astra": {"verified_on":"2026-12-21","source":"https://developers.openai.com/api/docs/pricing","per_million_tokens":{"input":8,"output":40,"cache_read":0.4,"cache_write_5m":10},"long_context":{"threshold":272000,"per_million_tokens":{"input":16,"output":60,"cache_read":0.8,"cache_write_5m":20}}}
  }
}
EOF

if "$bin" --config "$T/config.json" --now 2026-12-17T12:00:00-08:00 --json > "$T/report.json"; then
  pass "default invocation emits JSON"
else
  fail "JSON invocation" "command failed"
fi

if jq -e '
  (.windows | length) == 2 and
  .windows[0].key == "last_7_days" and
  .windows[1].key == "month_to_date" and
  (.windows[0].services | length) == 4 and
  .windows[0].services[0].plan_price == 45.16 and
  .windows[0].services[0].responses == 1 and
  .windows[0].services[0].pricing_complete == true and
  .windows[0].services[0].value_is_lower_bound == false and
  .windows[0].services[0].models[0].tokens.output == 1000000 and
  .windows[0].services[0].models[0].api_value == 29.8 and
  .windows[0].services[0].limit_hits == 1 and
  .windows[0].services[0].verdict == "cancel" and
  .windows[0].services[1].pricing_complete == true and
  .windows[0].services[1].value_is_lower_bound == false and
  (.windows[0].services[1].reason | contains("partial API value") | not) and
  .windows[0].services[1].api_equivalent_value == 27.3 and
  .windows[0].services[1].models[0].model == "gemini-4-neon" and
  .windows[0].services[1].models[0].responses == 1 and
  .windows[0].services[1].models[0].api_value == 18.15 and
  .windows[0].services[1].models[1].model == "gemini-helium" and
  .windows[0].services[1].models[1].logged_as == ["gemini-helium-high"] and
  .windows[0].services[1].models[1].responses == 1 and
  .windows[0].services[1].models[1].tokens.cache_write == 0 and
  .windows[0].services[1].models[1].api_value == 9.15 and
  .windows[0].services[1].limit_hits == 2 and
  .windows[0].services[1].verdict == "downgrade" and
  .windows[0].services[2].plan_price == 35.9 and
  .windows[0].services[2].models[0].tokens.input == 1000000 and
  .windows[0].services[2].models[0].api_value == 52.2 and
  .windows[0].services[2].limit_hits == 1 and
  .windows[0].services[2].verdict == "keep" and
  .windows[0].services[3].service == "openai" and
  .windows[0].services[3].plan_price == 23.48 and
  .windows[0].services[3].sessions == 1 and
  .windows[0].services[3].responses == 2 and
  .windows[0].services[3].pricing_complete == true and
  .windows[0].services[3].value_is_lower_bound == false and
  .windows[0].services[3].api_equivalent_value == 11.24 and
  .windows[0].services[3].limit_hits == 2 and
  .windows[0].services[3].verdict == "downgrade" and
  .windows[0].services[3].models[0].model == "gpt-6.3-astra" and
  .windows[0].services[3].models[0].tokens.input == 50000 and
  .windows[0].services[3].models[0].tokens.cache_read == 200000 and
  .windows[0].services[3].models[0].tokens.cache_write == 50000 and
  .windows[0].services[3].models[0].tokens.output == 100000 and
  .windows[0].services[3].models[0].api_value == 7.96 and
  .windows[0].services[3].models[1].model == "gpt-5.5" and
  .windows[0].services[3].models[1].tokens.input == 40000 and
  .windows[0].services[3].models[1].tokens.cache_read == 160000 and
  .windows[0].services[3].models[1].tokens.output == 100000 and
  .windows[0].services[3].models[1].api_value == 3.28 and
  .windows[1].services[0].plan_price == 109.68 and
  .windows[1].services[2].plan_price == 87.19 and
  .windows[1].services[3].plan_price == 57.02
' "$T/report.json" >/dev/null; then
  pass "windows, proration, aliases, rates, verdicts, and deduplication"
else
  fail "report values" "JSON assertions failed"
  jq '.windows | map({key, services: [.services[] | {name, plan_price, responses, models, limit_hits, verdict}]})' "$T/report.json"
fi

cat > "$T/config-unpriced.json" <<EOF
{
  "rates_verified_on": "2026-12-21",
  "verdict_thresholds": {"keep": 1.0, "downgrade": 0.25},
  "subscriptions": {
    "openai": {"name":"ChatGPT/Codex (\$100/mo)","billed_price":16800.0,"billed_currency":"JPY","fx_rate_per_usd":161.57,"period":"month","collector":"codex","roots":["$T/codex-unpriced"]},
    "google": {"name":"Google AI Ultra","price":200,"period":"month","collector":"antigravity","roots":["$T/agy-unpriced"]}
  },
  "rates": {}
}
EOF
if "$bin" --config "$T/config-unpriced.json" --now 2026-12-17T12:00:00-08:00 --days 7 --json |
   jq -e '
     .windows[0].services[0].pricing_complete == false and
     .windows[0].services[0].value_is_lower_bound == true and
     .windows[0].services[0].unpriced_models == ["codex-auto-review"] and
     .windows[0].services[0].models[0].tokens.input == 4000 and
     .windows[0].services[0].models[0].tokens.cache_read == 6000 and
     .windows[0].services[0].models[0].tokens.output == 500 and
     .windows[0].services[1].pricing_complete == false and
     .windows[0].services[1].value_is_lower_bound == true and
     .windows[0].services[1].unpriced_models == ["gemini-internal-exp"] and
     (.windows[0].services[1].reason | contains("(partial API value)"))
   ' >/dev/null; then
  pass "unpriced Codex and Antigravity models mark partial pricing and lower bound"
else
  fail "unpriced models" "unexpected JSON output"
fi

# shellcheck disable=SC2016 # The grep patterns match literal dollar amounts.
if "$bin" --config "$T/config-unpriced.json" --now 2026-12-17T12:00:00-08:00 --days 7 > "$T/report-unpriced.md" &&
   grep -q '| Google AI Ultra | \$45.16 | \$0.00+ |' "$T/report-unpriced.md" &&
   grep -q '(partial API value)' "$T/report-unpriced.md" &&
   grep -q '| Google AI Ultra | gemini-internal-exp |.*| \$0.00+ |' "$T/report-unpriced.md"; then
  pass "unpriced Antigravity model renders + and partial API value in Markdown"
else
  fail "unpriced Antigravity Markdown" "missing + or partial API value marker"
fi

repo_config="$FLAKE/home/ai-usage-report.json"
if jq -e '
     (.subscriptions | has("claude") | not) and
     .subscriptions.openai.name == "ChatGPT/Codex ($100/mo)" and
     .subscriptions.openai.billed_price == 16800.0 and
     .subscriptions.openai.billed_currency == "JPY" and
     .subscriptions.openai.fx_rate_per_usd == 161.57 and
     .model_aliases["gemini-helium-high"] == "gemini-helium" and
     .rates["gemini-helium"].per_million_tokens == {"input": 1.5, "output": 7.5, "cache_read": 0.075}
   ' "$repo_config" >/dev/null; then
  pass "repo config lists the upgraded OpenAI plan and preserves Gemini Helium pricing"
else
  fail "repo config" "failed to validate home/ai-usage-report.json"
fi

# shellcheck disable=SC2016 # The grep pattern matches literal dollar amounts.
if HOME="$T/empty-home" "$bin" --config "$repo_config" --now 2026-12-28T12:00:00-08:00 \
     --days 7 > "$T/report-repo.md" 2> "$T/report-repo.err" &&
   [ ! -s "$T/report-repo.err" ] &&
   grep -Fq '| ChatGPT/Codex ($100/mo) | $23.48 |' "$T/report-repo.md" &&
   ! grep -Fq 'Claude Max' "$T/report-repo.md"; then
  pass "repo config renders a clean seven-day report with the prorated OpenAI plan"
else
  fail "repo weekly report" "unexpected output or diagnostics"
  cat "$T/report-repo.err" "$T/report-repo.md"
fi

# shellcheck disable=SC2016 # The grep patterns match literal dollar amounts.
if "$bin" --config "$T/config.json" --now 2026-12-17T12:00:00-08:00 --days 7 > "$T/report.md" &&
   grep -q '^## Last 7 days$' "$T/report.md" &&
   grep -q '| Service | Plan | API value | Value/price |' "$T/report.md" &&
   grep -q '| Google AI Ultra | \$45.16 | \$27.30 |' "$T/report.md" &&
   ! grep -q '| Google AI Ultra | \$45.16 | \$27.30+ |' "$T/report.md" &&
   ! grep -q '(partial API value)' "$T/report.md" &&
   grep -q 'no separate cache-write fee' "$T/report.md" &&
   ! grep -q 'cache writes are not; its API value is therefore a lower bound' "$T/report.md" &&
   ! grep -q '^## Month to date$' "$T/report.md"; then
  pass "--days emits accurate Markdown without misleading Antigravity cache-write claim"
else
  fail "Markdown invocation" "window, table, or Antigravity note mismatch"
fi

if "$bin" --config "$T/config.json" --now 2026-12-17T12:00:00-08:00 \
     --start 2026-12-01 --end 2026-12-01 --json |
   jq -e '.windows | length == 1 and .[0].key == "custom" and .[0].services[0].plan_price == 6.45' >/dev/null; then
  pass "custom inclusive date window"
else
  fail "custom window" "unexpected output"
fi

printf '\n%d/%d passed\n' "$((n-fails))" "$n"
[ "$fails" -eq 0 ]
