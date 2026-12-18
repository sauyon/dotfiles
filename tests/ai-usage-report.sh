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
  "$T/agy/brain/a1/.system_generated/logs" "$T/agy/log"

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
EOF
cat > "$T/agy/log/cli-20261217_193230.log" <<'EOF'
E1217 11:32:30.000000 1 errorreport.go:282] agent executor error: transport error (ResourceExhausted, HTTP 429): Individual quota reached. Resets in 46h1m35s.
E1217 11:32:30.000001 1 errorreport.go:282] generating and executing: transport error (ResourceExhausted, HTTP 429): Individual quota reached. Resets in 46h1m35s.
E1217 11:32:30.000002 1 session.go:289] Print mode: run ended with error and no response: Individual quota reached. Resets in 46h1m35s.
EOF

cat > "$T/config.json" <<EOF
{
  "rates_verified_on": "2026-12-17",
  "verdict_thresholds": {"keep": 1.0, "downgrade": 0.25},
  "subscriptions": {
    "claude": {"name":"Claude Max","price":200,"period":"month","cancelled":true,"ends_on":"2026-12-21","collector":"claude","roots":["$T/claude"]},
    "google": {"name":"Google AI Ultra","price":200,"period":"month","collector":"antigravity","roots":["$T/agy"]},
    "kimi": {"name":"Kimi Ultra","price":159,"period":"month","billed":"yearly","collector":"kimi","roots":["$T/kimi"]}
  },
  "model_aliases": {
    "gemini-4-neon-high":"gemini-4-neon",
    "kimi-code/k3.1-pro":"kimi-k3.1-pro"
  },
  "rates": {
    "claude-opus-5-5": {"verified_on":"2026-12-17","source":"https://platform.claude.com/docs/en/about-claude/pricing","per_million_tokens":{"input":4,"output":20,"cache_read":0.2,"cache_write_5m":5,"cache_write_1h":8}},
    "gemini-4-neon": {"verified_on":"2026-12-17","source":"https://ai.google.dev/gemini-api/docs/pricing#gemini-4-neon","per_million_tokens":{"input":3,"output":15,"cache_read":0.15}},
    "kimi-k3.1-pro": {"verified_on":"2026-12-17","source":"https://platform.moonshot.ai/docs/pricing/chat","per_million_tokens":{"input":2,"output":10,"cache_read":0.2,"cache_write_5m":2,"cache_write_1h":4}}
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
  (.windows[0].services | length) == 3 and
  .windows[0].services[0].plan_price == 45.16 and
  .windows[0].services[0].responses == 1 and
  .windows[0].services[0].pricing_complete == true and
  .windows[0].services[0].models[0].tokens.output == 1000000 and
  .windows[0].services[0].models[0].api_value == 29.8 and
  .windows[0].services[0].limit_hits == 1 and
  .windows[0].services[0].verdict == "cancel" and
  .windows[0].services[1].models[0].model == "gemini-4-neon" and
  .windows[0].services[1].models[0].responses == 1 and
  .windows[0].services[1].models[0].api_value == 18.15 and
  .windows[0].services[1].limit_hits == 2 and
  .windows[0].services[1].verdict == "downgrade" and
  .windows[0].services[2].plan_price == 35.9 and
  .windows[0].services[2].models[0].tokens.input == 1000000 and
  .windows[0].services[2].models[0].api_value == 52.2 and
  .windows[0].services[2].limit_hits == 1 and
  .windows[0].services[2].verdict == "keep" and
  .windows[1].services[0].plan_price == 109.68 and
  .windows[1].services[2].plan_price == 87.19
' "$T/report.json" >/dev/null; then
  pass "windows, proration, aliases, rates, verdicts, and deduplication"
else
  fail "report values" "JSON assertions failed"
  jq '.windows | map({key, services: [.services[] | {name, plan_price, responses, models, limit_hits, verdict}]})' "$T/report.json"
fi

if "$bin" --config "$T/config.json" --now 2026-12-17T12:00:00-08:00 --days 7 > "$T/report.md" &&
   grep -q '^## Last 7 days$' "$T/report.md" &&
   grep -q '| Service | Plan | API value | Value/price |' "$T/report.md" &&
   ! grep -q '^## Month to date$' "$T/report.md"; then
  pass "--days emits only the requested Markdown window"
else
  fail "Markdown invocation" "window or table mismatch"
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
