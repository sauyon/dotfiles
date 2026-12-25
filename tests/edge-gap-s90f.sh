#!/usr/bin/env bash
# Cases for Samsung S90F-only edge gaps (defined in home.nix and hyprland.nix):
#   * Every desktop Linux (Hyprland) host scopes the 20px Waybar margin and
#     Hyprland `gaps_out` strictly to "Samsung Electric Company S90F 0x01000E00".
#   * Waybar defines three disjoint bars:
#       1. eDP-1 (battery, 0 margin)
#       2. Samsung S90F by EDID description (bluetooth, 20px top/left/right)
#       3. Catch-all external ["!eDP-1", "!<S90F>", "*"] (bluetooth, 0 margin)
#     Every test monitor (eDP-1, S90F on HDMI/DP, LG ULTRAGEAR on DP-4, another
#     display on HDMI-A-1, FALLBACK) matches exactly one bar with the expected
#     margins.
#   * Hyprland's generated hyprland.lua keeps general.gaps_out = 0 and targets
#     m[desc:Samsung Electric Company S90F 0x01000E00] with a named HL.CssGap
#     table { top = 0, right = 20, bottom = 20, left = 20 } (never a positional
#     array, which Hyprland 0.57.2's Lua API silently reads as [0, 0, 0, 0]).
#   * Hyprland --verify-config accepts the generated hyprland.lua.
#
#   ./tests/edge-gap-s90f.sh
#   ./tests/edge-gap-s90f.sh /path/to/flake
set -u
set -o pipefail

FLAKE="${1:-$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)}"
[ -f "$FLAKE/flake.nix" ] || { echo "no flake.nix in: $FLAKE" >&2; exit 1; }
command -v jq  >/dev/null 2>&1 || { echo "need jq on PATH"  >&2; exit 1; }
command -v lua >/dev/null 2>&1 || { echo "need lua on PATH" >&2; exit 1; }
echo "testing $FLAKE"

S90F="Samsung Electric Company S90F 0x01000E00"
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
fails=0; n=0
pass() { n=$((n+1)); echo "ok   $1"; }
fail() { n=$((n+1)); echo "FAIL $1: $2"; fails=$((fails+1)); }

cat > "$D/check-hypr.lua" <<'LUA'
local configPath = arg[1]
local configs, wsRules = {}, {}

local function dsp(path)
  return setmetatable({}, {
    __index = function(_, k) return dsp(path .. "." .. k) end,
    __call  = function(_, a) return { path = path, args = a } end,
  })
end

local hl = setmetatable({}, { __index = function(_, k) return dsp(k) end })
function hl.config(t) configs[#configs + 1] = t end
function hl.workspace_rule(t) wsRules[#wsRules + 1] = t end
function hl.on() return { remove = function() end } end
function hl.bind() end
function hl.monitor() end
function hl.device() end
function hl.dispatch() end

_G.hl = hl
dofile(configPath)

local genGapsOut = nil
for _, c in ipairs(configs) do
  if c.general and c.general.gaps_out ~= nil then
    genGapsOut = c.general.gaps_out
  end
end

if genGapsOut ~= 0 then
  io.stderr:write("expected general.gaps_out == 0, got " .. tostring(genGapsOut) .. "\n")
  os.exit(1)
end

if #wsRules ~= 1 then
  io.stderr:write("expected 1 workspace_rule, got " .. tostring(#wsRules) .. "\n")
  os.exit(1)
end

local r = wsRules[1]
local wantWs = "m[desc:" .. arg[2] .. "]"
if r.workspace ~= wantWs then
  io.stderr:write("workspace selector mismatch: want " .. wantWs .. ", got " .. tostring(r.workspace) .. "\n")
  os.exit(1)
end

local g = r.gaps_out
if type(g) ~= "table" or g[1] ~= nil
   or g.top ~= 0 or g.right ~= 20 or g.bottom ~= 20 or g.left ~= 20 then
  io.stderr:write("gaps_out must be named HL.CssGap {top=0,right=20,bottom=20,left=20}\n")
  os.exit(1)
end
LUA

wayland=$(nix eval --max-jobs 0 --json "$FLAKE#homeConfigurations" \
  --apply 'hs: builtins.mapAttrs (_: h: h.config.wayland.windowManager.hyprland.enable) hs' 2>/dev/null) \
  || { echo "could not list homeConfigurations" >&2; exit 1; }
hosts=$(jq -r 'to_entries[] | select(.value) | .key' <<<"$wayland")
[ -n "$hosts" ] || { echo "this flake has no hyprland hosts" >&2; exit 1; }

# Exact match of Waybar 0.16.0's isValidOutput array semantics:
#   - "!X" -> false immediately if X == name or X == identifier
#   - "X"  -> true immediately if X == name or X == identifier
#   - "*"  -> true immediately
check_waybar_match() {
  local cfg=$1 host=$2 name=$3 ident=$4 want_margin=$5
  local res
  res=$(jq -r --arg name "$name" --arg ident "$ident" '
    def matches($arr; $n; $id):
      reduce $arr[] as $item (null;
        if . != null then .
        elif ($item | startswith("!")) then
          ($item[1:]) as $pat |
          if ($pat == $n or $pat == $id) then false else null end
        elif ($item == $n or $item == $id or $item == "*") then true
        else null
        end
      ) // false;
    [ .[] | select(matches(.output; $name; $ident)) |
      [ (."margin-top" // 0), (."margin-left" // 0), (."margin-right" // 0) ] ]
    | "\(length)|\(.[0] // [] | map(tostring) | join(","))"
  ' "$cfg")
  local count=${res%%|*}
  local margins=${res#*|}
  local want="${want_margin},${want_margin},${want_margin}"
  if [ "$count" = "1" ] && [ "$margins" = "$want" ]; then
    pass "$host waybar ($name / $ident): 1 bar, margins=$margins"
  else
    fail "$host waybar ($name / $ident)" "want 1 bar with margins=$want, got count=$count margins=$margins"
  fi
}

for h in $hosts; do
  wb=$(nix build --no-link --print-out-paths \
    "$FLAKE#homeConfigurations.$h.config.xdg.configFile.\"waybar/config\".source") \
    || { fail "$h" "could not build waybar/config"; continue; }

  bar_count=$(jq 'length' "$wb")
  if [ "$bar_count" = "3" ]; then
    pass "$h waybar: 3 bar definitions (eDP-1, S90F, catch-all external)"
  else
    fail "$h waybar" "expected 3 bar definitions, got $bar_count"
  fi

  check_waybar_match "$wb" "$h" "eDP-1"    "BOE NE160QDM-NZ6 Unknown"               0
  check_waybar_match "$wb" "$h" "HDMI-A-1" "$S90F"                                  20
  check_waybar_match "$wb" "$h" "DP-1"     "$S90F"                                  20
  check_waybar_match "$wb" "$h" "DP-4"     "LG Electronics LG ULTRAGEAR 309NTVS8R807" 0
  check_waybar_match "$wb" "$h" "HDMI-A-1" "Dell Inc. DELL U3225QE ABC123"          0
  check_waybar_match "$wb" "$h" "FALLBACK" "FALLBACK"                               0

  hl=$(nix build --no-link --print-out-paths \
    "$FLAKE#homeConfigurations.$h.config.xdg.configFile.\"hypr/hyprland.lua\".source") \
    || { fail "$h" "could not build hypr/hyprland.lua"; continue; }

  if err=$(lua "$D/check-hypr.lua" "$hl" "$S90F" 2>&1); then
    pass "$h hyprland.lua: general.gaps_out=0, S90F m[desc:...] named CssGap {0,20,20,20}"
  else
    fail "$h hyprland.lua" "$err"
  fi
done

if command -v Hyprland >/dev/null 2>&1; then
  verify_host=$(head -n1 <<<"$hosts")
  hl_verify=$(nix build --no-link --print-out-paths \
    "$FLAKE#homeConfigurations.$verify_host.config.xdg.configFile.\"hypr/hyprland.lua\".source")
  if out=$(XDG_RUNTIME_DIR="$D" Hyprland --verify-config -c "$hl_verify" 2>&1) \
     && grep -q 'config ok' <<<"$out"; then
    pass "$verify_host hyprland.lua passes Hyprland --verify-config"
  else
    fail "$verify_host Hyprland --verify-config" "$out"
  fi
fi

echo "$((n-fails))/$n passed"
[ "$fails" -eq 0 ]
