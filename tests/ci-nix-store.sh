#!/usr/bin/env bash
# Cases for nix-home.yml's persistent /nix store mount and GC step.
#
# The contract pinned here:
#   1. The container mounts /nix:/nix, does not reference /nix-cache, and sets
#      cancel-in-progress: true so superseded runs do not queue up.
#   2. A mount preflight runs before the build step.
#   3. The post-push step is best-effort (continue-on-error), pins the built
#      out-paths under /nix/var/nix/gcroots/ci-nix-home, and runs `nix store gc`
#      only when free space on /nix drops below the threshold.
#
#   ./tests/ci-nix-store.sh            # against the working tree
#   WF=/path/to/nix-home.yml ./tests/ci-nix-store.sh
set -u

ROOT=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
WF="${WF:-$ROOT/.forgejo/workflows/nix-home.yml}"

D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
fails=0; n=0
ok()   { n=$((n+1)); echo "ok $n - $1"; }
fail() { n=$((n+1)); fails=$((fails+1)); echo "not ok $n - $1"; }
assert() {
  local desc=$1; shift
  if "$@"; then ok "$desc"; else fail "$desc"; fi
}

YQ=(nix run nixpkgs#yq-go --)
job='.jobs.build-and-push'

cip=$("${YQ[@]}" '.concurrency["cancel-in-progress"]' "$WF")
assert "cancel-in-progress is true" test "$cip" = "true"

vols=$("${YQ[@]}" "$job.container.volumes[]" "$WF" 2>/dev/null)
if [[ "$vols" == *"/nix:/nix"* ]]; then ok "container mounts /nix:/nix"; else fail "container mounts /nix:/nix"; fi
if [[ "$vols" != *"/nix-cache"* ]]; then ok "container does not mount /nix-cache"; else fail "container does not mount /nix-cache"; fi

conf=$("${YQ[@]}" "$job.env.NIX_CONFIG" "$WF")
if [[ "$conf" != *"file:///nix-cache"* ]]; then ok "NIX_CONFIG drops file:///nix-cache"; else fail "NIX_CONFIG drops file:///nix-cache"; fi
if [[ "$conf" == *"http://attic.attic.svc.cluster.local/kube"* ]]; then ok "NIX_CONFIG keeps in-cluster attic substituter"; else fail "NIX_CONFIG keeps in-cluster attic substituter"; fi
if [[ "$conf" == *"min-free ="* && "$conf" == *"max-free ="* ]]; then ok "NIX_CONFIG sets min-free and max-free"; else fail "NIX_CONFIG sets min-free and max-free"; fi

names=$("${YQ[@]}" "$job.steps[].name" "$WF")
pre=-1; build=-1; i=0
while IFS= read -r s; do
  case $s in
    *"persistent nix store must be mounted"*) pre=$i ;;
    "build home closures") build=$i ;;
  esac
  i=$((i+1))
done <<< "$names"
if [ "$pre" -ge 0 ] && [ "$pre" -lt "$build" ]; then
  ok "mount preflight exists and runs before the build"
else
  fail "mount preflight exists and runs before the build"
fi

pin='.steps[] | select(.name == "pin closure gcroots and gc if low disk")'
coe=$("${YQ[@]}" "$job | $pin | .continue-on-error" "$WF")
assert "pin/gc step is continue-on-error" test "$coe" = "true"

# Run the pin/gc step's real script with nix/df stubbed and paths redirected
# into $D: first with ample free space (no GC), then low free space (GC fires).
"${YQ[@]}" "$job | $pin | .run" "$WF" > "$D/pin.sh"
mkdir -p "$D/bin" "$D/nix/var/nix/gcroots"
cat > "$D/bin/nix" <<'STUB'
#!/usr/bin/env bash
printf '%s\n' "$*" > "$STUB_OUT"
STUB
cat > "$D/bin/df" <<'STUB'
#!/usr/bin/env bash
printf 'Filesystem 1048576-blocks Used Available Capacity Mounted on\n'
printf '/dev/sda 900000 100000 %s 12%% /nix\n' "$STUB_AVAIL"
STUB
chmod +x "$D/bin/nix" "$D/bin/df"
printf '/nix/store/aaa-utsuho\n/nix/store/bbb-fujiwara\n' > "$D/out-paths"

script=$(< "$D/pin.sh")
script=${script//\/tmp\/out-paths/$D\/out-paths}
script=${script//\/nix\/var\/nix/$D\/nix\/var\/nix}

STUB_AVAIL=500000 STUB_OUT="$D/gc-high" PATH="$D/bin:$PATH" bash -c "$script" > "$D/high.log" 2>&1
if [ "$(readlink "$D/nix/var/nix/gcroots/ci-nix-home/1")" = "/nix/store/aaa-utsuho" ] \
  && [ "$(readlink "$D/nix/var/nix/gcroots/ci-nix-home/2")" = "/nix/store/bbb-fujiwara" ]; then
  ok "pins all out-paths as gcroots"
else
  fail "pins all out-paths as gcroots"
fi
if [ ! -s "$D/gc-high" ]; then ok "skips gc when free space is above threshold"; else fail "skips gc when free space is above threshold"; fi

STUB_AVAIL=100000 STUB_OUT="$D/gc-low" PATH="$D/bin:$PATH" bash -c "$script" > "$D/low.log" 2>&1
if [[ "$(cat "$D/gc-low" 2>/dev/null)" == "store gc" ]]; then
  ok "runs nix store gc when free space drops below threshold"
else
  fail "runs nix store gc when free space drops below threshold"
fi

echo "$((n - fails))/$n passed"
[ "$fails" -eq 0 ]
