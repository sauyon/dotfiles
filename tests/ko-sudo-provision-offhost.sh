#!/usr/bin/env bash
# Offline. All key and request data are deterministic dummy fixtures.
set -euo pipefail
cd "$(dirname "$0")/.."
export T
T=$(mktemp -d /tmp/ko-test.XXXXXXXX)
trap 'rm -rf "$T"' EXIT
mkdir -p "$T/bin" "$T/repo/scripts" "$T/repo/system/ko-sudo"
# Redirect only the marker check, even when testing on the admin host.
sed 's| /etc/ko-sudo | "$T/marker" |g' scripts/ko-sudo-provision-offhost.sh > "$T/repo/scripts/run"
cd "$T/repo"
export PATH="$T/bin:$PATH" HOME="$T" KO_ADMIN_HOST=admin.local
unset RAILWAY_API_TOKEN RAILWAY_TOKEN RAILWAY_ENV
git init -q
dest=system/ko-sudo/host-sudo-pub.b64
printf '%s' 0123456789abcdef0123456789abcdef > "$T/hex"
head -c 32 /dev/zero | openssl base64 -A > "$T/seed"
head -c 1952 /dev/zero | openssl base64 -A > "$T/pub"
cat > "$T/bin/hostname" <<'EOF'
#!/usr/bin/env bash
echo "${MACHINE:-shiori}"
EOF
cat > "$T/bin/uname" <<'EOF'
#!/usr/bin/env bash
if [[ $1 == -n ]]; then echo "${NODE:-shiori.local}"; else echo "${PLATFORM:-Darwin arm64}"; fi
EOF
cat > "$T/bin/nix" <<'EOF'
#!/usr/bin/env bash
echo "$*" >> "$T/build"
echo "$T"
EOF
cat > "$T/bin/ko-sudo-keygen" <<'EOF'
#!/usr/bin/env bash
set -eu
if [[ $0 == *approve ]]; then [[ $1 == keygen ]]; shift; fi
echo "$1" > "$T/work"
[[ $(stat -c %a "$1") == 700 ]]
head -c "${PUB:-1952}" /dev/zero | openssl base64 -A > "$1/host-sudo-pub.b64"
head -c "${SEED:-32}" /dev/zero | openssl base64 -A > "$1/host-sudo-seed.b64"
if [[ ${BAD:-} ]]; then echo '!' >> "$1/host-sudo-pub.b64"; fi
cat "$T/seed" >&2
EOF
ln -s ko-sudo-keygen "$T/bin/ko-sudo-approve"
cat > "$T/bin/ssh" <<'EOF'
#!/usr/bin/env bash
echo "$*" >> "$T/ssh"
cat "$T/hex"
printf '\n'
case ${INVALID:-} in
  newline) printf '\n' ;;
  partial) exit 1 ;;
esac
EOF
cat > "$T/bin/railway" <<'EOF'
#!/usr/bin/env bash
set -eu
echo "$*" >> "$T/calls"
case $1 in
  whoami)
    if [[ -f $T/out || ${NO_LOGIN:-} ]]; then echo Unauthorized >&2; exit 1; fi ;;
  variable)
    [[ $* == 'variable set --service secguard --project ee28ff13-a863-405f-bcfa-ec68e85d267f --environment 4e98d40d-afdb-4b68-a93b-5e81f6a7f14e --skip-deploys '* ]]
    case $* in
      *' KO_AUTH_HOST_SUDO_SIGNING_SEED_B64 --stdin')
        cmp -s "$T/seed" -
        if [[ ${FAIL:-} ]]; then
          # Keep dummy inodes to inspect the overwrite after unlink.
          ln "$(cat "$T/work")/host-sudo-seed.b64" "$T/zero-seed"
          ln "$(cat "$T/work")/request-secret" "$T/zero-request"
          cat "$T/seed" >&2
          exit 1
        fi ;;
      *' KO_AUTH_HOST_SUDO_REQUEST_SECRET --stdin')
        [[ $(stat -c %a "$(cat "$T/work")/request-secret") == 600 ]]
        cmp -s "$T/hex" - ;;
      *' KO_AUTH_HOST_SUDO_HOSTS=fujiwara') ;;
      *) exit 1 ;;
    esac ;;
  unlink) [[ $2 == --yes ]] ;;
  logout) touch "$T/out" ;;
  *) exit 1 ;;
esac
EOF
chmod +x "$T"/bin/*
run() {
  local expected=$1 rc=0
  shift
  rm -f "$T"/{out,work,ssh,build}
  : > "$T/calls"
  bash scripts/run "$@" > "$T/log" 2>&1 || rc=$?
  if grep -Fq -f "$T/hex" -f "$T/seed" "$T/log" "$T/calls"; then
    echo "secret in logs or argv" >&2; exit 1
  fi
  if [[ -f $T/work ]]; then [[ ! -e $(cat "$T/work") ]]; fi
  if [[ $rc != "$expected" ]]; then cat "$T/log"; exit 1; fi
  if ((rc)); then
    if grep -q logout "$T/calls"; then exit 1; fi
  fi
}
for MACHINE in FUJIwaRa admin.example; do
  export MACHINE
  run 1
  [[ ! -f $T/build && ! -s $T/calls ]]
done
unset MACHINE
NODE=Fujiwara.local run 1
touch "$T/marker"
run 1
rm "$T/marker"
SEED=31 run 1
PUB=1953 run 1
BAD=1 run 1
[[ ! -s $T/calls ]]
run 0 --dry-run
[[ ! -f $T/ssh && ! -s $T/calls && ! -e $dest ]]
grep -q '#ko-sudo-keygen' "$T/build"
NO_LOGIN=1 run 1
[[ $(cat "$T/calls") == whoami && ! -f $T/ssh ]]
INVALID=newline run 1
[[ $(cat "$T/calls") == whoami ]]
INVALID=partial run 1
[[ $(cat "$T/calls") == whoami ]]
FAIL=1 run 1
head -c 44 /dev/zero | cmp -s - "$T/zero-seed"
head -c 32 /dev/zero | cmp -s - "$T/zero-request"
grep -q 'SIGNING_SEED_B64 --stdin' "$T/calls"
[[ ! -e $dest ]]
run 0 --host owner@remote
grep -qx -- '-o BatchMode=no owner@remote sudo cat /etc/ko-sudo/request-secret' "$T/ssh"
cmp -s "$T/pub" "$dest"
[[ $(stat -c %a "$dest") == 644 && $(grep -c '^variable' "$T/calls") == 3 ]]
[[ $(tail -3 "$T/calls") == $'unlink --yes\nlogout\nwhoami' ]]
grep -q "kid=$(head -c 1952 /dev/zero | sha256sum | cut -c1-32)" "$T/log"
run 1
[[ ! -s $T/calls ]]
rm "$dest"
PLATFORM='Linux x86_64' run 0 --skip-request-secret --keep-railway-login
grep -q '#ko-sudo-approve' "$T/build"
[[ ! -f $T/ssh && $(wc -l < "$T/calls") == 3 ]]
if grep -Eq 'REQUEST_SECRET|logout|unlink' "$T/calls"; then exit 1; fi
echo "ok   off-host provisioning"
