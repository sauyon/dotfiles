#!/usr/bin/env bash
# Owner workstation only. See docs/phone-approved-sudo.md before rotating.
set +vx
set -euo pipefail
umask 077
export LC_ALL=C
die() { echo "ko-sudo: $*" >&2; exit 1; }

short_name() {
  local name=${1##*@}
  printf '%s' "${name%%.*}" | tr '[:upper:]' '[:lower:]'
}
[[ ! -e /etc/ko-sudo && ! -L /etc/ko-sudo ]] || die "admin host marker present"
admin=$(short_name "${KO_ADMIN_HOST:-fujiwara}")
machine=$(hostname -s) || die "cannot identify workstation"
node=$(uname -n) || die "cannot identify workstation"
host=fujiwara
dry=0 skip=0 keep=0
while (($#)); do
  case $1 in
    --host) [[ ${2:-} =~ ^[a-zA-Z0-9_][a-zA-Z0-9_.@-]*$ ]] || die "expected SSH host or alias"
            host=$2; shift ;;
    --dry-run) dry=1 ;;
    --skip-request-secret) skip=1 ;;
    --keep-railway-login) keep=1 ;;
    *) die "usage: $0 [--host target] [--dry-run] [--skip-request-secret] [--keep-railway-login]" ;;
  esac
  shift
done
target=$(short_name "$host")
for name in "$machine" "$node"; do
  local_name=$(short_name "$name")
  [[ $local_name =~ ^[a-z0-9_][a-z0-9_-]*$ && $local_name != fujiwara &&
     $local_name != "$admin" && $local_name != "$target" ]] || die "run on a trusted off-host workstation"
done

cd "$(dirname "$0")/.."
dest=system/ko-sudo/host-sudo-pub.b64
for tool in git nix openssl jq ssh; do
  command -v "$tool" >/dev/null || die "install $tool"
done
check_destination() {
  local changes
  changes=$(git --no-optional-locks status --porcelain --untracked-files=all --ignored -- "$dest")
  [[ -z $changes && ! -L system && ! -L system/ko-sudo && ! -L $dest &&
     -w system/ko-sudo && ( ! -e $dest || -f $dest ) ]] || die "need a clean, writable $dest"
}
check_destination
case $(uname -sm) in
  'Darwin arm64')
    out=$(nix build --no-link --print-out-paths .#ko-sudo-keygen)
    keygen=("$out/bin/ko-sudo-keygen") ;;
  'Linux x86_64')
    out=$(nix build --no-link --print-out-paths .#ko-sudo-approve)
    keygen=("$out/bin/ko-sudo-approve" keygen) ;;
  *) die "use Apple Silicon macOS or x86_64 Linux" ;;
esac

# A fixed parent keeps the cleanup boundary independent of HOME and TMPDIR.
work=$(mktemp -d /tmp/ko-sudo.XXXXXXXX)
[[ $work =~ ^/tmp/ko-sudo\.[a-zA-Z0-9]{8}$ && -d $work && -O $work && ! -L $work &&
   ! $work -ef "$HOME" ]] || die "unsafe temporary directory"
readonly work
seed=$work/host-sudo-seed.b64
pub=$work/host-sudo-pub.b64
request=$work/request-secret
cleanup() {
  local file size
  trap '' HUP INT TERM
  [[ -d $work && -O $work && ! -L $work ]] || return 1
  # Best effort on flash and copy-on-write filesystems. Always unlink too.
  for file in "$seed" "$request"; do
    if [[ -f $file && ! -L $file ]]; then
      size=$(wc -c < "$file") &&
        dd if=/dev/zero of="$file" bs=1 count="$((size))" conv=notrunc 2>/dev/null ||
        echo "ko-sudo: zero overwrite failed" >&2
    fi
  done
  rm -f "$seed" "$request" "$pub" "$work/copy" "$work/public"
  rmdir "$work"
}
trap cleanup EXIT
trap 'exit 1' HUP INT TERM
chmod 700 "$work"

# Require canonical standard base64. Neither decoded seed nor encoded seed
# enters a shell variable, command argument or diagnostic.
validate() {
  local file=$1 bytes=$2 length
  [[ -f $file && ! -L $file ]] || return 1
  length=$(openssl base64 -d -A < "$file" | wc -c)
  [[ $length -eq $bytes ]] &&
    openssl base64 -d -A < "$file" | openssl base64 -A | cmp -s - "$file"
}
"${keygen[@]}" "$work" >/dev/null 2>&1 || die "keygen failed"
validate "$seed" 32 || die "invalid signing seed"
validate "$pub" 1952 || die "invalid ML-DSA-65 public key"
openssl base64 -d -A < "$pub" > "$work/public"
digest=$(openssl dgst -sha256 < "$work/public" | awk '{print $NF}')
[[ $digest =~ ^[0-9a-f]{64}$ ]] || die "cannot fingerprint public key"
install -m 0644 "$pub" "$work/copy"
cmp -s "$pub" "$work/copy" || die "public key copy failed"
printf 'kid=%s public key (1952 bytes) SHA-256=%s\n' "${digest:0:32}" "$digest"
if ((dry)); then
  echo "Dry run complete. Discarding this keypair."
  exit 0
fi

command -v railway >/dev/null || die "install Railway CLI"
[[ -z ${RAILWAY_TOKEN:-} && -z ${RAILWAY_API_TOKEN:-} && ${RAILWAY_ENV:-production} == production ]] ||
  die "unset Railway tokens and use the production CLI"
railway whoami >/dev/null 2>&1 || die "check connectivity and run railway login on this workstation"
if ((!skip)); then
  # Reject banners, embedded whitespace and extra lines. Strip at most one LF.
  ssh -o BatchMode=no "$host" sudo cat /etc/ko-sudo/request-secret 2>/dev/null |
    jq -Rsej 'select(test("\\A[0-9a-fA-F]{32,}\\n?\\z")) | rtrimstr("\n")' \
      > "$request" 2>/dev/null || die "SSH failed or invalid request secret"
  [[ -s $request ]] || die "empty request secret"
fi

# kube/ops/railway/lib/pin.sh, kon-secguard production. Pin every write
# independently of the caller's directory link. Stage one coordinated deploy.
pin=(--project ee28ff13-a863-405f-bcfa-ec68e85d267f --environment 4e98d40d-afdb-4b68-a93b-5e81f6a7f14e)
upload() {
  railway variable set --service secguard "${pin[@]}" --skip-deploys "$@" >/dev/null 2>&1 ||
    die "Railway write failed. Check staged changes before deploying."
}
check_destination
upload KO_AUTH_HOST_SUDO_HOSTS=fujiwara
if ((!skip)); then
  upload KO_AUTH_HOST_SUDO_REQUEST_SECRET --stdin < "$request"
fi
upload KO_AUTH_HOST_SUDO_SIGNING_SEED_B64 --stdin < "$seed"
mv -f "$work/copy" "$dest"
cmp -s "$pub" "$dest" || die "verify installed public key"
cleanup
trap - EXIT HUP INT TERM

echo "git add $dest && git commit && git push"
echo "Deploy secguard once from kube as described in docs/phone-approved-sudo.md."
if ((!keep)); then
  # An ID-pinned run also works without an existing directory link.
  railway unlink --yes >/dev/null 2>&1 || echo "No link removed. Check Railway links." >&2
  railway logout >/dev/null 2>&1 || die "run railway logout manually"
  if result=$(railway whoami 2>&1) ||
     ! grep -Eiq 'unauthorized|not logged in|please (run )?railway login' <<< "$result"; then
    die "could not confirm Railway logout"
  fi
fi
