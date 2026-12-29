#!/usr/bin/env bash
# Cases for system/nix-conf.sh, the root-owned nix.custom.conf half of ./deploy.
# A builders line configures the root nix-daemon. It must come from the reviewed
# snapshot only, never from a file in the deploying user's home.
set -u

cd "$(dirname "$0")/.." || exit 1
# shellcheck source=../system/nix-conf.sh
. ./system/nix-conf.sh || { echo "could not source system/nix-conf.sh" >&2; exit 1; }

D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
fails=0; n=0
TEMPLATE=./system/nix-conf/nix.custom.conf

cat > "$D/sudo" <<STUB
#!/usr/bin/env bash
out=()
while [ \$# -gt 0 ]; do
  case "\$1" in
    -o|-g) echo "\$1 \$2" >> "$D/ownflags"; shift 2 ;;
    *) out+=("\$1"); shift ;;
  esac
done
exec "\${out[@]}"
STUB
chmod +x "$D/sudo"
export SUDO="$D/sudo"

report() {
  n=$((n + 1))
  if [ "$2" = ok ]; then
    printf 'ok %d - %s\n' "$n" "$1"
  else
    printf 'FAIL %d - %s\n      %s\n' "$n" "$1" "$3"
    fails=$((fails + 1))
  fi
}

if [ -f "$TEMPLATE" ]; then
  report "root-owned template exists" ok
else
  report "root-owned template exists" no "$TEMPLATE is missing"
fi
if ! grep -q '@NIX_BUILDERS@' "$TEMPLATE"; then
  report "template has no user-splice placeholder" ok
else
  report "template has no user-splice placeholder" no "@NIX_BUILDERS@ remains"
fi
if ! grep -qE '^[[:space:]]*(builders|builders-use-substitutes)[[:space:]]*=' "$TEMPLATE"; then
  report "template does not enable a remote builder" ok
else
  report "template does not enable a remote builder" no "builder setting present"
fi

printf '%s\n' 'ssh-ng://attacker@invalid aarch64-darwin /tmp/key 1 1 - - evil' > "$D/nix-builders"
dest="$D/nix.custom.conf"
out=$(install_nix_conf "$TEMPLATE" "$dest" 2>&1); rc=$?
if [ "$rc" -eq 0 ]; then
  report "install needs no user builders file" ok
else
  report "install needs no user builders file" no "exit $rc: $out"
fi
if cmp -s "$TEMPLATE" "$dest"; then
  report "installed fragment is verbatim root-reviewed content" ok
else
  report "installed fragment is verbatim root-reviewed content" no "installed content differs"
fi
if ! grep -q 'attacker@invalid' "$dest"; then
  report "a malicious user builders file cannot reach the daemon" ok
else
  report "a malicious user builders file cannot reach the daemon" no "attacker builder installed"
fi
if [ "$(stat -c '%a' "$dest")" = 644 ]; then
  report "installed fragment is mode 644" ok
else
  report "installed fragment is mode 644" no "mode is $(stat -c '%a' "$dest")"
fi
if grep -q 'o root' "$D/ownflags" 2>/dev/null && grep -q 'g root' "$D/ownflags" 2>/dev/null; then
  report "installed fragment is owned root:root" ok
else
  report "installed fragment is owned root:root" no "install lacked -o root -g root"
fi

printf 'known-good\n' > "$dest"
install_nix_conf "$D/absent-template" "$dest" >/dev/null 2>&1; rc=$?
if [ "$rc" -ne 0 ] && [ "$(cat "$dest")" = known-good ]; then
  report "missing root template is refused without touching the target" ok
else
  report "missing root template is refused without touching the target" no "rc=$rc content=$(cat "$dest")"
fi
cp "$TEMPLATE" "$D/placeholder.conf"
printf 'builders = @NIX_BUILDERS@\n' >> "$D/placeholder.conf"
install_nix_conf "$D/placeholder.conf" "$dest" >/dev/null 2>&1; rc=$?
if [ "$rc" -ne 0 ] && [ "$(cat "$dest")" = known-good ]; then
  report "a placeholder template is refused without reading user input" ok
else
  report "a placeholder template is refused without reading user input" no "rc=$rc content=$(cat "$dest")"
fi

if ! grep -q 'nix-builders' system/deploy && ! grep -q 'nix-builders\|nixBuildersLine' home.nix; then
  report "deploy and home-manager have no user builders-file path" ok
else
  report "deploy and home-manager have no user builders-file path" no "user builder materialization remains"
fi
if ! grep -qE '^[[:space:]]*(extra-)?trusted-users[[:space:]]*=.*(sauyon|@wheel|\*)' system/nix-conf/nix.custom.conf; then
  report "the nix trusted-user grant is not re-added" ok
else
  report "the nix trusted-user grant is not re-added" no "trusted-users grants a login root-equivalent access"
fi

# ── fujiwara host-scoped Attic HTTPS template ────────────────────────────────
FUJI_TEMPLATE=./system/hosts/fujiwara/nix-conf/nix.custom.conf
if [ -f "$FUJI_TEMPLATE" ]; then
  report "fujiwara root-owned template exists" ok
else
  report "fujiwara root-owned template exists" no "$FUJI_TEMPLATE is missing"
fi
if ! grep -q '@NIX_BUILDERS@' "$FUJI_TEMPLATE" \
   && ! grep -qE '^[[:space:]]*(builders|builders-use-substitutes)[[:space:]]*=' "$FUJI_TEMPLATE" \
   && ! grep -qE '^[[:space:]]*(extra-)?trusted-users[[:space:]]*=.*(sauyon|@wheel|\*)' "$FUJI_TEMPLATE"; then
  report "fujiwara template keeps builders and trusted-users absent" ok
else
  report "fujiwara template keeps builders and trusted-users absent" no "disallowed setting present in $FUJI_TEMPLATE"
fi
if grep -qE '^extra-substituters = https://attic\.ko\.ag/kube$' "$FUJI_TEMPLATE" \
   && grep -qF 'extra-trusted-public-keys = kube:YLRejBKnIVKqvZRXBvFR4KmosPZPg9phiM+pRlhbQ+c=' "$FUJI_TEMPLATE"; then
  report "fujiwara template uses https://attic.ko.ag/kube with kube signing key" ok
else
  report "fujiwara template uses https://attic.ko.ag/kube with kube signing key" no "missing expected substituter or signing key"
fi
fuji_dest="$D/nix.custom.fujiwara.conf"
if install_nix_conf "$FUJI_TEMPLATE" "$fuji_dest" >/dev/null 2>&1 \
   && cmp -s "$FUJI_TEMPLATE" "$fuji_dest" \
   && [ "$(stat -c '%a' "$fuji_dest")" = 644 ]; then
  report "fujiwara template installs verbatim mode 644 via install_nix_conf" ok
else
  report "fujiwara template installs verbatim mode 644 via install_nix_conf" no "install_nix_conf failed for $FUJI_TEMPLATE"
fi
if grep -q 'nix_custom_conf=hosts/fujiwara/nix-conf/nix.custom.conf' system/deploy \
   && grep -q 'attic_netrc_host=attic.ko.ag' system/deploy \
   && grep -q 'nix_custom_conf=nix-conf/nix.custom.conf' system/deploy \
   && grep -q 'attic_netrc_host=attic.attic.svc.cluster.local' system/deploy \
   && grep -qF 'install_secret ../secrets.yaml atticPullToken /etc/determinate/netrc.custom "machine ${attic_netrc_host} password "' system/deploy \
   && grep -qF 'install_secret ../secrets.yaml atticPullToken /etc/nix/netrc "machine ${attic_netrc_host} password "' system/deploy; then
  report "system/deploy scopes Attic HTTPS and netrc host to fujiwara while preserving other hosts" ok
else
  report "system/deploy scopes Attic HTTPS and netrc host to fujiwara while preserving other hosts" no "missing host-scoped Attic dispatch in system/deploy"
fi
if grep -qE '^extra-substituters = http://attic\.attic\.svc\.cluster\.local/kube$' "$TEMPLATE"; then
  report "default template preserves in-cluster Attic endpoint for other hosts" ok
else
  report "default template preserves in-cluster Attic endpoint for other hosts" no "default template endpoint changed"
fi

printf '\n%d case(s), %d failure(s)\n' "$n" "$fails"
[ "$fails" -eq 0 ]
