#!/usr/bin/env bash
# Cases for post-quantum SSH hardening:
#   1. system/etc/ssh/sshd_config.d/05-pqc.conf (server side, Arch hosts)
#   2. programs.ssh in home.nix (client side: PQ-only for our cluster, PQ-first
#      for Host *, gated on isArchHost so kyuusaku's distro OpenSSH stays clean).
#
#   ./tests/ssh-pqc.sh
set -u

repo="$(cd "$(dirname "$0")/.." && pwd)"
dropin="$repo/system/etc/ssh/sshd_config.d/05-pqc.conf"

fails=0; n=0
ok()   { n=$((n+1)); printf 'ok %d - %s\n' "$n" "$1"; }
bad()  { n=$((n+1)); fails=$((fails+1)); printf 'FAIL %d - %s\n' "$n" "$1"; }
skip() { n=$((n+1)); printf 'skip %d - %s\n' "$n" "$1"; }

D=$(mktemp -d); trap 'rm -rf "$D"' EXIT

# ── 1. server drop-in (system/etc/ssh/sshd_config.d/05-pqc.conf) ─────────────

if [ -r "$dropin" ]; then
  ok "sshd 05-pqc.conf exists"
else
  bad "sshd 05-pqc.conf missing at $dropin"
  exit 1
fi

if grep -qE '^KexAlgorithms mlkem768x25519-sha256,sntrup761x25519-sha512' "$dropin" \
   && ! grep -qE '^KexAlgorithms .*(curve25519-sha256|ecdh-sha2|diffie-hellman)' "$dropin"; then
  ok "sshd 05-pqc.conf restricts KexAlgorithms to PQ-hybrid only"
else
  bad "sshd 05-pqc.conf KexAlgorithms allows classical fallback or lacks mlkem768x25519"
fi

if grep -q '^HostKey /etc/ssh/ssh_host_mldsa44_ed25519_key$' "$dropin" \
   && grep -q '^HostKey /etc/ssh/ssh_host_ed25519_key$' "$dropin" \
   && ! grep -qE '^HostKey .*(rsa|ecdsa)' "$dropin"; then
  ok "sshd 05-pqc.conf serves only mldsa44-ed25519 and ed25519 host keys"
else
  bad "sshd 05-pqc.conf HostKey directives unexpected"
fi

if command -v sshd >/dev/null 2>&1 && ssh -Q key 2>/dev/null | grep -qx 'ssh-mldsa44-ed25519'; then
  ssh-keygen -q -t mldsa44-ed25519 -N "" -f "$D/mldsa"
  ssh-keygen -q -t ed25519 -N "" -f "$D/ed25519"
  sed -e "s|/etc/ssh/ssh_host_mldsa44_ed25519_key|$D/mldsa|" \
      -e "s|/etc/ssh/ssh_host_ed25519_key|$D/ed25519|" \
      "$dropin" > "$D/sshd_config"
  if out=$(sshd -T -f "$D/sshd_config" 2>&1); then
    ok "sshd -T accepts 05-pqc.conf"
    pub=$(printf '%s\n' "$out" | awk 'tolower($1)=="pubkeyacceptedalgorithms"{print $2}')
    kex=$(printf '%s\n' "$out" | awk 'tolower($1)=="kexalgorithms"{print $2}')
    hk=$(printf '%s\n' "$out" | awk 'tolower($1)=="hostkeyalgorithms"{print $2}')
    if [ "$kex" = "mlkem768x25519-sha256,sntrup761x25519-sha512,sntrup761x25519-sha512@openssh.com" ]; then
      ok "sshd -T confirms PQ-only KexAlgorithms"
    else
      bad "sshd -T KexAlgorithms unexpected: $kex"
    fi
    if [ "$hk" = "ssh-mldsa44-ed25519-cert,ssh-mldsa44-ed25519,ssh-ed25519-cert-v01@openssh.com,ssh-ed25519" ]; then
      ok "sshd -T confirms PQ-first HostKeyAlgorithms (no RSA/ECDSA)"
    else
      bad "sshd -T HostKeyAlgorithms unexpected: $hk"
    fi
    case ",$pub," in
      *,ecdsa-sha2-nistp256,*) ok "sshd still accepts ecdsa-sha2-nistp256 (required for ssh-tpm-agent)" ;;
      *) bad "sshd dropped ecdsa-sha2-nistp256 (would break ssh-tpm-agent): $pub" ;;
    esac
    case ",$pub," in
      *,rsa-sha2-*) bad "sshd still accepts RSA pubkey auth: $pub" ;;
      *) ok "sshd rejects all rsa-sha2-* client pubkeys" ;;
    esac
  else
    bad "sshd -T rejected 05-pqc.conf: $out"
  fi
else
  skip "sshd -T validation (requires OpenSSH with ssh-mldsa44-ed25519)"
fi

# ── 2. client config (programs.ssh in home.nix) ──────────────────────────────

eval_ssh() { # eval_ssh <host>
  nix eval --max-jobs 0 --raw "$repo#homeConfigurations.$1.config.home.file.\".ssh/config\".text"
}

if fuji=$(eval_ssh fujiwara 2>"$D/eval.err"); then
  printf '%s\n' "$fuji" > "$D/fuji_ssh_config"
  ok "homeConfigurations.fujiwara .ssh/config evaluates"

  # Host * must appear AFTER the cluster blocks (OpenSSH first-match-wins).
  cluster_line=$(grep -n '^Host yui ' "$D/fuji_ssh_config" | cut -d: -f1)
  azusa_line=$(grep -n '^Host azusa$' "$D/fuji_ssh_config" | cut -d: -f1)
  star_line=$(grep -n '^Host \*$' "$D/fuji_ssh_config" | cut -d: -f1)
  if [ -n "$cluster_line" ] && [ -n "$azusa_line" ] && [ -n "$star_line" ] \
     && [ "$star_line" -gt "$cluster_line" ] && [ "$star_line" -gt "$azusa_line" ]; then
    ok "Host * appears after the cluster and azusa blocks (first-match-wins preserved)"
  else
    bad "Host * ordering wrong (cluster=${cluster_line:-missing}, azusa=${azusa_line:-missing}, star=${star_line:-missing})"
  fi

  if ssh -Q key 2>/dev/null | grep -qx 'ssh-mldsa44-ed25519'; then
    yui_kex=$(ssh -F "$D/fuji_ssh_config" -G yui | awk '$1=="kexalgorithms"{print $2}')
    yui_hk=$(ssh -F "$D/fuji_ssh_config" -G yui | awk '$1=="hostkeyalgorithms"{print $2}')
    yui_fa=$(ssh -F "$D/fuji_ssh_config" -G yui | awk '$1=="forwardagent"{print $2}')
    azusa_kex=$(ssh -F "$D/fuji_ssh_config" -G azusa | awk '$1=="kexalgorithms"{print $2}')
    azusa_hk=$(ssh -F "$D/fuji_ssh_config" -G azusa | awk '$1=="hostkeyalgorithms"{print $2}')
    azusa_fa=$(ssh -F "$D/fuji_ssh_config" -G azusa | awk '$1=="forwardagent"{print $2}')
    azusa_hn=$(ssh -F "$D/fuji_ssh_config" -G azusa | awk '$1=="hostname"{print $2}')
    gh_kex=$(ssh -F "$D/fuji_ssh_config" -G github | awk '$1=="kexalgorithms"{print $2}')
    gh_hk=$(ssh -F "$D/fuji_ssh_config" -G github | awk '$1=="hostkeyalgorithms"{print $2}')

    if [ "$yui_kex" = "mlkem768x25519-sha256,sntrup761x25519-sha512,sntrup761x25519-sha512@openssh.com" ]; then
      ok "cluster host (yui) requires PQ-hybrid KEX only"
    else
      bad "cluster host (yui) KexAlgorithms unexpected: $yui_kex"
    fi

    if [ "$yui_hk" = "ssh-mldsa44-ed25519-cert,ssh-mldsa44-ed25519,ssh-ed25519-cert-v01@openssh.com,ssh-ed25519" ]; then
      ok "cluster host (yui) restricts HostKeyAlgorithms to mldsa44-ed25519 and ed25519"
    else
      bad "cluster host (yui) HostKeyAlgorithms unexpected: $yui_hk"
    fi

    if [ "$yui_fa" = "yes" ]; then
      ok "on-prem cluster host (yui) keeps ForwardAgent yes"
    else
      bad "on-prem cluster host (yui) ForwardAgent unexpected: $yui_fa"
    fi

    if [ "$azusa_fa" = "no" ]; then
      ok "cloud VM (azusa) disables ForwardAgent"
    else
      bad "cloud VM (azusa) should not forward SSH agent, got ForwardAgent=$azusa_fa"
    fi

    if [ -n "$azusa_hn" ] && [ "$azusa_hn" != "azusa" ]; then
      ok "cloud VM (azusa) preserves cluster HostName expansion"
    else
      bad "cloud VM (azusa) lost cluster HostName expansion: ${azusa_hn:-<empty>}"
    fi

    if [ "$azusa_kex" = "mlkem768x25519-sha256,sntrup761x25519-sha512,sntrup761x25519-sha512@openssh.com" ]; then
      ok "cloud VM (azusa) keeps PQ-hybrid KEX only"
    else
      bad "cloud VM (azusa) KexAlgorithms unexpected: $azusa_kex"
    fi

    if [ "$azusa_hk" = "ssh-mldsa44-ed25519-cert,ssh-mldsa44-ed25519,ssh-ed25519-cert-v01@openssh.com,ssh-ed25519" ]; then
      ok "cloud VM (azusa) keeps mldsa44-ed25519 and ed25519 HostKeyAlgorithms"
    else
      bad "cloud VM (azusa) HostKeyAlgorithms unexpected: $azusa_hk"
    fi

    case "$gh_kex" in
      mlkem768x25519-sha256,*curve25519-sha256*)
        case "$gh_kex" in
          *nistp*|*diffie-hellman*) bad "default Host * KexAlgorithms still includes NIST ECDH or DH: $gh_kex" ;;
          *) ok "default Host * KexAlgorithms is PQ-first with curve25519 fallback only" ;;
        esac ;;
      *) bad "default Host * KexAlgorithms unexpected: $gh_kex" ;;
    esac

    case "$gh_hk" in
      ssh-mldsa44-ed25519-cert,ssh-mldsa44-ed25519,*)
        ok "default Host * prefers ssh-mldsa44-ed25519 host keys first" ;;
      *) bad "default Host * does not prioritize ssh-mldsa44-ed25519: $gh_hk" ;;
    esac
  else
    skip "ssh -G client validation (requires OpenSSH with ssh-mldsa44-ed25519)"
  fi
else
  bad "failed to evaluate fujiwara .ssh/config: $(cat "$D/eval.err")"
fi

if kyuu=$(eval_ssh kyuusaku 2>"$D/eval_k.err"); then
  printf '%s\n' "$kyuu" > "$D/kyuu_ssh_config"
  if printf '%s\n' "$kyuu" | grep -qE 'mlkem768|mldsa44'; then
    bad "kyuusaku (non-Arch) received OpenSSH 10.6-only PQ directives"
  else
    ok "kyuusaku (non-Arch) omits OpenSSH 10.6-only PQ directives"
  fi
  kyuu_azusa_fa=$(ssh -F "$D/kyuu_ssh_config" -G azusa | awk '$1=="forwardagent"{print $2}')
  if [ "$kyuu_azusa_fa" = "no" ]; then
    ok "kyuusaku (non-Arch) disables ForwardAgent for azusa"
  else
    bad "kyuusaku (non-Arch) should not forward SSH agent to azusa, got ForwardAgent=$kyuu_azusa_fa"
  fi
else
  bad "failed to evaluate kyuusaku .ssh/config: $(cat "$D/eval_k.err")"
fi

printf '\n%d case(s), %d failure(s)\n' "$n" "$fails"
[ "$fails" -eq 0 ]
