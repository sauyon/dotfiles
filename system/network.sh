#!/usr/bin/env bash
# NetworkManager helpers for ./deploy. Sourced, never executed: sourcing is what
# lets ../tests/kon-wireguard-profile.sh drive these against a temp tree instead
# of /etc. Nothing here has an effect at source time, and every path is an
# argument -- no function reaches for a location of its own.
#
# The seams are `${VAR-default}`, not `${VAR:-default}`, for the same reason
# ./pacman.sh gives: the tests set SUDO to the empty string to mean "write as
# me", which the :- form would quietly turn back into sudo.

# Install a WireGuard keyfile, carrying the per-device values over from whatever
# is already installed, plus the endpoint from a file.
#
# The repo owns every field except four, and none is committable: this
# device's private key, the home server's public key (which is the
# [wireguard-peer.*] section's name), and an optional per-peer preshared key
# (for post-quantum confidentiality) are read back out of $dest; the endpoint
# is <endpoint-file>, a one-line host:port maintained in dotfiles-private,
# because its DNS name carries the home WAN address and this repo is public.
#
# A destination with no key is an error, not something to paper over with an
# empty value. NetworkManager would accept the resulting profile and bring up
# a device that can never complete a handshake -- provisioned-looking and dead,
# which is the failure mode ../tests/system-secrets.sh case 2 is also about.
#
# The key never reaches another process: the splice is pure bash, and the write
# goes through a `printf` builtin into install's stdin, so it appears in no
# argv and no environment. See CLAUDE.md on secret handling.
install_wg_profile() { # install_wg_profile <template> <dest> <endpoint-file>
  local template=$1 dest=$2 endpoint_file=$3

  if [ ! -r "$template" ]; then
    echo "install_wg_profile: no readable template at $template" >&2
    return 1
  fi

  # $dest is 600 root-owned in production, hence SUDO. Failure to read it is
  # indistinguishable here from "it has no key", and both land in the error
  # below, which is the right outcome either way. preshared-key is optional:
  # carried over when already configured on the host (for PQ session security),
  # omitted when not yet provisioned on the peer.
  local priv peer psk psk_flags endpoint
  priv=$(${SUDO-sudo} sed -n 's/^private-key=\(..*\)$/\1/p' "$dest" 2>/dev/null | head -n1)
  peer=$(${SUDO-sudo} sed -n 's/^\[wireguard-peer\.\(..*\)\]$/\1/p' "$dest" 2>/dev/null | head -n1)
  psk=$(${SUDO-sudo} sed -n 's/^preshared-key=\(..*\)$/\1/p' "$dest" 2>/dev/null | head -n1)
  psk_flags=$(${SUDO-sudo} sed -n 's/^preshared-key-flags=\(..*\)$/\1/p' "$dest" 2>/dev/null | head -n1)

  # First line of the endpoint file, nothing else: an operator's stray second
  # line must not silently become part of the value.
  if [ ! -r "$endpoint_file" ]; then
    echo "install_wg_profile: no readable endpoint file at $endpoint_file" >&2
    echo "install_wg_profile: hms writes it from dotfiles-private; run 'hms' first, then re-run deploy." >&2
    return 1
  fi
  IFS= read -r endpoint < "$endpoint_file" || [ -n "$endpoint" ]

  if [ -z "$priv" ] || [ -z "$peer" ]; then
    cat >&2 <<MSG
install_wg_profile: $dest has no WireGuard private key and/or peer public key to
carry over, and this repo deliberately holds neither -- the private key is
per-device, and the peer key identifies the home server.

Seed them once by hand, then re-run deploy. Either import a .conf the home
server generated:

    sudo nmcli connection import type wireguard file <conf>

or write the two lines into $dest yourself (as root, mode 600):

    [wireguard]
    private-key=<this device's key, e.g. from \`wg genkey\`>

    [wireguard-peer.<the home server's public key>]

A key generated fresh also has to be added to the home server's peer list, or
the handshake will never complete.
MSG
    return 1
  fi

  if [ -z "$endpoint" ]; then
    echo "install_wg_profile: $endpoint_file is empty -- refusing to splice an empty endpoint" >&2
    return 1
  fi

  # Render fully before touching $dest. The ordering is the lesson from
  # ../tests/system-secrets.sh case 2: a producer that fails inside a pipeline
  # has already let `install` create and truncate the destination, so a failed
  # deploy destroys a working profile and exits 0 having written nothing.
  local rendered="" line
  while IFS= read -r line || [ -n "$line" ]; do
    rendered+="${line//@PEER_PUBKEY@/$peer}"$'\n'
    # NetworkManager accepts the key anywhere in the section; immediately after
    # the header keeps it next to the mtu/route-policy fields it belongs with.
    if [ "$line" = '[wireguard]' ]; then
      rendered+="private-key=$priv"$'\n'
    fi
    if [ -n "$psk" ] && [ "$line" = '[wireguard-peer.@PEER_PUBKEY@]' ]; then
      rendered+="preshared-key=$psk"$'\n'
      rendered+="preshared-key-flags=${psk_flags:-0}"$'\n'
    fi
  done < "$template"
  rendered=${rendered//@WG_ENDPOINT@/$endpoint}

  # Belt and braces: if the template ever loses its [wireguard] header or its
  # peer placeholder, the splice silently no-ops and we would install a profile
  # with no key. Refuse instead. The endpoint check is the same shape: an
  # unsubstituted @WG_ENDPOINT@ would install a profile that cannot even
  # resolve its peer.
  case $rendered in
    *"private-key=$priv"*) ;;
    *) echo "install_wg_profile: $template has no [wireguard] section; refusing to install" >&2
       return 1 ;;
  esac
  case $rendered in
    *"[wireguard-peer.$peer]"*) ;;
    *) echo "install_wg_profile: $template has no @PEER_PUBKEY@ placeholder; refusing to install" >&2
       return 1 ;;
  esac
  if [ -n "$psk" ]; then
    case $rendered in
      *"preshared-key=$psk"*) ;;
      *) echo "install_wg_profile: $template did not carry over preshared-key; refusing to install" >&2
         return 1 ;;
    esac
  fi
  case $rendered in
    *@WG_ENDPOINT@*) echo "install_wg_profile: $template has no @WG_ENDPOINT@ placeholder; refusing to install" >&2
       return 1 ;;
  esac

  printf '%s' "$rendered" \
    | ${SUDO-sudo} install -m600 -o root -g root /dev/stdin "$dest"
}
