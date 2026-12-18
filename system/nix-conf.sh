#!/usr/bin/env bash
# nix.conf helpers for ./deploy. Sourced, never executed: sourcing is what lets
# ../tests/nix-conf-splice.sh drive these against a temp tree instead of /etc.
# Nothing here has an effect at source time, and every path is an argument.
#
# The privilege seam is `${SUDO-sudo}`; tests set SUDO to a stub that strips
# ownership flags, while deploy's root phase uses the real root-owned install.

# Install only the reviewed template from deploy's root-fetched snapshot. There
# is deliberately no builders-file argument: a user-controlled builders line is
# configuration for the root nix-daemon and can turn a malicious build into root.
install_nix_conf() { # install_nix_conf <template> <dest>
  local template=$1 dest=$2

  if [ ! -r "$template" ]; then
    echo "install_nix_conf: no readable template at $template" >&2
    return 1
  fi
  if grep -q '@NIX_BUILDERS@' "$template"; then
    echo "install_nix_conf: refusing a user-spliced builders placeholder in $template" >&2
    return 1
  fi

  ${SUDO-sudo} install -m644 -o root -g root "$template" "$dest"
}
