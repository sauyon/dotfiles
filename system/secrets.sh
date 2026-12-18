#!/usr/bin/env bash
# sops helpers for ./deploy. Sourced, never executed: sourcing is what lets
# ../tests/system-secrets.sh drive these against a temp tree instead of /etc.
# Nothing here has an effect at source time, and every path is an argument --
# no function reaches for a location of its own.
#
# The seams are `${VAR-default}`, not `${VAR:-default}`, for the same reason
# ./pacman.sh gives: the tests set SUDO to the empty string to mean "write as
# me", which the :- form would quietly turn back into sudo.

# Only these credential variables may cross from a flake evaluation into the
# deploying user's clean environment. They are data, never shell source, and are
# never exported into deploy's root environment.
sops_credential_ok() { # sops_credential_ok <name> <value>
  local key=$1 value=$2
  case $key in
    GOOGLE_APPLICATION_CREDENTIALS)
      [[ $value =~ ^/[A-Za-z0-9._/-]+$ ]] && [[ $value != *..* ]]
      ;;
    GOOGLE_EXTERNAL_ACCOUNT_ALLOW_EXECUTABLES)
      [[ $value =~ ^[01]$ ]]
      ;;
    *) return 1 ;;
  esac
}

sops_credential_emit() { # sops_credential_emit <name> <value>
  if ! sops_credential_ok "$1" "$2"; then
    echo "sops: refusing invalid credential setting $1" >&2
    return 1
  fi
  printf '%s=%s\n' "$1" "$2"
}

# The sops credential environment for <host>, as validated KEY=VALUE lines.
# home.nix already makes this decision once per host. jq runs from the caller's
# root-owned absolute path in ./deploy, not through the user's PATH; its filter
# and the shell-side check are both allowlists so forged JSON cannot introduce
# another environment variable. PATH and every other sops-nix key are excluded.
sops_env_for() { # sops_env_for <repo> <host>
  local repo=$1 host=$2 json entries entry key value validated=
  json=$(${NIX-nix} eval --json "$repo#homeConfigurations.$host.config.sops.environment") || return 1
  entries=$(${JQ-jq} -r \
    'to_entries[] | select(.key == "GOOGLE_APPLICATION_CREDENTIALS" or .key == "GOOGLE_EXTERNAL_ACCOUNT_ALLOW_EXECUTABLES") | "\(.key)=\(.value)"' \
    <<<"$json") || return 1
  while IFS= read -r entry || [ -n "$entry" ]; do
    [ -n "$entry" ] || continue
    key=${entry%%=*}
    value=${entry#*=}
    sops_credential_ok "$key" "$value" || {
      echo "sops: refusing invalid credential setting $key" >&2
      return 1
    }
    validated+="$key=$value"$'\n'
  done <<< "$entries"
  printf '%s' "$validated"
}

# Explicit arguments are the unprivileged envfile's credential overrides. They
# are validated exactly like flake output and do not implicitly enable
# executable-sourced credentials: that flag is a code-execution interlock.
sops_env_select() { # sops_env_select <repo> <host> [credential-path] [allow-executables]
  local repo=$1 host=$2 credential=${3-} allow=${4-}
  if [ -n "$credential" ]; then
    sops_credential_ok GOOGLE_APPLICATION_CREDENTIALS "$credential" || {
      echo "sops: refusing invalid credential-path override" >&2
      return 1
    }
    if [ -n "$allow" ]; then
      sops_credential_ok GOOGLE_EXTERNAL_ACCOUNT_ALLOW_EXECUTABLES "$allow" || {
        echo "sops: refusing invalid ALLOW_EXECUTABLES override" >&2
        return 1
      }
    fi
    sops_credential_emit GOOGLE_APPLICATION_CREDENTIALS "$credential" || return 1
    if [ -n "$allow" ]; then
      sops_credential_emit GOOGLE_EXTERNAL_ACCOUNT_ALLOW_EXECUTABLES "$allow" || return 1
    fi
    return 0
  fi
  if [ -n "$allow" ]; then
    echo "sops: ALLOW_EXECUTABLES override requires a credential-path override" >&2
    return 1
  fi
  sops_env_for "$repo" "$host"
}

# Decrypt <key> from <secrets-file> and install it at <dest>, root-owned 0600,
# with <line-prefix> prepended if given.
#
# Decrypt first, install second, and that order is the entire point. The shape
# this replaces was
#
#   sops -d --extract '["k"]' ../secrets.yaml | sed 's#^#prefix #' \
#     | sudo install -m600 -o root -g root /dev/stdin DEST
#
# whose three stages run concurrently: install created and truncated DEST before
# sops had finished failing, then exited 0 having written nothing. So a failed
# deploy did not leave the previous credential in place, it replaced it with a
# 0-byte file that looks provisioned -- and `set -euo pipefail` then stopped the
# script on that line, so every step after it silently never ran.
#
# The plaintext lives in a shell variable and reaches `install` on stdin. It is
# never an argument: /proc/<pid>/cmdline is world-readable, so a secret in argv
# is a secret published to every user on the box for the duration of the call.
# printf is a bash builtin, so nothing is forked to do the write either.
# Tracing is off for the whole of the inner function and restored after, which
# is the price of holding the plaintext in a shell variable at all. `set -x`
# traces assignments and the arguments of builtins, so `bash -x system/deploy`
# -- how this script gets debugged, and whose output gets pasted into commit
# messages and issues in a public repo -- would otherwise print the attic pull
# token and the mari SSH private key in full to stderr. The pipeline this
# replaced never held the plaintext in the shell, so it never had that exposure;
# the new shape has to close it deliberately. One restore point, so no early
# return can skip it.
install_secret() { # install_secret <secrets-file> <key> <dest> [line-prefix]
  local xtrace=""
  case $- in *x*) xtrace=1; set +x ;; esac
  _install_secret "$@"
  local rc=$?
  [ -z "$xtrace" ] || set -x
  return "$rc"
}

_install_secret() { # not called directly; see install_secret above
  local secrets=$1 key=$2 dest=$3 prefix=${4-} val

  if ! val=$(${SOPS-sops} -d --extract "[\"$key\"]" "$secrets"); then
    echo "deploy: could not decrypt $key from $secrets" >&2
    return 1
  fi

  # An empty decrypt is the 0-byte-netrc shape arriving by another route. It has
  # to be an error here too, or the file still ends up looking provisioned.
  if [ -z "$val" ]; then
    echo "deploy: $key decrypted to nothing — refusing to install an empty $dest" >&2
    return 1
  fi

  # A prefix is a netrc-entry prefix, and a netrc entry is one line. Prefixing
  # only the first line of a multi-line value would leave a bare token on the
  # second -- a file curl parses happily and wrongly.
  if [ -n "$prefix" ] && [ "$(printf '%s' "$val" | wc -l)" -gt 0 ]; then
    echo "deploy: $key is multi-line; refusing to write it as a prefixed entry in $dest" >&2
    return 1
  fi

  printf '%s%s\n' "$prefix" "$val" \
    | ${SUDO-sudo} install -m600 -o root -g root /dev/stdin "$dest"
}
