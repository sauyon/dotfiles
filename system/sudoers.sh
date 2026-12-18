# shellcheck shell=bash
# sudoers policy checks for ./deploy and ../tests/ko-sudo.sh. Sourced for its
# functions; does nothing on its own.
#
# Two levels, both static (no root needed, no sudo involved):
#
#   sudoers_no_blanket FILE...   the deploy gate. Fails if any rule grants
#                                NOPASSWD with an ALL (or an alias, which could
#                                hide one) in its command list, or if any
#                                Defaults turns authentication off. Run over
#                                EVERY file sudo reads, managed or not.
#   sudoers_narrow_ok FILE...    the stricter rule set for the managed
#                                30-ko-nopasswd file: fixed absolute paths, fixed
#                                arguments, no wildcards, no command that is a
#                                root shell by another name.
#
# Both print one "file:line: reason: text" per finding on stderr and return 1
# if there was any. They read sudoers syntax well enough for policy linting --
# comments, `\` continuations, `#include` vs `# comment` -- and lean towards
# refusing what they cannot read, which for a gate is the right direction.

# _sudoers_lines FILE: emit "lineno<TAB>logical line" with continuations joined
# and comments removed (but #include/#includedir and #uid kept, since sudo
# honours them).
_sudoers_lines() {
  awk '
    { raw = $0 }
    acc == "" { start = NR }
    {
      line = raw
      # "#123" is a uid, not a comment ("#1000 ALL=... NOPASSWD: ALL" must
      # not slip past as one); "#include" is a directive.
      if (line !~ /^[[:space:]]*#include/) sub(/(^|[[:space:]])#([^0-9].*)?$/, "", line)
      if (line ~ /\\$/) { sub(/\\$/, " ", line); acc = acc line; next }
      acc = acc line
      gsub(/[[:space:]]+/, " ", acc); sub(/^ /, "", acc); sub(/ $/, "", acc)
      if (acc != "") printf "%d\t%s\n", start, acc
      acc = ""
    }
    END { if (acc != "") printf "%d\t%s\n", start, acc }
  ' "$1"
}

# _sudoers_nopasswd_cmds LINE: the command list of a NOPASSWD rule (everything
# after the first NOPASSWD tag), empty if the line has none.
_sudoers_nopasswd_cmds() {
  case $1 in
    *NOPASSWD*) printf '%s' "${1#*NOPASSWD}" | sed -E 's/^ ?: ?//' ;;
  esac
}

sudoers_no_blanket() {
  local f n line cmds bad=0
  for f in "$@"; do
    [ -f "$f" ] || continue
    while IFS=$'\t' read -r n line; do
      case $line in
        Defaults*'!authenticate'*)
          echo "$f:$n: Defaults turns authentication off: $line" >&2; bad=1; continue ;;
      esac
      cmds=$(_sudoers_nopasswd_cmds "$line")
      [ -n "$cmds" ] || continue
      # Strip the remaining tags (SETENV:, NOEXEC: ...) so they are not read
      # as aliases, then look for ALL or an alias name as a whole token.
      cmds=$(printf '%s' "$cmds" | sed -E 's/(^|[ ,])[A-Z_]+ ?:/\1/g')
      if printf '%s' "$cmds" | grep -Eq '(^|[ ,(=!])ALL($|[ ,)])'; then
        echo "$f:$n: NOPASSWD with ALL: $line" >&2; bad=1
      elif printf '%s' "$cmds" | grep -Eq '(^|[ ,!])[A-Z][A-Z0-9_]*($|[ ,])'; then
        echo "$f:$n: NOPASSWD with an alias (could hide ALL): $line" >&2; bad=1
      fi
    done < <(_sudoers_lines "$f")
  done
  return "$bad"
}

# Commands that execute or write something of the caller's choosing.
SUDOERS_ESCAPE_CMDS='sh bash zsh dash fish ksh csh tcsh busybox env sudo su sudoedit doas run0 pkexec
  vi vim nvim view vimdiff nano emacs ed ex less more most man pager
  python python3 perl ruby node lua php awk gawk mawk tclsh expect
  tee cp mv dd install ln rsync tar cpio chmod chown chgrp truncate sed
  find xargs git make nix nix-shell nix-env systemctl systemd-run journalctl
  crontab at mount umount ssh scp socat nc ncat curl wget docker podman'

# _sudoers_narrow_cmds FILE LINENO LINE: the narrow-rule checks for one
# NOPASSWD rule. Prints findings; returns 1 if any.
_sudoers_narrow_cmds() {
  local f=$1 n=$2 line=$3 cmds c path base bad=0
  cmds=$(_sudoers_nopasswd_cmds "$line")
  case $line in
    *'*'*|*'?'*|*'['*) echo "$f:$n: wildcard in rule: $line" >&2; return 1 ;;
  esac
  # One command per comma; each must be "/abs/path arg..." or '/abs/path ""'.
  while IFS= read -r c; do
    c=${c# }; c=${c% }
    path=${c%% *}
    case $path in
      /*) ;;
      *) echo "$f:$n: not an absolute path: $c" >&2; bad=1; continue ;;
    esac
    if [ "$path" = "$c" ]; then
      echo "$f:$n: no arguments given (that allows ANY arguments; use \"\" for none): $c" >&2; bad=1
    fi
    base=${path##*/}
    case " $(printf '%s' "$SUDOERS_ESCAPE_CMDS" | tr '\n' ' ') " in
      *" $base "*) echo "$f:$n: $base can run or write arbitrary things as root: $c" >&2; bad=1 ;;
    esac
  done < <(printf '%s\n' "$cmds" | tr ',' '\n')
  return "$bad"
}

sudoers_narrow_ok() {
  local f n line bad=0
  sudoers_no_blanket "$@" || bad=1
  for f in "$@"; do
    [ -f "$f" ] || continue
    while IFS=$'\t' read -r n line; do
      case $line in
        Defaults*) continue ;;
        '#include'*|'@include'*) echo "$f:$n: include not allowed here: $line" >&2; bad=1; continue ;;
      esac
      if [ -z "$(_sudoers_nopasswd_cmds "$line")" ]; then
        echo "$f:$n: only NOPASSWD rules belong in this file: $line" >&2; bad=1; continue
      fi
      _sudoers_narrow_cmds "$f" "$n" "$line" || bad=1
    done < <(_sudoers_lines "$f")
  done
  return "$bad"
}

# sudoers_host_policy_ok MAIN DROPIN...: the deploy audit over everything sudo
# reads on the host. sudoers_no_blanket, plus every other known way to get
# root (or env injection) without a per-command authentication:
#   * any NOPASSWD rule anywhere must pass the narrow-rule checks;
#   * no exempt_group, no timestamp_timeout other than 0, no SETENV tag or
#     positive `setenv` default (caller-set LD_PRELOAD etc.);
#   * the main file includes only /etc/sudoers.d, drop-ins include nothing.
sudoers_host_policy_ok() {
  local main=$1 f n line bad=0
  sudoers_no_blanket "$@" || bad=1
  for f in "$@"; do
    [ -f "$f" ] || continue
    while IFS=$'\t' read -r n line; do
      case $line in
        Defaults*exempt_group*)
          echo "$f:$n: exempt_group skips authentication: $line" >&2; bad=1 ;;
        Defaults*timestamp_timeout*)
          if ! printf '%s' "$line" | grep -Eq 'timestamp_timeout ?= ?0(\.0*)?($|[ ,])'; then
            echo "$f:$n: timestamp_timeout must be 0 (one approval = one command): $line" >&2; bad=1
          fi ;;
        Defaults*)
          if printf '%s' "$line" | grep -Eq '(^|[ ,])setenv($|[ ,])'; then
            echo "$f:$n: setenv lets callers pass LD_PRELOAD and friends: $line" >&2; bad=1
          fi ;;
        '#include'* | '@include'*)
          if [ "$f" != "$main" ] || [ "$line" != "@includedir ${SUDOERS_INCLUDEDIR:-/etc/sudoers.d}" ]; then
            echo "$f:$n: unexpected include: $line" >&2; bad=1
          fi ;;
        *)
          if printf '%s' "$line" | grep -Eq '(^|[ :(])SETENV ?:'; then
            echo "$f:$n: SETENV tag lets callers pass LD_PRELOAD and friends: $line" >&2; bad=1
          fi
          if [ -n "$(_sudoers_nopasswd_cmds "$line")" ]; then
            _sudoers_narrow_cmds "$f" "$n" "$line" || bad=1
          fi ;;
      esac
    done < <(_sudoers_lines "$f")
  done
  return "$bad"
}
