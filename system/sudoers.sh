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

sudoers_narrow_ok() {
  local f n line cmds c path base bad=0
  sudoers_no_blanket "$@" || bad=1
  for f in "$@"; do
    [ -f "$f" ] || continue
    while IFS=$'\t' read -r n line; do
      case $line in
        Defaults*) continue ;;
        '#include'*|'@include'*) echo "$f:$n: include not allowed here: $line" >&2; bad=1; continue ;;
      esac
      cmds=$(_sudoers_nopasswd_cmds "$line")
      if [ -z "$cmds" ]; then
        echo "$f:$n: only NOPASSWD rules belong in this file: $line" >&2; bad=1; continue
      fi
      case $line in
        *'*'*|*'?'*|*'['*) echo "$f:$n: wildcard in rule: $line" >&2; bad=1; continue ;;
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
    done < <(_sudoers_lines "$f")
  done
  return "$bad"
}
