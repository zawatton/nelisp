#!/bin/sh
# Refuse what bash 3.2 or BSD userland (macOS) lack in the shell scripts that
# run there.  No bash 3.2 is needed on the checking host.
#
#   sh tools/macos-shell-lint.sh [FILE...]
#
# Without FILEs the scripts of the macOS terminal editor and of the macOS
# acceptance are checked.  A line which only runs behind a probe carries
# "# macos-ok: REASON" and is skipped, as are comment lines.
set -u
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
if [ "$#" -eq 0 ]; then
  set -- "$root/bin/emacs-lib/nemacs" "$root/bin/nemacs" "$root/bin/nemacs-nw" \
    "$root/bin/nelisp" "$root/scripts/macho-image-acceptance.sh" \
    "$root/scripts/macos-nemacs-nw-acceptance.sh" \
    "$root/scripts/nemacs-runtime-exec.sh" \
    "$root"/tools/macos-*-test.sh
fi

findings=0
checked=0
rule() {                        # rule FILE EXTENDED-REGEXP WHAT
  # Number the lines before dropping comments and marked ones.
  found=$(grep -nE -e "$2" "$1" | grep -vE '^[0-9]+:[[:space:]]*#|# macos-ok: ')
  [ -n "$found" ] || return 0
  printf '%s\n' "$found" | while IFS= read -r line; do
    printf '%s:%s: %s\n' "$1" "${line%%:*}" "$3"
  done
  findings=$((findings + $(printf '%s\n' "$found" | wc -l)))
}

word='(^|[;&|({!]|[[:space:]])'
for file do
  if [ ! -r "$file" ]; then
    echo "$file: cannot read" >&2
    findings=$((findings + 1))
    continue
  fi
  checked=$((checked + 1))
  # bash 4 and later
  rule "$file" "${word}(declare|local|typeset) +-[a-zA-Z]*[An]" "associative array or nameref (bash 4)"
  rule "$file" "${word}(mapfile|readarray|coproc)([[:space:]]|\$)" "mapfile, readarray, coproc (bash 4)"
  rule "$file" '\$\{[A-Za-z_][A-Za-z_0-9]*(\[[^]]*\])?(,,?|\^\^?)[^}]*\}' 'case conversion (bash 4)'
  rule "$file" ';;&|;&|\|&|&>>' 'bash 4 operator'
  rule "$file" "${word}wait +-n|globstar|\\[\\[ +-v |\\\$\\{?BASHPID" 'bash 4 feature'
  rule "$file" '\$EPOCH(SECONDS|REALTIME)|\$\{EPOCH(SECONDS|REALTIME)\}' 'EPOCH variable without a default (bash 5)'
  # bash 3.2 traps
  rule "$file" '\$\([^)]*<<' 'here-document inside $( ) (bash 3.2 misparses its quotes)'
  rule "$file" '(^|[^+])"\$\{[A-Za-z_][A-Za-z_0-9]*\[[@*]\]\}"' 'array expansion which fails when empty under set -u (bash 3.2)'
  # BSD userland
  rule "$file" "${word}(sha256sum|sha1sum|md5sum)([[:space:])]|\$)" 'GNU checksum tool (use shasum)'
  rule "$file" "${word}(nproc|tac|flock|setsid|stdbuf)([[:space:])]|\$)" 'not on macOS'
  rule "$file" "${word}timeout +(-|[0-9]|\"?\\\$)" 'timeout is not on macOS'
  rule "$file" "${word}readlink +-[a-zA-Z]*f" 'readlink -f'
  rule "$file" "${word}stat +(-[a-zA-Z]*c|--format)" 'stat -c (GNU)'
  rule "$file" "${word}sed +(-[a-zA-Z]+ +)*-[a-zA-Z]*i([^a-zA-Z-]|\$)" 'sed -i differs in BSD sed'
  rule "$file" "${word}date +(-[a-zA-Z]*d[[:space:]]|--date)|\\+%[sN]*%N" 'GNU date'
  rule "$file" '/proc/' '/proc is Linux'
  rule "$file" "${word}(grep +-[a-zA-Z]*P|find .* -printf|xargs +-r|du +-b)([[:space:]]|\$)" 'GNU option'
  rule "$file" 'mktemp[^|;)]*XXX[^X"'"'"'[:space:])]' 'BSD mktemp keeps X'"'"'s before a suffix'
done

echo "GATE-COUNT checked=$checked findings=$findings"
[ "$findings" -eq 0 ]
