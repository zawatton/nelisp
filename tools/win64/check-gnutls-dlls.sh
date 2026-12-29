#!/usr/bin/env bash
# check-gnutls-dlls.sh [DATABASE]
#
# Name the pinned packages of gnutls-dlls.tsv for which the MSYS2 repository
# has another version.  DATABASE is a mingw64.db to compare with; without it
# the current one is fetched.  Exit 0 all current, 1 some outdated.
set -euo pipefail
list=$(cd "$(dirname "$0")" && pwd)/gnutls-dlls.tsv
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
db=${1:-}
if [[ -z "$db" ]]; then
  db=$work/mingw64.db
  curl -fsS --max-time 300 -o "$db" https://repo.msys2.org/mingw/mingw64/mingw64.db
fi
mkdir "$work/db"
tar -xf "$db" -C "$work/db" --no-same-owner
outdated=0
while IFS=$'\t' read -r package version _; do
  [[ -z "$package" || "$package" == \#* ]] && continue
  current=
  for desc in "$work/db/mingw-w64-x86_64-$package"-*/desc; do
    [[ $(sed -n '/^%NAME%$/{n;p;}' "$desc") == "mingw-w64-x86_64-$package" ]] &&
      current=$(sed -n '/^%VERSION%$/{n;p;}' "$desc")
  done
  if [[ "$current" != "$version" ]]; then
    echo "OUTDATED $package: pinned $version, repository ${current:-has none}"
    outdated=1
  fi
done < "$list"
(( outdated )) || echo "all pinned GnuTLS packages are current"
exit $outdated
