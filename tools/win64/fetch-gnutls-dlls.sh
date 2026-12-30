#!/usr/bin/env bash
# fetch-gnutls-dlls.sh OUTPUT-DIR [PACKAGE-CACHE]
#
# Put the pinned GnuTLS DLLs of gnutls-dlls.tsv, and their licence files, into
# the new directory OUTPUT-DIR.  Packages come from the MSYS2 repository (or
# PACKAGE-CACHE when it has them) and are used only if their SHA-256 matches.
# Nothing in a package is run.  Needs curl, tar with zstd, sha256sum.
set -euo pipefail
(( $# == 1 || $# == 2 )) || { sed -n '2,8p' "$0" >&2; exit 2; }
list=$(cd "$(dirname "$0")" && pwd)/gnutls-dlls.tsv
output=$1
[[ ! -e "$output" ]] || { echo "refusing to use existing $output" >&2; exit 2; }
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cache=${2:-$work/cache}
mkdir -p "$cache" "$output/licenses"
while IFS=$'\t' read -r package version sha licence dlls; do
  [[ -z "$package" || "$package" == \#* ]] && continue
  file=mingw-w64-x86_64-$package-$version-any.pkg.tar.zst
  [[ -f "$cache/$file" ]] ||
    curl -fsS --max-time 600 -o "$cache/$file" "https://repo.msys2.org/mingw/mingw64/$file"
  echo "$sha  $cache/$file" | sha256sum -c --quiet
  rm -rf "$work/root"; mkdir "$work/root"
  tar -xf "$cache/$file" -C "$work/root" --no-same-owner
  for dll in $dlls; do
    install -m 644 "$work/root/mingw64/bin/$dll" "$output/$dll"
  done
  printf '%s %s: %s\n' "$package" "$version" "$licence" >> "$output/licenses/GnuTLS-DLLS.txt"
  if [[ -d "$work/root/mingw64/share/licenses/$package" ]]; then
    cp -R "$work/root/mingw64/share/licenses/$package" "$output/licenses/"
  fi
done < "$list"
# Licence texts which the packages do not carry, from the upstream releases.
while IFS=$'\t' read -r package _ url sha files _; do
  [[ -z "$package" || "$package" == \#* || "$url" == - ]] && continue
  file=${url##*/}
  [[ -f "$cache/$file" ]] || curl -fsSL --max-time 600 -o "$cache/$file" "$url"
  echo "$sha  $cache/$file" | sha256sum -c --quiet
  rm -rf "$work/root"; mkdir "$work/root" "$output/licenses/$package"
  tar -xf "$cache/$file" -C "$work/root" --no-same-owner
  for name in $files; do
    install -m 644 "$work"/root/*/"$name" "$output/licenses/$package/$name"
  done
done < "${list%/*}/gnutls-sources.tsv"
printf '%s DLLs, %s bytes\n' "$(ls "$output"/*.dll | wc -l)" "$(cat "$output"/*.dll | wc -c)"
