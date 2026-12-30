#!/usr/bin/env bash
# fetch-dll-sources.sh NAME-dll-sources.tar [PACKAGE-CACHE]
#
# Write the source archive which is published beside NAME.zip: the MSYS2 source
# package of every package of gnutls-dlls.tsv, at exactly the DLL's version, and
# a README.  Packages come from the MSYS2 repository (or PACKAGE-CACHE when it
# has them) and are used only if size and SHA-256 match gnutls-sources.tsv.
# Nothing in them is unpacked or run.  The same pins and NAME give the same
# bytes.  Needs curl, GNU tar, python3.
set -euo pipefail
(( $# == 1 || $# == 2 )) || { sed -n '2,9p' "$0" >&2; exit 2; }
tools=$(cd "$(dirname "$0")" && pwd)
python=${PYTHON:-python3}
output=$1
base=$(basename "$output")
case "$base" in ?*-dll-sources.tar) ;; *) echo "OUTPUT must end in -dll-sources.tar: $output" >&2; exit 2;; esac
[[ ! -e "$output" ]] || { echo "refusing to overwrite $output" >&2; exit 2; }
"$python" -I "$tools/check-dll-sources.py" > /dev/null
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cache=${2:-$work/cache}
stage=$work/stage/${base%.tar}
mkdir -p "$cache" "$stage"
{
  printf 'Sources of the DLLs shipped in %s.zip (NeLisp for Windows)\n\n' "${base%-dll-sources.tar}"
  printf 'Each file is the MSYS2 source package (upstream source, patches, PKGBUILD) of\n'
  printf 'the DLL package of the same version.  Unpack with tar and zstd.\n\n'
} > "$stage/README.txt"
while IFS=$'\t' read -r package version _ licence dlls; do
  [[ -z "$package" || "$package" == \#* ]] && continue
  source=$(awk -F'\t' -v p="$package" '$1 == p { print $2 }' "$tools/gnutls-sources.tsv")
  file=mingw-w64-$source-$version.src.tar.zst
  if [[ ! -f "$cache/$file" ]]; then
    curl -fsS -A curl --max-time 900 -o "$cache/$file.partial" "https://repo.msys2.org/mingw/sources/$file"
    mv "$cache/$file.partial" "$cache/$file"
  fi
  cp "$cache/$file" "$stage/$file"
  printf '%s\n  package: %s %s\n  licence: %s\n  DLLs: %s\n' \
    "$file" "$package" "$version" "$licence" "$dlls" >> "$stage/README.txt"
done < "$tools/gnutls-dlls.tsv"
"$python" -I "$tools/check-dll-sources.py" "$stage"
tar -C "$work/stage" --format=ustar --sort=name --mtime='@0' --owner=0 --group=0 \
  --numeric-owner --mode='u=rwX,go=rX' -cf "$work/archive.tar" "${base%.tar}"
mv "$work/archive.tar" "$output"
printf '%s bytes, SHA-256 %s\n' "$(stat -c %s "$output")" "$(sha256sum < "$output" | cut -c1-64)"
