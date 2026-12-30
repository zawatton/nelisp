#!/usr/bin/env bash
# verify-dll-signatures.sh
#
# Verify the MSYS2 signatures of every pinned DLL package and source package.
# The keys are those of the msys2-keyring package pinned below (itself trusted
# on first download from the same repository).  Trust is set up as pacman does:
# the keys of msys2-trusted are signed with a throwaway local key.  Uses a
# temporary GnuPG home; nothing is installed.  Needs curl, gpg, tar with zstd.
set -euo pipefail
tools=$(cd "$(dirname "$0")" && pwd)
keyring='msys2-keyring-1~20261208-1-any.pkg.tar.zst'
keyring_sha=c4ae3241ebf20f7f4a5843ec415e161b1609cae381f960b15b523d499edf1982
work=$(mktemp -d)
export GNUPGHOME=$work/gnupg
trap 'gpgconf --kill all || true; rm -rf "$work"' EXIT
mkdir -m 700 "$GNUPGHOME"
mkdir "$work/keys"
fetch() { curl -fsS -A curl --max-time 900 -o "$work/${1##*/}" "https://repo.msys2.org/$1"; }
fetch "msys/x86_64/$keyring"
echo "$keyring_sha  $work/$keyring" | sha256sum -c --quiet
tar -xf "$work/$keyring" -C "$work/keys" --no-same-owner
keys=$work/keys/usr/share/pacman/keyrings
gpg -q --batch --import "$keys/msys2.gpg" 2>/dev/null
gpg -q --batch --passphrase '' --quick-gen-key local ed25519 cert never 2>/dev/null
while IFS=: read -r key _; do
  gpg -q --batch --yes --quick-lsign-key "$key" >/dev/null 2>&1
done < "$keys/msys2-trusted"
gpg -q --batch --import-ownertrust "$keys/msys2-trusted" 2>/dev/null
gpg -q --batch --check-trustdb >/dev/null 2>&1
failed=0
verify() {
  fetch "$1"; fetch "$1.sig"
  local file=$work/${1##*/} status signer
  status=$(gpg --batch --status-fd 1 --verify "$file.sig" "$file" 2>/dev/null) || true
  signer=$(awk '$2 == "VALIDSIG" { print $NF }' <<< "$status")
  if [[ -n "$signer" ]] && grep -qE ' GOODSIG ' <<< "$status" &&
     grep -qE ' TRUST_(FULLY|ULTIMATE)' <<< "$status" &&
     ! grep -q "$signer" "$keys/msys2-revoked"; then
    echo "ok ${1##*/} $signer"
  else
    echo "FAIL ${1##*/}"; failed=1
  fi
  rm -f "$file" "$file.sig"
}
while IFS=$'\t' read -r package version _; do
  [[ -z "$package" || "$package" == \#* ]] && continue
  source=$(awk -F'\t' -v p="$package" '$1 == p { print $2 }' "$tools/gnutls-sources.tsv")
  verify "mingw/mingw64/mingw-w64-x86_64-$package-$version-any.pkg.tar.zst"
  verify "mingw/sources/mingw-w64-$source-$version.src.tar.zst"
done < "$tools/gnutls-dlls.tsv"
exit $failed
