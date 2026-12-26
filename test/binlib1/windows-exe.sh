#!/usr/bin/env bash
# Check Windows programs: subsystem, resources, ASLR, and runs under Wine.
set -euo pipefail
ulimit -v 8388608
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
export BINLIB1_FIXTURES="$here"
work=$(mktemp -d "${TMPDIR:-/tmp}/binlib1-exe.XXXXXX")
trap 'rm -rf "$work"' EXIT
cd "$work"
mkdir home
prefix=x86_64-w64-mingw32
objdump=${OBJDUMP:-objdump}
build() {
    "${EMACS:-emacs}" -Q --batch -L "$root/lisp" -L "$root/src" -l "$here/build.el" --eval "$1"
}
run_wine() {
    env -i PATH="$PATH" HOME="$work/home" WINEDEBUG=-all timeout 90 wine "$@"
}
exit_code() {
    set +e
    run_wine "$1"
    local status=$?
    set -e
    if [[ $status != "$2" ]]; then
        echo "$1 returned $status, expected $2" >&2
        exit 1
    fi
}

options=":version-info '(:company \"日本 😀\" :copyright \"© & co\") :manifest '(:dpi-aware t :common-controls t)"
build "(binlib1-build-executable 'console \"console/program.exe\" $options)"
build "(binlib1-build-executable 'gui \"gui/program.exe\")"
build "(binlib1-build-executable 'console \"again/program.exe\" $options)"
cmp console/program.exe again/program.exe
"$objdump" -p console/program.exe > console-info
"$objdump" -p gui/program.exe > gui-info
grep -q '^Subsystem.*(Windows CUI)' console-info
grep -q '^Subsystem.*(Windows GUI)' gui-info
for info in console-info gui-info; do
    grep -q '^DllCharacteristics.*00000160' "$info"
    grep -q 'Resource Directory \[.rsrc\]' "$info"
    grep -q 'Exception Directory \[.pdata\]' "$info"
    grep -q 'reloc .*DIR64' "$info"
done

if ! command -v "$prefix-gcc" >/dev/null || ! command -v wine >/dev/null; then
    echo "Windows programs not run (MinGW GCC or Wine unavailable)"
    exit 0
fi

# Resource payloads must equal those of windres for the same description.
python3 -I - <<'PY'
from pathlib import Path
from struct import pack, unpack_from
from xml.etree import ElementTree


def resources(path):
    image = Path(path).read_bytes()
    pe, = unpack_from('<I', image, 60)
    count, = unpack_from('<H', image, pe + 6)
    for index in range(count):
        at = pe + 264 + 40 * index
        if image[at:at + 8].rstrip(b'\0') == b'.rsrc':
            _, rva, _, base = unpack_from('<4I', image, at + 8)
    found = {}

    def walk(offset, key):
        named, ids = unpack_from('<HH', image, base + offset + 12)
        assert named == 0
        for index in range(ids):
            number, target = unpack_from('<II', image, base + offset + 16 + 8 * index)
            if target >> 31:
                walk(target & 0x7fffffff, key + (number,))
            else:
                start, size = unpack_from('<II', image, base + target)
                start += base - rva
                found[key + (number,)] = image[start:start + size]
    walk(0, ())
    return found


ours = resources('console/program.exe')
assert set(ours) == {(3, 1, 1033), (14, 1, 1033), (16, 1, 1033), (24, 1, 1033)}
picture = ours[3, 1, 1033]
Path('icon.ico').write_bytes(pack('<HHHBBBBHHII', 0, 1, 1, 16, 16, 0, 0, 1, 32,
                                  len(picture), 22) + picture)
Path('manifest.xml').write_bytes(ours[24, 1, 1033])
root = ElementTree.fromstring(ours[24, 1, 1033])
assert root.tag == '{urn:schemas-microsoft-com:asm.v1}assembly'
Path('program.rc').write_text('''#pragma code_page(65001)
LANGUAGE 9, 1
1 ICON "icon.ico"
1 24 "manifest.xml"
1 VERSIONINFO
FILEVERSION 1,2,3,0
PRODUCTVERSION 1,2,3,0
FILEFLAGSMASK 0x3f
FILEOS 0x40004
FILETYPE 1
{
 BLOCK "StringFileInfo" { BLOCK "040904b0" {
  VALUE "CompanyName", "日本 😀"
  VALUE "FileDescription", "program"
  VALUE "FileVersion", "1.2.3"
  VALUE "InternalName", "program"
  VALUE "LegalCopyright", "© & co"
  VALUE "OriginalFilename", "program.exe"
  VALUE "ProductName", "program"
  VALUE "ProductVersion", "1.2.3"
 } }
 BLOCK "VarFileInfo" { VALUE "Translation", 0x409, 1200 }
}
''', encoding='utf-8')
PY
"$prefix-windres" -c 65001 program.rc program.res.o
flags=(-Wall -Werror -O0 -nostdlib -fno-stack-protector -Wl,-e,start)
"$prefix-gcc" "${flags[@]}" "$here/version.c" program.res.o -lversion -lkernel32 -o console/version.exe
python3 -I - <<'PY'
from pathlib import Path
from struct import pack_into, unpack_from


def section(image, name):
    pe, = unpack_from('<I', image, 60)
    count, = unpack_from('<H', image, pe + 6)
    for index in range(count):
        at = pe + 264 + 40 * index
        if image[at:at + 8].rstrip(b'\0') == name:
            return unpack_from('<4I', image, at + 8)
    raise SystemExit(f'missing section {name}')


def payloads(path):
    image = Path(path).read_bytes()
    _, rva, _, base = section(image, b'.rsrc')
    found = {}

    def walk(offset, key):
        named, ids = unpack_from('<HH', image, base + offset + 12)
        for index in range(named + ids):
            number, target = unpack_from('<II', image, base + offset + 16 + 8 * index)
            if target >> 31:
                walk(target & 0x7fffffff, key + (number,))
            else:
                start, size = unpack_from('<II', image, base + target)
                found[key + (number,)] = image[start + base - rva:][:size]
    walk(0, ())
    return found


ours, reference = payloads('console/program.exe'), payloads('console/version.exe')
assert set(ours) == set(reference), (set(ours), set(reference))
for key, data in ours.items():
    assert data == reference[key], (key, data, reference[key])

# Prefer an address that every process already uses, so the image must move.
image = bytearray(Path('console/program.exe').read_bytes())
pe, = unpack_from('<I', image, 60)
base, = unpack_from('<Q', image, pe + 48)
slot = section(image, b'.data')[3]
pointer, = unpack_from('<Q', image, slot)
taken = 0x7ffe0000
pack_into('<Q', image, pe + 48, taken)
pack_into('<Q', image, slot, pointer - base + taken)
Path('moved.exe').write_bytes(image)
pack_into('<II', image, pe + 24 + 112 + 5 * 8, 0, 0)
Path('unfixed.exe').write_bytes(image)
PY
exit_code console/program.exe 42
exit_code gui/program.exe 42
(cd console && exit_code version.exe 0)
exit_code moved.exe 42
if (exit_code unfixed.exe 42) > negative.log 2>&1; then
    echo "A moved program without base relocations unexpectedly worked" >&2
    exit 1
fi
echo "PASS Windows programs: subsystems, windres-equal resources, version API, ASLR and controls"
