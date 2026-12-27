# Shared by linux.sh and windows.sh, which define run_program.
ulimit -v 8388608
passed=0
ok() { passed=$((passed + 1)); echo "ok $passed - $1"; }
fail() { echo "FAIL $1" >&2; exit 1; }
set -E
trap 'echo "FAIL line $LINENO" >&2' ERR

# Copy the applications away from the checkout and give one an icon.
prepare_sources() {
    cp -r "$here/wordlist" "$here/planner" .
    python3 - <<'PY'
from pathlib import Path
from struct import pack
pixels = b''.join(pack('BBBB', x * 16, y * 16, 96, 255) for y in range(16) for x in range(16))
image = pack('<IiiHHIIiiII', 40, 16, 32, 1, 32, 0, len(pixels) + 64, 0, 0, 0, 0) + pixels + bytes(64)
Path('planner/planner.ico').write_bytes(
    pack('<HHHBBBBHHII', 0, 1, 1, 16, 16, 0, 0, 1, 32, len(image), 22) + image)
PY
    printf 'The cat and the dog.\nA cat, a Übung; ÜBUNG über dog cat\n' > text.txt
    printf 'dog dog\n' > "second file.txt"
    mkdir -p elsewhere
}

# make_application ARGUMENT...: with a search path of only what the wrapper needs.
make_application() {
    env -i PATH="$work/tools" HOME="$work" NELISP_BIN="$runtime" LC_ALL=C.UTF-8 \
        "$root/bin/nelisp" --make-application "$@"
}

run_gnu() { (cd elsewhere && "${EMACS:-emacs}" -Q --batch -l "$here/gnu-run.el" -- "$@"); }

# compare PROGRAM [ARGUMENT...]: standard output and exit status as in GNU Emacs.
compare() {
    local program=$1 want=0 got=0
    shift
    run_gnu "$program" "$@" < "${input:-/dev/null}" > want.out 2> want.err || want=$?
    run_program "$program" "$@" < "${input:-/dev/null}" > got.raw 2> got.err || got=$?
    tr -d '\r' < got.raw > got.out
    test "$got" = "$want" || fail "$program $*: status $got instead of $want: $(tail -3 got.err)"
    cmp want.out got.out || fail "$program $*: other output: $(head -c 300 got.out)"
}

# The same command lines for both systems; TEXT and SECOND are file names.
compare_all() {
    local list=$1 plan=$2
    compare "$list" "$TEXT"
    test "$(head -1 got.out)" = "   3 cat"
    compare "$list" --top 1 "$TEXT" "$SECOND"
    test "$(cat got.out)" = "   4 dog"
    compare "$list" --all --top 99 "$TEXT"
    grep -q '^   1 über$' got.out
    input=text.txt compare "$list" --top 2
    test -s got.out
    compare "$list" -- "$TEXT"
    compare "$list" "$TEXT" missing.txt
    grep -q '^wordlist: missing.txt: No such file or directory' got.err
    compare "$list" --wrong
    # Words that are options of the runtime belong to the application here.
    local word
    for word in --version --help --batch --eval --load -l -Q --cold-load-from --dump-file \
                --runtime-image --script -L -f; do
        compare "$list" "$word"
        compare "$plan" arguments "$word" x
    done
    ok "wordlist: files, standard input, usage and all options reach the program"

    compare "$plan" list
    compare "$plan" show house
    grep -q '^床を磨く' got.out
    compare "$plan" show "empty plan"
    compare "$plan" where
    grep -q '"/application:/lisp/planner.el"' got.out
    compare "$plan" arguments '' 'a b' 'ü"床' "it's" '\' 'end\' '"'
    grep -q 'ü' got.out
    ok "planner: package, library, autoload, data and arguments"

    local status
    for status in 0 1 2 77 255; do
        compare "$plan" exit $status
        compare "$plan" return $status
    done
    compare "$plan" return 256
    compare "$plan" return nil
    compare "$plan" return '"text"'
    compare "$plan" change
    grep -q 'Read-only file system' got.err
    compare "$plan" show nothing
    grep -q '/application:/data/plans/nothing.json' got.err
    for status in fail throw unknown; do compare "$plan" $status; tr -d "\r" < got.err | cmp want.err -; done
    ok "planner: exit status, errors and the read-only tree"

    compare "$plan" export house "$OUTPUT"
    mv elsewhere/report.txt report.got
    mv elsewhere/report.txt.json plan.got
    run_gnu "$plan" export house report.txt > /dev/null 2>&1
    cmp report.got elsewhere/report.txt
    cmp plan.got planner/data/plans/house.json
    rm elsewhere/report.txt elsewhere/report.txt.json
    test -z "$(ls -A elsewhere)" || fail "files left behind: $(ls -A elsewhere)"
    ok "planner: writes its output and leaves nothing else"
}

# Damaged programs name the problem and never start as a plain runtime.
damage() { # PROGRAM
    python3 - "$1" <<'PY'
import sys
from pathlib import Path
source = Path(sys.argv[1])
data = source.read_bytes()
size = len(data)
word = lambda index: int.from_bytes(data[size - 64 + 8 * index:size - 56 + 8 * index], 'little')
image, image_size, start = word(2), word(3), word(4)
def write(name, *changes):
    copy = bytearray(data)
    for offset, value in changes:
        copy[offset:offset + len(value)] = value
    target = Path('damaged') / (name + source.suffix)
    target.write_bytes(copy)
    target.chmod(0o755)
Path('damaged').mkdir(exist_ok=True)
write('magic', (size - 64, b'X'))
write('size', (size - 56, b'\1'))
write('image-offset', (size - 48, bytes(8)))
write('image-size', (size - 40, b'\xff' * 8))
write('start-offset', (size - 32, b'\xff' * 8))
write('start-size', (size - 24, bytes(8)))
write('image', (image, bytes(4096)))
for name, end in (('no-footer', size - 64), ('short', start), ('half', image + image_size // 2),
                  ('no-image', image), ('longer', None)):
    target = Path('damaged') / (name + source.suffix)
    target.write_bytes(data[:end] if end else data + b'\n')
    target.chmod(0o755)
PY
    local program status
    for program in damaged/*; do
        status=0
        run_program "$program" --version > got.out 2> got.err || status=$?
        test $status = 1 || fail "$program: status $status: $(head -c 300 got.out)"
        test ! -s got.out
        grep -q '^nelisp: the application data in this program is damaged' got.err ||
            fail "$program: $(head -c 300 got.err)"
    done
    rm -r damaged
}
