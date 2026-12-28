#!/usr/bin/env python3
"""Call every C function of GNU with junk, in GNU and in NeLisp, and compare.

  robust-fuzz.py run  --out DIR [--binary B --dump D] [--only NAME ...]
  robust-fuzz.py gnu  --out DIR            (GNU only; twice, to find noise)
  robust-fuzz.py report --out DIR
  robust-fuzz.py rows --out DIR            (write test/par-robust-NN.el/.gnu)

`rows' keeps every case that agrees with GNU.  A row lists the cases that
still differ as skipped, per function, with the kind of difference; that
list is the record of what is left.  Common causes not fixed here, because
they need objects or native data the runtime does not have:
  - wrong-number-of-arguments names a function written in Lisp by its arity
    pair or symbol; GNU's funcall path reports #<subr NAME>;
  - frames and windows are Lisp records, so they print differently and many
    frame and window functions do not check their designator;
  - running out of arena space ends the process (status 88) wherever no
    size check precedes the allocation; GNU signals an error.

Design note, signalling memory-full instead of status 88 (not implemented):
  - keep a reserve chunk that ordinary allocation cannot use;
  - on exhaustion the allocator collects once, then releases the reserve and
    sets a flag instead of exiting; it does not signal itself, because native
    code that allocates may not run Lisp or unwind;
  - eval and funcall test the flag where they test for quit and signal
    `memory-signal-data', preallocated at startup as GNU does, so signalling
    allocates nothing;
  - the reserve is restored by the next collection that frees enough; a second
    exhaustion without it still exits 88;
  - single requests larger than the reserve need a size check that signals
    before allocating (make-string, make-vector, concat, expt, format widths).

One process per function, 20 s each.  After a crash or a hang the function is
started again from the next case.
"""
import argparse
import concurrent.futures
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
LIB = ROOT / 'test' / 'robust-fuzz-lib.el'
NAMES = ROOT / 'test' / 'robust-fuzz-names.el'
TIMEOUT = 20


def sandbox():
    """A private process and network namespace, where the system allows one."""
    for prefix in (['unshare', '--pid', '--fork', '--kill-child', '--net'],
                   ['unshare', '--user', '--map-root-user', '--pid', '--fork',
                    '--kill-child', '--net']):
        if subprocess.run(prefix + ['true'], capture_output=True).returncode == 0:
            return prefix
    sys.exit('robust-fuzz: cannot make a process namespace; refusing to run')


SANDBOX = sandbox()

# Values that differ from run to run or from machine to machine: compare only
# the type of the value (errors are compared in full).
VOLATILE = set('''
current-time current-time-string current-time-zone current-cpu-time
get-internal-run-time random emacs-pid memory-use-counts memory-info
memory-use-total garbage-collect recent-keys user-uid user-real-uid group-gid
group-real-gid user-login-name user-real-login-name user-full-name system-name
num-processors load-average process-list buffer-list frame-list
sxhash-eq sxhash-eql sxhash-equal sxhash-equal-including-properties
buffer-hash secure-hash-algorithms list-system-processes process-attributes
system-users system-groups interpreter-trampoline daemonp
this-single-command-keys this-single-command-raw-keys this-command-keys
this-command-keys-vector float-time time-convert file-system-info
emacs-repository-get-version
'''.split())


def function_list():
    out = subprocess.run(['emacs', '-Q', '--batch', '-l', str(NAMES), '/opt/emacs-src/src'],
                         capture_output=True, text=True, check=True).stdout
    result = []
    for line in out.splitlines():
        name, lo, hi = line.split(' ')
        result.append((name, int(lo), None if hi == '-' else int(hi)))
    return result


def lisp_symbol(name):
    return re.sub(r'([\s()\[\]"\';,`\\#?])', r'\\\1', name)


def command(kind, args, form):
    if kind == 'gnu':
        return SANDBOX + ['emacs', '-Q', '--batch', '-l', str(LIB), '--eval', form]
    wrapped = ('(progn (nemacs-runtime-dump-reinit) (load %s nil t t) %s (kill-emacs 0))'
               % (json.dumps(str(LIB)), form))
    return SANDBOX + [str(args.binary), '--cold-load-from', str(args.dump), '--eval', wrapped]


def limits():
    import resource
    resource.setrlimit(resource.RLIMIT_AS, (2 << 30, 2 << 30))
    resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
    resource.setrlimit(resource.RLIMIT_FSIZE, (64 << 20, 64 << 20))


def run_function(kind, args, name, lo, hi):
    """{case: (keys, result)}; a result `CRASH sig` / `HANG` marks a bad case."""
    vol = 't' if name in VOLATILE else 'nil'
    cases = {}
    start = 0
    bad = 0
    while True:
        tmp = tempfile.mkdtemp(prefix='rf-', dir=args.tmp)
        env = dict(os.environ, LC_ALL='C.UTF-8', TZ='UTC', HOME=tmp, TMPDIR=tmp,
                   NELISP_HOME=str(ROOT), NELISP_GNU_LISP=str(ROOT / 'vendor' / 'emacs-lisp'))
        form = "(rf-run '%s %d %s %s %d)" % (lisp_symbol(name), lo,
                                             'nil' if hi is None else hi, vol, start)
        status = None
        with open(os.path.join(tmp, '.err'), 'w+b') as err:
            try:
                proc = subprocess.run(command(kind, args, form), cwd=tmp, env=env,
                                      stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL,
                                      stderr=err, timeout=TIMEOUT, preexec_fn=limits,
                                      start_new_session=True)
                status = proc.returncode
            except subprocess.TimeoutExpired:
                status = 'HANG'
            err.seek(0)
            text = err.read(16 << 20).decode('utf-8', 'replace')
        shutil.rmtree(tmp, ignore_errors=True)
        current = None
        ended = False
        for line in text.split('\n'):
            at = line.find('@@RF')
            if at < 0:
                continue
            line = line[at:]
            # A backtrace may quote the reporting form itself.
            if not re.match(r'@@RF(-BEGIN)? -?\d+ |@@RF-END$', line):
                continue
            if line.startswith('@@RF-BEGIN '):
                _, num, keys = line.split(' ', 2)
                current = int(num)
                cases[current] = (keys, None)
            elif line == '@@RF-END':
                ended = True
            elif line.startswith('@@RF '):
                _, num, result = line.split(' ', 2)
                cases[int(num)] = (cases.get(int(num), ('?', None))[0], result)
        if ended:
            return cases
        if current is None or cases[current][1] is not None:
            # Died outside a case: load failure, or between two cases.
            cases[-1] = ('-', 'NOSTART %s %s' % (status, text[-300:].replace('\n', ' | ')))
            return cases
        word = 'HANG' if status == 'HANG' else 'CRASH %s' % status
        cases[current] = (cases[current][0], word)
        bad += 1
        start = current + 1
        if bad >= (3 if status == 'HANG' else 25):
            cases[-2] = ('-', 'GAVE-UP at %d' % start)
            return cases


def run_all(kind, args, functions, path):
    done = {}
    started = time.time()
    with concurrent.futures.ThreadPoolExecutor(args.jobs) as pool:
        futures = {pool.submit(run_function, kind, args, *f): f[0] for f in functions}
        for n, future in enumerate(concurrent.futures.as_completed(futures), 1):
            done[futures[future]] = future.result()
            if n % 200 == 0:
                print(f'{kind}: {n}/{len(functions)} {time.time() - started:.0f}s', flush=True)
    path.write_text(json.dumps(done, ensure_ascii=False))
    return done


def load(path):
    return {name: {int(k): tuple(v) for k, v in cases.items()}
            for name, cases in json.loads(path.read_text()).items()}


def classify(gnu, mine):
    if mine.startswith('CRASH'):
        return 'crash'
    if mine == 'HANG':
        return 'hang'
    if gnu.startswith('!') and mine.startswith('!'):
        g, m = gnu.split(' ')[0], mine.split(' ')[0]
        if g != m:
            return 'void-function' if m == '!void-function' else 'error-symbol'
        return 'error-data'
    if gnu.startswith('!'):
        return 'no-error'
    if mine.startswith('!'):
        return 'void-function' if mine.startswith('!void-function') else 'spurious-error'
    return 'value'


def differences(args):
    gnu = load(args.out / 'gnu.json')
    noise = json.loads((args.out / 'noise.json').read_text())
    mine = load(args.out / 'nelisp.json')
    result = []
    for name in sorted(mine):
        for case, (keys, value) in sorted(mine[name].items()):
            if case in noise.get(name, ()):
                continue
            if case < 0:
                result.append((name, case, '-', 'nostart', '', value))
                continue
            reference = gnu.get(name, {}).get(case)
            if reference is None or reference[1] is None:
                continue
            if reference[1] == 'HANG' or reference[1].startswith('CRASH'):
                # GNU itself fails: only our own failure is a finding.
                if value != 'HANG' and not value.startswith('CRASH'):
                    continue
            if value != reference[1]:
                result.append((name, case, keys, classify(reference[1], value), reference[1], value))
    return result


def report(args):
    diffs = differences(args)
    with (args.out / 'diffs.tsv').open('w') as out:
        for row in diffs:
            out.write('\t'.join(str(x) for x in row) + '\n')
    kinds = {}
    for name, _, _, kind, _, _ in diffs:
        kinds.setdefault(kind, {}).setdefault(name, 0)
        kinds[kind][name] += 1
    for kind, names in sorted(kinds.items()):
        print(f'{kind}: {sum(names.values())} cases in {len(names)} functions')
    print(f'total: {len(diffs)}')


# These write to standard output or the terminal, around `standard-output'.
NOT_IN_ROWS = {'send-string-to-terminal', 'ding', 'self-insert-command'}
# GNU's answers to these describe the machine that ran it (its time zone,
# user and umask, network, libxml2, display), so no row may hold them.
MACHINE_DEPENDENT = re.compile(
    r'(?:decode|encode)-time|format-time-string|current-time.*|set-time-zone-rule'
    r'|.*file-modes|set-file-.*|file-(?:readable|writable|executable)-p|file-accessible-directory-p'
    r'|file-attributes|file-system-info|access-file|open-dribble-file|redirect-debugging-output'
    r'|write-region|add-name-to-file|copy-file|make-(?:directory|symbolic-link|temp-file).*'
    r'|(?:un)?lock-file|.*network.*|libxml-.*'
    r'|.*(?:frame|display|terminal|tty|font|tool-bar|menu-bar|tab-bar|fringe|image|color|face).*'
    r'|system-name|user-.*|group-.*|load-average|num-processors|memory-.*|emacs-pid'
    r'|list-system-processes|process-attributes|make-process|buffer-chars-modified-tick')
ROWS = 16


def run_row(kind, args, path):
    """Output of the row at PATH: {function: {case: result}}."""
    tmp = tempfile.mkdtemp(prefix='row-', dir=args.tmp)
    env = dict(os.environ, LC_ALL='C.UTF-8', TZ='UTC', HOME=tmp, TMPDIR=tmp,
               NELISP_HOME=str(ROOT), NELISP_GNU_LISP=str(ROOT / 'vendor' / 'emacs-lisp'))
    form = ('(progn (load %s nil t t t) (terpri) (princ "NEMLSPAR-END\\n") (kill-emacs 0))'
            % json.dumps(str(path)))
    if kind == 'gnu':
        cmd = SANDBOX + ['emacs', '--batch', '-Q', '--eval', form]
    else:
        cmd = SANDBOX + [str(args.binary), '--cold-load-from', str(args.dump), '--eval',
                         '(progn (nemacs-runtime-dump-reinit) ' + form[len('(progn '):]]
    started = time.time()
    try:
        out = subprocess.run(cmd, cwd=tmp, env=env, stdin=subprocess.DEVNULL,
                             capture_output=True, timeout=170).stdout
    except subprocess.TimeoutExpired as error:
        out = error.stdout or b''
    elapsed = time.time() - started
    shutil.rmtree(tmp, ignore_errors=True)
    # Bytes that are no UTF-8 must survive: the row runner compares bytes.
    text = out.decode('utf-8', 'surrogateescape')
    complete = 'NEMLSPAR-END' in text.split('\n')
    results = {}
    for line in text.split('\n'):
        match = re.match(r'(\S+) ([0-9,-]+) (.*)$', line)
        if not match:
            continue
        cases = results.setdefault(match[1], {})
        for part in match[2].split(','):
            a, _, b = part.partition('-')
            for case in range(int(a), int(b or a) + 1):
                cases[case] = match[3]
    body = text.split('\nNEMLSPAR-END')[0].rstrip('\n') + '\n'
    return results, body, complete, elapsed


def row_text(number, functions, skips):
    lines = [';;; par-robust-%02d.el --- junk arguments to C functions '
             '-*- lexical-binding: t; -*-' % number,
             ';; Generated by test/robust-fuzz.py rows; do not edit.',
             '(load (expand-file-name "robust-fuzz-lib.el"',
             '                        (file-name-directory load-file-name))',
             '      nil t t)']
    for name, lo, hi in functions:
        skip = skips.get(name, {})
        if '*' in skip:
            lines.append(';; %s: not run (%s)' % (name, skip['*']))
            continue
        kinds = {}
        for kind in skip.values():
            kinds[kind] = kinds.get(kind, 0) + 1
        note = ', '.join('%d %s' % (n, k) for k, n in sorted(kinds.items()))
        lines.append("(rf-row '%s %d %s %s '(%s))%s" % (
            lisp_symbol(name), lo, 'nil' if hi is None else hi,
            't' if name in VOLATILE else 'nil',
            ' '.join(map(str, sorted(skip))), ' ; differs: ' + note if note else ''))
    return '\n'.join(lines) + '\n'


def one_row(args, number, functions, skips):
    path = ROOT / 'test' / ('par-robust-%02d.el' % number)
    for attempt in range(40):
        path.write_text(row_text(number, functions, skips))
        gnu, body, complete, _ = run_row('gnu', args, path)
        mine, _, mine_complete, elapsed = run_row('nelisp', args, path)
        if not complete:
            # A function's lines come after its last case: blame the first
            # one with none.  Its cases are only safe in their own process.
            stopped = next((n for n, _, _ in functions
                            if n not in gnu and '*' not in skips.get(n, {})), None)
            if stopped is None:
                sys.exit(f'row {number}: GNU does not finish')
            skips.setdefault(stopped, {})['*'] = 'ends the row process in GNU'
            continue
        bad = 0
        for name, _, _ in functions:
            if '*' in skips.get(name, {}):
                continue
            expected, actual = gnu.get(name, {}), mine.get(name)
            if actual is None:
                if not mine_complete:
                    # The row died or ran out of time inside this function.
                    skips.setdefault(name, {})['*'] = 'ends or hangs the row process'
                    bad += 1
                    break
                actual = {}
            for case, value in expected.items():
                if actual.get(case) != value:
                    skips.setdefault(name, {})[case] = 'in-row'
                    bad += 1
        print(f'row {number:02d}: attempt {attempt} mismatches={bad} '
              f'complete={mine_complete} {elapsed:.0f}s', flush=True)
        if not bad and mine_complete:
            path.with_suffix('.gnu').write_bytes(body.encode('utf-8', 'surrogateescape'))
            return elapsed
    sys.exit(f'row {number}: does not settle')


def write_rows(args):
    functions = [f for f in function_list()
                 if f[0] not in NOT_IN_ROWS and not MACHINE_DEPENDENT.fullmatch(f[0])]
    gnu = load(args.out / 'gnu.json')
    noise = json.loads((args.out / 'noise.json').read_text())
    skips = {}
    for name, case, _, kind, _, _ in differences(args):
        if case < 0:
            skips.setdefault(name, {})['*'] = 'ends or hangs its process'
        else:
            skips.setdefault(name, {})[case] = kind
    for name, cases in noise.items():
        for case in cases:
            skips.setdefault(name, {})[case] = 'varies in GNU'
    # A case that costs GNU its process would cost the row too.
    for name, cases in gnu.items():
        for case, (_, value) in cases.items():
            if value is None or value == 'HANG' or value.startswith('CRASH'):
                skips.setdefault(name, {})[case] = 'GNU fails'
    for old in (ROOT / 'test').glob('par-robust-*'):
        old.unlink()
    size = (len(functions) + ROWS - 1) // ROWS
    chunks = [functions[i:i + size] for i in range(0, len(functions), size)]
    with concurrent.futures.ThreadPoolExecutor(args.jobs) as pool:
        times = list(pool.map(lambda c: one_row(args, c[0] + 1, c[1], skips),
                              enumerate(chunks)))
    print(f'rows={len(chunks)} slowest={max(times):.0f}s')


def main():
    p = argparse.ArgumentParser()
    p.add_argument('mode', choices=['gnu', 'run', 'report', 'rows'])
    p.add_argument('--out', required=True, type=Path)
    p.add_argument('--binary', type=Path, default=ROOT / 'target' / 'nelisp')
    p.add_argument('--dump', type=Path, default=ROOT / 'build' / 'nemacs-runtime.dump')
    p.add_argument('--only', nargs='*', default=[])
    p.add_argument('--jobs', type=int, default=os.cpu_count())
    args = p.parse_args()
    args.out.mkdir(parents=True, exist_ok=True)
    args.out = args.out.resolve()
    args.binary, args.dump = args.binary.resolve(), args.dump.resolve()
    args.tmp = str(args.out)
    if args.mode == 'report':
        return report(args)
    if args.mode == 'rows':
        return write_rows(args)
    functions = function_list()
    if args.only:
        functions = [f for f in functions if f[0] in set(args.only)]
    if args.mode == 'gnu':
        first = run_all('gnu', args, functions, args.out / 'gnu.json')
        second = run_all('gnu', args, functions, args.out / 'gnu2.json')
        noise = {}
        for name, cases in first.items():
            varying = [c for c, v in cases.items() if second[name].get(c) != v]
            if varying:
                noise[name] = sorted(varying)
        (args.out / 'noise.json').write_text(json.dumps(noise))
        print(f'functions={len(functions)} cases={sum(map(len, first.values()))} '
              f'noisy={sum(map(len, noise.values()))} in {len(noise)}')
    elif args.mode == 'run':
        out = args.out / 'nelisp.json'
        if args.only and out.exists():
            done = json.loads(out.read_text())
            done.update(json.loads(json.dumps(run_all('nelisp', args, functions, out))))
            out.write_text(json.dumps(done, ensure_ascii=False))
        else:
            run_all('nelisp', args, functions, out)
        report(args)


if __name__ == '__main__':
    sys.exit(main())
