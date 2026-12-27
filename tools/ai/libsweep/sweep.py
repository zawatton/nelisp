#!/usr/bin/env python3
"""Load every GNU Lisp library in a fresh process on GNU and on NeLisp.

  python3 tools/ai/libsweep/sweep.py --out DIR [--jobs 4] [--lib REL ...]

leim/, play/ and obsolete/ are swept only with --area.

DIR gets gnu/REL.out, nl/REL.out (raw transcripts), results.json and
failures.tsv.  GNU transcripts are kept and reused across runs.
"""
import argparse, concurrent.futures, json, os, re, shutil, subprocess, tempfile, time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[3]
HERE = Path(__file__).resolve().parent
LISP = ROOT / 'vendor' / 'emacs-lisp'


def lisp_string(text):
    return '"' + text.replace('\\', '\\\\').replace('"', '\\"') + '"'


def run_one(side, rel, how, names, args):
    out = args.out / side / (rel + '.out')
    if side == 'gnu' and out.exists():
        return out.read_text(errors='replace')
    out.parent.mkdir(parents=True, exist_ok=True)
    lib = Path(rel).stem
    if rel.startswith(('term/', 'leim/quail/', 'leim/ja-dic/')):
        # These directories are not on load-path: GNU loads "term/NAME",
        # "quail/NAME".
        lib, how = str(Path(rel).with_suffix('')).removeprefix('leim/'), 'load'
    with tempfile.TemporaryDirectory() as tmp:
        namefile = Path(tmp) / 'names'
        namefile.write_text('(' + ' '.join(lisp_string(n) for n in names) + ')')
        env = dict(os.environ, LC_ALL='C.UTF-8', LANG='C.UTF-8', TZ='UTC', HOME=tmp, TMPDIR=tmp,
                   LS_LIB=lib, LS_HOW=how, LS_NAMES=str(namefile),
                   NELISP_HOME=str(ROOT), NELISP_GNU_LISP=str(LISP),
                   LS_EXTRA=str(args.extra or ''), LS_SOURCE=str(LISP / rel))
        load = f'(load {lisp_string(str(HERE / ('compile-probe.el' if args.compile else 'probe.el')))} nil t t)'
        if side == 'gnu':
            # GNU buffers stdout; unbuffered, stderr messages cannot split a line.
            cmd = ['stdbuf', '-o0', 'emacs', '-Q', '--batch', '--eval', load]
        else:
            form = '(progn (nemacs-runtime-dump-reinit) %s %s (kill-emacs 0))' % (
                ' '.join(f'(load {lisp_string(s)} nil t t)' for s in args.load_source), load)
            cmd = [str(args.binary), '--cold-load-from', str(args.dump), '--eval', form]
        start = time.monotonic()
        try:
            proc = subprocess.run(cmd, cwd=tmp, env=env, stdin=subprocess.DEVNULL,
                                  stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                                  timeout=args.timeout)
            text, status = proc.stdout, str(proc.returncode)
        except subprocess.TimeoutExpired as exc:
            text, status = exc.stdout or b'', 'timeout'
        text = text.decode('utf-8', 'replace')[:2_000_000]
        for path, tag in ((tmp, '<tmp>'), (str(LISP), '<lisp>'),
                          ('/usr/local/share/emacs/31.1/lisp', '<lisp>')):
            text = text.replace(path, tag)
        if side != 'gnu':
            # Errors that name the running program (term/*-win.el).
            text = text.replace(f'"{args.binary.name}: ', '"emacs: ')
        text += f'\n@@EXIT {status} {time.monotonic() - start:.2f}\n'
    out.write_text(text)
    return text


def parse(text):
    r = {'load': None, 'messages': [], 'names': {}, 'cmds': {}, 'facts': {}, 'exit': None, 'done': False}
    state = 'pre'
    for line in text.split('\n'):
        if line == '@@BEGIN':
            state = 'load'
        elif line.startswith('@@LOADED '):
            r['load'], state = line[9:], 'post'
        elif line.startswith('@@EXIT '):
            r['exit'] = line.split()[1]
        elif line == '@@END':
            r['done'], state = True, 'done'
        elif state == 'load' and line:
            r['messages'].append(line)
        elif line.startswith('@@X '):
            key, _, val = line[4:].partition('\t')
            r['facts'][key] = val
        elif line.startswith('@@N '):
            key, val = line[4:].rsplit(' ', 1)
            r['names'][key] = val
        elif line.startswith('@@C '):
            key, val = line[4:].split(' ', 1)
            what, value = val.split('=', 1)
            r['cmds'].setdefault(key, {})[what] = value
    return r


def same_spec(gnu, nl):
    """GNU's preloaded commands are byte-compiled, so a computed spec reads
    (interactive (byte-code ...)) there while the runtime, which defines the
    same command from source, keeps the source expression.  Only that pair is
    treated as equal: a string or nil spec has no such excuse."""
    if gnu == nl:
        return True
    return bool(gnu and nl and gnu.startswith('(interactive (byte-code ')
                and nl.startswith(('(interactive (', '(interactive `'))
                and not nl.startswith(('(interactive "', '(interactive nil')))


def compare(gnu, nl, compiled=False):
    """List of (kind, detail) differences; empty means the library agrees."""
    diffs = []
    if nl['exit'] == 'timeout':
        return [('timeout', nl['messages'][-1] if nl['messages'] else '')]
    if not nl['done']:
        # A library that ends the process itself (mail/blessmail) does so on both.
        if not gnu['done'] and gnu['exit'] == nl['exit']:
            return []
        tail = nl['messages'][-3:]
        return [('crash', f"exit={nl['exit']} " + ' | '.join(tail))]
    if compiled:
        # Compiler warnings differ in wording; what was built is compared.
        gnu = dict(gnu, messages=[])
        nl = dict(nl, messages=[])
    if gnu['load'] != nl['load']:
        diffs.append(('load', f"gnu={gnu['load']} nl={nl['load']}"))
    if gnu['messages'] != nl['messages']:
        diffs.append(('messages', f"gnu={gnu['messages'][:4]} nl={nl['messages'][:4]}"))
    for key, want in gnu['names'].items():
        got = nl['names'].get(key)
        if got != want:
            diffs.append(('unbound' if want == 'bound' else 'extra', key))
    for key, want in gnu['cmds'].items():
        if nl['names'].get(key) != 'bound':
            continue
        got = nl['cmds'].get(key)
        if got is None:
            diffs.append(('not-command', key))
            continue
        for what in ('iform', 'arity', 'error'):
            same = same_spec(want.get(what), got.get(what)) if what == 'iform' else want.get(what) == got.get(what)
            if not same:
                diffs.append((what, f'{key} gnu={want.get(what)} nl={got.get(what)}'))
    for key in sorted(set(gnu['facts']) | set(nl['facts'])):
        if gnu['facts'].get(key) != nl['facts'].get(key):
            diffs.append(('fact', f"{key} gnu={gnu['facts'].get(key)} nl={nl['facts'].get(key)}"))
    for key in nl['cmds']:
        if key not in gnu['cmds'] and gnu['names'].get(key) == 'bound':
            diffs.append(('extra-command', key))
    return diffs


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('--out', required=True, type=Path)
    p.add_argument('--binary', type=Path, default=ROOT / 'target' / 'nelisp')
    p.add_argument('--dump', type=Path, default=ROOT / 'build' / 'nemacs-runtime.dump')
    p.add_argument('--jobs', type=int, default=4)
    p.add_argument('--timeout', type=float, default=60)
    p.add_argument('--lib', action='append', help='library path below vendor/emacs-lisp')
    p.add_argument('--area', choices=('leim', 'play', 'obsolete'),
                   help='sweep this directory instead of the main set')
    p.add_argument('--extra', type=Path,
                   help='Lisp run after the names; its "@@X key<TAB>value" lines are compared')
    p.add_argument('--compile', action='store_true',
                   help='byte-compile each library, load the result and compare that')
    p.add_argument('--load-source', action='append', default=[],
                   help='Lisp file the runtime loads first (to try a fix without a build)')
    args = p.parse_args()
    args.out = args.out.resolve()
    args.binary, args.dump = args.binary.resolve(), args.dump.resolve()
    args.load_source = [str(Path(s).resolve()) for s in args.load_source]
    args.extra = args.extra.resolve() if args.extra else None
    args.out.mkdir(parents=True, exist_ok=True)
    namesfile = args.out / 'names.tsv'
    if not namesfile.exists():
        subprocess.run(['emacs', '-Q', '--batch', '-l', str(HERE / 'names.el'), str(LISP), str(namesfile)], check=True)
    libs = []
    for line in namesfile.read_text().splitlines():
        rel, how, *names = line.split('\t')
        top = rel.split('/')[0]
        if args.lib:
            wanted = rel in args.lib
        elif args.area:
            wanted = top == args.area
        else:
            wanted = top not in ('leim', 'play', 'obsolete')
        if wanted:
            libs.append((rel, how, names))

    def one(item):
        rel, how, names = item
        gnu = parse(run_one('gnu', rel, how, names, args))
        nl = parse(run_one('nl', rel, how, names, args))
        return rel, compare(gnu, nl, args.compile)

    with concurrent.futures.ThreadPoolExecutor(args.jobs) as pool:
        results = dict(pool.map(one, libs))
    (args.out / 'results.json').write_text(json.dumps(results, indent=1) + '\n')
    failed = {k: v for k, v in results.items() if v}
    with (args.out / 'failures.tsv').open('w') as f:
        f.write('library\tkinds\tfirst difference\n')
        for rel, diffs in sorted(failed.items()):
            kinds = {}
            for kind, _ in diffs:
                kinds[kind] = kinds.get(kind, 0) + 1
            first = diffs[0][1].replace('\t', ' ')[:200]
            f.write(f"{rel}\t{','.join(f'{k}:{n}' for k, n in kinds.items())}\t{diffs[0][0]}: {first}\n")
    print(f'LIBRARIES={len(results)} AGREE={len(results) - len(failed)} DIFFER={len(failed)}')


if __name__ == '__main__':
    main()
