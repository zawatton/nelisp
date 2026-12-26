#!/usr/bin/env python3
"""Instructions per operation, by function name, for one Lisp form.

  python3 tools/ai/native-profile.py '(string-pad "a" 5)' [-n 1000] [--setup FORM]

Runs the form N times in the built runtime (in a byte-compiled loop) under
valgrind --tool=callgrind, or perf when valgrind is missing, then subtracts a
second run that is the same except that its loop is empty.  Kinds:
  fxir      baked Lisp function (nc_ID / nc_d_ID), shown with its Lisp name
  builtin   a builtin's arm (nl_apply_builtin_leaf_K_w, named through $EMACS
            and the build script) or a bf_* function
  bytecode  wf_bytecode_* and wf_vmproto_* (the byte-code engines)
  unit      other native Lisp unit of the image, with its source file
  other     runtime-generated code, shared libraries, code without a source
Names come from the binary's symbol table and the sources; the binary is not
changed.  Two runs differ by a few thousand instructions of their own, so
rows below that divided by N are noise.  Counts are local evidence only.
"""
import argparse
import bisect
import collections
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[2]


class Failed(Exception):
    pass


def symbols(binary):
    out = subprocess.run(['nm', '-n', str(binary)], capture_output=True, text=True).stdout
    table = [(int(m[1], 16), m[2]) for m in
             re.finditer(r'^([0-9a-f]+) [TtWw] (\S+)$', out, re.M)]
    if len(table) < 2:
        raise Failed(f'{binary}: no function symbols (stripped binary?); nothing can be named')
    return [a for a, _ in table], [n for _, n in table]


def unit_sources(root):
    """Native symbol -> source file that holds its (defun ...)."""
    found = {}
    pattern = re.compile(r'\(defun\s+((?:nl|nelisp|wf|bf|m5|nc)_[^\s()]+)')
    for directory in ('lisp', 'scripts'):
        for path in sorted((root / directory).glob('*.el')):
            text = path.read_text(errors='replace')
            for match in pattern.finditer(text):
                found.setdefault(match[1], f'{directory}/{path.name}')
    return found


def arm_names(root):
    """Static symbol id -> builtin name; the id is the K of a builtin leaf."""
    emacs = shutil.which(os.environ.get('EMACS') or 'emacs')
    if not emacs or not (root / 'scripts' / 'nelisp-standalone-build.el').exists():
        return {}
    done = subprocess.run(
        [emacs, '--batch', '-Q', '-L', 'lisp', '-L', 'src', '-L', 'scripts', '-l', 'nelisp-standalone-build',
         '--eval', '(dolist (n nelisp-standalone--reader-builtins) (let ((k (nelisp-standalone--sid n)))'
         ' (when k (princ (format "%d %s\\n" k n)))))'],
        cwd=root, capture_output=True, text=True, stdin=subprocess.DEVNULL)
    return {int(a): b for a, b in re.findall(r'^(\d+) (\S+)$', done.stdout, re.M)}


def builtin_names(root):
    """bf_ symbol -> builtin name, only where exactly one dispatch arm calls it."""
    path = root / 'scripts' / 'nelisp-standalone-build.el'
    if not path.exists():
        return {}
    claims = collections.defaultdict(set)
    arms = re.split(r'\(\(:lit "', path.read_text(errors='replace'))[1:]
    helper = re.compile(r'bf_(wrong|args|signal|arg_|error|arith)')
    for arm in arms:
        name = arm.split('"', 1)[0]
        body = arm[:600].split('\n    (', 1)[0]
        for symbol in re.findall(r'\((bf_[A-Za-z0-9_]+)', body):
            if not helper.match(symbol):
                claims[symbol].add(name)
                break
    return {s: next(iter(n)) for s, n in claims.items() if len(n) == 1}


class Namer:
    def __init__(self, binary, root, rows):
        self.binary = str(binary)
        self.addresses, self.names = symbols(binary)
        self.units = unit_sources(root)
        self.builtins = builtin_names(root)
        self.arms = arm_names(root)
        self.rows = rows

    def __call__(self, obj, address, fn):
        """(kind, label) of the code at ADDRESS in object OBJ."""
        if obj is not None and obj != self.binary:
            if obj == '???':
                return 'other', 'runtime-generated code'
            return 'other', f'[{Path(obj).name}]'
        index = bisect.bisect_right(self.addresses, address) - 1
        if index < 0 or address > self.addresses[-1] + 0x100000:
            return 'other', 'runtime-generated code'
        symbol = self.names[index]
        row = re.fullmatch(r'nc_(d_)?(\d+)', symbol)
        if row:
            name = self.rows.get(int(row[2]), '?')
            return 'fxir', f"{name} ({symbol}{', guarded direct entry' if row[1] else ''})"
        if symbol.startswith(('wf_bytecode_', 'wf_vmproto_')):
            return 'bytecode', symbol
        leaf = re.fullmatch(r'nl_apply_builtin_(?:frame_)?leaf_(\d+)_w', symbol)
        if leaf:
            name = self.arms.get(int(leaf[1]))
            return 'builtin', f'{symbol} ({name})' if name else symbol
        if symbol.startswith('bf_'):
            name = self.builtins.get(symbol)
            return 'builtin', f'{symbol} ({name})' if name else symbol
        if re.match(r'(nl|nelisp|wf|m5|nc)_', symbol):
            source = self.units.get(symbol.split('__')[0])
            return 'unit', f'{symbol} [{source}]' if source else symbol
        return 'other', symbol


def read_callgrind(path, binary):
    """{(object, address): self Ir}; needs --dump-instr=yes and no compression."""
    costs = collections.Counter()
    obj = None
    call = False
    ir = None
    total = None
    with open(path, errors='replace') as stream:
        for line in stream:
            if line.startswith('ob='):
                obj = line[3:].strip()
                if os.path.realpath(obj) == os.path.realpath(binary):
                    obj = str(binary)
            elif line.startswith('positions:'):
                columns = len(line.split()) - 1
            elif line.startswith('events:'):
                ir = columns + line.split()[1:].index('Ir')
            elif line.startswith('summary:'):
                total = int(line.split()[1])
            elif line.startswith('calls='):
                call = True
            elif line.startswith('0x'):
                if not call:
                    fields = line.split()
                    if len(fields) > ir:
                        costs[obj, int(fields[0], 16)] += int(fields[ir])
                call = False
    if total is None or sum(costs.values()) != total:
        raise Failed(f'{path}: incomplete callgrind profile')
    return costs


def read_perf(data, binary, period):
    out = subprocess.run(['perf', 'script', '-i', str(data), '-F', 'ip,dso'],
                         capture_output=True, text=True, check=True).stdout
    costs = collections.Counter()
    for match in re.finditer(r'^\s*([0-9a-f]+)\s+\((.*)\)\s*$', out, re.M):
        obj = match[2]
        if obj.startswith('[') or obj.startswith('/tmp/perf-') or obj.startswith('//anon'):
            obj = '???'
        elif os.path.realpath(obj) == os.path.realpath(binary):
            obj = str(binary)
        costs[obj, int(match[1], 16)] += period
    if not costs:
        raise Failed('perf recorded no samples; raise -n')
    return costs


def program(form, setup, count, warm, which, rows_file):
    # No optimizer: it would fold (abs -3) or (string-pad "a" 5) away.
    loop = '(byte-compile (lambda (n) (let ((i 0)) (while (< i n) (setq native-profile--sink {}) (setq i (1+ i))))))'
    rows = '"' + str(rows_file).replace('\\', '\\\\').replace('"', '\\"') + '"'
    return f'''(progn (nemacs-runtime-dump-reinit) {setup}
  (require 'bytecomp)
  (defvar native-profile--sink nil)
  (let ((byte-optimize nil))
    (defalias 'native-profile--body {loop.format(form)})
    (defalias 'native-profile--none {loop.format('nil')}))
  (native-profile--body {warm}) (native-profile--none {warm})
  (native-profile--{which} {count})
  (write-region (mapconcat (lambda (row) (format "%s %s\\n" (nth 1 row) (car row)))
                           (and (boundp 'nelisp-nc--table) nelisp-nc--table) "")
                nil {rows} nil 'silent)
  (princ "NATIVE-PROFILE-END\\n") (kill-emacs 0))'''


def run(tool, binary, dump, root, work, text, tag, period):
    env = dict(os.environ, LC_ALL='C.UTF-8', TZ='UTC', HOME=str(work), NELISP_HOME=str(root))
    command = [str(binary), '--cold-load-from', str(dump), '--eval', text]
    out = work / f'{tag}.data'
    if tool == 'callgrind':
        command = ['valgrind', '--tool=callgrind', '--dump-instr=yes', '--compress-pos=no',
                   '--compress-strings=no', f'--callgrind-out-file={out}', *command]
    else:
        command = ['perf', 'record', '-e', 'instructions:u', '-c', str(period),
                   '-o', str(out), '--', *command]
    done = subprocess.run(command, cwd=work, env=env, stdin=subprocess.DEVNULL,
                          capture_output=True, text=True, errors='replace')
    if done.returncode or 'NATIVE-PROFILE-END' not in done.stdout.splitlines():
        lines = (done.stdout + done.stderr).splitlines()
        lines = [x for x in lines if not x.startswith('==')] or lines
        raise Failed(f'the {tag} run failed (exit {done.returncode}):\n' + '\n'.join(lines[-8:]))
    return out


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument('form', help='Lisp form to measure')
    parser.add_argument('-n', type=int, default=1000, help='measured iterations (default 1000)')
    parser.add_argument('--warm', type=int, default=200, help='iterations before measuring (default 200)')
    parser.add_argument('--setup', default='', help='Lisp evaluated once before the loops')
    parser.add_argument('--binary', type=Path)
    parser.add_argument('--dump', type=Path)
    parser.add_argument('--root', type=Path, default=ROOT)
    parser.add_argument('--tool', choices=('callgrind', 'perf'))
    parser.add_argument('--top', type=int, default=25, help='rows to print; 0 = all')
    args = parser.parse_args()
    root = args.root.resolve()
    if args.n <= 0:
        parser.error('-n must be positive')
    built = [p for p in (root / 'target/nelisp-dynamic', root / 'target/nelisp') if p.exists()]
    binary = (args.binary or (built[0] if built else root / 'target/nelisp')).resolve()
    dump = (args.dump or root / 'build/nemacs-runtime.dump').resolve()
    for path, what in ((binary, 'binary'), (dump, 'dump')):
        if not path.exists():
            raise Failed(f'no {what} at {path}; build it first')
    tool = args.tool or ('callgrind' if shutil.which('valgrind') else 'perf' if shutil.which('perf') else None)
    if tool is None:
        raise Failed('neither valgrind nor perf is installed')
    symbols(binary)
    period = 10007
    with tempfile.TemporaryDirectory(prefix='native-profile.') as tmp:
        work = Path(tmp)
        costs = {}
        for which in ('body', 'none'):
            text = program(args.form, args.setup, args.n, args.warm, which, work / 'rows')
            out = run(tool, binary, dump, root, work, text, which, period)
            costs[which] = read_callgrind(out, binary) if tool == 'callgrind' else read_perf(out, binary, period)
        rows = {int(a): b for a, b in (line.split(' ', 1) for line in (work / 'rows').read_text().splitlines())}
        name = Namer(binary, root, rows)
        per_function = collections.Counter()
        for sign, which in ((1, 'body'), (-1, 'none')):
            for (obj, address), amount in costs[which].items():
                per_function[name(obj, address, None)] += sign * amount
    total = sum(per_function.values())
    kinds = collections.Counter()
    for (kind, _), amount in per_function.items():
        kinds[kind] += amount
    print(f'# {tool}, {args.n} iterations, {binary.name}: {total / args.n:.1f} instructions/op'
          + (f' (sampled every {period})' if tool == 'perf' else ''))
    print('# ' + '  '.join(f'{k}={v / args.n:.1f}' for k, v in kinds.most_common()))
    shown = [(k, v) for k, v in per_function.most_common() if abs(v) / args.n >= 0.5]
    for (kind, label), amount in shown[:args.top or None]:
        print(f'{amount / args.n:12.1f}  {kind:8}  {label}')
    if args.top and len(shown) > args.top:
        print(f'# {len(shown) - args.top} more rows; --top 0 shows all')


if __name__ == '__main__':
    try:
        main()
    except Failed as error:
        print(f'native-profile: {error}', file=sys.stderr)
        sys.exit(1)
