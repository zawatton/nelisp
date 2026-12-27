#!/usr/bin/env python3
"""tier-precheck.py BASE: static, build-free check for new slow-tier callees.

Why: tier-check.sh judges each function's own tier.  On 2026-12-21 safe-length
stayed `subr` but called two NEW helpers that ran in the FX tier; only the Ir
rows caught it, after a 45-minute build.  This check runs in about a second.

Reports every defun ADDED or CHANGED since BASE (a git ref; the working tree
is compared, so uncommitted edits count) in scripts/nelisp-stdlib-prelude.el,
lisp/*.el and packages/*/src/*.el that
  - is called from a caller that is pinned in tools/ai/compall-baked-pin.txt or
    is `subr`/`native`/`bytecode` in BASE's tier-baseline.tsv, and
  - is itself not pinned and has no bytecode/subr cell in
    test/nelisp-prelude-bytecode-parity-fixtures.tsv.
A changed callee counts only through a NEW edge (the caller did not mention it
at BASE) and only when BASE did not already run it as subr/native/bytecode
(tier-check.sh polices demotions of those).  An allowed name (tier-allow.txt) is
skipped.  Output: callee<TAB>caller<TAB>caller-tier<TAB>file:line (callee's
definition).  Exit 1 if any suspect, else 0.

Limits (text search, not a call graph): top-level forms are found by a column-0
"(defun|defsubst|cl-defun|cl-defsubst"; strings and comments are blanked, then
callers are matched by whole-symbol tokens, so a quoted symbol or a funcall
target counts as a call, and calls built dynamically or through macros are
missed, as are callers outside the scanned files.  For ADDED functions a second
pass follows new callers transitively and also reads defuns inside (when ...)
and wrappers installed by top-level forms.  Overloaded names defined twice use the
last definition.
"""
import re
import subprocess
import sys
from pathlib import Path

ROOT = Path(subprocess.check_output(['git', 'rev-parse', '--show-toplevel'], text=True).strip())
GLOBS = ['scripts/nelisp-stdlib-prelude.el', 'lisp/*.el', 'packages/*/src/*.el']
DEF = re.compile(r'^\((?:cl-)?(?:defun|defsubst)\s+(\S+)', re.M)
SKIP = re.compile(r'"(?:\\.|[^"\\])*"|;[^\n]*|\?\\?.')
TOKEN = re.compile(r"[^\s()'`,\[\]\"]+")
FAST = {'subr', 'native', 'bytecode'}


def git(*args):
    return subprocess.run(['git', *args], cwd=ROOT, text=True, capture_output=True, check=False)


def defuns(text):
    """name -> (line, set of body tokens, normalized body) for column-0 defuns."""
    out = {}
    starts = [m for m in DEF.finditer(text)]
    tops = [m.start() for m in re.finditer(r'^\(', text, re.M)] + [len(text)]
    for m in starts:
        end = next(p for p in tops if p > m.start())
        body = SKIP.sub(' ', text[m.start():end])
        toks = set(TOKEN.findall(body))
        toks.discard(m.group(1))
        out[m.group(1)] = (text.count('\n', 0, m.start()) + 1, toks, ' '.join(body.split()))
    return out


def blank(text):
    """TEXT with strings, comments and character literals blanked, same length."""
    return SKIP.sub(lambda m: re.sub(r'[^\n]', ' ', m.group(0)), text)


def inner_regions(text):
    """(name, tokens) of indented defuns, and (None, tokens) of the rest of
    every column-0 form that is not itself a defun (defalias, when ...)."""
    text = blank(text)
    tops = [m.start() for m in re.finditer(r'^\(', text, re.M)] + [len(text)]
    for a, b in zip(tops, tops[1:]):
        form = text[a:b]
        if DEF.match(form) or re.match(r'\((defvar|defconst|defcustom|defmacro|provide|require|declare)', form):
            continue
        rest = form
        for m in re.finditer(r'\((?:cl-)?defun\s+(\S+)', form):
            depth, i = 0, m.start()
            while i < len(form):
                depth += (form[i] == '(') - (form[i] == ')')
                i += 1
                if depth == 0:
                    break
            yield m.group(1), set(TOKEN.findall(form[m.start():i])) - {m.group(1)}
            rest = rest[:m.start()] + ' ' * (i - m.start()) + rest[i:]
        yield None, set(TOKEN.findall(rest))


def hot_new_callees(head, where, callees, pinned, tiers, allow, cells, known):
    """Added functions without a pin that hot code reaches: from a pinned or
    fast caller, an installed wrapper, or another such new function."""
    added = {n for n, k in callees.items() if k == 'added'}
    if not added:
        return []
    refs = {}  # caller -> added names it mentions
    seeds = {}  # added name -> (caller, tier)
    for f, d in head.items():
        for caller, (_, toks, _) in d.items():
            hit = toks & added
            if hit:
                refs.setdefault(caller, set()).update(hit)
        for caller, toks in inner_regions((ROOT / f).read_text(errors='replace')):
            hit = toks & added
            if caller is not None and hit:
                refs.setdefault(caller, set()).update(hit)
            elif hit:
                for n in hit:
                    seeds.setdefault(n, ('(top-level form)', f))
    for caller, names in refs.items():
        if caller in pinned or tiers.get(caller) in FAST:
            for n in names:
                seeds.setdefault(n, (caller, 'pinned' if caller in pinned else tiers[caller]))
    todo, reached = list(seeds), dict(seeds)
    while todo:
        n = todo.pop()
        for m in refs.get(n, ()):
            if m not in reached:
                reached[m] = (n, 'new')
                todo.append(m)
    out = []
    for n in sorted(reached):
        if n in pinned or n in allow or n in known or cells.get(n) in ('bytecode', 'subr'):
            continue
        caller, tier = reached[n]
        out.append((n, caller, tier, '%s:%d' % where[n]))
    return out


def evidence_bounds():
    """The startup evidence bound lives in two files; both must agree.
    2026-12-24: only one was raised, and a start without the dump could not
    load native code."""
    found = {}
    for path in ('lisp/nelisp-native-rooted-startup-evidence.el',
                 'templates/nelisp-native-rooted-abi-proof.el.in'):
        with open(path, encoding='utf-8') as handle:
            found[path] = re.findall(r'\(unless \(and \(<= nodes (\d+)\)', handle.read())
    values = {v for vs in found.values() for v in vs}
    if len(values) == 1 and all(found.values()):
        return True
    print(f'tier-precheck: FAIL root evidence node bounds differ: {found}', file=sys.stderr)
    return False


def baked_pins():
    """Baked pins must be functions of the dump; GUI package files load later.
    2026-12-24: three GUI pins stopped a formal build after ten minutes."""
    pins = {line.split()[0] for line in open('tools/ai/compall-baked-pin.txt', encoding='utf-8')
            if line.strip() and not line.startswith('#')}
    gui, other = set(), set()
    for path in Path('packages').glob('*/src/*.el'):
        names = set(re.findall(r'\(def(?:un|subst|alias) \'?([^\s()]+)', path.read_text(encoding='utf-8', errors='replace')))
        (gui if path.parts[1].startswith('nelisp-gui') else other).update(names)
    bad = sorted(pins & gui - other)
    if bad:
        print(f'tier-precheck: FAIL baked pins defined only in a GUI package: {" ".join(bad)}', file=sys.stderr)
    return not bad


def deleted(base, tiers, allow):
    """Every function deleted since BASE is declared in tier-allow.txt.

    tier-check.sh reports such a name only after the 13 minute build.
    2026-12-24: two definitions inside (unless (fboundp ...)) were missed.
    """
    d = git('diff', '-U0', base, '--', *GLOBS).stdout
    gone = set()
    in_scripts = False
    for l in d.splitlines():
        if l.startswith('--- '):
            in_scripts = l.startswith('--- a/scripts/')
        m = re.match(r"-\s*\((?:cl-)?(?:defun|defsubst) ([^\s()]+)", l)
        if m and (in_scripts or m.group(1) in tiers):
            gone.add(m.group(1))
    if gone:
        text = '\n'.join(p.read_text(errors='replace') for g in GLOBS for p in ROOT.glob(g))
        gone = {n for n in gone if n not in allow and not re.search(
            r"\((?:(?:cl-)?(?:defun|defsubst|defmacro) |defalias '|fset ')" + re.escape(n) + r'(?![^\s()])', text)}
    for n in sorted(gone):
        print(f'{n}\tdeleted since {base}: declare it in tier-allow.txt (and compall-retired-rows.txt if it has a native row)')
    return not gone


def main():
    if len(sys.argv) != 2:
        print('usage: tier-precheck.py BASE_REF', file=sys.stderr)
        return 2
    base = sys.argv[1]
    if git('rev-parse', '--verify', '-q', base + '^{commit}').returncode:
        print(f'tier-precheck: unknown base {base}', file=sys.stderr)
        return 2
    files = sorted({str(p.relative_to(ROOT)) for g in GLOBS for p in ROOT.glob(g)})
    # Both harvests: compall2-pin.txt (boot image) and compall-baked-pin.txt.
    pinned = {l.strip() for name in ('compall-baked-pin.txt', 'compall2-pin.txt')
              for l in (ROOT / 'tools/ai' / name).read_text().splitlines()
              if l.strip() and not l.startswith('#')}
    cells = {}
    for l in (ROOT / 'test/nelisp-prelude-bytecode-parity-fixtures.tsv').read_text().splitlines():
        f = l.split('\t')
        if len(f) >= 6 and not l.startswith('#'):
            cells[f[0]] = f[5]
    tbase = git('show', f'{base}:tools/ai/selfgate/tier-baseline.tsv')
    tiers = {}
    for l in (tbase.stdout if tbase.returncode == 0 else
              (ROOT / 'tools/ai/selfgate/tier-baseline.tsv').read_text()).splitlines():
        f = l.split('\t')
        if len(f) == 3 and not l.startswith('#'):
            tiers[f[0]] = f[1]
    # The image byte-compiles these names, whatever engine the fixture shows.
    dump = ROOT / 'tools/ai/dump-bytecode-functions.txt'
    if dump.exists():
        for l in dump.read_text(encoding='utf-8').splitlines():
            if l.strip() and not l.startswith('#'):
                cells.setdefault(l.split()[0], 'bytecode')
    allow = set()
    ap = ROOT / 'tools/ai/selfgate/tier-allow.txt'
    for l in ap.read_text().splitlines():
        if l and not l.startswith('#'):
            allow.add(l.split('\t')[0])
    # Names defined anywhere in the scanned files at BASE.
    gg = git('grep', '-h', '-E', r'^\((cl-)?(defun|defsubst) ', base, '--', *GLOBS)
    base_names = {m.group(1) for m in DEF.finditer(gg.stdout)}
    changed_files = set(git('diff', '--name-only', base, '--', *GLOBS).stdout.split())
    head = {}
    where = {}
    for f in files:
        d = defuns((ROOT / f).read_text(errors='replace'))
        head[f] = d
        for n, v in d.items():
            where[n] = (f, v[0])
    basedef = {}
    for f in changed_files:
        r = git('show', f'{base}:{f}')
        basedef[f] = defuns(r.stdout) if r.returncode == 0 else {}
    callees = {}  # name -> 'added' | 'changed'
    for f in changed_files & set(head):
        for n, v in head[f].items():
            if n not in base_names:
                callees[n] = 'added'
            elif f in basedef and (n not in basedef[f] or basedef[f][n][2] != v[2]):
                callees.setdefault(n, 'changed')
    suspects = []
    for callee, kind in sorted(callees.items()):
        if callee in pinned or callee in allow or cells.get(callee) in ('bytecode', 'subr'):
            continue
        if kind == 'changed' and tiers.get(callee) in FAST:
            continue
        seen = set()
        for f, d in head.items():
            for caller, (_, toks, _) in d.items():
                if caller == callee or callee not in toks or caller in seen:
                    continue
                tier = 'pinned' if caller in pinned else tiers.get(caller)
                if tier != 'pinned' and tier not in FAST:
                    continue
                # A package-file callee compiles to package bytecode, the normal
                # tier there; it matters only under a native or pinned caller.
                if where.get(callee, ('',))[0].startswith('packages/') and tier == 'bytecode':
                    continue
                bf = basedef.get(f)
                if kind == 'changed' and bf is not None and caller in bf:
                    # Not a new edge when BASE's caller already mentioned it.
                    old = [t for t in [re.search(r'(?<![^\s()\'`,])' + re.escape(callee) + r'(?![^\s()\'`,])', bf[caller][2])] if t]
                    if old:
                        continue
                if kind == 'changed' and bf is None:
                    continue
                seen.add(caller)
                cf, cl = where[callee]
                suspects.append((callee, caller, tier, f'{cf}:{cl}'))
    # Second pass: a NEW function reached only through other new functions, a
    # function defined inside (when ...) or an anonymous wrapper has no known
    # caller tier.  2026-12-23: the whole short edit path (short-insert-do,
    # short-delete-text ...) ran in the FX interpreter and nothing said so.
    suspects += hot_new_callees(head, where, callees, pinned, tiers, allow, cells,
                                {x[0] for x in suspects})
    for s in suspects:
        print('\t'.join(s))
    if suspects:
        print(f'tier-precheck: FAIL {len(suspects)} suspect(s): new/changed callee without a bytecode cell or pin '
              'called from a native/bytecode/pinned caller (add a pin or fixture cell, or list it in tier-allow.txt with a reason)',
              file=sys.stderr)
        return 1
    if not evidence_bounds() or not baked_pins() or not deleted(base, tiers, allow):
        return 1
    print(f'tier-precheck: PASS callees checked={len(callees)} base={base}')
    return 0


sys.exit(main())
