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
missed.  Callers that are themselves new have no known tier and are skipped, as
are callers outside the scanned files.  Overloaded names defined twice use the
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


def main():
    if len(sys.argv) != 2:
        print('usage: tier-precheck.py BASE_REF', file=sys.stderr)
        return 2
    base = sys.argv[1]
    if git('rev-parse', '--verify', '-q', base + '^{commit}').returncode:
        print(f'tier-precheck: unknown base {base}', file=sys.stderr)
        return 2
    files = sorted({str(p.relative_to(ROOT)) for g in GLOBS for p in ROOT.glob(g)})
    pinned = {l.strip() for l in (ROOT / 'tools/ai/compall-baked-pin.txt').read_text().splitlines()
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
    for s in suspects:
        print('\t'.join(s))
    if suspects:
        print(f'tier-precheck: FAIL {len(suspects)} suspect(s): new/changed callee without a bytecode cell or pin '
              'called from a native/bytecode/pinned caller (add a pin or fixture cell, or list it in tier-allow.txt with a reason)',
              file=sys.stderr)
        return 1
    print(f'tier-precheck: PASS callees checked={len(callees)} base={base}')
    return 0


sys.exit(main())
