#!/usr/bin/env python3
"""check-merges.py BASE [HEAD]: definitions that a merge lost, and conflict markers.

Why: 2026-12-26, a merge into r188 dropped a block of the prelude (sxhash, length=, length<, ...) which BOTH parents
had, and two merges were committed with conflict markers.  For every merge in BASE..HEAD, a name defined in the same
file in both parents must still be defined in the merge, unless HEAD defines it again; exit 1 with the names if not."""
import re, subprocess, sys
base = sys.argv[1]; head = sys.argv[2] if len(sys.argv) > 2 else 'HEAD'
def git(*a):
    return subprocess.run(['git', *a], capture_output=True, text=True, errors='replace').stdout
DEF = re.compile(r"^\s*\((?:cl-)?(?:defun|defmacro|defsubst|defvar|defconst|defalias|defcustom|ert-deftest)\s+'?([^\s()]+)", re.M)
def defs(rev, f): return set(DEF.findall(git('show', f'{rev}:{f}')))
bad = 0; merges = git('rev-list', '--merges', '--first-parent', f'{base}..{head}').split()
for m in merges:
    p1, p2 = git('rev-parse', f'{m}^1', f'{m}^2').split()
    files = [f for f in git('diff', '--name-only', p1, m).split('\n') if f.endswith('.el')]
    for f in files:
        lost = (defs(p1, f) & defs(p2, f)) - defs(m, f)
        if lost: lost -= defs(head, f)
        if lost:
            lost = {n for n in lost if not git('grep', '-lE', r"\((cl-)?def[a-z-]+ +'?" + re.escape(n) + r'([ )]|$)', head, '--', '*.el')}
        for n in sorted(lost):
            bad += 1; print(f'LOST {n}  {f}  in merge {m[:9]}')
marks = git('grep', '-lE', r'^(<<<<<<< |>>>>>>> )', head, '--', '*.el', '*.txt', '*.py', '*.sh', '*.md', '*.org', '*.mk', 'Makefile').split()
for f in marks: bad += 1; print('CONFLICT-MARKER', f)
print(f'check-merges: {len(merges)} merges, {bad} findings'); sys.exit(1 if bad else 0)
