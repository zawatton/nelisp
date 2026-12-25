#!/usr/bin/env python3
"""Exercise restored load paths without user configuration (including a mount move)."""
import os
import json
import re
from pathlib import Path
import resource
import shutil
import subprocess
import tempfile

resource.setrlimit(resource.RLIMIT_AS, (8 * 1024**3, 8 * 1024**3))
root = Path(__file__).resolve().parents[2]
(root / '.lane-tmp').mkdir(exist_ok=True)
with tempfile.TemporaryDirectory(prefix='dump-tree-', dir=root / '.lane-tmp') as tmp:
    work = Path(tmp)
    bare = work / 'bare'
    (bare / 'target').mkdir(parents=True)
    (work / 'home').mkdir()
    shutil.copy2(root / 'target/nelisp', bare / 'target/nelisp')
    env = os.environ.copy()
    for key in ('NELISP_HOME', 'EMACSLOADPATH', 'NEMACS_HOME'):
        env.pop(key, None)
    env.update(HOME=str(work / 'home'), TMPDIR=tmp)
    form = '''(progn (nemacs-runtime-dump-reinit)
      ;; A frozen #$ reference must retain its filename and embedded text.
      ;; A nil filename also forces commandp through its OClosure fallback.
      (let* ((fn (symbol-function 'tool-bar-local-item))
             (doc (aref fn 4)))
        (when (and (consp doc) (null (car doc)))
          (error "Broken frozen documentation reference"))
        (unless (string-match-p "Add an item to the tool bar" (documentation fn t))
          (error "Missing embedded documentation")))
      (dolist (p load-path)
        (unless (and (stringp p) (file-name-absolute-p p))
          (error "Relative load-path: %S" p)))
      (prin1 load-path) (terpri)
      (princ (if (condition-case nil (require 'org) (error nil))
                 "ORG-OK" "ORG-MISSING")) (terpri))'''

    def run(name, tree, cwd, extra=None, prefix=(), warning=False, org=True):
        actual = dict(env, **(extra or {}))
        p = subprocess.run([*prefix, str(tree / 'target/nelisp'),
                            '--cold-load-from', str(root / 'build/nemacs-runtime.dump'),
                            '--eval', form], cwd=cwd, env=actual,
                           capture_output=True, text=True, timeout=60)
        assert p.returncode == 0, (name, p.returncode, p.stderr)
        assert ('ORG-OK' if org else 'ORG-MISSING') in p.stdout, (name, p.stdout, p.stderr)
        if warning:
            assert p.stderr.count('Warning: NeLisp Lisp tree ') == 1, (name, p.stderr)
            assert str(tree) in p.stderr and 'missing lisp, packages' in p.stderr
        else:
            assert not p.stderr, (name, p.stderr)
        assert 'Relative load-path' not in p.stderr
        print(name + ': PASS')
        return p.stdout

    proper = run('proper', root, work)
    run('bare', bare, bare, warning=True, org=False)
    run('explicit-home', bare, bare, {'NELISP_HOME': str(root)})
    run('explicit-load-path', bare, bare,
        {'EMACSLOADPATH': os.pathsep.join(
            json.loads(p) for p in re.findall(r'"(?:\\.|[^"\\])*"',
                                             proper.splitlines()[0])) + ':'}, warning=True)
    moved = Path('/dev/shm') / ('nemacs relocated 日本語 ' + str(os.getpid()))
    # No copy can prove relocation while the original paths remain visible.
    moved_form = form.replace(str(root), str(moved))
    saved_root, saved_form = root, form
    root, form = moved, moved_form
    try:
        run('moved-masked', moved, '/', prefix=(
            'bwrap', '--ro-bind', '/', '/', '--dev-bind', '/dev', '/dev',
            '--proc', '/proc', '--tmpfs', str(saved_root),
            '--ro-bind', str(saved_root), str(moved), '--chdir', '/'))
    finally:
        root, form = saved_root, saved_form
print('DUMP-TREE-PASS cases=5')
