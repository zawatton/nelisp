"""Native primitives reached directly and through funcall keep native tiers."""
import importlib.util
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location('profiler', ROOT / 'tools/dev/nelisp-profiler.py')
profiler = importlib.util.module_from_spec(spec)
spec.loader.exec_module(profiler)

class NativeTierTest(unittest.TestCase):
    def test_legacy_builtin_and_funcall_accounting(self):
        binary = Path(os.environ.get('NELISP_TEST_BINARY', ROOT / 'target/nelisp')).resolve()
        dump = Path(os.environ.get('NELISP_TEST_DUMP', ROOT / 'build/nemacs-runtime.dump')).resolve()
        if not binary.is_file() or not dump.is_file():
            self.skipTest('built reader and runtime dump required')
        scratch = ROOT / '.lane-tmp'
        scratch.mkdir(exist_ok=True)
        with tempfile.TemporaryDirectory(prefix='profiler-tier-', dir=scratch) as tmp:
            tmp = Path(tmp)
            raw = tmp / 'profile.raw'
            program = tmp / 'probe.el'
            program.write_text(''';;; -*- lexical-binding: t; -*-
(nemacs-runtime-dump-reinit)
(load (expand-file-name "test/nelisp-profiler-reference.el" (getenv "NELISP_HOME")) nil t t)
(defalias 'profiler-tier-alias 'nelisp--char-table-epoch)
(defvar profiler-tier-object
  (nelisp--make-lisp-primitive (lambda () (aref [1 2] 0)) 'profiler-tier-lisp))
;; This leaf takes a callable activation; fully inlined leaves belong to
;; their parent's self time and have no activation to rename.
(defvar profiler-tier-native-object (symbol-function 'nelisp--char-table-epoch))
(unless (eq (nelisp--lisp-primitive-name profiler-tier-object) 'profiler-tier-lisp)
  (error "Primitive fixture lost its name"))
(with-temp-file (getenv "EVALCOST_REFERENCE")
  (dolist (op (list 'nelisp--char-table-epoch 'funcall 'aref
                    'profiler-tier-alias profiler-tier-object profiler-tier-native-object 'if))
    (let ((reference (nelisp-profiler-reference op 0)))
      (insert (format "%s\\t%d\\n" (car reference) (cdr reference))))))
(unless (equal (nelisp-profiler-reference 'funcall 2) '(funcall . 2))
  (error "Reference changed an already selected engine"))
(unless (equal (nelisp-profiler-reference profiler-tier-native-object 0)
               '(nelisp--char-table-epoch . 4))
  (error "Reference lost the native object's activation name"))
(unless (equal (nelisp-profiler-reference profiler-tier-native-object 2) '(nil . 2))
  (error "Reference resolved an object after engine selection"))
(dotimes (_ 40) (funcall profiler-tier-object))
(defun profiler-tier-dynamic-leaf () (nelisp--char-table-epoch))
(defun profiler-tier-dynamic-caller ()
  (eval '(profiler-tier-dynamic-leaf) nil))
(nelisp--profiler-control 0)
(dotimes (_ 1000)
  (nelisp--char-table-epoch)
  (funcall 'nelisp--char-table-epoch)
  (profiler-tier-alias)
  (funcall profiler-tier-object)
  (funcall profiler-tier-native-object)
  (profiler-tier-dynamic-caller)
  (eval '(if t nil nil) t)
  (eval '(aref [1 2] 0) t))
(nelisp--profiler-control 1)
(nelisp--profiler-control 2 (getenv "EVALCOST_RAW"))
(princ "PROFILE-COMPLETE\\n")
(kill-emacs 0)
''')
            env = dict(os.environ, HOME=str(tmp), TMPDIR=str(tmp), NELISP_HOME=str(ROOT),
                       NELISP_GNU_LISP=str(ROOT / 'vendor/emacs-lisp'), EVALCOST_RAW=str(raw),
                       EVALCOST_REFERENCE=str(tmp / 'reference.tsv'))
            result = subprocess.run([str(binary), '--cold-load-from', str(dump), '--load', str(program)],
                                    env=env, cwd=ROOT, capture_output=True, timeout=60)
            self.assertEqual(result.returncode, 0, result.stderr.decode(errors='replace'))
            self.assertIn(b'PROFILE-COMPLETE', result.stdout)
            functions, edges, *_ = profiler.read_profile(raw)
            by_name = {f[0]: f for f in functions}
            references = dict(line.split('\t') for line in (tmp / 'reference.tsv').read_text().splitlines())
            for name, minimum in [('nelisp--char-table-epoch', 3000), ('funcall', 3000), ('aref', 1000), ('profiler-tier-alias', 1000)]:
                with self.subTest(function=name):
                    self.assertIn(name, by_name)
                    f = by_name[name]
                    self.assertEqual(references[name], '4')
                    self.assertGreaterEqual(f[1], minimum)
                    self.assertEqual(f[4][0], 0, f'{name} incorrectly charged to tree')
                    self.assertGreater(f[4][4], 0, f'{name} has no subr charge')
            # The subrp compatibility surface does not make a Lisp primitive
            # native. Its name is known, and its real executing tier is kept.
            self.assertIn('profiler-tier-lisp', by_name)
            primitive = by_name['profiler-tier-lisp']
            self.assertEqual(references['profiler-tier-lisp'], '0')
            self.assertGreaterEqual(primitive[1], 1000)
            self.assertEqual(primitive[4][4], 0)
            self.assertGreater(sum(primitive[4][:4]), 0)
            self.assertLess(by_name.get('[unattributed]', ('', 0))[1], 1000,
                            'known primitive objects remained anonymous')
            self.assertIn('if', by_name)
            self.assertEqual(references['if'], '0')
            self.assertGreaterEqual(by_name['if'][1], 1000)
            self.assertGreater(by_name['if'][4][0], 0)
            self.assertEqual(by_name['if'][4][4], 0)
            self.assertGreaterEqual(by_name['profiler-tier-dynamic-leaf'][1], 1000)
            dynamic_edges = {(caller, callee): count for caller, callee, count, _ in edges}
            self.assertGreaterEqual(dynamic_edges.get(
                ('profiler-tier-dynamic-leaf', 'nelisp--char-table-epoch'), 0), 1000)
            self.assertGreaterEqual(dynamic_edges.get(
                ('eval', 'profiler-tier-dynamic-leaf'), 0), 1000)

if __name__ == '__main__':
    unittest.main()
