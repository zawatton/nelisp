#!/usr/bin/env python3
"""Check GUI bytecode installation without a runtime or a full rebuild."""
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]


class GuiSidecars(unittest.TestCase):
    def test_bake_dependency_and_missing_output_repair(self):
        with tempfile.TemporaryDirectory(prefix='gui-elc-') as directory:
            root = Path(directory)
            src = root / 'packages/nelisp-gui-xcb/src'
            src.mkdir(parents=True)
            (root / 'scripts').mkdir()
            (root / 'scripts/nemacs-gui-compile.el').touch()
            for name in ('one', 'two'):
                (src / (name + '.el')).write_text('(provide t)\n')
            compiler = root / 'emacs'
            compiler.write_text('''#!/usr/bin/env python3
import os, pathlib, sys
if 'nemacs-gui-compile-write-specials' in sys.argv:
    pathlib.Path(sys.argv[-1]).write_text('()')
else:
    source = pathlib.Path(sys.argv[-1])
    if os.environ.get('GUI_ELC_REJECT') == source.name:
        sys.exit(1)
    pathlib.Path(str(source) + 'c').write_text('compiled')
''')
            compiler.chmod(0o755)
            common = ['make', '-f', str(ROOT / 'mk/emacs-lib.mk'),
                      'NELISP_ROOT=.', 'NELISP_EMACS_API_SRC_FILES=',
                      'EMACS=' + str(compiler)]

            def run(*args, **kwargs):
                return subprocess.run(common + list(args), cwd=root,
                                      capture_output=True, text=True, **kwargs)

            graph = run('-qp', 'bake-runtime-dump').stdout
            rule = next(line for line in graph.splitlines()
                        if line.startswith('bake-runtime-dump:'))
            self.assertIn('build/nemacs-gui-elc.stamp', rule)
            first = run('nemacs-gui-elc')
            self.assertEqual(first.returncode, 0, first.stderr)
            victim = src / 'one.elc'
            self.assertTrue(victim.is_file())
            victim.unlink()
            repaired = run('nemacs-gui-elc')
            self.assertEqual(repaired.returncode, 0, repaired.stderr)
            self.assertTrue(victim.is_file())
            stamp = root / 'build/nemacs-gui-elc.stamp'
            previous = stamp.stat().st_mtime_ns
            victim.unlink()
            rejected = run('nemacs-gui-elc', env=dict(os.environ, GUI_ELC_REJECT='one.el'))
            self.assertNotEqual(rejected.returncode, 0)
            self.assertFalse(victim.exists())
            self.assertEqual(stamp.stat().st_mtime_ns, previous)

    def test_cross_file_special_remains_dynamic(self):
        with tempfile.TemporaryDirectory(prefix='gui-special-') as directory:
            root = Path(directory)
            (root / 'src').mkdir()
            provider = root / 'src/provider.el'
            provider.write_text(';;; -*- lexical-binding: t; -*-\n'
                                '(defvar gui-elc-test-special nil)\n')
            consumer = root / 'src/consumer.el'
            consumer.write_text(
                ';;; -*- lexical-binding: t; -*-\n'
                '(defun gui-elc-test-read () gui-elc-test-special)\n'
                '(defun gui-elc-test-bind ()\n'
                '  (let ((gui-elc-test-special 17)) (gui-elc-test-read)))\n')
            specials = root / 'specials.eld'
            command = ['emacs-31.1', '-Q', '--batch', '-l',
                       str(ROOT / 'scripts/nemacs-gui-compile.el')]
            subprocess.run(command + ['-f', 'nemacs-gui-compile-write-specials',
                                      str(root), str(specials)], check=True,
                           capture_output=True)
            subprocess.run(command + ['-f', 'nemacs-gui-compile-file',
                                      str(specials), str(consumer)], check=True,
                           capture_output=True)
            form = (f'(progn (load "{provider}" nil t t) '
                    f'(load "{consumer}c" nil t t) '
                    '(prin1 (list (gui-elc-test-bind) gui-elc-test-special '
                    "(byte-code-function-p (symbol-function 'gui-elc-test-bind)))))")
            result = subprocess.check_output(
                ['emacs-31.1', '-Q', '--batch', '--eval', form], text=True)
            self.assertEqual(result, '(17 nil t)')


if __name__ == '__main__':
    unittest.main()
