"""Guard against the stale-bytecode experiment that masked timer latency."""
import importlib.util
import os
from pathlib import Path
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location('timer_bench', ROOT / 'tools/ai/gui-startup-timer-bench.py')
bench = importlib.util.module_from_spec(spec)
spec.loader.exec_module(bench)


class StartupInputs(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        (ROOT / '.lane-tmp').mkdir(exist_ok=True)

    def test_source_reload_is_rejected_and_fresh_bytecode_accepted(self):
        with tempfile.TemporaryDirectory(dir=ROOT / '.lane-tmp') as directory:
            root = Path(directory)
            source = root / 'packages/emacs-lib-core/src/emacs-redisplay.el'
            bytecode = root / 'build/nemacs-bootstrap.el.bytecode/packages/emacs-lib-core/src/emacs-redisplay.elc'
            for f in (source, bytecode):
                f.parent.mkdir(parents=True, exist_ok=True)
                f.write_text('fixture')
            os.utime(source, ns=(200, 200))
            os.utime(bytecode, ns=(100, 100))
            with self.assertRaisesRegex(ValueError, 'stale'):
                bench.validate(root)
            os.utime(bytecode, ns=(300, 300))
            self.assertEqual(bench.validate(root), [source, bytecode])

    def test_bare_pin_is_rejected(self):
        with tempfile.TemporaryDirectory(dir=ROOT / '.lane-tmp') as directory:
            with self.assertRaisesRegex(ValueError, 'full tree'):
                bench.validate(Path(directory))


if __name__ == '__main__':
    unittest.main()
