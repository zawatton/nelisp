#!/usr/bin/env python3
"""Fail-closed lane reuse boundary tests, without a native build."""
import contextlib
import importlib.util
import io
import json
import os
import shutil
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

REPO = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location('lane_iter', REPO / 'tools/ai/lane-iter-build.py')
lane = importlib.util.module_from_spec(spec)
spec.loader.exec_module(lane)


class CompilerProducerDiscoveryTest(unittest.TestCase):
    def test_runtime_compiler_dependency_is_fenced_without_blocking_sample_libraries(self):
        emacs = os.environ.get('NELISP_BUILD_EMACS') or shutil.which('emacs')
        self.assertTrue(emacs, 'GNU Emacs is required')
        previous = Path.cwd()
        try:
            os.chdir(REPO)
            producers = lane.producer_files(emacs)
        finally:
            os.chdir(previous)
        self.assertIn('lisp/nelisp-hash-custom.el', producers)
        self.assertNotIn('lisp/nelisp-project-profile.el', producers)
        self.assertNotIn('packages/emacs-lib-core/src/emacs-os-detect.el', producers)


class ReuseBoundaryTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        self.old_cwd = Path.cwd()
        self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.root)
        self.addCleanup(patch.stopall)
        patch.object(lane, 'ROOT', self.root).start()
        patch.object(lane, 'identity', return_value={'toolchain': 'same'}).start()
        patch.object(lane, 'producer_files', return_value=['lisp/compiler.el']).start()
        patch.object(lane.resource, 'setrlimit').start()
        patch.object(lane.subprocess, 'check_output', return_value='full-commit\n').start()
        patch.dict(os.environ, {k: '' for k in os.environ if k.startswith('NEMACS_') or k in
            ('BUILD_DIR', 'STANDALONE_DYNAMIC_BIN', 'MAKEFLAGS', 'MFLAGS',
             'MAKEOVERRIDES', 'NELISP_BOOTSTRAP_VENDOR_DIR')}).start()
        self.commands = []
        patch.object(lane.subprocess, 'run', side_effect=self.run_command).start()
        for name in (*lane.INPUT_FILES, 'lisp/runtime.el', 'lisp/compiler.el',
                     'packages/runtime.el', 'packages/pinned.el', 'scripts/build.el'):
            p = Path(name)
            p.parent.mkdir(parents=True, exist_ok=True)
            p.write_text('original\n')

    def run_command(self, command, **kwargs):
        self.commands.append(command)
        Path('target').mkdir(exist_ok=True)
        Path('target/lane-reader-inputs.json').write_text(json.dumps(['lisp/runtime.el']))
        for name in ('target/nelisp-dynamic', 'target/nelisp-dynamic.cold',
                     'target/nelisp-dynamic.artifact.cold', 'target/nelisp-dynamic.version.json',
                     'build/nemacs-runtime.dump', 'build/nemacs-terminal-runtime.dump'):
            p = Path(name)
            p.parent.mkdir(parents=True, exist_ok=True)
            p.write_text('built\n')
        kwargs['stdout'].write(b'META-FIT yes\n')
        return type('Result', (), {'returncode': 0})()

    def main(self, *args):
        with patch('sys.argv', ['lane-iter-build', *args]), contextlib.redirect_stdout(io.StringIO()):
            lane.main()

    def seed(self):
        self.main('--full')
        self.commands.clear()

    def test_no_unverified_cache_adoption(self):
        with self.assertRaises(SystemExit):
            self.main('--check')
        self.assertEqual(self.commands, [])

    def test_ordinary_lisp_uses_only_reader_and_dumps(self):
        self.seed()
        for name in ('packages/runtime.el', 'lisp/runtime.el'):
            Path(name).write_text('new definition\n')
            self.main()
            if name.startswith('lisp/'):
                self.assertEqual(len(self.commands), 2)
                self.assertIn('standalone-reader-dynamic', self.commands[0])
            else:
                self.assertEqual(len(self.commands), 1)
            self.assertIn('bake-terminal-runtime-dump', self.commands[-1])
            self.assertFalse(any('compall' in str(c) for c in self.commands))
            self.commands.clear()

    def test_script_compiler_rows_and_bake_helpers_refuse_before_build(self):
        for name in ('scripts/build.el', 'lisp/compiler.el',
                     'lisp/nelisp-fxir-native-data.el',
                     'tools/dev/nemacs-runtime-dump.py',
                     'tools/dev/nemacs-runtime-dump-compact.el',
                     'tools/dev/nl-sidecar-key.sh'):
            with self.subTest(name=name):
                p = Path(name)
                p.parent.mkdir(parents=True, exist_ok=True)
                p.write_text('original\n')
                self.seed()
                p.write_text('unsafe change\n')
                with self.assertRaises(SystemExit):
                    self.main()
                self.assertEqual(self.commands, [])
                p.write_text('original\n')

    def test_pinned_source_can_reuse_rows_but_never_regenerates_them(self):
        self.seed()
        Path('packages/pinned.el').write_text('changed pinned function body\n')
        self.main()
        self.assertEqual(len(self.commands), 1)
        self.assertIn('bake-terminal-runtime-dump', self.commands[0])

    def test_corrupt_output_refuses_before_build(self):
        self.seed()
        Path('target/nelisp.cold').write_text('tampered\n')
        with self.assertRaises(SystemExit):
            self.main()
        self.assertEqual(self.commands, [])

    def test_environment_change_refuses_before_build(self):
        self.seed()
        with patch.object(lane, 'identity', return_value={'toolchain': 'changed'}):
            with self.assertRaises(SystemExit):
                self.main()
        self.assertEqual(self.commands, [])

    def test_failed_build_does_not_certify_partial_outputs(self):
        self.seed()
        original = Path('target/lane-iter-state.json').read_bytes()
        with patch.object(lane.subprocess, 'run', return_value=type('Result', (), {'returncode': 7})()):
            with self.assertRaises(RuntimeError):
                self.main()
        self.assertEqual(Path('target/lane-iter-state.json').read_bytes(), original)

    def test_concurrent_source_edit_does_not_certify_outputs(self):
        self.seed()
        original = Path('target/lane-iter-state.json').read_bytes()
        def change(command, **kwargs):
            Path('lisp/runtime.el').write_text('changed during build\n')
            return self.run_command(command, **kwargs)
        with patch.object(lane.subprocess, 'run', side_effect=change):
            with self.assertRaises(RuntimeError):
                self.main()
        self.assertEqual(Path('target/lane-iter-state.json').read_bytes(), original)

    def test_source_symlink_edits_cannot_hide_dependencies(self):
        self.seed()
        Path('outside.el').write_text('original\n')
        provider = Path('lisp/runtime.el')
        provider.unlink()
        provider.symlink_to(self.root/'outside.el')
        with self.assertRaises(SystemExit):
            self.main()
        self.assertEqual(self.commands, [])

    def test_directory_symlink_is_not_silently_omitted(self):
        self.seed()
        Path('outside').mkdir()
        Path('outside/provider.el').write_text('new definition\n')
        Path('packages/hidden').symlink_to(self.root/'outside', target_is_directory=True)
        with self.assertRaises(RuntimeError):
            self.main()
        self.assertEqual(self.commands, [])

    def test_dry_run_or_output_overrides_cannot_certify_old_outputs(self):
        self.seed()
        for name, value in [('MAKEFLAGS', '-n'), ('NEMACS_RUNTIME_DUMP', '/tmp/elsewhere')]:
            with self.subTest(name=name), patch.dict(os.environ, {name: value}):
                with self.assertRaises(SystemExit):
                    self.main('--full')
                self.assertEqual(self.commands, [])

    def test_content_attribution_accepts_touches_and_rejects_real_changes(self):
        self.seed()
        os.utime('lisp/runtime.el', None)
        with patch.dict(os.environ, {'MAKEFLAGS': '-n'}):
            self.main('--check-current')
        self.assertEqual(self.commands, [])
        Path('lisp/runtime.el').write_text('different source\n')
        with self.assertRaises(SystemExit):
            self.main('--check-current')
        self.assertEqual(self.commands, [])

    def test_content_attribution_rejects_a_replaced_binary(self):
        self.seed()
        Path('target/nelisp').write_text('different binary\n')
        with self.assertRaises(SystemExit):
            self.main('--check-current')
        self.assertEqual(self.commands, [])


if __name__ == '__main__':
    unittest.main()
