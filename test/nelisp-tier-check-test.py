#!/usr/bin/env python3
"""Host contract tests for the tier gate. Scratch remains under .lane-tmp."""
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
HEADER = '# tier-map-v1; phase=buffer-warm-v1; name\ttier\tprovider\n'

class TierCheck(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix='tier-test.', dir=ROOT / '.lane-tmp')
        self.work = Path(self.tmp.name)
        self.here = self.work / 'tools/ai/selfgate'
        self.here.mkdir(parents=True)
        for name in ('tier-check.sh', 'tier-allow.txt'):
            shutil.copy(ROOT / 'tools/ai/selfgate' / name, self.here / name)
        self.base = self.work / 'base.tsv'
        self.candidate = self.work / 'candidate.tsv'

    def tearDown(self):
        self.tmp.cleanup()

    def write_map(self, path, rows):
        path.write_text(HEADER + ''.join(f'{n}\t{t}\t{p}\n' for n,t,p in sorted(rows))
                        + f'# complete rows={len(rows)}\n')

    def run_gate(self, old, new, expected=0):
        self.write_map(self.base, old)
        self.write_map(self.candidate, new)
        return self.invoke(expected)

    def invoke(self, expected=0, base=None, candidate=None, env=None):
        variables = dict(os.environ, SELFGATE_CPUS='6,7')
        variables.pop('NELISP_FX_DISABLE', None)
        variables.pop('NELISP_FX_RANGE', None)
        variables.update(env or {})
        r = subprocess.run([str(self.here/'tier-check.sh'), str(base or self.base),
                            str(candidate or self.candidate)], capture_output=True, text=True,
                           env=variables, timeout=10)
        self.assertEqual(r.returncode, expected, r.stdout+r.stderr)
        return r.stdout+r.stderr

    def test_identical(self):
        self.assertIn('findings=0', self.run_gate([('a','fx','row')], [('a','fx','row')]))

    def test_lane_cpu(self):
        self.write_map(self.base, [('a','fx','row')])
        self.write_map(self.candidate, [('a','fx','row')])
        self.assertIn('findings=0', self.invoke(env={'SELFGATE_CPUS':'20'}))

    def test_required_demotions(self):
        for old in ('subr','native','fx'):
            for new in ('bytecode','tree','autoload'):
                with self.subTest(old=old,new=new):
                    self.assertIn('DEMOTION\ta\t', self.run_gate([('a',old,'row')], [('a',new,'source')], 1))
        self.run_gate([('a','bytecode','file')], [('a','tree','file')], 1)

    def test_disappearance(self):
        for old in ('subr','native','fx','alias:fx','macro:native','alias:macro:subr'):
            with self.subTest(old=old):
                self.assertIn('-> missing', self.run_gate([('a',old,'row')], [('b','tree','file')],1))

    def test_resolved_alias_and_macro(self):
        self.run_gate([('a','alias:macro:fx','alias=b')], [('a','alias:macro:bytecode','alias=b')],1)

    def test_promotions_and_fast_replacement(self):
        out=self.run_gate([('a','tree','file'),('b','bytecode','file'),('c','native','row')],
                          [('a','bytecode','file'),('b','fx','row'),('c','subr','row'),('d','subr','-')])
        self.assertIn('promotions=3',out)
        self.assertNotIn('DEMOTION',out)

    def test_best_working_tier_is_preserved(self):
        for old, new in [('native','fx'), ('subr','fx'), ('bytecode','autoload'), ('tree','autoload')]:
            with self.subTest(old=old,new=new):
                self.assertIn('DEMOTION\ta\t', self.run_gate([('a',old,'row')], [('a',new,'row')], 1))

    def test_allow_exact_with_reason(self):
        (self.here/'tier-allow.txt').write_text('a\tIntentional demotion under review\n')
        out=self.run_gate([('a','fx','row'),('aa','fx','row')],
                          [('a','tree','file'),('aa','bytecode','file')],1)
        self.assertIn('ALLOW\ta\t',out)
        self.assertIn('DEMOTION\taa\t',out)
        self.assertIn('allowed=1',out)

    def test_invalid_allow(self):
        for text in ('a\n','a\t \n','a\treason\na\tother\n'):
            with self.subTest(text=text):
                (self.here/'tier-allow.txt').write_text(text)
                self.run_gate([('a','fx','row')],[('a','fx','row')],1)

    def test_invalid_maps(self):
        self.write_map(self.base,[('a','fx','row')])
        for text in ('',HEADER,HEADER+'a\tfx\trow\n',
                     HEADER+'a\tnonsense\trow\n# complete rows=1\n',
                     HEADER+'a\tfx\trow\na\tfx\trow\n# complete rows=2\n',
                     HEADER+'b\tfx\trow\na\tfx\trow\n# complete rows=2\n',
                     HEADER+'a\tfx\trow\n# complete rows=2\n',
                     HEADER+'# complete rows=0\n'):
            with self.subTest(text=text):
                self.candidate.write_text(text)
                self.invoke(1)

    def fake_pin(self, name, body):
        root=self.work/name
        (root/'target').mkdir(parents=True)
        (root/'build').mkdir()
        (root/'build/nemacs-runtime.dump').write_text('dump')
        binary=root/'target/nelisp'
        binary.write_text('#!/bin/bash\n'+body)
        binary.chmod(0o755)
        return root

    def test_directory_collection_and_home(self):
        text=HEADER+'a\tfx\trow\n# complete rows=1\n'
        import shlex
        body='[ "$NELISP_HOME" = "$PWD" ] || exit 31\n[ "$1" = --cold-load-from ] || exit 32\n'
        body+='[ "$2" = build/nemacs-runtime.dump ] || exit 33\n[ "$3" = --load ] || exit 34\n'
        body+='[ "$(ulimit -v)" = 8388608 ] || exit 35\nprintf %s '+shlex.quote(text)+'\n'
        pin=self.fake_pin('pin',body)
        self.assertIn('tier: PASS',self.invoke(0,base=pin,candidate=pin))

    def test_collection_failure_and_stderr(self):
        self.write_map(self.base,[('a','fx','row')])
        for name,body in [('failure','exit 1\n'),('stderr','echo unexpected >&2\n')]:
            with self.subTest(name=name):
                self.assertIn('tier: FAIL',self.invoke(1,candidate=self.fake_pin(name,body)))

    def test_overrides_rejected(self):
        self.write_map(self.base,[('a','fx','row')])
        self.write_map(self.candidate,[('a','fx','row')])
        for env in ({'NELISP_FX_DISABLE':'1'},{'NELISP_FX_RANGE':'0:1'},{'SELFGATE_CPUS':'9'}):
            with self.subTest(env=env):
                self.assertIn('tier: FAIL',self.invoke(2,env=env))

    def test_r146_r147_demotion_corpus(self):
        rows = [line.split('\t') for line in
                (ROOT/'test/fixtures/tier-r146-r147-demotions.tsv').read_text().splitlines()
                if line and not line.startswith('#')]
        self.assertEqual(len(rows), 418)
        old = [(name, before, bp) for name,before,after,bp,cp in rows]
        new = [(name, after, cp) for name,before,after,bp,cp in rows]
        out = self.run_gate(old, new, 1)
        detected = {line.split('\t')[1] for line in out.splitlines() if line.startswith('DEMOTION\t')}
        self.assertEqual(detected, {r[0] for r in rows})
        self.assertIn('buffer-line-statistics', detected)

    def test_lane_receipt_status(self):
        source = (ROOT/'tools/ai/lane-selfgate.sh').read_text()
        block = source.split('# --- tier ---', 1)[1].split('# --- goldens',1)[0]
        # Keep only the executable lines after the dashed section title.
        block = block.split('\n',1)[1]
        runner = self.here/'tier-check.sh'
        base = self.fake_pin('receipt-base', 'exit 0\n')
        (self.work/'target').mkdir()
        (self.work/'target/nelisp').write_text('candidate')
        (self.work/'build').mkdir()
        (self.work/'build/nemacs-runtime.dump').write_text('dump')
        for rc in (0,1):
            runner.write_text('#!/bin/bash\necho "GATE-COUNT checked=1 findings='+str(rc)+'"\nexit '+str(rc)+'\n')
            runner.chmod(0o755)
            for pin in (str(base), ''):
                with self.subTest(rc=rc,pin=pin):
                    script='set -u\nstatus=PASS\ncpus=1,2\nwork='+str(self.work)+'\n'
                    script+='note() { echo "$1"; }\n'+block+'\necho "status: $status"\n'
                    result=subprocess.run(['bash','-c',script],cwd=self.work,capture_output=True,
                                          text=True,env=dict(os.environ,SELFGATE_BASE_PIN=pin),timeout=10)
                    self.assertEqual(result.returncode,0,result.stderr)
                    want='PASS' if pin and rc==0 else 'FAIL'
                    self.assertIn('tier: '+want,result.stdout)
                    self.assertIn('status: '+want,result.stdout)

    @unittest.skipUnless(os.environ.get('TIER_TEST_RUNTIME') == '1',
                         'set TIER_TEST_RUNTIME=1 to exercise the speed-line runtime')
    def test_runtime_map_classification_and_determinism(self):
        root = Path(os.environ.get('TIER_TEST_RUNTIME_ROOT',ROOT)).resolve()
        inject = """(progn
          (defun tier-fixture-tree (x) (eval x))
          (fset 'tier-fixture-subr (symbol-function 'car))
          (fset 'tier-fixture-alias 'car)
          (fset 'tier-fixture-native 'add-hook)
          (fset 'tier-fixture-bytecode (byte-compile '(lambda (x) (car x))))
          (defun tier-fixture-fx (x) (+ x 1))
          (nelisp--fx-register-1 'tier-fixture-fx)
          (autoload 'tier-fixture-autoload "tier-does-not-exist"))"""
        command=['taskset','-c','1','timeout','55',str(root/'target/nelisp'),
                 '--cold-load-from',str(root/'build/nemacs-runtime.dump'),
                 '--eval',inject,'--load',str(ROOT/'tools/ai/selfgate/tier-map.el')]
        maps=[]
        for _ in range(2):
            r=subprocess.run(command,cwd=root,capture_output=True,text=True,timeout=60,
                             env=dict(os.environ,NELISP_HOME=str(root),TMPDIR=str(self.work)))
            self.assertEqual(r.returncode,0,r.stderr)
            self.assertEqual(r.stderr,'')
            maps.append(r.stdout)
        self.assertEqual(maps[0],maps[1])
        rows={p[0]:p[1] for line in maps[0].splitlines() if not line.startswith('#')
              for p in [line.split('\t')]}
        expected={'tree':'tree','subr':'subr','alias':'alias:subr',
                  'native':'alias:native','bytecode':'bytecode','fx':'fx',
                  'autoload':'autoload'}
        for name,tier in expected.items():
            self.assertEqual(rows['tier-fixture-'+name],tier,name)

if __name__ == '__main__':
    (ROOT/'.lane-tmp').mkdir(exist_ok=True)
    unittest.main()
