#!/usr/bin/env python3
"""Alternate fresh Xvfb processes and record GUI sidecar timing/FX evidence."""
import argparse
import csv
import hashlib
import json
import os
from pathlib import Path
import resource
import shutil
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[2]
p = argparse.ArgumentParser(description=__doc__)
p.add_argument('--base-root', required=True, type=Path)
p.add_argument('--base-binary', required=True, type=Path)
p.add_argument('--base-dump', required=True, type=Path)
p.add_argument('--output', required=True, type=Path)
p.add_argument('--cpus', required=True)
p.add_argument('--gnu', default='emacs-31.1')
p.add_argument('--runs', type=int, default=3)
a = p.parse_args()
resource.setrlimit(resource.RLIMIT_AS, (8388608 * 1024, 8388608 * 1024))
out = a.output.resolve()
out.mkdir(parents=True, exist_ok=True)
engines = {
    'base': (a.base_root.resolve(), a.base_binary.resolve(), a.base_dump.resolve()),
    'candidate': (ROOT, ROOT / 'target/nelisp', ROOT / 'build/nemacs-runtime.dump'),
    'gnu': (ROOT, Path(shutil.which(a.gnu) or a.gnu).resolve(), None),
}
def identity(path):
    if path is None:
        return None
    with path.open('rb') as stream:
        digest = hashlib.file_digest(stream, 'sha256').hexdigest()
    return dict(path=str(path), bytes=path.stat().st_size, sha256=digest)


identities = {}
for name, (root, binary, dump) in engines.items():
    identities[name] = dict(binary=identity(binary), dump=identity(dump),
                            sources={str(f.relative_to(root)): identity(f)
                                     for f in sorted((root / 'packages/nelisp-gui-xcb/src').glob('*.el*'))})
(out / 'artifacts.json').write_text(json.dumps(identities, indent=2) + '\n')
results = []
for traced, runs in ((False, a.runs), (True, 1)):
    for fold in (0, 1):
        for repeat in range(runs):
            order = ['base', 'candidate', 'gnu']
            if repeat % 2:
                order.reverse()
            for engine in order:
                if traced and engine == 'gnu':
                    continue
                root, binary, dump = engines[engine]
                tag = f'{engine}-fold{fold}-{repeat + 1}' + ('-fx' if traced else '')
                work = out / tag
                for name in ('home', 'tmp', 'cache', 'config', 'data'):
                    (work / name).mkdir(parents=True, exist_ok=True)
                env = dict(os.environ)
                for key in list(env):
                    if key.startswith(('NELISP_', 'NEMACS_', 'GUI_PROBE_')):
                        env.pop(key)
                env.update(HOME=str(work / 'home'), TMPDIR=str(work / 'tmp'),
                           XDG_CACHE_HOME=str(work / 'cache'), XDG_CONFIG_HOME=str(work / 'config'),
                           XDG_DATA_HOME=str(work / 'data'), LC_ALL='C.UTF-8',
                           GUI_PROBE_OUT=str(work / 'probe.tsv'), GUI_PROBE_FOLD=str(fold),
                           NELISP_HOME=str(root), NEMACS_HOME=str(root),
                           NEMACS_NELISP=str(binary), NEMACS_RUNTIME_DUMP=str(dump or ''))
                if traced:
                    env['NELISP_FX_TRACE'] = str(work / 'fx.log')
                args = ['-Q', '-l', str(ROOT / 'tools/ai/gui-sidecar-probe.el')]
                if engine == 'gnu':
                    command = [str(binary), *args]
                else:
                    form = (
                        '(progn (nemacs-runtime-dump-reinit) '
                        '(setq nemacs-nelisp-executable ' + json.dumps(str(binary)) + ' '
                        'nemacs-main-options '
                        '(list :driver (quote nelisp) :frontend (quote xcb) :home '
                        + json.dumps(str(root)) + ' :frontend-directory '
                        + json.dumps(str(root / 'packages/nelisp-gui-xcb/src'))
                        + ' :startup-arguments (list "-Q" "--display" (getenv "DISPLAY")) '
                        ':load (list ' + json.dumps(str(ROOT / 'tools/ai/gui-sidecar-probe.el'))
                        + '))) (nemacs-main))')
                    command = [str(binary), '--cold-load-from', str(dump), '--eval', form]
                command = ['taskset', '-c', a.cpus, 'xvfb-run', '-a', '-e', str(work / 'xvfb.log'), '-s',
                           '-screen 0 1280x900x24', sys.executable, '-c',
                           "import os,sys,time; os.environ['GUI_PROBE_LAUNCH_AT']=str(time.time()); "
                           "args=sys.argv[1:]; "
                           "i=args.index('-Q') if '-Q' in args else len(args); "
                           "args[i:i]=['--display',os.environ['DISPLAY']] if '-Q' in args else []; "
                           "os.execvpe(args[0],args,os.environ)",
                           'timeout', '--kill-after=5', '180', *command]
                with (work / 'stdout').open('wb') as stdout, (work / 'stderr').open('wb') as stderr:
                    proc = subprocess.run(command, cwd=root, env=env, stdin=subprocess.DEVNULL,
                                          stdout=stdout, stderr=stderr)
                row = dict(engine=engine, fold=fold, repeat=repeat + 1, traced=traced,
                           exit=proc.returncode, binary=str(binary), root=str(root), dump=str(dump))
                report = work / 'probe.tsv'
                if report.exists():
                    for fields in csv.reader(report.open(), delimiter='\t'):
                        if fields[0] == 'time':
                            row[fields[1]] = float(fields[2])
                if traced:
                    lines = (work / 'fx.log').read_text().splitlines() if (work / 'fx.log').exists() else []
                    row['fx_total'] = len(lines)
                    row['fx_gui'] = sum('nelisp-gui-' in line for line in lines)
                results.append(row)
                (out / 'results.json').write_text(json.dumps(results, indent=2) + '\n')
                print(json.dumps(row), flush=True)
                if proc.returncode or 'first' not in row:
                    raise SystemExit(f'{tag} failed; inspect {work}')
