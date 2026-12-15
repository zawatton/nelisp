#!/usr/bin/env python3
"""Conservative lane build driver; a full build establishes the reuse boundary."""
import argparse
import hashlib
import json
import os
import resource
from pathlib import Path
import shutil
import subprocess
import sys
import time

ROOT = Path(__file__).resolve().parents[2]
INPUT_DIRS = ('lisp', 'src', 'scripts', 'packages', 'vendor', 'templates',
              'standalone-compat', 'mk', 'etc', 'share')
INPUT_FILES = ('Makefile', 'tools/nelisp-standalone-reader-build.sh',
               'tools/ai/lane-iter-build.sh', 'tools/ai/lane-iter-build.py',
               'tools/ai/lane-reader-inputs.el',
               'tools/dev/nemacs-runtime-dump.py',
               'tools/dev/nemacs-runtime-dump-compact.el',
               'tools/dev/nl-sidecar-key.sh',
               'tools/ai/compall-gen.el', 'tools/ai/compall2-unit.el',
               'tools/ai/compall2-pin.txt', 'tools/ai/compall2-select.txt',
               'tools/ai/compall2-exclude.txt', 'tools/ai/compall-baked-pin.txt',
               'test/nelisp-prelude-bytecode-parity-fixtures.tsv',
               'test/fixtures/native-bytecode/gnu-31.1-opcodes.json')
# These are compiler/runtime producers, not ordinary Lisp providers. Even
# with identical native row data, changing them needs metadata validation.
PRODUCERS = ('lisp/nelisp-cc-', 'lisp/nelisp-aot-', 'lisp/nelisp-asm-',
             'lisp/nelisp-standalone-', 'lisp/nelisp-static-linker',
             'lisp/nelisp-elf-', 'lisp/nelisp-pe-', 'lisp/nelisp-macho-',
             'lisp/nelisp-fxir-native-', 'lisp/nelisp-bytecode-',
             'lisp/nelisp-native-', 'lisp/nelisp-sexp-layout',
             'lisp/nelisp-value-layout', 'lisp/nelisp-heap-accessors')


def sha(path):
    with path.open('rb') as f:
        return hashlib.file_digest(f, 'sha256').hexdigest()


def inputs():
    paths = {Path(p) for p in INPUT_FILES}
    for directory in INPUT_DIRS:
        for p in Path(directory).rglob('*'):
            if p.is_symlink() and p.is_dir():
                raise RuntimeError('Unsupported source directory symlink: ' + str(p))
            if p.is_file():
                paths.add(p)
    return {str(p): [os.readlink(p) if p.is_symlink() else None, sha(p)]
            for p in sorted(paths) if p.is_file()}


def artifacts():
    paths = [Path('build/nemacs-runtime.dump'), Path('build/nemacs-terminal-runtime.dump'),
             Path('target/lane-reader-inputs.json')]
    for stem in ('target/nelisp', 'target/nelisp-dynamic'):
        paths.extend(Path(stem + suffix) for suffix in ('', '.cold', '.artifact.cold', '.version.json'))
    paths.extend(Path('target').glob('nelisp-artifact-runtime.el*'))
    return {str(p): sha(p) for p in sorted(paths) if p.is_file()}


def identity(emacs):
    names = ('EMACSLOADPATH', 'EMACSDATA', 'EMACSPATH', 'TZ', 'TZDIR', 'F1_FORCE_GC')
    env = {k: v for k, v in os.environ.items()
           if (k.startswith('NELISP_') and k not in
               ('NELISP_STANDALONE_FORCE_REBUILD', 'NELISP_STANDALONE_JOBS',
                'NELISP_STANDALONE_JOB_WRAPPER', 'NELISP_BUILD_EMACS')) or k in names}
    executable = Path(shutil.which(emacs) or emacs).resolve()
    return dict(root=str(ROOT), emacs=str(executable), emacs_sha256=sha(executable), env=env)


def producer_files(emacs):
    # Resolve both the reader builder and the runtime cache's declared compiler
    # modules. The latter includes helpers such as nelisp-hash-custom that
    # neither a filename prefix nor the builder's require closure identifies.
    form = """(progn
      (load "nelisp-native-cache.el" nil t t)
      (dolist (f (nelisp-standalone-cachekey-require-closure
          (append nelisp-standalone-cachekey-root-features
                  (mapcar #'symbol-name nelisp-native-cache--compiler-modules)
                  (nelisp-standalone-cachekey-file-requires "scripts/nelisp-standalone-build.el"))
          default-directory load-path))
        (unless (string-prefix-p "?" f) (princ f) (terpri))))"""
    output = subprocess.check_output([emacs, '--batch', '-Q', '-L', 'lisp', '-L', 'src',
        '-L', 'scripts', '-l', 'nelisp-standalone-cachekey', '--eval', form], text=True)
    return sorted(str(Path(p).relative_to(ROOT)) for p in output.splitlines()
                  if Path(p).is_relative_to(ROOT))


def unsafe_changes(old, new, producers=()):
    changed = sorted(p for p in old.keys() | new.keys() if old.get(p) != new.get(p))
    unsafe = []
    for p in changed:
        # Ignored .elc files are actual load inputs. Only the build may update
        # them; a user-provided bytecode edit is never treated as Lisp source.
        if (not p.endswith('.el') or not p.startswith(('lisp/', 'packages/', 'vendor/'))
                or p.startswith(PRODUCERS) or p in producers
                or p not in old or p not in new
                or old.get(p, [None])[0] is not None or new.get(p, [None])[0] is not None):
            unsafe.append(p)
    return changed, unsafe


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument('--full', action='store_true', help='run the six formal steps and seal reuse inputs')
    mode.add_argument('--check', action='store_true', help='classify without building')
    mode.add_argument('--check-current', action='store_true', help='read-only content attribution for the size gate')
    args = parser.parse_args()
    os.chdir(ROOT)
    statefile = Path('target/lane-iter-state.json')
    if args.check_current:
        if not statefile.exists():
            parser.exit(1, 'No lane build state.\n')
        state = json.loads(statefile.read_text())
        if (state.get('format') != 1 or state.get('last_inputs') != inputs()
                or state.get('artifacts', {}).get('target/nelisp') != sha(Path('target/nelisp'))):
            parser.exit(1, 'Lane build inputs or binary changed.\n')
        print('Lane build inputs and binary match.')
        return
    overrides = sorted(k for k, v in os.environ.items() if v and
        (k.startswith('NEMACS_') or k in ('BUILD_DIR', 'STANDALONE_DYNAMIC_BIN',
         'MAKEFLAGS', 'MFLAGS', 'MAKEOVERRIDES', 'NELISP_BOOTSTRAP_VENDOR_DIR')))
    if overrides:
        parser.exit(2, 'Lane builds require canonical make inputs; unset: ' + ', '.join(overrides) + '\n')
    emacs = os.environ.get('NELISP_BUILD_EMACS', os.environ.get('EMACS', 'emacs'))
    current_identity = identity(emacs)
    current_inputs = inputs()
    state = None
    if not args.full:
        if os.environ.get('NELISP_STANDALONE_NATIVE_COMPILER_COLD') in ('1', 'template'):
            parser.exit(2, 'Compiler cold-image variants require --full.\n')
        if not statefile.exists():
            parser.exit(2, 'No verified reuse state; run tools/ai/lane-iter-build.sh --full first.\n')
        state = json.loads(statefile.read_text())
        if state.get('format') != 1 or state.get('identity') != current_identity:
            parser.exit(2, 'Toolchain, environment or state format changed; run --full.\n')
        changed, unsafe = unsafe_changes(state['last_inputs'], current_inputs,
            state['producers'])
        if unsafe:
            parser.exit(2, 'Full build required (unsafe inputs):\n  ' + '\n  '.join(unsafe) + '\n')
        if artifacts() != state['artifacts']:
            parser.exit(2, 'Built artifacts changed or are missing; run --full.\n')
        reader_needed = any(p in state['reader_inputs'] for p in changed)
        print('iteration: ' + ('reader + dumps' if reader_needed else 'dumps only')
              + '; reuse native rows and metadata gate; changed: '
              + (', '.join(changed) or 'none'), flush=True)
    if args.check:
        return
    # Use the same 8 GiB per-process bound as the formal build guidance.
    limit, hard = resource.getrlimit(resource.RLIMIT_AS)
    bound = 8388608 * 1024
    resource.setrlimit(resource.RLIMIT_AS, (min(bound, hard) if hard >= 0 else bound, hard))
    evidence = Path('target/lane-build') / str(time.time_ns())
    evidence.mkdir(parents=True)
    timings = []

    def run(name, command, extra_env=None):
        env = {k: v for k, v in os.environ.items() if not k.startswith('COMPALL_')}
        env.update(extra_env or {})
        start = time.monotonic()
        log = evidence / (name + '.log')
        print(f'{name}: running (log {log})', flush=True)
        with log.open('wb') as out:
            result = subprocess.run(command, env=env, stdout=out, stderr=subprocess.STDOUT)
        record = dict(step=name, seconds=round(time.monotonic() - start, 3), exit=result.returncode)
        timings.append(record)
        (evidence / 'times.json').write_text(json.dumps(timings, indent=2) + '\n')
        print(f'{name}: {record["seconds"]}s, exit {result.returncode}', flush=True)
        if result.returncode:
            raise RuntimeError(f'{name} failed; see {log}')
        return log

    def reader(name):
        run(name, ['make', 'standalone-reader-dynamic', f'NELISP_BUILD_EMACS={emacs}'],
            {'NELISP_STANDALONE_FORCE_REBUILD': '1' if args.full else '0',
             'NELISP_LANE_READER_INPUTS': 'target/lane-reader-inputs.json'})
        # Copy only runtime companions, never a stamp whose output path is
        # the dynamic variant. Shared artifact-runtime files already live here.
        for suffix in ('', '.cold', '.cold.digest', '.cold.key', '.artifact.cold',
                       '.artifact.cold.key', '.version.json'):
            source = Path('target/nelisp-dynamic' + suffix)
            dest = Path('target/nelisp' + suffix)
            if source.exists():
                if not dest.exists() or sha(source) != sha(dest):
                    shutil.copy2(source, dest)
            elif dest.exists():
                dest.unlink()

    def bake(name, terminal=False):
        command = ['make', '-f', 'mk/emacs-lib.mk', 'bake-runtime-dump']
        if terminal:
            command.append('bake-terminal-runtime-dump')
        run(name, command + ['NELISP_ROOT=.', 'NELISP_BIN=target/nelisp', f'EMACS={emacs} --batch'])

    if args.full or reader_needed:
        reader('step1-reader')
    else:
        print('step1-reader: reused (no embedded or compiler input changed)', flush=True)
        timings.append(dict(step='step1-reader', seconds=0, exit=0, reused=True))
    if args.full:
        run('step2-boot-rows', ['timeout', '900', './target/nelisp', '--load', 'tools/ai/compall-gen.el'],
            {'COMPALL_OUT': 'target/compall-boot.el'})
        bake('step3-bootstrap-dump')
        run('step4-baked-rows', ['timeout', '900', './target/nelisp', '--cold-load-from',
            'build/nemacs-runtime.dump', '--eval',
            '(progn (nemacs-runtime-dump-reinit) (load (expand-file-name "tools/ai/compall-gen.el") nil t t))'],
            {'COMPALL_BASE_ROWS': 'target/compall-boot.el', 'COMPALL_PIN': 'tools/ai/compall-baked-pin.txt',
             'COMPALL_SELECT': '/dev/null'})
        log = run('step5-metadata', [emacs, '--batch', '-Q', '-L', 'lisp', '-L', 'src', '-L', 'scripts',
                  '-l', 'tools/ai/compall2-unit.el'],
                  {'NELISP_READER_DYNAMIC': '1', 'COMPALL2_META_CEILING': '2456797'})
        if 'META-FIT yes' not in log.read_text().splitlines():
            raise RuntimeError('Metadata gate did not print META-FIT yes')
        reader('step6a-final-reader')
    bake('step6b-final-dumps', terminal=True)
    final_inputs = inputs()
    # Bytecode generated by make is expected; accepting a concurrent source
    # edit would falsely certify artifacts built from a different tree.
    changed_during_build = [p for p in current_inputs.keys() | final_inputs.keys()
        if current_inputs.get(p) != final_inputs.get(p) and not p.endswith('.elc')
        and not (args.full and p == 'lisp/nelisp-fxir-native-data.el')]
    if changed_during_build:
        raise RuntimeError('Inputs changed during build; state not written: ' + ', '.join(sorted(changed_during_build)))
    output = artifacts()
    required = ('target/nelisp', 'target/nelisp.cold', 'target/nelisp-dynamic',
                'build/nemacs-runtime.dump', 'build/nemacs-terminal-runtime.dump')
    if any(p not in output for p in required):
        raise RuntimeError('Missing required output; reuse state not written')
    record = dict(format=1, identity=current_identity,
                  full_inputs=final_inputs if args.full else state['full_inputs'],
                  last_inputs=final_inputs,
                  artifacts=output,
                  producers=producer_files(emacs) if args.full else state['producers'],
                  reader_inputs=json.loads(Path('target/lane-reader-inputs.json').read_text()),
                  full_commit=subprocess.check_output(
                      ['git', 'rev-parse', 'HEAD'], text=True).strip() if args.full else state['full_commit'])
    temp = statefile.with_suffix('.tmp')
    temp.write_text(json.dumps(record, sort_keys=True, indent=2) + '\n')
    temp.replace(statefile)
    print(f'build complete: {sum(t["seconds"] for t in timings):.3f}s; evidence: {evidence}', flush=True)


if __name__ == '__main__':
    try:
        main()
    except (OSError, ValueError, KeyError, RuntimeError) as error:
        sys.exit(str(error))
