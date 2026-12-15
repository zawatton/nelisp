"""Compile explicit GNU bytecode fixtures without changing runtime lazy loads."""
from pathlib import Path
import shutil
import subprocess


def compile_private(source: Path, emacs: str, log: Path, load_paths=()) -> None:
    command = [emacs, '--batch', '-Q']
    for directory in load_paths:
        command.extend(['-L', str(directory)])
    command.extend(['--eval', '(setq native-comp-jit-compilation nil)',
                    '-f', 'batch-byte-compile', str(source)])
    result = subprocess.run(command, stdout=subprocess.PIPE,
                            stderr=subprocess.STDOUT, text=True)
    log.write_text(result.stdout)
    compiled = source.with_suffix('.elc')
    if result.returncode or not compiled.is_file() or not compiled.stat().st_size:
        raise RuntimeError('Private bytecode compilation failed; see ' + str(log))


def stage_org_macs(root: Path, destination: Path, emacs: str) -> Path:
    vendor = root / 'vendor' / 'emacs-lisp'
    destination.mkdir(parents=True)
    for entry in vendor.iterdir():
        target = destination / entry.name
        if entry.name != 'org':
            target.symlink_to(entry.resolve(), target_is_directory=entry.is_dir())
            continue
        target.mkdir()
        for library in entry.iterdir():
            if library.name == 'org-macs.elc':
                continue
            if library.name == 'org-macs.el':
                # A real copy ensures GNU cannot resolve a source symlink and
                # publish the compiled companion into the vendor directory.
                shutil.copyfile(library, target / library.name)
            else:
                (target / library.name).symlink_to(
                    library.resolve(), target_is_directory=library.is_dir())
    source = destination / 'org' / 'org-macs.el'
    compile_private(source, emacs, destination.parent / 'org-macs-bytecompile.log')
    return destination


def stage_tramp(root: Path, destination: Path, emacs: str) -> Path:
    destination.mkdir(parents=True)
    source = destination / 'tramp.el'
    net = root / 'vendor/emacs-lisp/net'
    shutil.copyfile(net / source.name, source)
    compile_private(source, emacs, destination / 'bytecompile.log', (net,))
    return destination


if __name__ == '__main__':
    import argparse
    parser = argparse.ArgumentParser(description='Stage the private Tramp reload fixture')
    parser.add_argument('--root', type=Path, required=True)
    parser.add_argument('--destination', type=Path, required=True)
    parser.add_argument('--emacs', required=True)
    arguments = parser.parse_args()
    stage_tramp(arguments.root.resolve(), arguments.destination.resolve(), arguments.emacs)
