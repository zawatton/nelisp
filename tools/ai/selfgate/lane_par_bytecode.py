"""Compile the explicit Org bytecode load fixture without changing lazy loads."""
from pathlib import Path
import shutil
import subprocess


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
    result = subprocess.run(
        [emacs, '--batch', '-Q', '--eval',
         '(setq native-comp-jit-compilation nil)',
         '-f', 'batch-byte-compile', str(source)],
        stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
    (destination.parent / 'org-macs-bytecompile.log').write_text(result.stdout)
    compiled = source.with_suffix('.elc')
    if result.returncode or not compiled.is_file() or not compiled.stat().st_size:
        raise RuntimeError('Private org-macs bytecode compilation failed; see '
                           + str(destination.parent / 'org-macs-bytecompile.log'))
    return destination
