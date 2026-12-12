"""Make-free preparation for build-nemacs-dump.ps1 and Linux parity checks."""

import argparse
import json
import os
import re
import shutil
import subprocess
import sys
from pathlib import Path


ROOT = Path(__file__).resolve().parents[2]
VENDOR_PARTS = ("emacs-lisp", "staged-emacs-lisp", "emacs-etc")


def run(arguments, *, env=None, stdout=None):
    print(f"+ {arguments!a}", flush=True)
    return subprocess.run(arguments, cwd=ROOT, env=env, stdout=stdout,
                          stdin=subprocess.DEVNULL, check=True).stdout


def copy_tracked(destination, roots, *, strip_vendor=False):
    names = run(["git", "--no-optional-locks", "ls-files", "-z", "--", *roots],
                stdout=subprocess.PIPE).decode("utf-8").split("\0")
    for name in filter(None, names):
        relative = Path(name)
        source = ROOT / relative
        if source.is_file() and source.suffix.lower() not in {".elc", ".dll"}:
            if strip_vendor:
                relative = relative.relative_to("vendor")
            target = destination / relative
            target.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(source, target)


def make_value(makefile, name, syntax):
    assignment = re.search(rf"^{re.escape(name)}[ \t]*:?=[ \t]*(.+)$", makefile, re.M)
    value = assignment and re.fullmatch(syntax, assignment[1].strip())
    if not value:
        raise ValueError(f"Unsupported {name} definition in mk/emacs-lib.mk")
    return value


def require_file(path):
    if not path.is_file() or path.stat().st_size == 0:
        raise ValueError(f"Missing or empty file: {path}")


def check_source_inputs(makefile, vendor):
    # These Make prerequisites only invalidate a cached bundle. The isolated
    # build always regenerates it, and the builder itself selects the members.
    api = make_value(makefile, "NELISP_EMACS_API_SRC_FILES",
                     r"\$\(shell find (\S+) -type f -name '\*\.el' -print 2>/dev/null\)\s+(.+)")
    inputs = [path for path in ROOT.glob(api[1] + "/**/*.el") if path.is_file()]
    inputs.extend(ROOT / name for name in api[2].split())
    rule = re.search(r"^\$\(NEMACS_BOOTSTRAP_BUNDLE\): (.+)$", makefile, re.M)
    if not rule:
        raise ValueError("Missing bootstrap target in mk/emacs-lib.mk")
    vendor_prefix = "$(NELISP_BOOTSTRAP_VENDOR_ROOT)/"
    for name in rule[1].split():
        if name in {"$(NELISP_EMACS_API_SRC_FILES)", "$(NELISP_BOOTSTRAP_VENDOR_INPUTS)",
                    "$(NEMACS_BOOTSTRAP_BUNDLE).elc-inputs"}:
            continue
        if name.startswith(vendor_prefix):
            inputs.append(vendor / name[len(vendor_prefix):])
        elif "$" in name:
            raise ValueError(f"Unsupported bootstrap prerequisite: {name}")
        else:
            inputs.append(ROOT / name)
    for source in inputs:
        if not source.is_file():
            raise ValueError(f"Missing bootstrap prerequisite: {source}")
    print(f"Checked {len(inputs)} bootstrap source prerequisites", flush=True)


def record_bytecode(record, directories):
    paths = sorted(file.as_posix().encode("utf-8")
                   for directory in directories for file in directory.rglob("*.elc")
                   if file.is_file())
    contents = b"".join(path + b"\n" for path in paths)
    if not record.exists() or record.read_bytes() != contents:
        record.write_bytes(contents)


def build_bootstrap(work, emacs):
    vendor = work / "vendor-build"
    bundle = work / "nemacs-bootstrap.el"
    repl = work / "nemacs-bootstrap.repl"
    record = bundle.with_name(bundle.name + ".elc-inputs")
    bytecode = bundle.with_name(bundle.name + ".bytecode")
    bytecode_dirs = (vendor / "emacs-lisp", bytecode)
    makefile = (ROOT / "mk/emacs-lib.mk").read_text(encoding="utf-8").replace("\\\n", " ")
    check_source_inputs(makefile, vendor)

    batch = [emacs, "--batch", "-Q"]
    roots = run(batch + ["--eval", '(unless (equal emacs-version "31.1") '
                         '(error "GNU Emacs 31.1 required, got %s" emacs-version))',
                         "-L", "./packages/nelisp-pkg/src", "-l", "./scripts/doc211-source-roots.el"],
                env=dict(os.environ, DOC211_SOURCE_ROOTS_PRINT="1"), stdout=subprocess.PIPE)
    package_dirs = [path for path in roots.decode("utf-8").replace("\\", "/").splitlines()
                    if re.fullmatch(r"packages/.+/src", path)]
    if not package_dirs:
        raise ValueError("doc211-source-roots.el returned no package source directories")
    # Preserve the -L ordering (including the repeated src) from NELISP_LOAD_PATH.
    load_path = [argument for path in [*package_dirs, "src", "src"]
                 for argument in ("-L", "./" + path)]

    lazy = make_value(makefile, "NELISP_LAZY_GNU_BYTECODE",
                      r"\$\(addprefix \$\(NELISP_BOOTSTRAP_VENDOR_ROOT\)/emacs-lisp/,\s*([\w/ .\t-]+)\)")
    for name in lazy[1].split():
        compiled = vendor / "emacs-lisp" / name
        if compiled.suffix != ".elc":
            raise ValueError(f"Expected an .elc target in NELISP_LAZY_GNU_BYTECODE: {name}")
        source = compiled.with_suffix(".el")
        require_file(source)
        run(batch + ["-f", "batch-byte-compile", source.as_posix()])
        require_file(compiled)

    record_bytecode(record, bytecode_dirs)
    command = batch + ["-L", "scripts", *load_path, *load_path]
    for variable, path in (("output-file", bundle), ("repl-output-file", repl),
                           ("repo-root", ROOT)):
        value = json.dumps(path.as_posix(), ensure_ascii=False)
        command += ["--eval", f"(setq nelisp-bootstrap-{variable} {value})"]
    # The generator invokes a fresh Emacs for its bytecode, including the
    # early and late subsets of staged subr.el. It leaves staged subr.el intact.
    run(command + ["-l", "scripts/build-nelisp-bootstrap.el", "-f", "nelisp-bootstrap-build-batch"],
        env=dict(os.environ, NELISP_BOOTSTRAP_VENDOR_DIR=vendor.as_posix()))
    require_file(bundle)
    require_file(repl)
    require_file(bytecode / "vendor/staged-emacs-lisp/subr.elc")
    record_bytecode(record, bytecode_dirs)
    times = bundle.stat()
    os.utime(record, ns=(times.st_atime_ns, times.st_mtime_ns))


def stage_dist(work):
    dist = work / "dist"
    preloads = sorted((ROOT / "scripts").glob("nemacs-runtime-*-preload.el"))
    if not preloads:
        raise ValueError("Missing nemacs-runtime-*-preload.el scripts")
    for name in ("bin/nemacs-win32.cmd", "bin/nemacs-win32-start.el",
                 "scripts/nemacs-win32-image.el", "scripts/nemacs-runtime-dump-reinit.el",
                 *(path.relative_to(ROOT) for path in preloads)):
        target = dist / name
        target.parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(ROOT / name, target)
    for name in ("nemacs-bootstrap.el", "nemacs-bootstrap.repl"):
        shutil.copyfile(work / name, dist / name)
    copy_tracked(dist, ["lisp", "packages", "src"])
    for part in VENDOR_PARTS:
        source = work / "vendor-build" / part
        if source.is_dir():
            shutil.copytree(source, dist / "vendor" / part)
    (dist / "vendor/emacs-etc").mkdir(parents=True, exist_ok=True)


def compile_cc_fonts(work, emacs):
    relative = Path("emacs-lisp/progmodes/cc-fonts.el")
    vendor = work / "vendor-build"
    run([emacs, "--batch", "-Q", "-L", (vendor / "emacs-lisp").as_posix(),
         "-f", "batch-byte-compile", (vendor / relative).as_posix()])
    compiled = relative.with_suffix(".elc")
    require_file(vendor / compiled)
    shutil.copyfile(vendor / compiled, work / "dist/vendor" / compiled)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("step", choices=("vendor", "bootstrap", "stage", "cc-fonts"))
    parser.add_argument("work", type=Path)
    parser.add_argument("--emacs", default="emacs")
    args = parser.parse_args()
    work = args.work.resolve()
    if args.step == "vendor":
        copy_tracked(work / "vendor-build", ["vendor/" + part for part in VENDOR_PARTS],
                     strip_vendor=True)
    elif args.step == "bootstrap":
        build_bootstrap(work, args.emacs)
    elif args.step == "stage":
        stage_dist(work)
    else:
        compile_cc_fonts(work, args.emacs)


if __name__ == "__main__":
    try:
        main()
    except (OSError, ValueError, subprocess.CalledProcessError) as error:
        sys.exit(str(error))
