#!/usr/bin/env python3
"""Share one standalone reader between CI jobs.

  ci-prebuilt.py pack TARGET [--reads LOG]   builder: stage ./prebuilt/
  ci-prebuilt.py finalize TARGET             consumer: after the download
  ci-prebuilt.py verify TARGET               consumer: instead of any build

A job with NELISP_STANDALONE_PREBUILT=TARGET never builds the default reader:
the stamp tool and the platform scripts call `verify', which fails when the
download is missing, comes from other sources or no longer matches.

`finalize' does what only the target host can do for a cross-built reader:
sign it (macOS) and dump the cold and boot images.
"""
import hashlib
import json
import os
import re
import shutil
import subprocess
import sys

MANIFEST = "target/nelisp-prebuilt.json"
LOCAL = "target/nelisp-prebuilt.local.json"
# Verified copies made by `finalize'; `verify' restores companion files from them.
KEEP = "target/nelisp-prebuilt.keep"
SOURCES = ["lisp", "src", "scripts", "vendor", "packages", "templates",
           "standalone-compat", "Makefile"]
# NELISP_* variables that cannot change the built reader.
HARMLESS = {"NELISP_BUILD_EMACS", "NELISP_BUILD_BACKTRACE",
            "NELISP_STANDALONE_PREBUILT", "NELISP_STANDALONE_TARGET",
            "NELISP_STANDALONE_JOBS", "NELISP_STANDALONE_JOB_WRAPPER",
            "NELISP_STANDALONE_RUN_EMACS",
            "NELISP_NO_RUNTIME_DUMP",
            "NELISP_TEST_SHARD", "NELISP_SUBSTRATE_PARITY_JOBS",
            "NELISP_GATE_DIR", "NELISP_CHECK_SKIP", "NELISP_BIN",
            "NELISP_CI_COMPILER", "NELISP_HOST_EMACS",
            "NELISP_SERVICE_RETIREMENT_METRICS",
            "NELISP_WINDOWS_NATIVE_DEADLINE"}
HARMLESS_PREFIXES = ("NELISP_GATE_MUTATION_", "NELISP_FUZZ_")
DEFAULT_SOURCE = "(+ 40 2)"


def fail(msg):
    print("standalone-reader: PREBUILT REJECTED: %s" % msg, file=sys.stderr)
    sys.exit(1)


def binary_name(target):
    return "nelisp.exe" if target.startswith("windows") else "nelisp"


def sha(path):
    with open(path, "rb") as f:
        data = f.read()
    if path.endswith(".nelc.manifest.el"):
        # Only timestamps change when a variant build rewrites this file.
        data = re.sub(rb" :(mtime|ctime) (\([^()]*\)|nil|-?[0-9]+)", b"", data)
    return hashlib.sha256(data).hexdigest()


def git(*args):
    return subprocess.check_output(("git",) + args, text=True).strip()


def clean_head():
    head = git("rev-parse", "HEAD")
    present = [p for p in SOURCES if os.path.exists(p)]
    dirty = git("status", "--porcelain", "--", *present)
    if dirty:
        fail("the source tree differs from HEAD:\n" + dirty[:600])
    return head


def nelisp_env():
    env = {k: v for k, v in os.environ.items()
           if k.startswith("NELISP_") and k not in HARMLESS
           and not k.startswith(HARMLESS_PREFIXES)}
    if env.get("NELISP_SRC") == DEFAULT_SOURCE:
        del env["NELISP_SRC"]
    return env


def pack(target, reads_log):
    out = "prebuilt"
    shutil.rmtree(out, ignore_errors=True)
    names = []
    for entry in sorted(os.listdir("target")):
        path = os.path.join("target", entry)
        if not entry.startswith("nelisp") or entry.endswith(".job-start"):
            continue
        if os.path.isfile(path):
            names.append(entry)
        elif entry == "nelisp-boot-image":
            for root, _, files in os.walk(path):
                names += [os.path.relpath(os.path.join(root, f), "target")
                          .replace(os.sep, "/") for f in files]
    if binary_name(target) not in names:
        fail("no target/%s to pack" % binary_name(target))
    for name in names:
        dest = os.path.join(out, name)
        os.makedirs(os.path.dirname(dest), exist_ok=True)
        shutil.copyfile(os.path.join("target", name), dest)
    reads = []
    if reads_log:
        root = os.path.abspath(".") + os.sep
        with open(reads_log, encoding="utf-8") as f:
            for line in set(f.read().splitlines()):
                if line.startswith(root) and os.path.isfile(line):
                    rel = line[len(root):].replace(os.sep, "/")
                    if not rel.startswith("target/"):
                        reads.append(rel)
        if not reads:
            fail("the build read log %s lists no repository file" % reads_log)
    manifest = {"target": target, "head": clean_head(), "env": nelisp_env(),
                "reads": sorted(reads),
                "files": {n: sha(os.path.join("target", n)) for n in names}}
    with open(os.path.join(out, os.path.basename(MANIFEST)), "w") as f:
        json.dump(manifest, f, indent=1, sort_keys=True)
    print("standalone-reader: packed %s, %d files, HEAD %s, binary sha256 %s"
          % (target, len(names), manifest["head"][:12],
             manifest["files"][binary_name(target)][:12]))


def load(target):
    try:
        with open(MANIFEST, encoding="utf-8") as f:
            manifest = json.load(f)
    except (OSError, ValueError) as e:
        fail("cannot read %s: %s" % (MANIFEST, e))
    if manifest["target"] != target:
        fail("artifact is for %s, wanted %s" % (manifest["target"], target))
    head = clean_head()
    if manifest["head"] != head:
        fail("stale: built from %s, this tree is %s" % (manifest["head"], head))
    env = nelisp_env()
    if env != manifest["env"]:
        keys = sorted(k for k in set(env) | set(manifest["env"])
                      if env.get(k) != manifest["env"].get(k))
        fail("build variables differ from the builder: " + ", ".join(keys))
    return manifest


def check_files(files):
    for name, want in sorted(files.items()):
        path = os.path.join("target", name)
        if not os.path.isfile(path):
            fail("missing %s" % path)
        if sha(path) != want:
            fail("%s changed" % path)


def restore_companions(target, files):
    """Put back companion files that a gate removed or rewrote.

    A gate may delete a cache next to the reader (the performance gate removes
    the enable marker) and expect the next `make standalone-reader' to bring it
    back, as a build would.  The binary is never restored: a changed or missing
    reader stays an error."""
    for name, want in sorted(files.items()):
        path = os.path.join("target", name)
        if name == binary_name(target) \
           or (os.path.isfile(path) and sha(path) == want):
            continue
        kept = os.path.join(KEEP, name)
        if not os.path.isfile(kept) or sha(kept) != want:
            fail("%s is missing or changed and has no verified copy" % path)
        os.makedirs(os.path.dirname(path), exist_ok=True)
        shutil.copyfile(kept, path)
        print("standalone-reader: restored %s from the shared artifact" % path)


def verify(target):
    manifest = load(target)
    try:
        with open(LOCAL, encoding="utf-8") as f:
            local = json.load(f)
    except (OSError, ValueError):
        fail("the download was not finalized (no %s)" % LOCAL)
    if local["head"] != manifest["head"]:
        fail("%s belongs to another artifact" % LOCAL)
    restore_companions(target, local["files"])
    check_files(local["files"])
    print("standalone-reader: using the shared prebuilt %s reader "
          "(HEAD %s, binary sha256 %s)"
          % (target, manifest["head"][:12],
             local["files"][binary_name(target)][:12]))


def finalize(target):
    manifest = load(target)
    check_files(manifest["files"])
    binary = os.path.abspath(os.path.join("target", binary_name(target)))
    os.chmod(binary, 0o755)
    if target.startswith("macos"):
        subprocess.check_call(["codesign", "-f", "-s", "-", binary])
    files = dict(manifest["files"])
    cold = binary_name(target) + ".cold"
    if cold not in files:
        emacs = os.environ.get("NELISP_BUILD_EMACS") or "emacs"
        path = binary.replace("\\", "/")
        env = dict(os.environ, NELISP_STANDALONE_TARGET=target,
                   NELISP_NO_RUNTIME_DUMP="1")
        subprocess.check_call(
            [emacs, "--batch", "-Q", "-L", "lisp", "-L", "src", "-L", "scripts",
             "--eval", "(setq load-prefer-newer t)",
             "-l", "nelisp-standalone-build", "--eval",
             '(progn (nelisp-standalone--build-cold-image "%s")'
             ' (nelisp-standalone--build-substrate-image "%s"))'
             % (path, path)], env=env)
        if not os.path.isfile(binary + ".cold"):
            fail("the cold image was not written")
        for entry in os.listdir("target"):
            if entry.startswith(binary_name(target) + ".") \
               and entry.endswith(".cold"):
                files[entry] = None
    files = {n: sha(os.path.join("target", n)) for n in files}
    shutil.rmtree(KEEP, ignore_errors=True)
    for name in files:
        kept = os.path.join(KEEP, name)
        os.makedirs(os.path.dirname(kept), exist_ok=True)
        shutil.copyfile(os.path.join("target", name), kept)
    with open(LOCAL, "w") as f:
        json.dump({"head": manifest["head"], "files": files}, f)
    verify(target)


def main(argv):
    if len(argv) >= 2 and argv[0] == "pack":
        reads = argv[3] if len(argv) == 4 and argv[2] == "--reads" else None
        pack(argv[1], reads)
    elif len(argv) == 2 and argv[0] == "finalize":
        finalize(argv[1])
    elif len(argv) == 2 and argv[0] == "verify":
        verify(argv[1])
    else:
        sys.exit(__doc__)


if __name__ == "__main__":
    main(sys.argv[1:])
