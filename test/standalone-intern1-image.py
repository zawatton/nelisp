#!/usr/bin/env python3
"""Exercise Linux intern image mapping and its sparse restore path."""
import argparse
import hashlib
import os
from pathlib import Path
import resource
import shutil
import struct
import subprocess
import tempfile
import time

FIXTURE = Path(__file__).with_suffix(".el")
FIXED_BASE = 0x200040000000
SLOT_BYTES = 1 << 24
RESULT = "INTERN1-PASS"


def run(binary, image, mode, **settings):
    env = dict(os.environ, INTERN1_MODE=mode, **settings)
    return subprocess.run(command(binary, image), env=env, text=True,
                          capture_output=True, timeout=300)


def command(binary, image):
    return [binary, "--cold-load-from", image, "--eval",
            "(nemacs-runtime-dump-reinit)", "--load", FIXTURE]


def checked(result):
    assert result.returncode == 0 and RESULT in result.stdout.splitlines(), (
        result.args, result.returncode, result.stdout, result.stderr)
    return result.stdout


def slot_mapping(pid):
    for line in Path(f"/proc/{pid}/maps").read_text().splitlines():
        span, flags, _, _, inode, *_ = line.split(maxsplit=5)
        start, stop = (int(word, 16) for word in span.split("-"))
        if start == FIXED_BASE and stop == start + SLOT_BYTES and flags == "rw-p":
            return int(inode)
    return None


def wait_ready(process, path, timeout=45):
    deadline = time.monotonic() + timeout
    while not path.exists():
        if process.poll() is not None:
            raise AssertionError(process.communicate())
        if time.monotonic() >= deadline:
            raise TimeoutError(path)
        time.sleep(0.02)


def private_mapping(binary, image, replacement, work, forced=False):
    active = work / ("relocated.dump" if forced else "private.dump")
    shutil.copyfile(image, active)
    inode = active.stat().st_ino
    with active.open("rb") as stream:
        original = hashlib.file_digest(stream, "sha256").digest()
    proceed = work / "proceed"
    proceed.unlink(missing_ok=True)
    processes = []
    try:
        for n in range(2):
            ready = work / f"ready-{n}"
            ready.unlink(missing_ok=True)
            env = dict(os.environ, INTERN1_MODE="hold", INTERN1_READY=str(ready),
                       INTERN1_CONTINUE=str(proceed), INTERN1_NAME=f"intern1-peer-{n}",
                       INTERN1_OTHER=f"intern1-peer-{1-n}")
            if forced:
                env["NELISP_COLD_FORCE_RELOCATE"] = "1"
            proc = subprocess.Popen(command(binary, active), env=env, text=True,
                                    stdout=subprocess.PIPE, stderr=subprocess.PIPE)
            processes.append(proc)
            wait_ready(proc, ready)
            mapped = slot_mapping(proc.pid)
            assert (mapped != inode if forced else mapped == inode), (forced, mapped, inode)
        with active.open("rb") as stream:
            assert hashlib.file_digest(stream, "sha256").digest() == original
        swap = work / "replacement.dump"
        shutil.copyfile(replacement, swap)
        os.replace(swap, active)
        if not forced:
            assert all(slot_mapping(proc.pid) == inode for proc in processes)
        proceed.touch()
        for proc in processes:
            out, err = proc.communicate(timeout=45)
            assert proc.returncode == 0 and RESULT in out.splitlines(), (out, err)
    finally:
        for proc in processes:
            if proc.poll() is None:
                proc.kill()
            proc.communicate()


def slot_records(image):
    """Check both encodings and retain each stable slot, pointer and prehash."""
    with image.open("rb") as stream:
        header = stream.read(112)
        heap, logical = struct.unpack_from("<2Q", header, 8)
        base, = struct.unpack_from("<Q", header, 56)
        content, slots_off, slot_bytes = struct.unpack_from("<3Q", header, 88)
        assert slot_bytes == SLOT_BYTES
        stream.seek(content + heap)
        sentinel, count = struct.unpack("<2Q", stream.read(16))
        assert sentinel == 1397773107 and count <= SLOT_BYTES // 16
        records = list(struct.iter_unpack("<3Q", stream.read(24 * count)))
        names = stream.read(logical - SLOT_BYTES)
        stream.seek(slots_off)
        slots = stream.read(SLOT_BYTES)
    assert len(records) == count and len(slots) == SLOT_BYTES
    assert sum(words != (0, 0) for words in struct.iter_unpack("<2Q", slots)) == count
    stable = {}
    for index, length, address in records:
        assert struct.unpack_from("<2Q", slots, index * 16) == (length, address)
        if length:
            offset = address - base - SLOT_BYTES
            name_length = (length & ~(1 << 62)) - 1
            assert 16 <= offset <= len(names) - name_length
            name = names[offset:offset + name_length]
            prehash, = struct.unpack_from("<Q", names, offset - 16)
            stable[index] = (length, address, name, prehash)
    return stable


def rejected(binary, image):
    result = subprocess.run([binary, "--cold-load-from", image, "--eval",
                             '(princ "LOADED")'], text=True, capture_output=True,
                            timeout=45)
    assert result.returncode == 1 and "LOADED" not in result.stdout
    assert "cold-load rejected" in result.stderr
    assert "not a dump file" in result.stderr


def implicit_fallback(binary, image, work):
    local = work / "fallback"
    local.mkdir(exist_ok=True)
    candidate = local / "nelisp"
    shutil.copy2(binary, candidate)
    shutil.copyfile(image, candidate.with_suffix(".cold"))
    result = subprocess.run([candidate, "--eval", '(princ "FELL-BACK")'],
                            capture_output=True, text=True, timeout=60,
                            env=dict(os.environ, NELISP_NO_RUNTIME_DUMP="1"))
    assert result.returncode == 0 and "FELL-BACK" in result.stdout, result.stderr
    assert "cold-load rejected" in result.stderr


def artifact_mapping(binary, artifact, work):
    local = work / "artifact"
    local.mkdir()
    executable = local / "nelisp"
    companion = executable.with_suffix(".artifact.cold")
    shutil.copy2(binary, executable)
    shutil.copyfile(artifact, companion)
    source = local / "hold.el"
    compiled = local / "hold.nelc"
    ready, proceed = local / "ready", local / "proceed"
    source.write_text(";;; -*- lexical-binding: t -*-\n(defun intern1-artifact () 42)\n")
    subprocess.run([executable, "compile-elisp-artifact", "--kind", "nelc",
                    "--input", source, "--output", compiled],
                   check=True, capture_output=True, timeout=120)
    form = (f'(progn (with-temp-file "{ready}") '
            f'(while (not (file-exists-p "{proceed}"))) '
            '(intern1-artifact))')
    inode = companion.stat().st_ino
    for intact in (True, False):
        if not intact:
            # Keep the exact extent and footer, and invalidate the seal by
            # changing one byte in the newly mapped section.
            with companion.open("r+b") as stream:
                stream.seek(-33, os.SEEK_END)
                byte = stream.read(1)[0]
                stream.seek(-1, os.SEEK_CUR)
                stream.write(bytes([byte ^ 1]))
        ready.unlink(missing_ok=True)
        proceed.unlink(missing_ok=True)
        with subprocess.Popen([executable, "eval-elisp-artifact", compiled, form],
                              text=True, stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE) as proc:
            try:
                wait_ready(proc, ready, timeout=120)
                mapped = slot_mapping(proc.pid)
                assert (mapped == inode) == intact, (intact, mapped, inode, proc.poll())
                proceed.touch()
                out, err = proc.communicate(timeout=45)
                assert proc.returncode == 0 and out.strip() == "42", (out, err)
            finally:
                if proc.poll() is None:
                    proc.kill()
                    proc.communicate()


def malformed_cases(binary, image, previous, work):
    with image.open("rb") as stream:
        header = stream.read(112)
    offset, length = struct.unpack_from("<2Q", header, 96)
    assert (length == SLOT_BYTES and offset % 4096 == 0
            and offset + length == image.stat().st_size)
    heap, = struct.unpack_from("<Q", header, 8)
    content, = struct.unpack_from("<Q", header, 88)
    malformed = work / "malformed.dump"
    for field, value, end in (
        (96, offset + 1, offset + length + 1),
        (96, offset - 4096, offset + length - 4096),
        (104, length - 4096, offset + length - 4096),
        (None, None, offset + length - 1),
        (None, None, offset + length + 1),
        (None, None, offset + length + 32),
        (content + heap + 16, 1 << 20, None),
    ):
        shutil.copyfile(image, malformed)
        with malformed.open("r+b") as stream:
            if field is not None:
                stream.seek(field)
                stream.write(struct.pack("<Q", value))
            if end is not None:
                stream.truncate(end)
        rejected(binary, malformed)
        implicit_fallback(binary, malformed, work)
    rejected(binary, previous)
    implicit_fallback(binary, previous, work)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, required=True)
    parser.add_argument("--image", type=Path, required=True)
    parser.add_argument("--previous", type=Path, required=True)
    parser.add_argument("--base", type=Path, required=True)
    parser.add_argument("--base-image", type=Path, required=True)
    parser.add_argument("--work-root", type=Path, required=True)
    args = parser.parse_args()
    cap = 8 * 1024**3
    soft, hard = resource.getrlimit(resource.RLIMIT_AS)
    if soft < 0 or soft > cap:
        resource.setrlimit(resource.RLIMIT_AS, (cap, hard))
    binary, image = args.binary.resolve(), args.image.resolve()
    with tempfile.TemporaryDirectory(prefix="intern1-", dir=args.work_root) as temp:
        work = Path(temp)
        current = image
        stable = slot_records(image)
        for n in range(1, 4):
            new = work / f"generation-{n}.dump"
            checked(run(binary, current, "generation", INTERN1_GENERATION=str(n),
                        INTERN1_OUTPUT=str(new)))
            new_slots = slot_records(new)
            assert stable.items() <= new_slots.items()
            if n == 2:
                assert len(new_slots) - len(stable) > 1 << 17
            stable = new_slots
            current = new
        checked(run(binary, current, "verify", INTERN1_GENERATION="3"))
        shifted = work / "shifted-writer.dump"
        checked(run(binary, current, "generation", INTERN1_GENERATION="4",
                    INTERN1_OUTPUT=str(shifted), NELISP_COLD_FORCE_RELOCATE="1"))
        checked(run(binary, shifted, "verify", INTERN1_GENERATION="4"))
        # The relocated writer uses new virtual addresses, then biases the
        # file back to the same fixed-base representation as its input.
        assert stable.items() <= slot_records(shifted).items()
        print("generation 1–3 and relocated writer: PASS", flush=True)
        private_mapping(binary, image, current, work)
        private_mapping(binary, image, current, work, forced=True)
        malformed_cases(binary, image, args.previous.resolve(), work)
        print("private mapping, rename, relocation, and invalid images: PASS", flush=True)
        artifact_mapping(binary, binary.with_suffix(".artifact.cold"), work)
        print("sealed artifact mapping and damaged seal fallback: PASS", flush=True)
        for mode in ("fork", "thread"):
            checked(run(binary, image, mode))
            print(f"{mode}: PASS", flush=True)
        assert checked(run(binary, image, "order")) == checked(
            run(args.base.resolve(), args.base_image.resolve(), "order"))
        print("r178 mapatoms order: PASS", flush=True)


if __name__ == "__main__":
    main()
