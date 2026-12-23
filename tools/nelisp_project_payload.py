"""Build and inspect the version 1 NeLisp application overlay."""

import hashlib
import os
from pathlib import Path
import re
import struct
import sys

MAGIC = b"NLAPP01\n"
SOURCE = b"00000001"
PREFIX_SIZE = 96
FOOTER_SIZE = 160
MAX_SOURCE_BYTES = 16 * 1024 * 1024
LINUX = "linux-x86_64"
WINDOWS = "windows-x86_64"
ELF_MAGIC = b"\x7fELF\x02\x01\x01"
ELF_MACHINE = b"\x02\x00\x3e\x00"
DELTA_MAGIC = b"NLDLT01\n"
DELTA_SPAN = struct.Struct("<II")
DELTA_LITERAL = 0xFFFFFFFF
MAX_RUNTIME_BYTES = 128 * 1024 * 1024


def is_linux_executable(data):
    return data[:7] == ELF_MAGIC and data[16:20] == ELF_MACHINE


def delta_path(path):
    return path.with_name(path.name + ".delta")


def restore_runtime(base, delta):
    """Apply the bundle's copy/literal spans to its exact base image."""
    if not delta.startswith(DELTA_MAGIC):
        raise ValueError("invalid application runtime delta header")
    image = bytearray()
    cursor = len(DELTA_MAGIC)
    while cursor < len(delta):
        if len(delta) - cursor < DELTA_SPAN.size:
            raise ValueError("truncated application runtime delta span")
        offset, length = DELTA_SPAN.unpack_from(delta, cursor)
        cursor += DELTA_SPAN.size
        if not 0 < length <= MAX_RUNTIME_BYTES - len(image):
            raise ValueError("invalid application runtime delta length")
        if offset == DELTA_LITERAL:
            if length > len(delta) - cursor:
                raise ValueError("truncated application runtime delta literal")
            image.extend(delta[cursor:cursor + length])
            cursor += length
        else:
            if offset + length > len(base):
                raise ValueError("application runtime delta copy is out of bounds")
            image.extend(base[offset:offset + length])
    return bytes(image)


def runtime_delta(base, image):
    """Encode reusable byte ranges and unmatched literals for the archive."""
    if max(len(base), len(image)) > MAX_RUNTIME_BYTES:
        raise ValueError("application runtime exceeds the delta size limit")
    width = 16
    anchors = {}
    for offset in range(0, len(base) - width + 1, width):
        anchors.setdefault(base[offset:offset + width], offset)

    delta = bytearray(DELTA_MAGIC)
    position = literal = 0
    while position <= len(image) - width:
        match = anchors.get(image[position:position + width])
        if match is None:
            position += 1
            continue
        while position > literal and match > 0 and base[match - 1] == image[position - 1]:
            position -= 1
            match -= 1
        if position > literal:
            delta.extend(DELTA_SPAN.pack(DELTA_LITERAL, position - literal))
            delta.extend(image[literal:position])
        limit = min(len(base) - match, len(image) - position)
        size = width
        while size + 64 <= limit and base[match + size:match + size + 64] == image[position + size:position + size + 64]:
            size += 64
        while size < limit and base[match + size] == image[position + size]:
            size += 1
        delta.extend(DELTA_SPAN.pack(match, size))
        position += size
        literal = position
    if literal < len(image):
        delta.extend(DELTA_SPAN.pack(DELTA_LITERAL, len(image) - literal))
        delta.extend(image[literal:])
    return bytes(delta)


def bundle_runtime_deltas(directory):
    """Replace the two archived templates with equivalent deltas."""
    base = (directory / "nelisp-runtime").read_bytes()
    paths = [directory / name for name in ("nelisp-app-runtime", "nelisp-app-runtime-release")]
    for path in paths:
        image = verified_runtime(path)
        delta = runtime_delta(base, image)
        if restore_runtime(base, delta) != image:
            raise ValueError(f"application runtime delta did not round-trip: {path}")
        delta_path(path).write_bytes(delta)
        base = image
    for path in paths:
        path.unlink()


def verified_runtime(path):
    """Read a provisioned runtime and check the distribution's SHA-256."""
    expected = Path(str(path) + ".sha256").read_text(encoding="ascii").strip()
    if not re.fullmatch(r"[0-9a-f]{64}", expected):
        raise ValueError(f"invalid application runtime checksum: {path}")
    if path.is_file():
        data = path.read_bytes()
    else:
        if path.name == "nelisp-app-runtime-release":
            base = verified_runtime(path.with_name("nelisp-app-runtime"))
        elif path.name == "nelisp-app-runtime":
            base = path.with_name("nelisp-runtime").read_bytes()
        else:
            raise ValueError(f"no prebuilt application runtime at {path}")
        data = restore_runtime(base, delta_path(path).read_bytes())
    if hashlib.sha256(data).hexdigest() != expected:
        raise ValueError(f"application runtime checksum mismatch: {path}")
    if b"NeLisp application payload checksum mismatch" not in data:
        raise ValueError(f"runtime lacks the v1 application payload loader: {path}")
    return data


def runtime_path(root, release, target):
    windows = target == WINDOWS
    override = os.environ.get("NELISP_WINDOWS_RUNTIME" if windows else "NELISP_APP_RUNTIME")
    if override:
        path = Path(override).expanduser().resolve()
    else:
        name = "nelisp-app-runtime.exe" if windows else "nelisp-app-runtime"
        installed = root / "libexec" / name
        path = installed if (installed.is_file() or delta_path(installed).is_file()) else root / "target" / name
    if release:
        name = path.stem + "-release.exe" if windows else path.name + "-release"
        path = path.with_name(name)
    if not (path.is_file() or delta_path(path).is_file()):
        if windows:
            raise ValueError(f"no prebuilt Win64 application runtime at {path}; set NELISP_WINDOWS_RUNTIME")
        raise ValueError(f"no prebuilt application runtime at {path}; run make project-runtime or set NELISP_APP_RUNTIME")
    return path


def pack(runtime, source, debug_digest=""):
    if not 0 < len(source) <= MAX_SOURCE_BYTES:
        raise ValueError("application payload must be between 1 byte and 16 MiB")
    debug = debug_digest.encode("ascii") if debug_digest else b"0" * 64
    if not re.fullmatch(rb"[0-9a-f]{64}", debug):
        raise ValueError("invalid debug map digest")
    prefix = MAGIC + SOURCE + f"{len(source):016x}".encode("ascii") + debug
    return runtime + source + prefix + hashlib.sha256(prefix + source).hexdigest().encode("ascii")


def unpack(binary):
    """Verify a payload before returning its source and debug map digest."""
    footer = binary[-FOOTER_SIZE:]
    if len(footer) != FOOTER_SIZE or footer[:16] != MAGIC + SOURCE:
        raise ValueError("missing or unsupported NeLisp application payload")
    if not re.fullmatch(rb"[0-9a-f]{144}", footer[16:]):
        raise ValueError("invalid NeLisp application footer")
    length = int(footer[16:32], 16)
    if not 0 < length <= MAX_SOURCE_BYTES or len(binary) <= length + FOOTER_SIZE:
        raise ValueError("invalid NeLisp application payload length")
    source = binary[-FOOTER_SIZE - length:-FOOTER_SIZE]
    if footer[PREFIX_SIZE:] != hashlib.sha256(footer[:PREFIX_SIZE] + source).hexdigest().encode("ascii"):
        raise ValueError("NeLisp application payload checksum mismatch")
    return source, footer[32:PREFIX_SIZE]


if __name__ == "__main__":
    bundle_runtime_deltas(Path(sys.argv[1]))
