"""Build and inspect the version 1 NeLisp application overlay."""

import hashlib
import os
from pathlib import Path
import re

MAGIC = b"NLAPP01\n"
SOURCE = b"00000001"
PREFIX_SIZE = 96
FOOTER_SIZE = 160
MAX_SOURCE_BYTES = 16 * 1024 * 1024
LINUX = "linux-x86_64"
WINDOWS = "windows-x86_64"
ELF_MAGIC = b"\x7fELF\x02\x01\x01"
ELF_MACHINE = b"\x02\x00\x3e\x00"


def is_linux_executable(data):
    return data[:7] == ELF_MAGIC and data[16:20] == ELF_MACHINE


def verified_runtime(path):
    """Read a provisioned runtime and check the distribution's SHA-256."""
    data = path.read_bytes()
    expected = Path(str(path) + ".sha256").read_text(encoding="ascii").strip()
    if not re.fullmatch(r"[0-9a-f]{64}", expected):
        raise ValueError(f"invalid application runtime checksum: {path}")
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
        path = installed if installed.is_file() else root / "target" / name
    if release:
        name = path.stem + "-release.exe" if windows else path.name + "-release"
        path = path.with_name(name)
    if not path.is_file():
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
