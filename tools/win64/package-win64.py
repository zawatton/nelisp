#!/usr/bin/env python3
"""Package a verified Win64 GUI build run as a portable ZIP.

Usage: package-win64.py RUN_DIR OUTPUT_ZIP DLL_DIR SOURCE_TAR

RUN_DIR is a run directory written by tools/ai/win32-gui-regression.sh from
this checkout; its stock smoke must have passed.  The ZIP contains the fresh
PE, GUI DLL and stock runtime image from that run, the launcher and README
from tools/win64/, LICENSE, and BUILD-INFO.txt recording the source revision
the run was built from.  Wine-only test files (winsqlite3.dll) are refused.
DLL_DIR is the output of tools/win64/fetch-gnutls-dlls.sh: the DLLs go to
bin/, their licence texts and a list of versions and source to licenses/.
SOURCE_TAR is OUTPUT-dll-sources.tar, made by fetch-dll-sources.sh; it is
checked and written beside the ZIP, and the notice in the ZIP names it.
Normally invoked by tools/win64/build-win64-zip.sh.
"""
from datetime import datetime, timezone
from hashlib import file_digest, sha256
from json import loads
from pathlib import Path
from shutil import copyfile
from subprocess import check_call, check_output
from sys import argv, executable
from zipfile import ZIP_DEFLATED, ZipFile

SHIPPED_DIRECTORIES = ("bin", "lisp", "packages", "scripts", "src",
                       "standalone-compat", "vendor")
REQUIRED_MEMBERS = ("bin/nelisp.exe", "bin/nelisp.exe.cold",
                    "bin/nemacs-win32.dump",
                    "bin/nelisp-win32-gui.dll", "bin/nemacs-win32.cmd",
                    "bin/nemacs-win32-start.el")
PASS_MARKER = "WIN32-GUI PASS build stock-image launcher"


def git(root, *args):
    return check_output(["git", "-C", str(root), *args], text=True)


def source_identity(root):
    """Return the checkout's revision, branch and local-change summary."""
    head = git(root, "rev-parse", "HEAD").strip()
    branch = git(root, "rev-parse", "--abbrev-ref", "HEAD").strip()
    describe = git(root, "describe", "--always", "--dirty", "--tags").strip()
    status = [entry for entry in git(
        root, "status", "--porcelain", "-z", "--untracked-files=all").split("\0") if entry]
    diff = check_output(["git", "-C", str(root), "diff", "--binary", "HEAD"])
    untracked = sorted(line[3:] for line in status if line.startswith("?? "))
    digest = sha256(diff)
    for name in untracked:
        digest.update(name.encode() + b"\0" + (root / name).read_bytes())
    return {
        "source_revision": head,
        "source_branch": branch,
        "source_describe": describe,
        "source_dirty": bool(status),
        "source_changes": [line[3:] for line in status],
        "source_changes_sha256": digest.hexdigest() if status else "",
    }


def table(path):
    return [line.split("\t") for line in path.read_text(encoding="utf-8").splitlines()
            if line and not line.startswith("#")]


def third_party(tools, directory, archive_name, archive_sha):
    """Return the (member, bytes) pairs of the DLLs and their legal texts."""
    packages = table(tools / "gnutls-dlls.tsv")
    sources = {row[0]: row for row in table(tools / "gnutls-sources.tsv")}
    members, listing = [], []
    for package, version, _, licence, dlls in packages:
        for dll in dlls.split():
            members.append((f"bin/{dll}", (directory / dll).read_bytes()))
        texts = sorted(file for file in (directory / "licenses" / package).rglob("*")
                       if file.is_file())
        if not texts:
            raise SystemExit(f"No licence text for {package} in {directory}")
        members += [(f"licenses/{file.relative_to(directory / 'licenses').as_posix()}",
                     file.read_bytes()) for file in texts]
        _, base, url = sources[package][:3]
        listing += ["", f"{package} {version}", f"  licence: {licence}",
                    f"  files: {dlls}",
                    "  source: https://repo.msys2.org/mingw/sources/"
                    f"mingw-w64-{base}-{version}.src.tar.zst"]
        if url != "-":
            listing.append(f"  upstream release: {url}")
    notice = (tools / "SOURCE-OFFER.txt.in").read_text(encoding="ascii")
    notice = notice.replace("@ARCHIVE@", archive_name).replace("@SHA256@", archive_sha)
    text = notice + "\n".join(listing) + "\n"
    members.append(("licenses/DLL-SOURCE.txt", text.replace("\n", "\r\n").encode()))
    return members


def main():
    if len(argv) != 5:
        raise SystemExit(__doc__)
    run, output = Path(argv[1]).resolve(), Path(argv[2]).resolve()
    root = Path(__file__).resolve().parents[2]
    if output.exists():
        raise SystemExit(f"Output already exists: {output}")
    sources = Path(argv[4]).resolve()
    beside = output.with_name(output.stem + "-dll-sources.tar")
    if sources.name != beside.name or not sources.is_file():
        raise SystemExit(f"Need the DLL source archive {beside.name}, got {sources}")
    if beside.exists() and beside != sources:
        raise SystemExit(f"Output already exists: {beside}")
    check_call([executable, "-I", str(root / "tools/win64/check-dll-sources.py"), str(sources)])
    with sources.open("rb") as file:
        sources_sha = file_digest(file, "sha256").hexdigest()
    identity = source_identity(root)
    extra = third_party(root / "tools/win64", Path(argv[3]).resolve(),
                        beside.name, sources_sha)

    stock_result = (run / "result.log").read_text(encoding="utf-8")
    if PASS_MARKER not in stock_result:
        raise SystemExit(f"The Win64 stock build in {run} has no passing result")
    dist = run / "wine-prefix" / "drive_c" / "NeLisp"
    for directory in SHIPPED_DIRECTORIES:
        if not (dist / directory).is_dir():
            raise SystemExit(f"Missing shipped directory: {dist / directory}")
    shipped = sorted(
        file for directory in SHIPPED_DIRECTORIES
        for file in (dist / directory).rglob("*") if file.is_file())
    if any(file.is_symlink() for file in shipped):
        raise SystemExit("The distribution contains symbolic links")
    if any(file.name.lower() == "winsqlite3.dll" for file in shipped):
        raise SystemExit("The Wine-only SQLite test DLL leaked into the distribution")

    exe = dist / "bin/nelisp.exe"
    with exe.open("rb") as file:
        if file.read(2) != b"MZ":
            raise SystemExit("bin/nelisp.exe is not a PE file")
        file.seek(0)
        pe_sha = file_digest(file, "sha256").hexdigest()
    metadata = loads((dist / "bin/nelisp.exe.version.json").read_text(encoding="utf-8"))
    if metadata.get("target") != "x86_64-windows":
        raise SystemExit(f"Unexpected PE target: {metadata}")
    if metadata.get("binary_sha256") != pe_sha:
        raise SystemExit("PE metadata does not describe this executable")
    if metadata.get("source_revision") != identity["source_revision"]:
        raise SystemExit(
            f"The run was built from {metadata.get('source_revision')}, "
            f"but this checkout is at {identity['source_revision']}")
    run_mtime = (run / "result.log").stat().st_mtime
    newer = [name for name in identity["source_changes"]
             if (root / name).is_file() and (root / name).stat().st_mtime > run_mtime
             and not name.startswith(("tools/win64/", "docs/"))]
    if newer:
        raise SystemExit("Sources changed after the build run: " + ", ".join(newer))

    tools = root / "tools/win64"
    revision = identity["source_revision"] + ("-dirty" if identity["source_dirty"] else "")
    readme = (tools / "README.txt.in").read_text(encoding="ascii").replace(
        "@SOURCE_REVISION@", revision)
    lines = [
        "NeLisp Win64 GUI build information",
        f"source_revision: {identity['source_revision']}",
        f"source_branch: {identity['source_branch']}",
        f"source_describe: {identity['source_describe']}",
        f"source_dirty: {'yes' if identity['source_dirty'] else 'no'}",
    ]
    if identity["source_dirty"]:
        lines.append(f"source_changes_sha256: {identity['source_changes_sha256']}")
        lines += [f"source_change: {name}" for name in identity["source_changes"]]
    lines += [
        f"pe_version: {metadata.get('version', '')}",
        f"pe_sha256: {pe_sha}",
        f"target: {metadata['target']}",
        f"build_run: {run.name}",
        f"packaged_utc: {datetime.now(timezone.utc).strftime('%Y-%m-%dT%H:%M:%SZ')}",
    ]
    build_info = "\r\n".join(lines) + "\r\n"

    output.parent.mkdir(parents=True, exist_ok=True)
    partial = output.with_name(output.name + ".partial")
    partial.unlink(missing_ok=True)
    with ZipFile(partial, "x", compression=ZIP_DEFLATED, compresslevel=6) as archive:
        archive.write(tools / "Start NeLisp.cmd", "NeLisp/Start NeLisp.cmd")
        archive.writestr("NeLisp/README.txt", readme)
        archive.writestr("NeLisp/BUILD-INFO.txt", build_info)
        archive.write(root / "LICENSE", "NeLisp/LICENSE")
        for file in shipped:
            archive.write(file, f"NeLisp/{file.relative_to(dist).as_posix()}")
        for member, data in extra:
            archive.writestr(f"NeLisp/{member}", data)
    with ZipFile(partial) as archive:
        if archive.testzip() is not None:
            raise SystemExit("ZIP self-test failed")
        if sha256(archive.read("NeLisp/bin/nelisp.exe")).hexdigest() != pe_sha:
            raise SystemExit("ZIP PE differs from the built PE")
        for member in REQUIRED_MEMBERS:
            if archive.read("NeLisp/" + member) != (dist / member).read_bytes():
                raise SystemExit(f"ZIP member differs: {member}")
        for member, data in extra:
            if archive.read("NeLisp/" + member) != data:
                raise SystemExit(f"ZIP member differs: {member}")
        names = archive.namelist()
        if len(names) != len(set(names)):
            raise SystemExit("ZIP contains duplicate members")
        added = [archive.getinfo("NeLisp/" + member) for member, _ in extra]
        print(f"DLLs and legal texts: {sum(i.compress_size for i in added)} bytes packed, "
              f"{sum(i.file_size for i in added)} unpacked")
        if any(name.lower().endswith("winsqlite3.dll") for name in names):
            raise SystemExit("ZIP contains the Wine-only SQLite test DLL")
        count = len(names)
    if beside != sources:
        copyfile(sources, beside)
    partial.rename(output)
    with output.open("rb") as file:
        digest = file_digest(file, "sha256").hexdigest()
    print(f"{digest}  {output}")
    print(f"{sources_sha}  {beside}")
    print(f"{output.stat().st_size} bytes; {count} files; source {revision}; PE SHA-256 {pe_sha}")


if __name__ == "__main__":
    main()
