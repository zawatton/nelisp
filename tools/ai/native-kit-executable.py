#!/usr/bin/env python3
"""Stream-check a pure move, deriving checksum slots from ELF literal symbols.

No caller offsets are accepted. Source lists use the builder's nonrecursive
src/lisp/scripts census and exact Lisp serialization. Run under the 8 GiB cap.
"""
import hashlib
import json
import mmap
import os
import subprocess
from pathlib import Path
import re
import struct


def source_identity(root):
    rows = [[p.relative_to(root).as_posix(), hashlib.sha256(p.read_bytes()).hexdigest()]
            for directory in ('src', 'lisp', 'scripts')
            for p in sorted((root / directory).glob('*.el'))]
    p = root / 'vendor/staged-emacs-lisp/subr.el'
    rows.append([p.relative_to(root).as_posix(), hashlib.sha256(p.read_bytes()).hexdigest()])
    preimage = '(' + ' '.join('("%s" "%s")' % tuple(row) for row in rows) + ')'
    return dict(sources=rows, preimage=preimage,
                identity=hashlib.sha256(preimage.encode()).hexdigest())


def symbols(d):
    if d[:6] != b'\x7fELF\x02\x01':
        raise ValueError('requires ELF64 little endian')
    shoff = struct.unpack_from('<Q', d, 40)[0]
    size, count = struct.unpack_from('<HH', d, 58)
    sections = [struct.unpack_from('<IIQQQQIIQQ', d, shoff+i*size) for i in range(count)]
    out = {}
    for section in sections:
        if section[1] != 2:
            continue
        strings = sections[section[6]]
        for off in range(section[4], section[4]+section[5], section[9]):
            name, info, _, index, value, extent = struct.unpack_from('<IBBHQQ', d, off)
            if not index or index >= count or info & 15 != 1:
                continue
            s = sections[index]
            pos = strings[4]+name
            label = d[pos:d.find(b'\0', pos)].decode()
            out[label] = (s[4]+value-s[3], extent)
    return out


def regions(d):
    syms = symbols(d)
    slots = {}
    patterns = {
        'source': rb'\(defvar nelisp-native-cache--build-source-identity "([0-9a-f]{64})"\)',
        'startup': rb'\(expected-hash "([0-9a-f]{64})"\)',
    }
    for key, pattern in patterns.items():
        hits = []
        for name, (off, size) in syms.items():
            if name.startswith('nl_driver_lit_') or name == 'nl_repl_prelude_source_literal_data':
                for m in re.finditer(pattern, d[off:off+size]):
                    hits.append(dict(offset=off+m.start(1), size=64, symbol=name))
        if len(hits) != 1:
            raise ValueError(f'{key}: expected one symbol-owned binding, got {hits}')
        slots[key] = hits[0]
    off, _ = syms['nl_build_digest']
    # Layout of nl_build_digest is the builder's marker followed by SHA256.
    if d[off:off+16] != b'\x7fNELISP-BLDDGST\x01':
        raise ValueError('build digest layout marker differs')
    slots['digest'] = dict(offset=off+16, size=32, symbol='nl_build_digest')
    return slots


def recompute_startup(directory, root, receipt):
    """Regenerate from actual candidate sources, independently of the capture."""
    work = directory.resolve()/'recomputed'
    work.mkdir(exist_ok=True)
    (work/'tmp').mkdir(exist_ok=True)
    prefix = work/'nelisp'
    generated = work/'nelisp.native-startup.el'
    if generated.exists():
        generated.unlink()
    env = dict(os.environ, **receipt['build_environment'],
               TMPDIR=str(work/'tmp'), NK_RECOMPUTE_OUTPUT=str(prefix),
               NELISP_STANDALONE_UNIT_CACHE_NOPRUNE='1')
    with (work/'recompute.log').open('wb') as log:
        subprocess.run(['emacs', '-Q', '--batch', '-L', 'lisp', '-L', 'src', '-L', 'scripts',
                        '-l', 'tools/ai/native-kit-recompute.el'],
                       cwd=root, env=env, stdout=log, stderr=subprocess.STDOUT, check=True)
    with generated.open('rb') as a, (directory/'nelisp.native-startup.el').open('rb') as b:
        while True:
            x, y = a.read(65536), b.read(65536)
            if x != y:
                raise ValueError('startup companion differs from source reconstruction')
            if not x:
                break


def verify(directory, root=None):
    receipt = json.loads((directory/'sources.json').read_text())
    preimage = '(' + ' '.join('("%s" "%s")' % tuple(row) for row in receipt['sources']) + ')'
    identity = hashlib.sha256(preimage.encode()).hexdigest()
    if root is not None:
        if any(receipt.get(k) != v for k, v in source_identity(root).items()):
            raise ValueError('candidate source receipt does not match current sources')
        recompute_startup(directory, root, receipt)
    startup = hashlib.sha256((directory/'nelisp.native-startup.el').read_bytes()).hexdigest()
    with (directory/'nelisp').open('rb') as f:
        d = mmap.mmap(f.fileno(), 0, access=mmap.ACCESS_READ)
        slots = regions(d)
        for name, value in [('source', identity.encode()), ('startup', startup.encode())]:
            off = slots[name]['offset']
            if d[off:off+64] != value:
                raise ValueError(f'{name} does not match recomputed sources')
        off = slots['digest']['offset']
        h = hashlib.sha256()
        for start in range(0, len(d), 65536):
            block = bytearray(d[start:start+65536])
            for pos in range(max(start, off), min(start+len(block), off+32)):
                block[pos-start] = 0
            h.update(block)
        if d[off:off+32] != h.digest():
            raise ValueError('build digest does not match zero-slot binary SHA256')
        for slot in slots.values():
            off, size = slot['offset'], slot['size']
            slot['value'] = d[off:off+size].hex()
            slot['sha256'] = (d[off:off+size].decode('ascii') if size == 64
                              else d[off:off+size].hex())
        d.close()
    return slots


def compare(left, right, root=None):
    a, b = verify(left), verify(right, root)
    if a.keys() != b.keys() or any((a[k]['offset'], a[k]['size']) != (b[k]['offset'], b[k]['size']) for k in a):
        raise ValueError('checksum layout changed')
    ranges = [(s['offset'], s['offset']+s['size']) for s in b.values()]
    count = 0
    changed = {key: 0 for key in b}
    with (left/'nelisp').open('rb') as f, (right/'nelisp').open('rb') as g:
        pos = 0
        while True:
            x, y = f.read(65536), g.read(65536)
            if len(x) != len(y):
                raise ValueError('executable size changed')
            for i, (u, v) in enumerate(zip(x, y), pos):
                if u != v:
                    if not any(lo <= i < hi for lo, hi in ranges):
                        raise ValueError(f'non-checksum executable difference at {i}')
                    changed[next(key for key, s in b.items()
                                 if s['offset'] <= i < s['offset']+s['size'])] += 1
                    count += 1
            if not x:
                break
            pos += len(x)
    return dict(differing_bytes=count, differing_by_region=changed,
                left=a, right=b, other_bytes_identical=True,
                startup_reconstructed_from_sources=root is not None)


if __name__ == '__main__':
    import argparse
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('left', type=Path, nargs='?')
    p.add_argument('right', type=Path, nargs='?')
    p.add_argument('--source-root', type=Path)
    p.add_argument('--write-receipt', type=Path,
                   help='record current source hashes after a successful capture')
    args = p.parse_args()
    if args.write_receipt:
        if args.source_root is None:
            p.error('--write-receipt needs --source-root')
        (args.write_receipt/'sources.json').write_text(
            json.dumps(dict(source_identity(args.source_root),
                            build_environment={k: os.environ[k] for k in
                              ('NELISP_REPRODUCIBLE_BUILD', 'NELISP_SOURCE_REVISION', 'NELISP_VERSION')}),
                       indent=2)+'\n')
        print(json.dumps(verify(args.write_receipt), indent=2))
    else:
        if args.left is None or args.right is None:
            p.error('two evidence directories are required')
        print(json.dumps(compare(args.left, args.right, args.source_root), indent=2))
