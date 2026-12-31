#!/usr/bin/env python3
"""Inspect Linux cold-image sections and relocation-neutral block differences.

Offsets in the report are zero based. This is structural classification, not
graph equivalence. Use under ulimit -v 8388608. Input is mmap-backed; relocation
flags use one byte per arena word and blocks are hashed one at a time. Region
CSV is streamed (use a .gz suffix); no per-byte Python collections are built.
"""
import argparse
from array import array
import bisect
import collections
import gzip
import hashlib
import json
import mmap
import resource
import struct
import time


def output_file(path):
    return gzip.open(path, 'wt') if path.endswith('.gz') else open(path, 'w')


def layout(data, pointers):
    """Classify physical bytes from packed blocks, not guessed address ranges."""
    u = lambda off: struct.unpack_from('<Q', data, off)[0]
    total, fixed = u(8), u(72)
    starts = array('Q')
    tags = bytearray()
    special = {}
    off = 0
    while off < total:
        size = u(5120 + off)
        if size < 8 or size % 8 or off + size > total:
            raise ValueError('invalid arena block')
        starts.append(off)
        tags.append(u(5120 + off + 8) & 63 if size >= 16 else 255)
        if off == 0:
            special[off] = 'bootstrap-state'
        if size == 32 and tags[-1] == 22:
            meta = u(5120 + off + 16) - 6 - fixed
            index = u(5120 + off + 24) - 6 - fixed
            if not (8 <= meta < total - 120 and 8 <= index < total):
                off += size
                continue
            # Raw scratch blocks can coincidentally begin with 0x116. Only
            # recognize the table when its metadata really is a 15+ vector.
            mh = u(5120 + meta)
            if mh & 63 != 8 or mh >> 8 < 15:
                off += size
                continue
            special[meta - 8] = 'hash-metadata'
            special[index - 8] = 'hash-index'
            for slot, name in ((12, 'hash-codes'), (14, 'hash-next')):
                ptr = u(5120 + meta + 8 + slot * 8)
                if ptr & 7 == 6:
                    target = ptr - 6 - fixed
                    if not 8 <= target < total:
                        # A raw scratch block that looks like a hash table
                        # (observed on r159 bases): not a table, keep its tag.
                        special.pop(meta - 8, None)
                        special.pop(index - 8, None)
                        break
                    special[target - 8] = name
        off += size
    # String footer: header-array begin/end are ARENA OFFSETS, not pointers.
    if u(5120 + total - 24) != 21754191157611598:
        raise ValueError('missing v5 string footer')
    hbegin, hend = u(5120 + total - 16), u(5120 + total - 8)
    special[hbegin - 8] = 'string-headers'
    special[hend] = 'string-data'

    def kind(section, relative):
        if section == 'header':
            return 'header.word-' + str(relative // 8)
        if section != 'arena':
            if section == 'intern':
                start = 5120 + total
                names = 16 + 24 * u(start + 8)
                return 'intern.names' if relative >= names else 'intern.sparse-records'
            return section
        if pointers[relative // 8]:
            return 'arena.relocated-pointer'
        i = bisect.bisect_right(starts, relative) - 1
        role = special.get(starts[i], 'block-tag-' + str(tags[i]))
        return 'arena.' + role
    return kind


def image(path):
    with open(path, 'rb') as stream:
        data = mmap.mmap(stream.fileno(), 0, access=mmap.ACCESS_READ)
    def u(off):
        return struct.unpack_from('<Q', data, off)[0]
    version = {0x35425553: 5, 0x36425553: 6}.get(u(64))
    if u(0) & 0xffffffff != 1179407692 or version is None or u(88) != 5120:
        raise ValueError('requires a Linux v5 or v6 image')
    total, intern, count = u(8), u(16), u(24)
    end = 5120 + total
    if u(end) != 1397773107:
        raise ValueError('missing sparse intern section')
    trailer = end + 16 + 24 * u(end + 8) + intern - min(intern, 16777216)
    reloc = trailer + 48
    # A legacy evidence dump has no layout number and a two-bit stream.
    # This decoder only inspects saved bytes; the runtime rejects that header.
    bits = 2 if u(0) >> 32 == 0 else 3
    expected = 1380732980 if bits == 2 else 1380732981
    if u(trailer) != 1195655758 or u(trailer + 8) != version or u(reloc) != expected:
        raise ValueError('invalid trailer/relocations')
    reloc_end = reloc + 16 + u(reloc + 8)
    if version == 6:
        slots_off, slots_size = u(96), u(104)
        aligned_end = (reloc_end + 4095) & -4096
        if (slots_size != 1 << 24 or slots_off != aligned_end
                or slots_off + slots_size != len(data)):
            raise ValueError('invalid mapped intern extent')
    elif reloc_end != len(data):
        raise ValueError('unclassified trailing bytes')
    pointers = bytearray(total // 8)
    nreloc = 0
    prev = value = shift = 0
    for pos in range(reloc + 16, reloc_end):
        byte = data[pos]
        value |= (byte & 127) << shift
        if byte & 128:
            shift += 7
            if shift >= 35:
                raise ValueError('oversized relocation varint')
        else:
            prev += value >> bits
            off = prev * 8
            if off + 8 > total or pointers[prev]:
                raise ValueError('invalid relocation offset')
            tag = (value & ((1 << bits) - 1)) << (1 if bits == 2 else 0)
            pointers[prev] = tag + 1
            nreloc += 1
            value = shift = 0
    if shift or nreloc != count:
        raise ValueError('invalid relocation count')
    sections = [('header', 0, 5120), ('arena', 5120, end),
                ('intern', end, trailer), ('trailer', trailer, reloc),
                ('relocations', reloc, reloc_end)]
    if version == 6:
        sections.extend([('slot-padding', reloc_end, slots_off),
                         ('slots', slots_off, len(data))])
    return data, sections, pointers, count


def blocks(data, pointers):
    """Yield one neutral block at a time; never retain a byte-level graph."""
    total = struct.unpack_from('<Q', data, 8)[0]
    off = 0
    while off < total:
        size = struct.unpack_from('<Q', data, 5120 + off)[0]
        if size < 8 or size % 8 or off + size > total:
            raise ValueError('invalid arena block')
        block = bytearray(data[5120 + off:5120 + off + size])
        for word in range(off // 8, (off + size) // 8):
            kind = pointers[word]
            if kind:
                struct.pack_into('<Q', block, word * 8 - off, kind - 1)
        yield hashlib.sha256(block).digest(), off, size, block
        off += size


def compare(left, right, regions=None):
    a, sa, pa, na = image(left)
    b, sb, pb, nb = image(right)
    ca, cb = (collections.Counter(x[0] for x in blocks(data, ptrs))
              for data, ptrs in ((a, pa), (b, pb)))
    ka, kb = layout(a, pa), layout(b, pb)
    if len(sa) < len(sb):
        sa.extend((name, len(a), len(a)) for name, _, _ in sb[len(sa):])
    elif len(sb) < len(sa):
        sb.extend((name, len(b), len(b)) for name, _, _ in sa[len(sb):])
    def digest(data):
        h = hashlib.sha256()
        for off in range(0, len(data), 65536):
            h.update(data[off:off+65536])
        return h.hexdigest()
    report = {'left': str(left), 'right': str(right), 'sections': [],
              'image_sha256': [digest(a), digest(b)]}
    for (name, x, y), (_, p, q) in zip(sa, sb):
        differing = runs = 0
        begin = active = None
        categories = collections.Counter()
        common = min(y-x, q-p)
        # Retain at most two 64 KiB slices; emit every unequal run immediately.
        for base in range(0, common, 65536):
            aa = a[x+base:x+min(base+65536, common)]
            ab = b[p+base:p+min(base+65536, common)]
            for i, (c, d) in enumerate(zip(aa, ab), base):
                if c != d:
                    differing += 1
                    kind = (ka(name, i), kb(name, i))
                    categories[' / '.join(kind)] += 1
                    if active != kind:
                        if active is not None:
                            runs += 1
                            if regions:
                                regions.write(f'{name},{x+begin},{x+i},{p+begin},{p+i},{active[0]},{active[1]}\n')
                        begin = i
                        active = kind
                elif begin is not None:
                    runs += 1
                    if regions:
                        regions.write(f'{name},{x+begin},{x+i},{p+begin},{p+i},{active[0]},{active[1]}\n')
                    begin = active = None
        if begin is not None:
            runs += 1
            if regions:
                regions.write(f'{name},{x+begin},{x+common},{p+begin},{p+common},{active[0]},{active[1]}\n')
        if y-x != q-p:
            runs += 1
            if regions:
                regions.write(f'{name}-tail,{x+common},{y},{p+common},{q}\n')
        report['sections'].append(dict(name=name, left=[x, y], right=[p, q],
            equal=differing == 0 and y-x == q-p, differing_aligned_bytes=differing,
            differing_runs=runs, length_delta=(q-p)-(y-x), categories=dict(categories)))
    for label, data, ptrs, counts in [('left_only', a, pa, ca-cb), ('right_only', b, pb, cb-ca)]:
        examples = []
        kinds = collections.Counter()
        n = 0
        for digest, off, size, block in blocks(data, ptrs):
            if counts[digest]:
                tag = struct.unpack_from('<Q', block, 8)[0] & 63 if size >= 16 else -1
                kinds[f'size={size},tag={tag}'] += 1
                n += 1
                if len(examples) < 12:
                    examples.append(dict(offset=off, size=size, prefix=block[:80].hex(), sha256=digest.hex()))
                counts[digest] -= 1
        report[label] = dict(count=n, kinds=dict(kinds), examples=examples)
    report['relocation_counts'] = [na, nb]
    a.close()
    b.close()
    return report


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('left')
    parser.add_argument('right')
    parser.add_argument('--regions', type=output_file,
                        help='stream every unequal run as section,left-start,left-end,right-start,right-end')
    args = parser.parse_args()
    start = time.monotonic()
    try:
        result = compare(args.left, args.right, args.regions)
    finally:
        if args.regions:
            args.regions.close()
    result['wall_seconds'] = round(time.monotonic() - start, 3)
    result['peak_rss_kib'] = resource.getrusage(resource.RUSAGE_SELF).ru_maxrss
    print(json.dumps(result, indent=2))
