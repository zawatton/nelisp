#!/usr/bin/env python3
"""Load arm64 Mach-O images the way dyld does and run them in Unicorn.

usage: macho-emulate.py verify IMAGE...        check the code signatures
       macho-emulate.py fixups IMAGE SEGMENT   list the chained pointers
       macho-emulate.py run SYMBOL IMAGE [DYLIB...] [-- ARG...]

`run' maps every image at a slid address, checks the segment rules of Apple
silicon (16 KiB pages, no page writable and executable), applies the chained
fixups, looks imports up in the exports tries of the other images, and calls
SYMBOL, or the LC_MAIN entry when SYMBOL is "-".  It prints x0 as a signed
number.  libSystem is replaced by a few functions written here.

This is a test aid.  It is written from the published structures and shares no
code with the writer, but it is not macOS: it proves neither that the kernel
accepts an image nor that dyld does.
"""
import hashlib
import struct
import sys

PAGE = 0x4000


class Bad(Exception):
    pass


def need(condition, *what):
    if not condition:
        raise Bad(' '.join(str(w) for w in what))


def cstring(data, at):
    return data[at:data.index(b'\0', at)].decode()


def uleb(data, at):
    value = shift = 0
    while True:
        byte = data[at]
        at += 1
        value |= (byte & 0x7f) << shift
        shift += 7
        if not byte & 0x80:
            return value, at


class Image:
    def __init__(self, path):
        self.path = path
        self.data = data = open(path, 'rb').read()
        head = struct.unpack_from('<8I', data)
        need(head[0] == 0xfeedfacf and head[1] == 0x0100000c, path, 'not arm64')
        self.filetype = head[3]
        self.segments, self.dylibs = [], []
        self.fixups = self.trie = self.signature = self.entry = self.name = None
        at = 32
        for _ in range(head[4]):
            cmd, size = struct.unpack_from('<2I', data, at)
            need(size % 8 == 0 and size >= 8, 'load command size', size)
            if cmd == 0x19:
                name = data[at + 8:at + 24].rstrip(b'\0').decode()
                self.segments.append((name,) + struct.unpack_from('<4Q2I', data, at + 24))
            elif cmd in (0xc, 0x80000018):
                self.dylibs.append(cstring(data, at + struct.unpack_from('<I', data, at + 8)[0]))
            elif cmd == 0xd:
                self.name = cstring(data, at + struct.unpack_from('<I', data, at + 8)[0])
            elif cmd == 0x80000034:
                self.fixups = struct.unpack_from('<2I', data, at + 8)
            elif cmd == 0x80000033:
                self.trie = struct.unpack_from('<2I', data, at + 8)
            elif cmd == 0x1d:
                self.signature = struct.unpack_from('<2I', data, at + 8)
            elif cmd == 0x80000028:
                self.entry = struct.unpack_from('<Q', data, at + 8)[0]
            at += size
        need(at == 32 + head[5], 'sizeofcmds')
        self.base = [s for s in self.segments if s[0] == '__TEXT'][0][1]

    def verify(self):
        need(self.signature, 'no code signature')
        offset, size = self.signature
        need(offset % 16 == 0 and offset + size == len(self.data), 'signature is not last')
        blob = self.data[offset:]
        magic, length, count = struct.unpack_from('>3I', blob)
        need(magic == 0xfade0cc0 and length <= size and count >= 1, 'superblob')
        _, at = struct.unpack_from('>2I', blob, 12)
        cd = blob[at:]
        (magic, length, version, flags, hashes, ident, special, slots, limit,
         hash_size, hash_type, _, page) = struct.unpack_from('>9I4B', cd)
        need(magic == 0xfade0c02 and version >= 0x20400, 'code directory')
        need(flags & 2, 'not ad hoc')
        need((hash_size, hash_type, page) == (32, 2, 12), 'hash type')
        need(limit == offset, 'codeLimit', limit, offset)
        need(slots == (limit + 4095) // 4096, 'slot count')
        need(hashes + 32 * slots <= length, 'hashes outside the blob')
        for i in range(slots):
            want = hashlib.sha256(self.data[i * 4096:min(limit, (i + 1) * 4096)]).digest()
            need(cd[hashes + 32 * i:hashes + 32 * i + 32] == want, 'page hash', i)
        text = [s for s in self.segments if s[0] == '__TEXT'][0]
        base, exec_limit, exec_flags = struct.unpack_from('>3Q', cd, 64)
        need((base, exec_limit) == (text[3], text[4]), 'execSeg')
        need(exec_flags & 1 == (self.filetype == 2), 'execSegFlags')
        return cstring(cd, ident), slots

    def check_segments(self):
        end = offset_end = 0
        for name, address, vmsize, offset, filesize, maxprot, prot in self.segments:
            need(address % PAGE == 0, name, 'address is not page aligned')
            need(address >= end, name, 'overlaps')
            need(prot & 6 != 6 and maxprot & 6 != 6, name, 'is writable and executable')
            need(filesize <= vmsize, name, 'filesize')
            if filesize:
                need(offset % PAGE == 0 and offset >= offset_end, name, 'file offset')
                offset_end = offset + filesize
            if name != '__LINKEDIT':
                need(vmsize % PAGE == 0, name, 'size is not page aligned')
            end = address + vmsize
        need(self.segments[-1][0] == '__LINKEDIT' and offset_end == len(self.data), '__LINKEDIT')

    def fixups_blob(self):
        if not self.fixups or not self.fixups[1]:
            return None
        blob = self.data[self.fixups[0]:sum(self.fixups)]
        head = struct.unpack_from('<7I', blob)
        need((head[0], head[5], head[6]) == (0, 1, 0), 'fixups header')
        return blob, head

    def imports(self):
        """Return (ordinal, name, weak) of every import."""
        blob, head = self.fixups_blob() or (b'', (0,) * 7)
        words = [struct.unpack_from('<I', blob, head[2] + 4 * i)[0] for i in range(head[4])]
        return [(w & 0xff, cstring(blob, head[3] + (w >> 9)), w >> 8 & 1) for w in words]

    def chains(self):
        """Yield (address, word) for every chained pointer."""
        blob, head = self.fixups_blob() or (None, None)
        if not blob:
            return
        starts = head[1]
        segments = struct.unpack_from('<I', blob, starts)[0]
        need(segments == len(self.segments), 'seg_count')
        for i in range(segments):
            info = struct.unpack_from('<I', blob, starts + 4 + 4 * i)[0]
            if not info:
                continue
            at = starts + info
            size, page, pointer, offset, _, pages = struct.unpack_from('<IHHQIH', blob, at)
            need(page == PAGE and pointer == 2 and size >= 22 + 2 * pages, 'chain starts')
            need(offset + self.base == self.segments[i][1], 'segment_offset')
            need(self.segments[i][6] & 2, 'fixup in a read-only segment')
            for p in range(pages):
                where = struct.unpack_from('<H', blob, at + 22 + 2 * p)[0]
                while where != 0xffff:
                    need(where + 8 <= PAGE, 'fixup crosses a page')
                    in_segment = p * PAGE + where
                    word = struct.unpack_from('<Q', self.data, self.segments[i][3] + in_segment)[0]
                    yield self.base + offset + in_segment, word
                    step = word >> 51 & 0xfff
                    where = where + 4 * step if step else 0xffff

    def print_fixups(self, segment):
        """Print the fixups of SEGMENT relative to its start and the lowest target."""
        base = [s for s in self.segments if s[0] == segment][0]
        table = self.imports()
        words = [(a - base[1], w) for a, w in self.chains() if base[1] <= a < base[1] + base[2]]
        low = min([w & (1 << 36) - 1 for _, w in words if not w >> 63], default=0)
        for at, word in words:
            if word >> 63:
                print(at, 'bind', *table[word & 0xffffff], word >> 24 & 0xff)
            else:
                print(at, 'rebase', (word & (1 << 36) - 1) - low)

    def lookup(self, name):
        """Walk the exports trie; return an offset from the image base."""
        if not self.trie or not self.trie[1]:
            return None
        trie = self.data[self.trie[0]:self.trie[0] + self.trie[1]]
        at, rest = 0, name.encode()
        while True:
            size, at = uleb(trie, at)
            if not rest:
                if not size:
                    return None
                flags, at = uleb(trie, at)
                need(flags == 0, 'export flags', flags)
                return uleb(trie, at)[0]
            at += size
            children, at = trie[at], at + 1
            for _ in range(children):
                end = trie.index(b'\0', at)
                edge = trie[at:end]
                target, at = uleb(trie, end + 1)
                if rest.startswith(edge):
                    at, rest = target, rest[len(edge):]
                    break
            else:
                return None


def signed(value):
    return value - (1 << 64) if value >> 63 else value


def run(symbol, paths, args):
    from unicorn import Uc, UC_ARCH_ARM64, UC_MODE_ARM, UC_HOOK_CODE
    from unicorn import arm64_const as reg
    uc = Uc(UC_ARCH_ARM64, UC_MODE_ARM)
    images = [Image(p) for p in paths]
    host = {'_abs': lambda *a: abs(signed((a[0] & 0xffffffff) << 32) >> 32),
            '_labs': lambda *a: abs(signed(a[0]))}
    host_base, stack = 0x7f0000000000, 0x7e0000000000
    uc.mem_map(host_base, PAGE)
    uc.mem_write(host_base, struct.pack('<I', 0xd65f03c0) * (PAGE // 4))    # ret
    uc.mem_map(stack, 0x100000)
    uc.mem_map(0x100000, PAGE)          # libSystem's data
    host_address = {name: host_base + 16 * i for i, name in enumerate(sorted(host))}
    host_data = {'_environ': 0x100000}

    for i, image in enumerate(images):
        image.check_segments()
        image.verify()
        image.slide = (0x300000000 if i else 0x5a4000) + 0x100000000 * i
        for name, address, vmsize, offset, filesize, _, prot in image.segments:
            if name == '__PAGEZERO' or not vmsize:
                continue
            uc.mem_map(address + image.slide, (vmsize + PAGE - 1) // PAGE * PAGE, 3)
            uc.mem_write(address + image.slide, image.data[offset:offset + filesize])

    def resolve(image, ordinal, name, weak):
        if ordinal in (0xfe, 0xff):
            candidates = images
        else:
            need(1 <= ordinal <= len(image.dylibs), 'library ordinal', ordinal)
            path = image.dylibs[ordinal - 1]
            candidates = [j for j in images if j.name == path]
            if path.startswith('/usr/lib/libSystem'):
                if name in host_address:
                    return host_address[name]
                if name in host_data:
                    return host_data[name]
        for other in candidates:
            found = other.lookup(name)
            if found is not None:
                return found + other.base + other.slide
        need(weak, 'symbol not found:', name)
        return 0

    for image in images:
        table = [resolve(image, *entry) for entry in image.imports()]
        for address, word in image.chains():
            if word >> 63:
                value = table[word & 0xffffff] + (word >> 24 & 0xff)
            else:
                value = (word & (1 << 36) - 1) + image.slide | (word >> 36 & 0xff) << 56
            uc.mem_write(address + image.slide, struct.pack('<Q', value))
    for image in images:
        for name, address, vmsize, _, _, flags, prot in image.segments:
            if name != '__PAGEZERO' and vmsize:
                uc.mem_protect(address + image.slide, (vmsize + PAGE - 1) // PAGE * PAGE,
                               1 if name == '__DATA_CONST' else prot)

    def call(uc, address, size, user):
        name = {v: k for k, v in host_address.items()}.get(address)
        if name:
            value = host[name](*[uc.reg_read(reg.UC_ARM64_REG_X0 + i) for i in range(8)])
            uc.reg_write(reg.UC_ARM64_REG_X0, value & (1 << 64) - 1)
    uc.hook_add(UC_HOOK_CODE, call, begin=host_base, end=host_base + PAGE)
    first = images[0]
    start = first.entry if symbol == '-' else first.lookup(symbol)
    need(start is not None, 'no such symbol:', symbol)
    done = host_base + PAGE - 16
    uc.reg_write(reg.UC_ARM64_REG_SP, stack + 0xff000)
    uc.reg_write(reg.UC_ARM64_REG_LR, done)
    for i, arg in enumerate(args):
        uc.reg_write(reg.UC_ARM64_REG_X0 + i, int(arg) & (1 << 64) - 1)
    uc.emu_start(first.base + first.slide + start, done, count=1000000)
    need(uc.reg_read(reg.UC_ARM64_REG_PC) == done, 'did not return')
    print(signed(uc.reg_read(reg.UC_ARM64_REG_X0)))


def main(argv):
    try:
        if argv[0] == 'verify':
            for path in argv[1:]:
                print(path.rsplit('/', 1)[-1], *Image(path).verify())
        elif argv[0] == 'fixups':
            Image(argv[1]).print_fixups(argv[2])
        else:
            rest = argv[2:]
            split = rest.index('--') if '--' in rest else len(rest)
            run(argv[1], rest[:split], rest[split + 1:])
    except Bad as problem:
        print('BAD:', problem)
        return 1
    return 0


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
