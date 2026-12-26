#!/usr/bin/env python3
"""Check that two builds execute the same instructions.

  equiv.py OLD_BINARY NEW_BINARY

For each function the two instruction graphs are walked together from the
entry: `nop' and `jmp' are transparent, a conditional jump must lead to
equivalent code on both edges, jump tables are followed entry by entry, and
every other instruction must be the same once addresses are written as
symbol+offset.  The GC stack maps are compared site by site.  Encodings,
jump widths, padding and unreachable jumps may differ; nothing else may.
x86_64 ELF, unstripped.  Exit status 1 on any difference.
"""
import bisect, os, re, struct, subprocess, sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import census

HEX = re.compile(r'\$0x([0-9a-f]+)')


class Image:
    def __init__(self, path):
        self.path = path
        self.data = open(path, 'rb').read()
        d = self.data
        shoff = struct.unpack_from('<Q', d, 0x28)[0]
        ent, num, strndx = struct.unpack_from('<HHH', d, 0x3a)
        secs = [struct.unpack_from('<IIQQQQIIQQ', d, shoff + i * ent) for i in range(num)]
        def name(off, base):
            return d[base + off:d.index(b'\0', base + off)].decode()
        self.sections = [(s[3], s[3] + s[5], name(s[0], secs[strndx][4]), s[4]) for s in secs if s[3]]
        sym = next(s for s in secs if s[1] == 2)
        syms = {}
        for off in range(sym[4], sym[4] + sym[5], sym[9]):
            n, _i, _o, shndx, value, _s = struct.unpack_from('<IBBHQQ', d, off)
            if n and 0 < shndx < num and value:
                nm = name(n, secs[sym[6]][4])
                if value not in syms or nm < syms[value]:
                    syms[value] = nm
        self.addrs = sorted(syms)
        self.names = [syms[a] for a in self.addrs]
        self.img = census.elf(path)
        self.text = next(s for s in self.sections if s[2] == '.text')

    def symbolize(self, a):
        for lo, hi, sec, _ in self.sections:
            if lo <= a < hi:
                i = bisect.bisect_right(self.addrs, a) - 1
                if i >= 0 and self.addrs[i] >= lo:
                    return '<%s+%d>' % (context_free(self.names[i]), a - self.addrs[i])
                return '<%s+%d>' % (sec, a - lo)
        return None

    def bytes_at(self, a, n):
        off = self.text[3] + a - self.text[0]
        return self.data[off:off + n]


def context_free(name):
    return re.sub(r'--nelisp-context-[0-9a-f]+', '--nelisp-context', name)


class Func:
    def __init__(self, image, func, ins):
        self.image, self.start, self.end = image, func[0], func[0] + func[1]
        self.ins = {a: (n, t.split('#')[0].split(' <')[0].strip()) for a, n, t in ins}

    def inside(self, a):
        return self.start <= a < self.end

    def decode(self, a):
        """Decode from A: table data inside a function puts the linear sweep
        out of step behind it."""
        out = subprocess.run(['objdump', '-d', '-j', '.text', '--insn-width=16',
                              '--start-address=%d' % a, '--stop-address=%d' % self.end,
                              self.image.path], capture_output=True, text=True).stdout
        for line in out.splitlines():
            m = census.INS.match(line)
            if m:
                at = int(m.group(1), 16)
                if at in self.ins:
                    break
                self.ins[at] = (len(m.group(2).split()), (m.group(3) or '').split('#')[0].split(' <')[0].strip())

    def follow(self, a, seen=None):
        """Skip nops, direct jumps inside the function, and conditional jumps
        whose two edges lead to the same instruction."""
        seen = set() if seen is None else seen
        if a not in self.ins and self.inside(a):
            self.decode(a)
        while a in self.ins and a not in seen:
            seen.add(a)
            n, t = self.ins[a]
            if t.startswith(('nop', 'cs nopw', 'data16')) or t == 'xchg   %ax,%ax':
                a += n
                continue
            m = census.TARGET.match(t)
            if m and m.group(1) != 'call' and self.inside(int(m.group(2), 16)):
                tgt = int(m.group(2), 16)
                if m.group(1) == 'jmp':
                    a = tgt
                    continue
                other = self.follow(a + n, set(seen))
                if self.follow(tgt, set(seen)) == other:
                    return other
            break
        return a

    def symbolic(self, t):
        """T with every address-sized constant written as symbol+offset."""
        def sub(h):
            v = int(h.group(1), 16)
            return (v >= 0x400000 and self.image.symbolize(v)) or h.group(0)
        return HEX.sub(sub, t)

    def canon(self, a):
        """(canonical text, successor addresses, lea target inside or None)."""
        n, t = self.ins[a]
        lea = None
        m = census.TARGET.match(t)
        if m:
            op, tgt = m.group(1), int(m.group(2), 16)
            if self.inside(tgt):
                if op == 'call':
                    return 'call local', [a + n, tgt], None
                return op, [a + n, tgt], None
            succ = [] if op == 'jmp' else [a + n]
            return '%s %s' % (op, self.image.symbolize(tgt)), succ, None
        r = census.RIP.search(t)
        if r:
            tgt = a + n + int(r.group(1) or '0', 16)
            if self.inside(tgt):
                lea = tgt
                t = census.RIP.sub('.local', t)
            else:
                t = census.RIP.sub(lambda _: self.image.symbolize(tgt) or hex(tgt), t)
        t = ' '.join(t.split())
        stop = t.startswith(('ret', 'jmp', 'ud2', 'hlt'))
        return t, ([] if stop else [a + n]), lea


def walk(f, g):
    """Return None when F and G are equivalent, else a description."""
    todo, seen = [(f.start, g.start)], set()
    tables = []
    relative_to_slot = False

    def run():
        nonlocal relative_to_slot
        while todo:
            a, b = todo.pop()
            a, b = f.follow(a), g.follow(b)
            if (a, b) in seen:
                continue
            seen.add((a, b))
            if a not in f.ins or b not in g.ins:
                if (a in f.ins) != (b in g.ins):
                    return 'flow leaves one function only at %x / %x' % (a, b)
                continue
            x, sx, lx = f.canon(a)
            y, sy, ly = g.canon(b)
            if (x != y and f.symbolic(x) != g.symbolic(y)) or len(sx) != len(sy):
                return '%x: %s  !=  %x: %s' % (a, x, b, y)
            if x.startswith('lea 0x4(%r10'):
                relative_to_slot = True
            if (lx is None) != (ly is None):
                return '%x: local reference on one side only' % a
            if lx is not None:
                if x.endswith(',%r10'):
                    tables.append((lx, ly))
                else:
                    todo.append((lx, ly))
            todo.extend(zip(sx, sy))
        return None

    err = run()
    done = set()
    while err is None and tables:
        x, y = tables.pop()
        if (x, y) in done:
            continue
        done.add((x, y))
        i, first = 0, f.end
        while x + 4 * i + 4 <= first:
            tx = struct.unpack('<i', f.image.bytes_at(x + 4 * i, 4))[0]
            ty = struct.unpack('<i', g.image.bytes_at(y + 4 * i, 4))[0]
            bx = x + 4 * i + 4 if relative_to_slot else x
            by = y + 4 * i + 4 if relative_to_slot else y
            a, b = bx + tx, by + ty
            if not (f.inside(a) and g.inside(b)):
                break
            if a > x:
                first = min(first, a)
            todo.append((a, b))
            i += 1
        err = run()
    return err


def stackmaps(image):
    base = next((f for f in image.img['funcs'] if f[2][0] == 'nl_stackmap_base'), None)
    if not base:
        return {}
    a = base[0]
    head = a + 16
    magic, _v, _f, nf, _ns, maps_off, _total = struct.unpack('<IHHIIII', image.bytes_at(head, 24))
    assert magic == 0x4d534c4e, hex(magic)
    by_addr = {f[0]: f[2][0] for f in image.img['funcs']}
    out = {}
    for i in range(nf):
        rec = head + 24 + 12 * i
        rel, off, count, flags = struct.unpack('<iIHH', image.bytes_at(rec, 12))
        start = rec + rel
        sites = []
        for k in range(count):
            ret, moff = struct.unpack('<II', image.bytes_at(head + off + 8 * k, 8))
            m = b''
            if moff:
                h = image.bytes_at(head + maps_off + moff, 8)
                fixed = struct.unpack_from('<H', h)[0]
                m = h + image.bytes_at(head + maps_off + moff + 8, (fixed + 7) // 8)
            ok = image.bytes_at(start + ret - 5, 1) == b'\xe8'
            sites.append((m, ok))
        out[context_free(by_addr.get(start, hex(start)))] = (flags, sites)
    return out


def main():
    old, new = Image(sys.argv[1]), Image(sys.argv[2])
    a = {context_free(f[2][0]): (f, i) for f, i in census.bodies(old.path, old.img)}
    b = {context_free(f[2][0]): (f, i) for f, i in census.bodies(new.path, new.img)}
    bad = 0
    for n in sorted(set(a) ^ set(b)):
        print('only in one binary:', n)
        bad += 1
    for n in sorted(set(a) & set(b)):
        if n == 'nl_stackmap_base':
            continue
        err = walk(Func(old, *a[n]), Func(new, *b[n]))
        if err:
            bad += 1
            if bad <= 20:
                print(n, err)
    sa, sb = stackmaps(old), stackmaps(new)
    maps = sum(1 for n in set(sa) | set(sb) if sa.get(n) != sb.get(n))
    sites = sum(len(v[1]) for v in sb.values())
    print('functions compared %d, different %d; stack maps: %d functions, %d sites, %d different' %
          (len(set(a) & set(b)), bad, len(sb), sites, maps))
    if maps:
        print('stack map differs:', [n for n in set(sa) | set(sb) if sa.get(n) != sb.get(n)][:10])
    sys.exit(1 if bad or maps else 0)


main()
