#!/usr/bin/env python3
"""Code-size census of a standalone runtime (ELF x86_64, unstripped).

  census.py BINARY [--units DIR] [--compare OLD_BINARY --compare-units DIR]
            [--dups] [--top N] [--tsv FILE]

A function's size is the distance to the next .text symbol (the linker gives
functions no st_size), so it includes the padding behind the body.  DIR is
the build's unit cache (target/standalone-units/<mode>); it attributes each
function to the link unit that defines it.

--dups disassembles .text and reports (a) functions that are identical once
every outward reference is written as its absolute target and every inward
one as an offset, (b) trailing padding, (c) shape duplicates (same opcodes,
different operands), as an upper bound only.
"""
import argparse, bisect, collections, glob, hashlib, os, re, struct, subprocess, sys


def elf(path):
    data = open(path, 'rb').read()
    shoff = struct.unpack_from('<Q', data, 0x28)[0]
    shentsize, shnum, shstrndx = struct.unpack_from('<HHH', data, 0x3a)
    secs = [struct.unpack_from('<IIQQQQIIQQ', data, shoff + i * shentsize) for i in range(shnum)]
    strs = secs[shstrndx]
    def name(off, base):
        end = data.index(b'\0', base + off)
        return data[base + off:end].decode()
    by = {name(s[0], strs[4]): (i, s) for i, s in enumerate(secs)}
    ti, text = by['.text']
    _, sym = by['.symtab']
    strtab = secs[sym[6]][4]
    addrs = {}
    for off in range(sym[4], sym[4] + sym[5], sym[9]):
        n, info, _o, shndx, value, _size = struct.unpack_from('<IBBHQQ', data, off)
        if shndx == ti and n:
            nm = name(n, strtab)
            # several names on one address (aliases): keep the first, count none twice
            addrs.setdefault(value, []).append(nm)
    start, size = text[3], text[5]
    keys = sorted(addrs)
    funcs = []
    for i, a in enumerate(keys):
        nxt = keys[i + 1] if i + 1 < len(keys) else start + size
        funcs.append((a, nxt - a, addrs[a]))
    return {'funcs': funcs, 'text_start': start, 'text_size': size, 'file': len(data)}


def unit_map(d):
    """symbol name -> unit name, from the newest cache file of each unit."""
    newest = {}
    for f in glob.glob(os.path.join(d, '*.unit')):
        unit = os.path.basename(f).rsplit('.', 2)[0]
        if unit not in newest or os.path.getmtime(f) > os.path.getmtime(newest[unit]):
            newest[unit] = f
    out = {}
    for unit, f in newest.items():
        s = open(f, encoding='utf-8', errors='replace').read()
        i = s.find(' :symbols (')
        j = s.find(' :relocs', i)
        if i < 0:
            continue
        for n in re.findall(r':name "((?:[^"\\]|\\.)*)"', s[i:j if j > i else len(s)]):
            out.setdefault(n, unit)
    return out


def group(names, unit):
    n = names[0]
    if n == 'nl_stackmap_base':
        return 'table: GC stack map'
    if unit and unit.startswith('fxir-native-direct'):
        return 'generated native rows (direct entries)'
    if unit and unit.startswith('fxir-native'):
        return 'generated native rows'
    if re.match(r'nc_', n):
        return 'generated native rows'
    if n in ('nl_subr_desc', 'nl_apply_builtin_name_key', 'bf_n2_direct_arity', 'nl_directcall_id'):
        return 'table: builtin names/arity/dispatch'
    if unit and unit.startswith('applyfn'):
        return 'kernel: builtin dispatch (applyfn.o)'
    return 'kernel units'


def rows(img, units):
    for a, size, names in img['funcs']:
        unit = next((units[n] for n in names if n in units), None)
        yield a, size, names, unit


def census(img, units):
    g = collections.Counter(); gc = collections.Counter()
    u = collections.Counter(); uc = collections.Counter()
    f = {}
    for a, size, names, unit in rows(img, units):
        k = group(names, unit)
        g[k] += size; gc[k] += 1
        u[unit or '?'] += size; uc[unit or '?'] += 1
        f[names[0]] = size
    return g, gc, u, uc, f


def table(title, new, newc, old, oldc, top=None):
    keys = sorted(set(new) | set(old or ()), key=lambda k: -(new.get(k, 0)))
    if old:
        keys = sorted(keys, key=lambda k: -(new.get(k, 0) - old.get(k, 0)))
    print('\n| %s | bytes | count |%s' % (title, ' old bytes | old count | delta |' if old else ''))
    print('|---|---:|---:|' + ('---:|---:|---:|' if old else ''))
    for k in keys[:top]:
        line = '| %s | %d | %d |' % (k, new.get(k, 0), newc.get(k, 0))
        if old:
            line += ' %d | %d | %+d |' % (old.get(k, 0), oldc.get(k, 0), new.get(k, 0) - old.get(k, 0))
        print(line)
    tot = '| **total** | %d | %d |' % (sum(new.values()), sum(newc.values()))
    if old:
        tot += ' %d | %d | %+d |' % (sum(old.values()), sum(oldc.values()), sum(new.values()) - sum(old.values()))
    print(tot)


INS = re.compile(r'^\s*([0-9a-f]+):\t([0-9a-f ]+?)\s*(?:\t(.*))?$')
TARGET = re.compile(r'^(call|jmp|j[a-z]+)\s+([0-9a-f]+)\b')
RIP = re.compile(r'(-?0x[0-9a-f]+)?\(%rip\)')


def bodies(path, img):
    """Yield (func, instructions) where an instruction is (addr, len, text)."""
    funcs = img['funcs']
    starts = [f[0] for f in funcs]
    p = subprocess.Popen(['objdump', '-d', '-j', '.text', '--insn-width=16', path],
                         stdout=subprocess.PIPE, text=True)
    cur, ins = 0, []
    for line in p.stdout:
        m = INS.match(line)
        if not m:
            continue
        a = int(m.group(1), 16)
        while cur + 1 < len(starts) and a >= starts[cur + 1]:
            yield funcs[cur], ins
            cur, ins = cur + 1, []
        ins.append((a, len(m.group(2).split()), m.group(3) or ''))
    yield funcs[cur], ins
    p.wait()


def normalize(func, ins):
    a0, size, _ = func
    out, shape = [], []
    end = len(ins)
    while end and (ins[end - 1][2].startswith(('nop', 'int3', 'data16', 'cs nopw', 'xchg   %ax,%ax'))
                   or ins[end - 1][2] == ''):
        end -= 1
    pad = sum(i[1] for i in ins[end:])
    for a, n, t in ins[:end]:
        t = t.split('#')[0].split(' <')[0].rstrip()
        m = TARGET.match(t)
        if m:
            tgt = int(m.group(2), 16)
            t = '%s %s' % (m.group(1), '.%d' % (tgt - a0) if a0 <= tgt < a0 + size else '@%x' % tgt)
        else:
            r = RIP.search(t)
            if r:
                tgt = a + n + int(r.group(1) or '0', 16)
                t = RIP.sub('.%d' % (tgt - a0) if a0 <= tgt < a0 + size else '@%x' % tgt, t)
        out.append(t)
        shape.append(t.split(None, 1)[0] if t else '')
    return '\n'.join(out), ' '.join(shape), pad


def dups(path, img, units, top):
    exact = collections.defaultdict(list); shapes = collections.defaultdict(list)
    pad = 0; padded = 0
    for func, ins in bodies(path, img):
        if func[2][0] == 'nl_stackmap_base':
            continue
        body, shape, p = normalize(func, ins)
        pad += p
        key = hashlib.sha1(body.encode()).digest()
        exact[key].append((func[2][0], func[1]))
        shapes[hashlib.sha1(shape.encode()).digest()].append((func[2][0], func[1]))
    def waste(t):
        return sum(sum(s for _, s in v) - max(s for _, s in v) for v in t.values() if len(v) > 1)
    groups = [v for v in exact.values() if len(v) > 1]
    print('\n## Duplicates\n')
    print('- identical bodies: %d groups, %d redundant functions, %d bytes' %
          (len(groups), sum(len(v) - 1 for v in groups), waste(exact)))
    print('- same opcode sequence, any operands (upper bound, not foldable as is): %d bytes' % waste(shapes))
    print('- padding behind function bodies: %d bytes' % pad)
    for v in sorted(groups, key=lambda v: -sum(s for _, s in v[1:]))[:top]:
        print('  - %d x %d B: %s' % (len(v), v[0][1], ' '.join(n for n, _ in v[:6])))


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('binary'); ap.add_argument('--units'); ap.add_argument('--compare')
    ap.add_argument('--compare-units'); ap.add_argument('--dups', action='store_true')
    ap.add_argument('--top', type=int, default=30); ap.add_argument('--tsv')
    a = ap.parse_args()
    img = elf(a.binary); units = unit_map(a.units) if a.units else {}
    g, gc, u, uc, f = census(img, units)
    og = ogc = ou = ouc = of = None
    if a.compare:
        oimg = elf(a.compare); ounits = unit_map(a.compare_units) if a.compare_units else {}
        og, ogc, ou, ouc, of = census(oimg, ounits)
        print('.text %d (old %d, %+d); file %d (old %d)' %
              (img['text_size'], oimg['text_size'], img['text_size'] - oimg['text_size'], img['file'], oimg['file']))
    else:
        print('.text %d; file %d' % (img['text_size'], img['file']))
    table('group', g, gc, og, ogc)
    table('unit', u, uc, ou, ouc, a.top)
    one = collections.Counter(dict.fromkeys(f, 1)); oone = collections.Counter(dict.fromkeys(of or (), 1))
    table('function', f, one, of, oone, a.top) if not a.compare else table('function (largest growth)', f, one, of, oone, a.top)
    if a.dups:
        dups(a.binary, img, units, a.top)
    if a.tsv:
        with open(a.tsv, 'w') as out:
            for addr, size, names, unit in rows(img, units):
                out.write('%s\t%d\t%s\t%s\n' % (' '.join(names), size, unit or '?', group(names, unit)))


if __name__ == '__main__':
    main()
