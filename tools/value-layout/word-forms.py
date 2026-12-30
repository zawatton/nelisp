#!/usr/bin/env python3
"""Value-word forms (Doc 252): rewrite, list and refuse direct tag arithmetic.

Native sources are quoted code.  Inside it the tag layout is spelled with the
forms of lisp/nelisp-value-layout.el (`nelisp-value-layout-lower'):

  (vw-is CLASS W) (vw-isnt CLASS W)   class tests
  (vw-addr CLASS W)                   object address of a reference WORD
  (vw-ref CLASS A [OFFSET])           reference WORD of an object address, plus a constant offset
  (vw-retag FROM TO W)                WORD of the same address in another class
  (vw-off CLASS FIELD)                FIELD's offset from the tagged WORD
  (vw-fixnum N) (vw-fixnum-shl N)     WORD of a range-checked integer (by * or shl)
  (vw-tag CLASS) (vw-bits W)          CLASS's low bits; a reference WORD's low bits
  (vw-slot) (vw-nil) (vw-t)           slot size in bytes, nil and t

  word-forms.py list [FILE...]     direct uses left: file:line, family, defun, form
  word-forms.py counts [FILE...]   the same, counted per file and family
  word-forms.py rewrite [FILE...]  replace every direct use this tool can prove
  word-forms.py check BASELINE     exit 1 when a file/family count grew

Two families are only listed.  `emitter' is a machine-code emitter that compares
a register masked with 7 against a literal class instead of
`nelisp-value-layout-constant'; `lisp' is the same test in ordinary Lisp.

The rewrite is by family.  `test', `addr' and `off' are decided by the form
itself or by evidence in the same definition (the operand is tag-tested, or a
full-word access is aligned only for one tag); everything else is only listed.
"""
from bisect import bisect_right
from collections import Counter
from pathlib import Path
import re
import runpy
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[2]
tokens = runpy.run_path(str(ROOT / "tools/ai/word-heap-accessors.py"))["tokens"]
CLASS = {0: "view", 2: "cons", 4: "string", 6: "vectorlike"}
WIDE = re.compile(r"(?:heap|ptr)-(?:read|write)-u64$")
ACCESS = re.compile(r"(?:heap|ptr)-(?:read|write)-[us](?:8|16|32|64)$")
INT = re.compile(r"-?[0-9]+$")
# Operands of (+ X 6) that are positions, not object addresses.
COUNTS = {"pc", "offset", "i", "at", "n"}
# Byte positions, indices, and fixnum increments in these definitions.
POSITIONS = {"nl_json_read_string_decode": {"s", "o"}, "nl_json_read_value": {"e"},
             "nl_json_write_run": {"s", "o"}, "bf_scan_file_bytes_w": {"pos"},
             "bf_mksym_suffix": {"s"}, "m5_rx_scan": {"entry"},
             "nl_native_handlers_land_v2": {"r"},
             "wf_bytecode_w_fast_run": {"a", "tail-value"},
             "nl_ht_remove_index": {"cnt"}, "nl_sb_pop_saved_local": {"count-word"},
             "nl_sp_comment": {"incomment"}, "nl_rx_context": {"done"},
             "m5_fx_run_body": {"a"}, "-": {",a"}}
# Operands reviewed by hand: with this tag they are WORDs in every definition.
WORDS = {6: set("b record buffer caps context codes memo owner box hint w f gobj fd old "
                "obj sexp-ptr src".split()),
         4: set("w string word p out arg fmt result".split()),
         2: set("src cur2".split()),
         0: set("w word val value arg key k sym data tag name function saved src src_slot "
                "carw cdrw valw saved0 nsecond kw target table init sy view nw arg0 arg1 "
                "val-ptr args_list_ptr v a b bfn box p ,param".split())}
CLASSED = {"w", "a", ",a", "value", "name", "src", "sexp-ptr", "fn", "func", "fw", "item",
           "other", "word", "e"}
# Raw states and token classes whose low bits look like a fixnum's.
STATES = {"mode", "state", "mantissa", "class"}
# These read header mark bits, not a WORD.
MARKS = set("""nl_dump_compact_assign nl_alloc_large_fast nl_alloc_pop_fast nl_gc_index_fill_boot_stream
               nl_gc_index_fill_extent nl_gc_index_fill_extent_slow nl_gc_index_fill nl_gc_sweep_merge_range nl_cold_clear_marks""".split())
ADDRESS = {0: ("nl_alloc_", "bf_identity_hash", "nl_bvx_", "nl_dump_include")}
# Definitions that own the layout, generated data, and sources that run as
# ordinary Lisp in the image.
SKIP = {"lisp/nelisp-value-layout.el", "lisp/nelisp-fxir-native-data.el"}


EMITTER = re.compile(
    r"-(?:mov-imm(?:32|64)) buf ('?\w+) 7\)\s*\(nelisp-asm-\w+-and-reg-reg buf \1[^()]*\)[^\n]*\s*"
    r"(?:;[^\n]*\s*)*(\(nelisp-asm-\w+-cmp-imm(?:32)? buf \1 [1-7]\))")
LISP = re.compile(r"\(=\s+\(logand\s+[\w-]+\s+7\)\s+[246]\)")


def plain(text, family, pattern):
    """Yield the rows of a listed-only FAMILY found by PATTERN."""
    for m in pattern.finditer(text):
        k = m.lastindex and 2 or 0
        found = text.rfind("\n(def", 0, m.start())
        name = re.match(r"\n\(\S+ (\S+)", text[found:]).group(1) if found >= 0 else "-"
        yield m.start(k), m.end(k), family, None, m.group(k), name


def others():
    """Files whose Lisp may read raw WORDs but holds no quoted native units."""
    native = set(paths())
    out = subprocess.check_output(["git", "ls-files", "lisp", "scripts", "packages/*/src"],
                                  cwd=ROOT, text=True)
    return [n for n in out.split()
            if n.endswith(".el") and n not in native and n not in SKIP
            and "logand" in (ROOT / n).read_text(errors="replace")]


def paths():
    out = subprocess.check_output(["git", "ls-files", "lisp", "scripts"], cwd=ROOT, text=True)
    for name in out.split():
        base = name.rsplit("/", 1)[-1]
        if name in SKIP or not name.endswith(".el"):
            continue
        if (base.startswith("nelisp-cc-") or name.startswith("scripts/native/")
                or base in ("nelisp-standalone-build.el", "nelisp-aot-bytecode.el")):
            yield name


class Form(list):
    """A list form with its source span and whether it is quoted code."""
    start = end = 0
    quoted = False


def parse(text):
    """Return every list form of TEXT with children, outermost first."""
    forms, stack, prefix = [], [], []
    for token, start, end in tokens(text):
        if token in ("'", "`", ",", "@", ",@", "#'"):
            prefix.append(token)
            continue
        parent = stack[-1] if stack else None
        inherited = parent.quoted if parent is not None else False
        quoted = inherited
        for mark in prefix:
            quoted = True if mark in ("'", "`") else False if mark in (",", ",@", "@") else quoted
        if parent and atom(parent[0]) in ("quote", "backquote"):
            quoted = True
        if token in "([" and len(token) == 1:
            form = Form()
            form.start, form.quoted, form.pre = start, quoted, tuple(prefix)
            if parent is not None:
                parent.append(form)
            stack.append(form)
            forms.append(form)
        elif token in ")]" and len(token) == 1:
            if stack:
                stack.pop().end = end
        elif parent is not None:
            parent.append((token, start, end, tuple(prefix)))
        prefix = []
    return forms


def atom(x):
    return x[0] if isinstance(x, tuple) else None


def num(x):
    a = atom(x)
    return int(a) if a and INT.match(a) and not x[3] else None


def residue(x):
    """The sum of X's literal terms: an address of an 8-byte field has 0 mod 8."""
    if isinstance(x, tuple):
        return num(x) or 0
    head = atom(x[0]) if x else None
    if head == "+":
        return sum(residue(y) for y in x[1:])
    if head == "-" and len(x) > 2:
        return residue(x[1]) - sum(residue(y) for y in x[2:])
    return 0


def terms(x):
    """The literal terms of the sum X that are no multiple of 8."""
    if isinstance(x, tuple):
        return [x] if (num(x) or 0) % 8 else []
    head = atom(x[0]) if x else None
    return [t for y in x[1:] for t in terms(y)] if head == "+" else []


def folded(group, evidence):
    """Yield (form, term or None, tag): offsets that carry a tag inside a sum.

    An 8-byte access is aligned, so a sum of 2 mod 8 is a field of a WORD whose
    tag is 6.  GROUP is one definition; EVIDENCE its class-tested variables."""
    bases, sums = set(), []
    for f in group:
        head = atom(f[0])
        if head and WIDE.match(head) and len(f) >= 3:
            if atom(f[1]):
                bases.add(atom(f[1]))
            sums += [x for x in f[1:3]] if (residue(f[1]) + residue(f[2])) % 8 else []
    for f in group:
        head = atom(f[0])
        bound = f[1] if len(f) == 2 and head in bases else (
            f[2] if head == "setq" and len(f) == 3 and atom(f[1]) in bases else None)
        while isinstance(bound, Form) and bound and atom(bound[0]) == "if" and len(bound) == 4:
            sums.append(bound[2])
            bound = bound[3]
        if bound is not None:
            sums.append(bound)
        if head == "+" and len(f) > 2 and atom(f[1]) in evidence and residue(f) % 8 == 2:
            sums.append(f)
    seen = set()
    for x in sums:
        if not isinstance(x, Form) or x.start in seen or not x.end:
            continue
        seen.add(x.start)
        if atom(x[0]) == "-" and len(x) == 3 and num(x[2]) in (2, 4, 6):
            yield x, None, num(x[2])
        elif atom(x[0]) == "+" and len(terms(x)) == 1 and residue(x) % 2 == 0:
            term = terms(x)[0]
            if term[1] not in seen:
                seen.add(term[1])
                yield x, term, -num(term) % 8


def scan(text):
    """Yield (start, end, family, replacement or None, form, defun)."""
    for row in candidates(text):
        # The x86-64 MOVABS stub's immediate starts two bytes into machine code.
        # CODEPAGE is a raw executable-memory address, not a tagged object.
        if (row[2] == "off" and " ".join(row[4].split()) ==
                "(ptr-write-u64 (+ codepage ,(plist-get stub :offset)) 2 "
                "(data-addr ,(intern (plist-get stub :name))))"):
            continue
        operand = re.match(r"\((?:[-+]|<=) (,?[a-z][a-z0-9_-]*) [0-9]", row[4])
        if operand and operand[1] in POSITIONS.get(row[5], ()):
            continue
        yield row


def candidates(text):
    forms = parse(text)
    src = lambda x: text[x[1]:x[2]] if isinstance(x, tuple) else text[x.start:x.end]
    whole = lambda x: "".join(x[3] if isinstance(x, tuple) else x.pre) + src(x)
    # The innermost quoted definition owns its variables.
    defs = [f for f in forms if len(f) > 2 and atom(f[0]) == "defun" and f.quoted]
    starts = [f.start for f in defs]

    def owner(form):
        i = bisect_right(starts, form.start) - 1
        while i >= 0:
            if defs[i].end >= form.end:
                return i
            i -= 1
        return -1

    norm = lambda s: re.sub(r"\s+", " ", s)
    evidence = set()
    code = [f for f in forms if f.quoted and f and atom(f[0]) and f.end]
    for f in code:
        if atom(f[0]) in ("=", "/=") and len(f) == 3 and isinstance(f[1], Form) \
                and len(f[1]) == 3 and atom(f[1][0]) == "logand":
            mask, want = num(f[1][2]), num(f[2])
            if (mask, want) in ((7, 2), (7, 4), (7, 6), (3, 1)):
                if atom(f[1][1]) not in STATES:
                    evidence.add((owner(f), norm(whole(f[1][1]))))
        elif atom(f[0]) in ("vw-is", "vw-isnt", "vw-addr") and len(f) == 3:
            evidence.add((owner(f), norm(whole(f[2]))))
    done = set()
    groups = {}
    for f in code:
        groups.setdefault(owner(f), []).append(f)
    for where, group in groups.items():
        name = (atom(defs[where][1]) or "-") if where >= 0 else "-"
        if name in MARKS:
            continue
        for f, term, tag in folded(group, {x for w, x in evidence if w == where}):
            if term is None:
                yield (f.start, f.end, "folded", f"(vw-addr {CLASS[tag]} {whole(f[1])})", src(f), name)
            else:
                yield (term[1], term[2], "folded",
                       f"(vw-off {CLASS[tag]} {num(term) + tag})", src(f), name)
    # (let* ((TAG (logand W 7))) ... (= TAG 6)): the comparison names a class.
    for f in code:
        if atom(f[0]) not in ("let", "let*") or len(f) < 3 or not isinstance(f[1], Form):
            continue
        for b in f[1]:
            if not (isinstance(b, Form) and len(b) == 2 and isinstance(b[1], Form)
                    and len(b[1]) == 3 and atom(b[1][0]) == "logand" and num(b[1][2]) == 7
                    and whole(b[1][1]) in CLASSED):
                continue
            uses = [c for c in code if f.start < c.start < f.end and atom(c[0]) in ("=", "/=")
                    and len(c) == 3 and whole(c[1]) == whole(b[0])]
            # A header mark or an octal digit is compared with other numbers.
            if any(num(c[2]) not in CLASS for c in uses):
                continue
            for c in uses:
                if num(c[2]):
                    where = owner(c)
                    yield (c[2][1], c[2][2], "class", f"(vw-tag {CLASS[num(c[2])]})", src(c),
                           (atom(defs[where][1]) or "-") if where >= 0 else "-")
    for f in code:
        head, where = atom(f[0]), owner(f)
        name = (atom(defs[where][1]) or "-") if where >= 0 else "-"
        known = lambda x: (where, norm(whole(x))) in evidence
        if head in ("=", "/=") and len(f) == 3 and isinstance(f[1], Form) \
                and len(f[1]) == 3 and atom(f[1][0]) == "logand" and num(f[2]) is not None:
            mask, want, word = num(f[1][2]), num(f[2]), f[1][1]
            cls = None
            if name in MARKS:
                continue
            if mask == 7 and want in CLASS and (
                    want or known(word) or (whole(word) in WORDS[0]
                                            and not name.startswith(ADDRESS[0]))):
                cls = CLASS[want]
            elif mask == 3 and want == 1:
                # A shifted header (symbol flags) or a raw state is not a WORD.
                if atom(word) in STATES or isinstance(word, Form) and atom(word[0]) == "sar":
                    continue
                cls = "fixnum"
            elif mask == 1 and want in (0, 1) and known(word):
                cls = "immediate" if want else "heap"
            if cls or known(word) and mask in (1, 3, 7) or mask == 7 and want:
                done.add(f[1].start)
                yield (f.start, f.end, "test", cls and
                       f"({'vw-is' if head == '=' else 'vw-isnt'} {cls} {whole(word)})", src(f), name)
        elif head in ("=", "/=") and len(f) == 3 and num(f[2]) in (3, 7) and known(f[1]) \
                and name not in MARKS:
            yield (f.start, f.end, "nil" if num(f[2]) == 3 else "t",
                   f"({'vw-is' if head == '=' else 'vw-isnt'} "
                   f"{'nil' if num(f[2]) == 3 else 't'} {whole(f[1])})", src(f), name)
        elif head == "logand" and len(f) == 3 and num(f[2]) in (1, 3, 6, 7) and f.start not in done:
            if num(f[2]) == 6 and (known(f[1]) or atom(f[1]) in ("w", "kw", "old", "word")):
                yield f.start, f.end, "mask", f"(vw-bits {whole(f[1])})", src(f), name
            elif known(f[1]) or num(f[2]) == 7 and whole(f[1]) in WORDS[0]:
                yield f.start, f.end, "mask", None, src(f), name
        elif head == "-" and len(f) == 3 and num(f[2]) in (2, 4, 6):
            if known(f[1]) or atom(f[1]) in WORDS[num(f[2])] \
                    or isinstance(f[1], Form) and num(f[2]) == 6 \
                    or isinstance(f[1], Form) and atom(f[1][0]) in ("nl_alloc_str_w", "nl_cons_car_word"):
                yield (f.start, f.end, "addr",
                       f"(vw-addr {CLASS[num(f[2])]} {whole(f[1])})", src(f), name)
        elif head == "+" and len(f) == 3 and num(f[2]) == 1 and isinstance(f[1], Form) \
                and len(f[1]) == 3 and atom(f[1][0]) in ("*", "shl") \
                and num(f[1][2]) == (4 if atom(f[1][0]) == "*" else 2):
            yield (f.start, f.end, "fixnum", 
                   f"({'vw-fixnum' if atom(f[1][0]) == '*' else 'vw-fixnum-shl'} {whole(f[1][1])})",
                   src(f), name)
        elif head == "+" and len(f) == 3 and num(f[2]) == 6 and f.end \
                and (atom(f[1]) not in COUNTS if atom(f[1]) else
                     atom(f[1][0]) not in ("*", "shl")):
            yield f.start, f.end, "ref", f"(vw-ref vectorlike {whole(f[1])})", src(f), name
        elif head == "+" and len(f) == 3 and num(f[2]) in (2, 4) and f.end \
                and atom(f[1]) not in COUNTS:
            # A cons or string reference spelled by hand, or a position: listed
            # only, so that the gate refuses new ones.
            yield f.start, f.end, "ref24", None, src(f), name
        elif head == "if" and len(f) == 4 and {num(f[2]), num(f[3])} == {3, 7} \
                and name != "nl_rxc_dec":
            # A predicate's value: nil or t.
            for x in f[2:]:
                yield x[1], x[2], "result", "(vw-t)" if num(x) == 7 else "(vw-nil)", src(f), name
        elif head in ("nelisp_cons_construct_w", "wf_bytecode_w_cons2"):
            for x in f[1:]:
                if num(x) in (3, 7):
                    yield x[1], x[2], "result", "(vw-t)" if num(x) == 7 else "(vw-nil)", src(f), name
        elif head == "alloc-bytes" and len(f) == 3 and num(f[1]) == 32 and num(f[2]) == 8:
            yield f.start, f.end, "slot", "(alloc-bytes (vw-slot) 8)", src(f), name
        elif head and ACCESS.match(head) and len(f) >= 3:
            off, base, wide = num(f[2]), f[1], head.endswith("64")
            if isinstance(base, Form) and len(base) == 3 and atom(base[0]) == "-" \
                    and num(base[2]) in (2, 4, 6) and off is not None and off % 8 == 0 \
                    and wide and not known(base[1]):
                yield (base.start, base.end, "addr",
                       f"(vw-addr {CLASS[num(base[2])]} {whole(base[1])})", src(base), name)
            if off is None or off % 2 or off % 8 == 0:
                continue
            tag = -off % 8
            if (wide or off < 0) and off + tag >= 0:
                yield (f[2][1], f[2][2], "off", f"(vw-off {CLASS[tag]} {off + tag})", src(f), name)


def rewrite(text):
    """Apply every provable rewrite until none is left (forms nest)."""
    total = Counter()
    while True:
        edits, last = [], -1
        for start, end, family, new, _, _ in sorted(scan(text), key=lambda r: r[0]):
            if new and start >= last:
                edits.append((start, end, new))
                total[family] += 1
                last = end
        if not edits:
            return text, total
        for start, end, new in reversed(edits):
            text = text[:start] + new + text[end:]


def main():
    if len(sys.argv) < 2 or sys.argv[1] not in ("list", "counts", "rewrite", "check"):
        raise SystemExit(__doc__)
    mode, args = sys.argv[1], sys.argv[2:]
    chosen = args if args and mode != "check" else None
    names = chosen or list(paths())
    native = set(names) if not chosen else set(paths())
    if mode != "rewrite" and not chosen:
        names += others()
    counts = Counter()
    for name in names:
        text = (ROOT / name).read_text()
        if mode == "rewrite":
            new, total = rewrite(text)
            if new != text:
                (ROOT / name).write_text(new)
                print(name, *(f"{k}={v}" for k, v in sorted(total.items())))
            continue
        line = [0, *(m.end() for m in re.finditer("\n", text))]
        rows = scan(text) if name in native or chosen and name not in others() else (
            *plain(text, "emitter", EMITTER), *plain(text, "lisp", LISP))
        for start, _, family, _, form, defun in rows:
            counts[name, family] += 1
            if mode == "list":
                print(f"{name}:{bisect_right(line, start)}\t{family}\t{defun}\t"
                      + re.sub(r"\s+", " ", form)[:120])
    if mode == "counts":
        for (name, family), n in sorted(counts.items()):
            print(name, family, n, sep="\t")
    if mode == "check":
        saved = Counter()
        for row in Path(args[0]).read_text().splitlines():
            if row and not row.startswith("#"):
                name, family, n = row.split("\t")
                saved[name, family] = int(n)
        grown = [(k, n) for k, n in sorted(counts.items()) if n > saved[k]]
        for (name, family), n in grown:
            print(f"{name}: {family}: {n} direct uses, {saved[name, family]} allowed; "
                  "use a vw- form (tools/value-layout/word-forms.py)")
        print(f"VALUE-WORD-FORMS files={len(names)} direct={sum(counts.values())} "
              f"grown={len(grown)} {'FAIL' if grown else 'PASS'}")
        return bool(grown)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
