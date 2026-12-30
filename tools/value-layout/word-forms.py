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
  (vw-both-immediate A B)             both operands are immediate WORDs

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


# Encoded increments of buffer position/length and modification
# counters. These locals and record fields are WORDs or WORD deltas.
BUFFER_DELTAS = {
    "nl_gb_modiff": {"inc"},
    "nl_gb_replace_plain": {"length"},
    "nl_si_mark": {"from"},
    "nl_si_hooked_after": {"at"},
    "nl_rx_propertize": {"asked"},
    "nl_rxbuf_point": {"(ptr-read-u64 record 112)"},
    "nl_buf_forward_char": {"(ptr-read-u64 r 120)"},
}

EMITTER = re.compile(
    r"-(?:mov-imm(?:32|64)) buf ('?\w+) 7\)\s*\(nelisp-asm-\w+-and-reg-reg buf \1[^()]*\)[^\n]*\s*"
    r"(?:;[^\n]*\s*)*(\(nelisp-asm-\w+-cmp-imm(?:32)? buf \1 [1-7]\))")
LISP = re.compile(r"\(=\s+\(logand\s+[\w-]+\s+7\)\s+[246]\)")
# The VM prototype emits machine instructions directly. These raw shifts
# and low-bit masks are the encoded fixnum ABI in that emitter.
VM_FIXNUM_EMITTER = re.compile(
    r"\(vmp-(?:sari|shli|shri) [^\s()]+ 2\)"
    r"|\(vmp-(?:andi32|testi8|test32i) [^\s()]+ 3\)"
    r"|\(vmp-andi [^\s()]+ -4\)|\(vmp--op t #x83 6 0 -4\)"
    r"|\(vmp-shri vmp-rdx 10\)|\(vmp-shri 0 9\)")


# These names and slots carry tagged sentinel fixnums in the regexp
# context, even when the native regexp status ABI uses raw negative ints.
RX_CONTEXT_SENTINEL = re.compile(
    r"\(rx_syntax_context -3\)|\(= rx_syntax_context -3\)"
    r"|\(ptr-write-u64 \(\+ to ,\(\* 8 (?:460|nelisp-rx-context-syntax-state-slot)\)\) 0 -3\)"
    r"|,\(\* 8 \(1- nelisp-rx-capture-length\)\) (?:-3|5)\)"
    r"|,\(\* 8 nelisp-rx-capture-length\)\) 5\)"
    r"|\(\* syntax-context-slot 8\) -3\)")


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
    yield from word_literals(text)
    yield from plain(text, "rx-context-fixnum", RX_CONTEXT_SENTINEL)


# These functions' arguments/results are WORDs by their native ABI.  An
# integer returned by nl_val_tag or sexp-tag is an object kind instead.
WORD_RESULTS = set("nl_cons_car_word nl_cons_cdr_word nl_vector_slot_word "
                   "nl_record_slot_word wf_arg_word nl_let_fcdr_w nl_let_fcar_w "
                   "nelisp_eval_call_w nl_word_canon nl_word_clone "
                   "nl_ent_w nl_vci_float nl_directcall_hash_get_leaf_w "
                   "nl_gv_fast wf_bytecode_w_cons2 wf_aot_cache_invalidate "
                   "bf_char_table_parent_w bf_expand_words_list_w bf_clear_string_bytes_w "
                   "m5_float_fast_w nl_alloc_symbol_named_w nl_intern_lookup_finish_w "
                   "nl_intern_lookup_pos_w nl_let_collect_nil_slot nl_s1_case_string "
                   "nl_s1_b64_encode nl_s1_b64_decode "
                   "vw-nil vw-t vw-fixnum vw-fixnum-shl vw-ref".split())
WORD_ARGUMENTS = {"nl_cons_car_word": (1,), "nl_cons_cdr_word": (1,),
                  "nl_val_tag": (1,), "nl_word_canon": (1,),
                  "nelisp_cons_construct_w": (1, 2),
                  "wf_bytecode_w_cons2": (1, 2),
                  "wf_word_store_out": (2,), "nl_vector_set_slot": (3,),
                  "nl_ht_marker_word_set": (3,), "nl_ct_extra_fill_value": (4,),
                  "nl_directcall_hash_get_leaf_w": (3,),
                  "nl_vci_float": (1,),
                  "nelisp_reader_parse_one_with_context_w": (6,)}


def word_literals(text):
    """Find literal nil/t in a provable local WORD flow, including stores."""
    forms = parse(text)
    # The dispatch table explicitly declares its result ABI.  Follow only
    # return positions; an argument or condition can still be a raw integer.
    def result_words(node, values=(3, 7)):
        if isinstance(node, tuple):
            if num(node) in values:
                yield node
        elif node:
            head = atom(node[0])
            if head == "if" and len(node) == 4:
                for branch in node[2:]:
                    yield from result_words(branch, values)
            elif head == "cond":
                for clause in node[1:]:
                    if isinstance(clause, Form) and len(clause) > 1:
                        yield from result_words(clause[-1], values)
            elif head in ("let", "let*", "seq", "progn") and len(node) > 1:
                yield from result_words(node[-1], values)

    for form in forms:
        body = None
        if (len(form) == 4 and isinstance(form[0], Form) and form[0]
                and atom(form[0][0]) in (":lit", ":u8")
                and atom(form[1]) == ":word" and atom(form[2]) == "."):
            body = form[3]
        elif form.quoted and len(form) > 1 and atom(form[0]) == ":word":
            # A generator may construct the arm with (cons '(:lit NAME)
            # '(:word if ...)), so the body is the tail of the quoted list.
            body = form[1:]
        if body is not None:
            for node in result_words(body):
                yield (node[1], node[2], "word-dispatch",
                       "(vw-nil)" if num(node) == 3 else "(vw-t)",
                       text[form.start:form.end], "-")
        # The AOT leaf generator documents BODY as a nonzero result WORD.
        # It is quoted inside an unquoted helper call, outside the usual
        # quoted-defun body traversal.
        if len(form) == 3 and atom(form[0]) == "nelisp-aot--leaf-guarded":
            for node in result_words(form[2]):
                yield (node[1], node[2], "word-generator",
                       "(vw-nil)" if num(node) == 3 else "(vw-t)",
                       text[form.start:form.end], "nelisp-aot--leaf-guarded")
    # Host generators return a syntax tree containing a WORD.  Their literal
    # result is an integer for the host's constant/purity tests, so the
    # appropriate replacement here is the layout constant, not a runtime form.
    host_generators = {"nelisp-cc-fxir-native--lower", "nelisp-cc-fxir-native--defun",
                       "nelisp-standalone--abi-definer-word", "nelisp-standalone--abi-fset-word",
                       "nelisp-aot-bytecode-dsl-defuns", "nelisp-aot--emit-block",
                       "nelisp-cc-fxir-native--direct-stmts",
                       "nelisp-standalone--vmproto-fast-run-form", "nelisp-standalone--rx-gap-form"}
    for definition in forms:
        if not (len(definition) > 3 and not definition.quoted and atom(definition[0]) == "defun"
                and atom(definition[1]) in host_generators):
            continue
        name = atom(definition[1])
        for form in forms:
            if not (definition.start < form.start < definition.end and form):
                continue
            head = atom(form[0])
            node = None
            if name in ("nelisp-standalone--vmproto-fast-run-form", "nelisp-standalone--rx-gap-form"):
                # The activation footer's function and the buffer's multibyte
                # flag are WORD fields, including in the generated fast runs.
                base, offset, value = ("foot", 0, 3) if name.endswith("fast-run-form") else ("r", 32, 7)
                if (form.quoted and head == "=" and len(form) == 3 and num(form[2]) == value
                        and isinstance(form[1], Form) and len(form[1]) == 3
                        and atom(form[1][0]) == "ptr-read-u64" and atom(form[1][1]) == base
                        and num(form[1][2]) == offset):
                    node = form[2]
                    yield (node[1], node[2], "word-generator", "(vw-nil)" if value == 3 else "(vw-t)",
                           text[form.start:form.end], name)
                continue
            if name == "nelisp-cc-fxir-native--direct-stmts":
                # The generated guard reads the live symbol function cell
                # and the cached closure's Lisp record slot 7.
                if form.quoted and head == "=" and len(form) == 3 and num(form[2]) == 3:
                    operand = form[1]
                    if atom(operand) == "cell" or (isinstance(operand, Form)
                            and len(operand) == 3 and atom(operand[0]) == "ptr-read-u64"
                            and isinstance(operand[1], Form) and len(operand[1]) == 3
                            and atom(operand[1][0]) == "+" and atom(operand[1][1]) == "grec"):
                        node = form[2]
                        yield (node[1], node[2], "word-generator", "(vw-nil)",
                               text[form.start:form.end], name)
                continue
            if name == "nelisp-aot--emit-block":
                # AOT direct calls pad missing optional Lisp arguments with nil.
                if (not form.quoted and head == "make-list" and len(form) == 3
                        and isinstance(form[1], Form) and len(form[1]) == 3
                        and atom(form[1][0]) == "-" and atom(form[1][1]) == "maxargs"
                        and atom(form[1][2]) == "n" and num(form[2]) == 3):
                    node = form[2]
                    yield (node[1], node[2], "word-generator", "'(vw-nil)",
                           text[form.start:form.end], name)
                continue
            if name == "nelisp-aot-bytecode-dsl-defuns":
                # Entry adapters read WORD arguments from MEM and build the
                # rest list by consing those same argument words onto RL.
                if (form.quoted and head == "if" and len(form) == 4
                        and isinstance(form[2], Form) and len(form[2]) == 3
                        and atom(form[2][0]) == "ptr-read-u64" and atom(form[2][1]) == "mem"
                        and num(form[3]) == 3):
                    node = form[3]
                elif (form.quoted and head == "rl" and len(form) == 2 and num(form[1]) == 3):
                    node = form[1]
                if node is not None:
                    yield (node[1], node[2], "word-generator", "(vw-nil)",
                           text[form.start:form.end], name)
                continue
            if form.quoted:
                continue
            if name == "nelisp-cc-fxir-native--lower":
                if head == "cons" and len(form) == 3 and atom(form[1]) == "nil":
                    node = form[2]
                elif head == "val" and len(form) == 2:
                    node = form[1]
            elif name == "nelisp-cc-fxir-native--defun" and head == "list" and len(form) == 3:
                if (atom(form[1]) == "v" or isinstance(form[1], Form) and form[1]
                        and atom(form[1][0]) == "nelisp-cc-fxir-native--local"):
                    node = form[2]
            elif head == "if" and len(form) == 4 and isinstance(form[1], Form):
                test = form[1]
                if len(test) == 3 and atom(test[0]) == "=" and atom(test[1]) == "x" and num(test[2]) == 0:
                    node = form[2]
            if node is not None and num(node) in (3, 7):
                kind = "nil" if num(node) == 3 else "t"
                yield (node[1], node[2], "word-generator", f"(nelisp-value-layout-constant :{kind})",
                       text[form.start:form.end], name)
    for definition in forms:
        if not (definition.quoted and len(definition) > 3
                and atom(definition[0]) == "defun" and atom(definition[1])):
            continue
        name = atom(definition[1])
        if name in MARKS:
            continue
        if name == "wf_mapcar_cap_setup":
            # Zero is the raw retry answer. The never answer is a WORD,
            # stored directly in the walk's Lisp cache root.
            for node in result_words(definition[-1], (5,)):
                yield (node[1], node[2], "word-fixnum-literal", "(vw-fixnum-literal 1)",
                       text[definition.start:definition.end], name)
        known = set()
        if name == "wf_bytecode_scratch":
            # A bytecode activation's +24 slot owns either nil or its
            # legacy scratch address. The address is itself a WORD.
            known.add("b")
        rooted_words = set()
        if name == "wf_bytecode_cleanup_kind_p":
            known.add("word")
        if name == "wf_bytecode_unwind_inline_cleanup":
            rooted_words.add("slot")
        if name == "nl_buf_leaf_run":
            # RESW receives the point/min/max result as a WORD.
            rooted_words.add("resw")
        reader_word_slots = set()
        bindings = []
        expressions = []

        def visit(form):
            if not isinstance(form, Form) or not form.quoted or not form:
                return
            head = atom(form[0])
            if head in ("let", "let*") and len(form) > 2 and isinstance(form[1], Form):
                for binding in form[1]:
                    if isinstance(binding, Form) and len(binding) == 2 and atom(binding[0]):
                        bindings.append((binding[0], binding[1], binding))
                        visit(binding[1])
                for body in form[2:]:
                    visit(body)
                return
            if head == "setq":
                for i in range(1, len(form) - 1, 2):
                    if atom(form[i]):
                        bindings.append((form[i], form[i + 1], form))
            if head in ("vw-is", "vw-isnt", "vw-addr") and len(form) == 3 and atom(form[2]):
                known.add(atom(form[2]))
            if head == "nelisp_reader_p_word_slot_set" and len(form) == 3 and atom(form[1]):
                reader_word_slots.add(atom(form[1]))
            expressions.append(form)
            for child in form[1:]:
                visit(child)

        def is_word(node):
            if isinstance(node, tuple):
                return atom(node) in known
            if not node:
                return False
            head = atom(node[0])
            if head in WORD_RESULTS:
                return True
            if head == "extern-call" and len(node) > 1 and atom(node[1]) in WORD_RESULTS:
                return True
            # The reader's marker-215 transport slot starts with a WORD;
            # sexp-tag on that slot is a raw load, not the semantic kind.
            if head == "sexp-tag" and len(node) == 2 and atom(node[1]) in reader_word_slots:
                return True
            if head in ("ptr-read-u64", "heap-read-u64") and len(node) == 3:
                return is_word_slot(node[1], node[2])
            if head == "if" and len(node) == 4:
                return is_word(node[2]) or is_word(node[3])
            if head in ("seq", "progn") and len(node) > 1:
                return is_word(node[-1])
            return False

        def is_word_slots(node):
            if isinstance(node, tuple):
                return atom(node) in rooted_words
            if not node:
                return False
            head = atom(node[0])
            if head in ("nl_root_frame", "nl_root_words", "nl_root_words_scratch"):
                return True
            if head == "+" and len(node) == 3:
                return is_word_slots(node[1])
            if head == "if" and len(node) == 4:
                return is_word_slots(node[2]) or is_word_slots(node[3])
            return False

        def is_word_slot(base, offset):
            return (is_word_slots(base) or
                    (isinstance(base, Form) and len(base) == 3 and atom(base[0]) == "vw-addr"
                     and atom(base[1]) == "cons" and num(offset) in (0, 8)) or
                    (isinstance(offset, Form) and len(offset) == 3 and atom(offset[0]) == "vw-off"
                     and atom(offset[1]) == "cons" and num(offset[2]) in (0, 8)))

        for form in definition[3:]:
            visit(form)
        # Assignments and initializers share a local's WORD representation.
        # Do not infer types from the number or the spelling of a variable.
        while True:
            before = (len(known), len(rooted_words))
            for var, value, _ in bindings:
                if is_word(value):
                    known.add(atom(var))
                if is_word_slots(value):
                    rooted_words.add(atom(var))
            if (len(known), len(rooted_words)) == before:
                break
        found = set()

        def literal(node, family, form):
            value = num(node)
            if value is None or node[1] in found:
                return
            if value in (3, 7):
                replacement = "(vw-nil)" if value == 3 else "(vw-t)"
            elif value != 1 and value % 4 == 1 and (
                    family in ("word-test", "word-argument")
                    or family == "word-store" and name == "nl_buf_leaf_run"):
                # The known WORD ABI makes these constant fixnums. Raw
                # negative interpreter statuses and JSON byte-pattern tests
                # are separate domains, even when their integer bits match.
                if (value == -3 and name == "m5_fx_run_body") or name == "nl_json_write_run":
                    return
                replacement = f"(vw-fixnum-literal {(value - 1) // 4})"
                family = "word-fixnum-literal"
            else:
                return
            found.add(node[1])
            return (node[1], node[2], family, replacement,
                    text[form.start:form.end], name)

        for var, value, form in bindings:
            if atom(var) in known:
                row = literal(value, "word-local", form)
                if row:
                    yield row
        if name in WORD_RESULTS:
            for node in result_words(definition[-1]):
                row = literal(node, "word-result", definition)
                if row:
                    yield row
        for form in expressions:
            head = atom(form[0])
            # Legacy view headers and raw status codes are distinct from
            # immediate values even when v1 gives them equal integers.
            if (name == "m5_fx_first_call_apply_3" and head == "ptr-write-u64" and len(form) == 4
                    and atom(form[1]) == "args" and num(form[2]) == 0
                    and isinstance(form[3], Form) and atom(form[3][0]) == "vw-t"):
                node = form[3]
                yield (node.start, node.end, "word-kind", "7", text[form.start:form.end], name)
            if (name == "m5_sort_value_error" and head == "seq" and form[-1] is definition[-1][-1]
                    and isinstance(form[-1], Form) and atom(form[-1][0]) == "vw-nil"):
                node = form[-1]
                yield (node.start, node.end, "word-kind", "3", text[form.start:form.end], name)
            if (head == "sar" and len(form) == 3 and num(form[2]) == 2
                    and isinstance(form[1], Form) and len(form[1]) == 3
                    and atom(form[1][0]) == "nl_ent_w" and num(form[1][2]) == 7):
                # The optional forwarding descriptor is nil or a fixnum;
                # decoding nil by shifting accidentally gives 1 in swap-nt.
                yield (form.start, form.end, "word-fixnum-decode", None,
                       text[form.start:form.end], name)
            # Local WORD transport also proves the operand of an immediate
            # test when the current definition has no explicit class test.
            if (head in ("=", "/=") and len(form) == 3
                    and isinstance(form[1], Form) and len(form[1]) == 3
                    and atom(form[1][0]) == "logand" and num(form[1][2]) == 1
                    and num(form[2]) in (0, 1)):
                operand = form[1][1]
                paired = (isinstance(operand, Form) and len(operand) == 3
                          and atom(operand[0]) == "logand"
                          and is_word(operand[1]) and is_word(operand[2]))
                if paired or is_word(operand):
                    yield (form.start, form.end, "word-immediate", None,
                           text[form.start:form.end], name)
            indices = WORD_ARGUMENTS.get(head, ())
            family = "word-argument"
            if head in ("=", "/=") and len(form) == 3:
                indices = tuple(i for i in (1, 2) if is_word(form[3 - i]))
                family = "word-test"
                # The JSON key cache stores a raw hash code or the raw
                # sentinel 3, independent of the value layout.
                if name == "nl_json_read_value" and atom(form[1]) == "hash":
                    indices = ()
            elif head == "if" and len(form) == 4 and is_word(form):
                indices = (2, 3)
                family = "word-result"
            elif head == "ptr-write-u64" and len(form) == 4:
                base, offset = form[1:3]
                if is_word_slot(base, offset):
                    indices = (3,)
                    family = "word-store"
            for i in indices:
                if i < len(form):
                    row = literal(form[i], family, form)
                    if row:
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
    fixnums = set()
    fixnum_fields = set()
    # These numeric reads are WORD-valued by their documented native ABI.
    word_slot_readers = {
        "nelisp_frame_slot_raw_word", "nelisp_frame_bind_slot_raw_word",
        "nelisp_frame_pop_depth_word", "nelisp_frame_push_depth_word",
        "nelisp_mirror_slot_raw_word", "nl_tp_slot", "nl_record_slot_word",
        "nl_vector_slot_word", "nl_la_value", "wf_arg_word", "nl_cons_car_word",
    }
    code = [f for f in forms if f.quoted and f and atom(f[0]) and f.end]
    for f in code:
        if (atom(f[0]) == "ptr-write-u64" and len(f) == 4
                and isinstance(f[3], Form) and f[3]
                and atom(f[3][0]) in ("vw-fixnum", "vw-fixnum-shl", "vw-fixnum-literal")):
            fixnum_fields.add((owner(f), norm(whole(f[1])), norm(whole(f[2]))))
        if atom(f[0]) in ("=", "/=") and len(f) == 3 and isinstance(f[1], Form) \
                and len(f[1]) == 3 and atom(f[1][0]) == "logand":
            mask, want = num(f[1][2]), num(f[2])
            if (mask, want) in ((7, 2), (7, 4), (7, 6), (3, 1)):
                if atom(f[1][1]) not in STATES:
                    evidence.add((owner(f), norm(whole(f[1][1]))))
                    if (mask, want) == (3, 1):
                        fixnums.add((owner(f), norm(whole(f[1][1]))))
        elif atom(f[0]) in ("vw-is", "vw-isnt", "vw-addr") and len(f) == 3:
            evidence.add((owner(f), norm(whole(f[2]))))
            if atom(f[0]) in ("vw-is", "vw-isnt") and atom(f[1]) == "fixnum":
                fixnums.add((owner(f), norm(whole(f[2]))))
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
        # A signed decode following an explicit fixnum type test depends on
        # the encoded payload shift. List it until that ABI is generalized.
        if head == "sar" and len(f) == 3 and num(f[2]) == 2:
            operand = f[1]
            word_call = isinstance(operand, Form) and operand and atom(operand[0]) in word_slot_readers
            word_field = (isinstance(operand, Form) and len(operand) == 3
                          and atom(operand[0]) in ("ptr-read-u64", "heap-read-u64")
                          and (where, norm(whole(operand[1])), norm(whole(operand[2]))) in fixnum_fields)
            # The AOT symbol switch decodes hash-table WORD fields and
            # bucket and chain elements, not the raw vector length.
            aot_hash_word = (name == "wf_aot_switch_sym" and isinstance(operand, Form)
                             and len(operand) == 3 and atom(operand[0]) == "ptr-read-u64"
                             and (atom(operand[1]) in {"ib", "nb"}
                                  or atom(operand[1]) == "fh" and num(operand[2]) in (48, 56, 64)))
            if (where, norm(whole(operand))) in fixnums or word_call or word_field or aot_hash_word:
                yield f.start, f.end, "fixnum-decode", f"(vw-fixnum-sar {whole(operand)})", src(f), name
        # The ASCII regexp map is a vector of encoded signed fixnums.
        if (name == "m5_rx_sy" and head == "/" and len(f) == 3 and num(f[2]) == 4
                and isinstance(f[1], Form) and len(f[1]) == 3
                and atom(f[1][0]) == "-" and num(f[1][2]) == 1):
            yield f.start, f.end, "fixnum-decode-division", None, src(f), name
        if (name == "m5_rx_syntax_at" and head == "=" and len(f) == 3
                and atom(f[1]) == "state" and num(f[2]) == -3):
            yield f.start, f.end, "rx-context-fixnum", None, src(f), name
        if (head == "+" and len(f) == 3 and num(f[2]) == 4
                and norm(whole(f[1])) in BUFFER_DELTAS.get(name, ())):
            yield f.start, f.end, "fixnum-delta", None, src(f), name
        if (name == "wf_mapcar_cap_fill" and head == "ptr-write-u64" and len(f) == 4
                and norm(whole(f[1])) == "(+ v (vw-off vectorlike 8))"
                and num(f[2]) == 0 and num(f[3]) == 309):
            yield f.start, f.end, "word-fixnum-literal", None, src(f), name
        # In-place cleanup and saved-local event kinds are stored as fixnums
        # in AUX slots, distinct from the raw unwind result/status ABI.
        if (name in {"wf_bytecode_w_aux_spill", "nl_sb_pop_saved_local"}
                and head == "=" and len(f) == 3
                and norm(whole(f[1])) == "(ptr-read-u64 slot 0)" and num(f[2]) == 13):
            yield f.start, f.end, "word-fixnum-literal", None, src(f), name
        if (name in {"wf_aot_lean_call", "wf_aot_prof"} and head == "+" and len(f) == 3
                and num(f[2]) == 4 and isinstance(f[1], Form) and len(f[1]) == 3
                and atom(f[1][0]) == "ptr-read-u64" and atom(f[1][1]) == "lc"):
            yield f.start, f.end, "fixnum-delta", None, src(f), name
        # These bit operations operate on the encoded payload, not a raw
        # pointer alignment or unrelated packed integer.
        if (name in {"nl_bit_ash_fixnum_w", "nl_bit_fixnum_w"}
                and head in ("logand", "logxor") and len(f) == 3 and num(f[2]) == -4):
            yield f.start, f.end, "fixnum-mask", None, src(f), name
        # These functions' contract is the physical compatibility view pool,
        # not an arbitrary 32-byte record or byte offset.
        if (name in {"nelisp_reader_p_slot", "nl_gc_mark_pool_slots",
                     "nl_compact_rw_pool_slots", "nl_fa_pool_slots",
                     "wf_bytecode_slot", "wf_bytecode_w_call_views",
                     "nl_fmt_sexp_try_reader_macro", "nl_fmt_sexp_write_list_body"}
                and head in ("*", "+") and len(f) == 3 and num(f[2]) == 32):
            yield f.start, f.end, "view-stride", None, src(f), name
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
            *plain(text, "emitter", EMITTER), *plain(text, "lisp", LISP),
            *(plain(text, "vm-fixnum", VM_FIXNUM_EMITTER) if name == "scripts/nelisp-vmproto.el" else ()))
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
