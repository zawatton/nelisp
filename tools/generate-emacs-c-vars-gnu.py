#!/usr/bin/env python3
"""Generate emacs-c-vars-gnu.el from GNU Emacs 31.1 C sources (syms_of_* initial values).

Usage: tools/generate-emacs-c-vars-gnu.py GNU-31.1-SRC-DIR OUT.el
GNU-31.1-SRC-DIR is the src/ directory of an Emacs 31.1 source tree."""
import re, sys, glob, os
SRC = sys.argv[1]; OUT = sys.argv[2]
files = sorted(glob.glob(os.path.join(SRC, '*.c')))
text = {f: open(f, encoding='utf-8', errors='replace').read() for f in files}
# DEFSYM (Qfoo, "foo")
qsym = {}
for t in text.values():
    for m in re.finditer(r'DEFSYM\s*\(\s*(Q\w+)\s*,\s*"([^"]*)"\s*\)', t):
        qsym[m.group(1)] = m.group(2)
# Plain constants behind #define, so that `make_fixnum (DEFAULT_X)' converts.
MACROS = ('DEFAULT_TAB_BAR_BUTTON_MARGIN', 'DEFAULT_TAB_BAR_BUTTON_RELIEF',
          'DEFAULT_TOOL_BAR_BUTTON_MARGIN', 'DEFAULT_TOOL_BAR_BUTTON_RELIEF',
          'MAX_IMAGE_SIZE', 'EMACS_CLASS')
headers = [open(f, encoding='utf-8', errors='replace').read()
           for f in glob.glob(os.path.join(SRC, '*.h'))]
macro = {}
for t in headers + list(text.values()):
    for m in re.finditer(r'^#\s*define\s+(\w+)\s+\(?("[^"\n]*"|-?[\d.]+)\)?\s*(?:/\*.*)?$', t, re.M):
        if m.group(1) in MACROS: macro.setdefault(m.group(1), m.group(2))
missing = [n for n in MACROS if n not in macro]
if missing: raise ValueError(f'No plain #define found for {missing}')
# Terminal-local variables that a new terminal starts with nil.
KBOARD_NIL = ('default-minibuffer-frame', 'last-repeatable-command', 'system-key-alist')
def cstr(s):
    out = s.encode('utf-8').decode('unicode_escape').encode('latin-1', 'replace').decode('utf-8', 'replace')
    return '"' + out.replace('\\', '\\\\').replace('"', '\\"').replace('\n', '\\n') + '"'
def split_args(s):
    args, depth, cur, q = [], 0, '', False
    for ch in s:
        if ch == '"' and (not cur.endswith('\\')): q = not q
        if not q and ch == '(': depth += 1
        if not q and ch == ')': depth -= 1
        if not q and ch == ',' and depth == 0: args.append(cur.strip()); cur = ''; continue
        cur += ch
    if cur.strip(): args.append(cur.strip())
    return args
def conv(e, kind):
    e = re.sub(r'\b(' + '|'.join(MACROS) + r')\b', lambda m: macro[m.group(1)], e.strip())
    e = re.sub(r'^\((.*)\)$', r'\1', e)
    if kind == 'BOOL':
        if e in ('true', '1'): return 't'
        if e in ('false', '0'): return 'nil'
        return None
    if kind == 'INT':
        if re.fullmatch(r'-?\d+', e): return e
        m = re.fullmatch(r'(\d+)\s*<<\s*(\d+)', e)
        if m: return str(int(m.group(1)) << int(m.group(2)))
        return None
    if e == 'Qnil': return 'nil'
    if e == 'Qt': return 't'
    m = re.fullmatch(r'make_(?:fixnum|int)\s*\(\s*(-?\d+)\s*\)', e)
    if m: return m.group(1)
    m = re.fullmatch(r'make_float\s*\(\s*(-?[\d.]+)\s*\)', e)
    if m: return m.group(1) if '.' in m.group(1) else m.group(1) + '.0'
    m = re.fullmatch(r'(?:build_string|build_pure_c_string|build_unibyte_string|make_pure_c_string)\s*\(\s*("(?:[^"\\]|\\.)*")\s*(?:,\s*\d+\s*)?\)', e)
    if m: return cstr(m.group(1)[1:-1])
    if re.fullmatch(r'Q\w+', e) and e in qsym: return "'" + qsym[e]
    m = re.fullmatch(r'intern(?:_c_string)?\s*\(\s*"([^"]*)"\s*\)', e)
    if m: return "'" + m.group(1)
    m = re.fullmatch(r'Fmake_char_table\s*\(\s*(Q\w+)\s*,\s*(.+)\)', e, re.S)
    if m:
        sub = 'nil' if m.group(1) == 'Qnil' else ("'" + qsym[m.group(1)] if m.group(1) in qsym else None)
        init = conv(m.group(2), 'LISP')
        if sub is not None and init is not None:
            return '(make-char-table ' + sub + ' ' + init + ')'
    m = re.fullmatch(r'list(\d)\s*\((.*)\)', e, re.S)
    if m:
        items = [conv(a, 'LISP') for a in split_args(m.group(2))]
        if all(i is not None for i in items):
            return "'(" + ' '.join(i.lstrip("'") for i in items) + ")"
    return None
# Values that C computes at startup, spelled out from GNU 31.1 on GNU/Linux:
# emacs.c emacs_copyright; keyboard.c init_while_no_input_ignore_events and
# init_kboard (a keymap inheriting `function-key-map'); lread.c
# DYNAMIC_LIB_SUFFIX and DYNAMIC_LIB_SECONDARY_SUFFIX.
COMPUTED = {
    'dynamic-library-suffixes':
        '(cond ((eq system-type \'windows-nt) \'(".dll" ""))'
        ' ((eq system-type \'darwin) \'(".dylib" ".so")) (t \'(".so" "")))',
    'emacs-copyright': '"Copyright (C) 2026 Free Software Foundation, Inc."',
    # character.c syms_of_character; characters.el clears unassigned codes.
    'printable-chars':
        "(let ((table (make-char-table nil nil))) (set-char-table-range table '(32 . 126) t) (set-char-table-range table '(160 . #x3fffff) t) table)",
    'local-function-key-map':
        '(let ((map (make-sparse-keymap))) (set-keymap-parent map function-key-map) map)',
    'while-no-input-ignore-events':
        "'(sleep-event thread-event file-notify select-window help-echo move-frame"
        " iconify-frame make-frame-visible focus-in focus-out config-changed-event"
        " selection-request monitors-changed toolkit-theme-changed)",
}
ok, skipped = [], []
# Read-only in GNU (make_symbol_constant): never assign them.
constants = set()
for t in text.values():
    constants.update(re.findall(r'make_symbol_constant\s*\(\s*intern_c_string\s*\(\s*"([^"]+)"', t))
defvar_re = re.compile(r'DEFVAR_(LISP|LISP_NOPRO|INT|BOOL|PER_BUFFER|KBOARD)\s*\(\s*"([^"]+)"\s*,\s*([^,]+?)\s*,', re.S)
buf = text.get(os.path.join(SRC, 'buffer.c'), '')
# integer-width is declared by syms_of_alloc but initialized by init_bignum.
external_initializers = {'integer-width': 'bignum.c'}
for f, t in text.items():
    for m in defvar_re.finditer(t):
        kind, name, cvar = m.group(1), m.group(2), m.group(3).strip().lstrip('&')
        k = 'LISP' if kind.startswith('LISP') else kind
        if name in COMPUTED: ok.append((name, COMPUTED[name], False)); continue
        if name in constants: skipped.append((name, 'read-only constant in GNU')); continue
        if kind == 'KBOARD' and name in KBOARD_NIL: ok.append((name, 'nil', False)); continue
        if kind == 'KBOARD': skipped.append((name, 'kboard-local')); continue
        if kind == 'PER_BUFFER':
            field = re.sub(r'.*\(\s*\w+\s*,\s*(\w+)\s*\)', r'\1', cvar) if 'BVAR' in cvar else cvar
            mm = re.search(r'bset_' + re.escape(field) + r'\s*\(\s*&buffer_defaults\s*,\s*(.+?)\);', buf, re.S) \
                 or re.search(r'XSETFASTINT\s*\(\s*BVAR\s*\(\s*&buffer_defaults\s*,\s*' + re.escape(field) + r'\s*\)\s*,\s*(\d+)\s*\)', buf)
            if not mm: v = 'nil'
            else:
                v = mm.group(1) if mm.group(1).isdigit() else conv(mm.group(1), 'LISP')
            if v is None: skipped.append((name, 'buffer default not a literal')); continue
            ok.append((name, v, True)); continue
        # function body: from DEFVAR to the end of the enclosing function
        end = t.find('\n}', m.end())
        body = t[m.end(): end if end > 0 else len(t)]
        assignment = r'(?<![\w.>])' + re.escape(cvar) + r'\s*=\s*(.+?);'
        am = re.search(assignment, body, re.S)
        if not am and name in external_initializers:
            source = text[os.path.join(SRC, external_initializers[name])]
            am = re.search(assignment, source, re.S)
            if not am:
                raise ValueError(f'No initializer found for {name}')
        if not am:
            v = {'LISP': 'nil', 'INT': '0', 'BOOL': 'nil'}[k]
        else:
            v = conv(am.group(1), k)
            if v is None: skipped.append((name, 'initial value computed in C: ' + ' '.join(am.group(1).split())[:60])); continue
        ok.append((name, v, False))
# syms_of_* make some forwarded variables automatically buffer-local
# (syntax-propertize--done, deactivate-mark, wrap-prefix, ...).
symbol_names = {}
for t in text.values():
    symbol_names.update(re.findall(r'DEFSYM\s*\(\s*(Q\w+)\s*,\s*"([^"]+)"\s*\)', t))
auto_local = set()
for t in text.values():
    for m in re.finditer(r'Fmake_variable_buffer_local\s*\(\s*(?:intern(?:_c_string)?\s*\(\s*"([^"]+)"\s*\)|(Q\w+))\s*\)', t):
        name = m.group(1) or symbol_names.get(m.group(2))
        if name: auto_local.add(name)
seen = set(); res = []
for n, v, bl in sorted(ok):
    if n in seen: continue
    seen.add(n); res.append((n, v, bl))
with open(OUT, 'w') as o:
    o.write(";;; emacs-c-vars-gnu.el --- GNU 31.1 C-level variables and their initial values  -*- lexical-binding: t; -*-\n"
            ";; GENERATED by tools/generate-emacs-c-vars-gnu.py from the GNU Emacs 31.1 C sources\n"
            ";; (src/*.c DEFVAR_* and their syms_of_* initial values; DEFVAR_PER_BUFFER defaults from\n"
            ";; buffer.c's buffer_defaults).  Do not edit by hand.  Each variable gets GNU's C initial\n"
            ";; value unless the NeLisp substrate already binds it; Lisp files set the rest as in GNU.\n"
            ";; Every C DEFVAR is special in GNU, so a variable the substrate already binds is still\n"
            ";; declared special; otherwise a lexical `let' of it would not reach called functions.\n\n")
    for n, v, bl in res:
        en = re.sub(r'([^A-Za-z0-9+*/_<>=:!?.%&~^@-])', r'\\\1', n)
        if n == 'w32-use-full-screen-buffer':
            o.write(";; w32 builds only: frame.el's `display-mouse-p' reads (boundp ...) as\n"
                    ";; \"a w32 console has a mouse\", so defining it elsewhere enables dialogs on a tty.\n"
                    "(when (eq system-type 'windows-nt)\n"
                    f"  (unless (boundp '{en}) (condition-case nil (defvar {en} {v}) (error nil))))\n")
            continue
        if n == 'fill-column':
            o.write(";; The prelude defines fill-column before the generated Lisp loads.\n"
                    ";; Leave its provenance to the C variable entry in DOC.\n")
        else:
            o.write(f"(if (boundp '{en}) (internal--define-uninitialized-variable '{en}) (condition-case nil (defvar {en} {v}) (error nil)))\n")
        if bl or n in auto_local: o.write(f"(make-variable-buffer-local '{en})\n")
    o.write("\n;; DEFVAR_PER_BUFFER: `kill-local-variable' notifies no watcher for these\n"
            ";; (data.c Fkill_local_variable, SYMBOL_FORWARDED).\n"
            "(dolist (symbol '(" + ' '.join(n for n, _, bl in res if bl) + "))\n"
            "  (put symbol 'nelisp--per-buffer t))\n")
    o.write("\n;; Skipped (value computed at run time in C, or kboard-local):\n")
    for n, why in sorted(set(skipped)):
        if n not in seen: o.write(f";;   {n}: {why}\n")
    o.write("\n;; The skipped variables are still C DEFVARs, so declare them special.\n")
    for n in sorted(set(n for n, _ in skipped) - seen):
        en = re.sub(r'([^A-Za-z0-9+*/_<>=:!?.%&~^@-])', r'\\\1', n); o.write(f"(internal--define-uninitialized-variable '{en})\n")
    # syms_of_* also fill some char-tables after creating them, e.g.
    # character.c: CHAR_TABLE_SET (Vauto_fill_chars, ' ', Qt).  The
    # substrate may already bind the table, so set the entries either way.
    lispname = {}
    for t in text.values():
        for m in re.finditer(r'DEFVAR_LISP\s*\(\s*"([^"]+)"\s*,\s*(V\w+)', t):
            lispname[m.group(2)] = m.group(1)
    sets = []
    for f in files:
        for m in re.finditer(r"CHAR_TABLE_SET\s*\(\s*(V\w+)\s*,\s*'(\\?.)'\s*,\s*(Qt|Qnil)\s*\)", text[f]):
            if m.group(1) in lispname and lispname[m.group(1)] in seen:
                ch = {' ': '?\\s', '\\n': '?\\n', '\\t': '?\\t'}.get(m.group(2), '?' + m.group(2))
                sets.append((lispname[m.group(1)], ch, 't' if m.group(3) == 'Qt' else 'nil'))
    # character.c: char_table_set_range (Vchar_width_table, 0x80, 0x9F, 4).
    ranges = []
    for f in files:
        for m in re.finditer(r"char_table_set_range\s*\(\s*(V\w+)\s*,\s*(0x[0-9A-Fa-f]+)\s*,\s*(0x[0-9A-Fa-f]+)\s*,\s*make_fixnum\s*\(\s*(\d+)\s*\)\s*\)", text[f]):
            if m.group(1) in lispname and lispname[m.group(1)] in seen:
                ranges.append((lispname[m.group(1)], int(m.group(2), 16), int(m.group(3), 16), m.group(4)))
    if sets or ranges:
        o.write("\n;; Char-table entries that syms_of_* set after creating the table.\n")
        for n, ch, v in sets:
            o.write(f"(when (char-table-p {n}) (aset {n} {ch} {v}))\n")
        for n, lo, hi, v in ranges:
            o.write(f"(when (char-table-p {n}) (set-char-table-range {n} '(#x{lo:X} . #x{hi:X}) {v}))\n")
    o.write("\n(provide 'emacs-c-vars-gnu)\n;;; emacs-c-vars-gnu.el ends here\n")
print(f"vars={len(res)} skipped={len(set(n for n,_ in skipped) - seen)} buffer-local={sum(1 for r in res if r[2])}")
