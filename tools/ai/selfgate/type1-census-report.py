#!/usr/bin/env python3
"""Attribute context-sensitive Callgrind N-minus-zero instruction costs."""
import argparse
import bisect
from collections import defaultdict
import csv
from functools import cache
from pathlib import Path
import re
import subprocess


# A phase owns its named implementation and any unclassified runtime called
# from it. This separates variable operations from the code that needs them.
PHASES = {
    'variable access': (r'\b(?:symbol-value|default-value|boundp|local-variable-p|'
                        r'make-local-variable|kill-local-variable|setq-default)\b|'
                        r'^(?:nl_(?:gv_|sv_|glv_|symbol_value|varref)|'
                        r'wf_(?:vl_|bytecode_w_(?:varref|varset|varbind))|'
                        r'F(?:symbol_value|default_value|boundp|local_variable_p)|'
                        r'(?:find|set)_symbol_value|specbind|unbind_to)'),
    'syntax-ppss and font-lock': (r'font-lock|font_lock|jit-lock|jit_lock|syntax-ppss|syntax_ppss|'
                                    r'syntax-propertize|syntax_propertize|scan_sexps|parse_partial_sexp'),
    'undo amalgamation and boundaries': (r'undo-auto|undo_auto|undo-boundary|undo_boundary'),
    'undo record': (r'undo-record|record-inser|record_insert|record-delet|record_delete|'
                    r'record-change|record_change|primitive-undo|primitive_undo|'
                    r'truncate_undo_list|buffer-undo-list|undo-start|undo-more|note-undoable-change|insert-char-recording'),
    'text properties and markers': (r'nelisp--tp-|nelisp-buffer--tp-|text-propert|text_propert|'
                                    r'interval|marker|overlay|properties_at|propertize|'
                                    r'get_pos_property|sticky'),
    'change hooks': (r'first-change|first_change|before-change|before_change|after-change|after_change|'
                     r'public-change|prepare_to_modify|modify_region|change-edit|run-edit'),
    'post-self-insert hook': r'post-self-insert|run-hooks|run_hook|run-hook',
    'text insertion and deletion': (r'insert-char|insert_char|insert and inherit|insert-and-inherit|'
                                    r'insert_and_inherit|insert-for-yank|insert_1|insert_2|'
                                    r'native-nelisp-insert|native-nelisp-delete|shift_gap|move_gap|'
                                    r'make_gap|plain-insert|insert-buffer|insert_buffer|'
                                    r'buf_(?:leaf|gap|insert|delete)|buffer-insert|buffer-delete|'
                                    r'delete-region|delete-char|delete_region|delete_char|del_range'),
    'command dispatch and interactive spec': (r'command-execute|command_execute|call-interactively|'
                                               r'call_interactively|interactive-form|interactive_form|'
                                               r'callint|commandp|prefix-numeric-value|indirect-function|'
                                               r'indirect_function|Ffuncall_interactively'),
    'command body and other work': (r'self-insert|self_insert|kill-line|kill_word|kill-region|kill-new|'
                                    r'(?<![\w-])yank\b|Fnewline|^newline$|^undo$'),
}
PHASES = {group: re.compile(rule) for group, rule in PHASES.items()}
COST = re.compile(r'^(?:0x[0-9a-fA-F]+|\d+|[+*-]\d*) ')
FN = re.compile(r'\((\d+)\)(?: (.*))?')
NATIVE = re.compile(r'nc_(d_)?(\d+)(?:\+0x[0-9a-f]+)?$')


def load_fx_rows(root):
    return {int(row): name for source in (root / 'lisp').glob('nelisp-fxir-native*data.el')
            for name, row in re.findall(r'^\s*\(([^\s()]+) (\d+) ', source.read_text(), re.M)}


class Symbols:
    def __init__(self, binary, rows):
        self.rows = rows
        self.symbols = [match.groups()
                        for line in subprocess.check_output(['nm', '-n', binary], text=True).splitlines()
                        if (match := re.fullmatch(r'([0-9a-f]+)\s+[Tt]\s+(\S+)', line))]
        self.addresses = [int(address, 16) for address, _ in self.symbols]

    @cache
    def name(self, raw):
        if raw.startswith('0x') and int(raw, 16) >= self.addresses[0]:
            address = int(raw, 16)
            i = bisect.bisect_right(self.addresses, address) - 1
            if address <= self.addresses[-1] and address - self.addresses[i] < 512:
                raw = self.symbols[i][1]
        if (match := NATIVE.fullmatch(raw)) and int(match[2]) in self.rows:
            entry = ' [direct entry]' if match[1] else ''
            return 'FX:' + self.rows[int(match[2])] + entry
        return raw


@cache
def named_group(function):
    function = function.removeprefix('FX:').removesuffix(' [direct entry]')
    return next((group for group, match in PHASES.items() if match.search(function)), None)


def bucket(name, callers):
    for function in (name, *callers):
        if group := named_group(function):
            return group
    return 'VM, allocation and other unclassified work'


def profile(path, symbols):
    names = {}
    costs = defaultdict(lambda: [0, 0])
    current = None
    is_edge = False
    total = None
    with path.open() as source:
        for line in source:
            if line.startswith('positions:'):
                positions = len(line.split()) - 1
            elif line.startswith('events:'):
                ir_index = line.split()[1:].index('Ir')
            elif line.startswith('summary:'):
                total = int(line.split()[1 + ir_index])
            elif line.startswith(('fn=', 'cfn=')):
                value = line.rstrip('\n').split('=', 1)[1]
                match = FN.fullmatch(value)
                key, label = match.groups() if match else (value, value)
                if label is not None:
                    names[key] = label
                if line.startswith('fn='):
                    current, is_edge = key, False
            elif line.startswith('calls='):
                is_edge = True
            elif current is not None and COST.match(line):
                amount = int(line.split()[positions + ir_index])
                costs[current][1] += amount
                if not is_edge:
                    costs[current][0] += amount
                is_edge = False
    if total is None or total != sum(cost[0] for cost in costs.values()):
        raise ValueError(f'incomplete Callgrind profile: {path}')
    functions = defaultdict(lambda: [0, 0])
    groups = defaultdict(int)
    for key, (own, inclusive) in costs.items():
        function, *callers = (symbols.name(name) for name in names[key].split("'"))
        group = bucket(function, callers)
        functions[group, function][0] += own
        functions[group, function][1] += inclusive
        groups[group] += own
    return total, functions, groups


def report(engine, mode, entry, command, count, path, symbols):
    prefix = path / '.'.join((engine, mode, entry, command))
    total, functions, groups = profile(Path(f'{prefix}.{count}.cg'), symbols)
    zero, startup, startup_groups = profile(Path(f'{prefix}.0.cg'), symbols)
    total -= zero
    funcs = defaultdict(lambda: [0, 0])
    breakdown = defaultdict(int)
    groups_by_function = defaultdict(lambda: defaultdict(int))
    for (group, name) in functions.keys() | startup.keys():
        before = startup.get((group, name), (0, 0))
        after = functions.get((group, name), (0, 0))
        for column in (0, 1):
            funcs[name][column] += after[column] - before[column]
        breakdown[group] += after[0] - before[0]
        groups_by_function[name][group] += after[0] - before[0]
    assert sum(breakdown.values()) == total
    return total, sorted(funcs.items(), key=lambda pair: (-pair[1][0], pair[0])), breakdown, groups_by_function


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--root', type=Path, required=True, help='checkout owning the profiled NeLisp artifact')
    parser.add_argument('--gnu', type=Path, required=True, help='profiled GNU Emacs binary')
    parser.add_argument('--profiles', type=Path, nargs='+', required=True)
    parser.add_argument('--out', type=Path, required=True)
    parser.add_argument('--iterations', type=int, default=None)
    parser.add_argument('--engines', nargs='+', default=('nelisp', 'gnu'))
    args = parser.parse_args()
    symbols = {'gnu': Symbols(args.gnu, {}),
               'nelisp': Symbols(args.root / 'target/nelisp', load_fx_rows(args.root))}
    prefix_columns = ('engine', 'mode', 'entry', 'command', 'iterations')
    with (args.out / 'functions.tsv').open('w') as output, (args.out / 'groups.tsv').open('w') as totals:
        rows = csv.writer(output, delimiter='\t', lineterminator='\n')
        phases = csv.writer(totals, delimiter='\t', lineterminator='\n')
        rows.writerow((*prefix_columns, 'function', 'self_ir', 'inclusive_ir', 'self_pct', 'inclusive_pct', 'largest_self_group'))
        phases.writerow((*prefix_columns, 'group', 'self_ir', 'self_pct'))
        for path in args.profiles:
            for profile_path in sorted(path.glob('*.0.cg')):
                engine, mode, entry, command = profile_path.name.split('.')[:4]
                if engine not in args.engines:
                    continue
                sample_count = 500 if command == 'self-insert-command' else 200
                for n in (args.iterations or sample_count,):
                    log = path / profile_path.name.replace('.0.cg', f'.{n}.log')
                    if not log.exists() or 'I   refs:' not in log.read_text():
                        continue
                    label = (engine, mode, entry, command, n)
                    total, functions, breakdown, groups_by_function = report(engine, mode, entry, command, n, path, symbols[engine])
                    phases.writerow((*label, 'total', f'{total/n:.2f}', '100'))
                    for group, own in sorted(breakdown.items(), key=lambda pair: -pair[1]):
                        phases.writerow((*label, group, f'{own/n:.2f}', f'{100*own/total:.2f}'))
                    for name, (own, inclusive) in functions:
                        if max(own, inclusive) >= total / 100:
                            rows.writerow((*label, name, f'{own/n:.2f}', f'{inclusive/n:.2f}',
                                           f'{100*own/total:.2f}', f'{100*inclusive/total:.2f}',
                                           max(groups_by_function[name].items(), key=lambda pair: pair[1])[0]))


if __name__ == '__main__':
    main()
