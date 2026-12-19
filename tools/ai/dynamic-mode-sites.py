"""Count dynamic-mode refusals in shared closure entrypoints with GDB.

Run under the usual address cap, e.g.:
  taskset -c 2 gdb -q -batch -x tools/ai/dynamic-mode-sites.py --args \
    target/nelisp --cold-load-from build/nemacs-runtime.dump --load PROBE.el

The probe should do lexical setup followed by one dynamic evaluation.
NELISP_MODE_NAMES optionally selects comma-separated native symbols. Counts
are for executed mask sites in those symbols, including their inlined code;
this does not count mode tests in other symbols. No target file is changed.
"""
import collections
import json
import os
import re

import gdb


DEFAULT_NAMES = ('m5_fx_prepared_apply_rec', 'm5_fx_cap_rec',
                 'm5_fx_covered_rec', 'm5_fx_funcall_cap')
counts = collections.Counter()
sites = collections.Counter()
exit_codes = []
gdb.events.exited.connect(lambda event: exit_codes.append(getattr(event, 'exit_code', None)))


class ModeSite(gdb.Breakpoint):
    def __init__(self, address, name, register):
        super().__init__('*' + address, internal=True)
        self.name, self.register = name, register

    def stop(self):
        if int(gdb.parse_and_eval('$' + self.register)) & 0x200000:
            counts[self.name] += 1
        return False


names = os.environ.get('NELISP_MODE_NAMES', ','.join(DEFAULT_NAMES)).split(',')
for name in names:
    if not re.fullmatch(r'[A-Za-z_][A-Za-z0-9_]*', name):
        raise ValueError('Invalid native symbol: ' + name)
    assembly = gdb.execute('disassemble ' + name, to_string=True).splitlines()
    for index, line in enumerate(assembly[:-1]):
        match = re.search(r'and\s+\$0x200000,%(\w+)', line)
        if match:
            address = re.search(r'0x[0-9a-f]+', assembly[index + 1])
            if address:
                ModeSite(address[0], name, match[1])
                sites[name] += 1
    if not sites[name]:
        raise ValueError('No dynamic-mode mask site found: ' + name)

gdb.execute('run')
if not exit_codes or exit_codes[-1] != 0:
    raise RuntimeError('Probe did not exit successfully: ' + repr(exit_codes))
print('DYNAMIC-MODE-SITES ' + json.dumps({
    name: {'sites': sites[name], 'dynamic': counts[name]} for name in names
}, sort_keys=True))
