#!/usr/bin/env python3
"""Against-artifact rejection controls; accepts a captured evidence directory."""
import importlib.util
import hashlib
from pathlib import Path
import shutil
import sys
import tempfile

root = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location('exe', root/'tools/ai/native-kit-executable.py')
m = importlib.util.module_from_spec(spec)
spec.loader.exec_module(m)
base = Path(sys.argv[1]).resolve()
slots = m.verify(base)
assert m.compare(base, base)['differing_bytes'] == 0
with tempfile.TemporaryDirectory(dir=root/'target', prefix='nk-controls-') as tmp:
    candidate = Path(tmp)
    for name in ('sources.json', 'nelisp.native-startup.el', 'nelisp'):
        shutil.copyfile(base/name, candidate/name)
    for name, offset in [('outside', 100), ('source', slots['source']['offset']),
                         ('startup', slots['startup']['offset']), ('digest', slots['digest']['offset'])]:
        shutil.copyfile(base/'nelisp', candidate/'nelisp')
        with (candidate/'nelisp').open('r+b') as f:
            f.seek(offset)
            byte = f.read(1)
            f.seek(offset)
            f.write(bytes([byte[0] ^ 1]))
        if name == 'outside':
            # Keep all three accepted fields valid: only the streamed
            # outside-region check can reject this forged executable.
            data = bytearray((candidate/'nelisp').read_bytes())
            off = slots['digest']['offset']
            data[off:off+32] = bytes(32)
            data[off:off+32] = hashlib.sha256(data).digest()
            (candidate/'nelisp').write_bytes(data)
            m.verify(candidate)
        try:
            m.compare(base, candidate)
        except ValueError:
            pass
        else:
            raise AssertionError(f'accepted {name} corruption')
    shutil.copyfile(base/'nelisp', candidate/'nelisp')
    (candidate/'nelisp.native-startup.el').write_text('unrelated source')
    try:
        m.verify(candidate)
    except ValueError:
        pass
    else:
        raise AssertionError('accepted wrong startup source')
print('PASS identity plus 5 rejection controls')
