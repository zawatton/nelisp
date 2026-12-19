#!/usr/bin/env python3
"""Exact acceptance-limit rejection controls for native-kit medians."""
import importlib.util
from pathlib import Path
import tempfile
import os
os.chdir(Path(__file__).resolve().parents[1])
s=importlib.util.spec_from_file_location('perf','tools/ai/native-kit-perf.py');m=importlib.util.module_from_spec(s);s.loader.exec_module(m)
with tempfile.TemporaryDirectory(dir='target') as tmp:
 a,b=(Path(tmp)/n for n in ('a','b'))
 for p in a,b:
  p.mkdir(); (p/'nelisp').write_bytes(b'binary'); (p/'runtime.dump').write_bytes(b'dump')
 def write(p,value):
  (p/'ir.tsv').write_text(''.join(f'{r}\t{row}\t1000\t0\t0\t0\t10\t{10+value}\n' for row in m.ROWS for r in (1,2,3)))
 write(a,100000)
 for value,passed in [(100049,True),(100050,True),(100051,False),(99950,True),(99949,False)]:
  write(b,value); assert m.compare(a,b)['passed']==passed
print('PASS exact +/-0.05% boundary controls')
