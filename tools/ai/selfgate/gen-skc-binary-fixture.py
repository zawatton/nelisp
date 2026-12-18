#!/usr/bin/env python3
"""Move census padding before the headers for a valid binary-search fixture.

Recipe: python3 tools/ai/selfgate/gen-skc-binary-fixture.py .lane-tmp/binary-jisyo
The canonical 86034-byte linear-search fixture is left unchanged. Trailing
padding comments are not sorted dictionary entries: GNU also misses the key
when asked to binary-search that original file.
"""
from pathlib import Path
import sys

source = Path(__file__).with_name("skk-census-jisyo").read_bytes()
marker = b";; padding for synthetic dictionary\n"
start = source.index(marker)
assert source[start:] == marker * (len(source[start:]) // len(marker))
result = source[start:] + source[:start]
assert len(result) == len(source) == 86034
Path(sys.argv[1]).write_bytes(result)
