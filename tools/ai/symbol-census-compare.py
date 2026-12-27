#!/usr/bin/env python3
"""Compare GNU and nelisp symbol census JSONL dumps."""
from __future__ import annotations
import argparse, collections, pathlib, re, sys, json

# Frozen starting budget. Each class may only stay level or fall.
BASELINES = {
    "missing definitions": 518,
    "wrong arity": 2490,
    "wrong default value": 338,
    "missing custom data": 4392,
    "wrong interactive form": 2514,
}
VALUE_FIELDS = ("kind", "autoload", "special-variable-p", "custom-type",
                "risky-local-variable", "safe-local-variable", "permanent-local",
                "local-variable-if-set-p", "advertised-calling-convention", "obsolete",
                "gnu-c-loadup-keys")

def read_dump(path):
    result = {}
    for n, line in enumerate(pathlib.Path(path).read_text(encoding="utf-8").splitlines(), 1):
        if not line:
            continue
        row = json.loads(line)
        result[row["name"]] = row
    return result

def read_ignores(path):
    rules = []
    for line in pathlib.Path(path).read_text(encoding="utf-8").splitlines():
        if not line or line.startswith("#"):
            continue
        field, pattern, reason = line.split("\t", 2)
        rules.append((field, re.compile(pattern), reason))
    return rules

def ignored(field, name, rules):
    return next((reason for f, p, reason in rules if f == field and p.search(name)), None)

def source_usage(root, names):
    counts = collections.Counter()
    token = re.compile(r"(?<![A-Za-z0-9_+*/<=>!?$%&~^:-])([A-Za-z0-9_+*/<=>!?$%&~^:-]+)")
    for folder in ("lisp", "packages", "scripts"):
        base = pathlib.Path(root) / folder
        for path in base.rglob("*.el"):
            try:
                for match in token.finditer(path.read_text(encoding="utf-8", errors="ignore")):
                    word = match.group(1)
                    if word in names:
                        counts[word] += 1
            except OSError:
                pass
    return counts

def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--gnu", required=True)
    ap.add_argument("--runtime", required=True)
    ap.add_argument("--ignore", default="tools/ai/symbol-census.ignore")
    ap.add_argument("--root", default=".")
    args = ap.parse_args()
    gnu, runtime = read_dump(args.gnu), read_dump(args.runtime)
    rules = read_ignores(args.ignore)
    names = set(gnu)
    use = source_usage(args.root, names)
    diffs = collections.defaultdict(list)
    for name in names:
        g, r = gnu[name], runtime.get(name, {})
        if g.get("fboundp") and not r.get("fboundp"):
            diffs["missing definitions"].append(name)
        elif g.get("boundp") and not r.get("boundp"):
            diffs["missing definitions"].append(name)
        if g.get("fboundp") and r.get("fboundp") and g.get("func-arity") != r.get("func-arity"):
            diffs["wrong arity"].append(name)
        if g.get("boundp") and r.get("boundp") and g.get("default-value") != r.get("default-value"):
            if not ignored("default-value", name, rules):
                diffs["wrong default value"].append(name)
        if g.get("fboundp") and r.get("fboundp") and g.get("interactive-form") != r.get("interactive-form"):
            if not ignored("interactive-form", name, rules):
                diffs["wrong interactive form"].append(name)
        if any(g.get(f) != r.get(f) and not ignored(f, name, rules) for f in VALUE_FIELDS):
            diffs["missing custom data"].append(name)
    total = sum(len(v) for v in diffs.values())
    regressions = []
    for cls in BASELINES:
        rows = sorted(set(diffs[cls]), key=lambda s: (-use[s], s))
        print(f"{cls}: {len(rows)} / {BASELINES[cls]}")
        for name in rows[:12]:
            print(f"  {name} [{use[name]}]")
        if len(rows) > BASELINES[cls]:
            regressions.append(cls)
    print(f"GNU names: {len(gnu)}; runtime names: {len(runtime)}; class entries: {total}")
    return 1 if regressions else 0

if __name__ == "__main__":
    sys.exit(main())
