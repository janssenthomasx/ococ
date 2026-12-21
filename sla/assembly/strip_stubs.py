#!/usr/bin/env python3
"""Replace panic-stub fn definitions in a unit .sa with @extern lines.
Usage: strip_stubs.py <in.sa> <out.sa> <stub_name>...
Line-based single pass: a fn block starts at a line '@name(...)-> T:'
and ends before the next line starting with '@' at column 0.
"""
import re, sys

names = set(sys.argv[3:])
sigs = []
out = []
skipping = False
fn_re = re.compile(r'^@([A-Za-z_]\w*)\((.*)\) -> (\S+):')
with open(sys.argv[1]) as f:
    for line in f:
        if line.startswith('@'):
            m = fn_re.match(line)
            if m and m.group(1) in names:
                sigs.append(f"@extern {m.group(1)}({m.group(2)}) -> {m.group(3)}\n")
                skipping = True
                continue
            skipping = False
        if not skipping:
            out.append(line)
with open(sys.argv[2], 'w') as f:
    f.writelines(sigs)
    f.writelines(out)
print(f'stripped {len(sigs)} stubs')
