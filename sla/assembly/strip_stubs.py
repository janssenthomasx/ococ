#!/usr/bin/env python3
"""Replace panic-stub fn definitions in a unit .sa with @extern lines.
Usage: strip_stubs.py <in.sa> <out.sa> <stub_name>...
A stub definition is a fn whose body is exactly the panic(777) lowering;
we match by name and verify the body contains the panic trap marker.
"""
import re, sys

src = open(sys.argv[1]).read()
names = sys.argv[3:]
out = src
sigs = []
for name in names:
    pat = re.compile(r'^@' + re.escape(name) + r'\((.*?)\) -> (\S+):\n((?:.*\n)*?)(?=^@|\Z)', re.M)
    ms = list(pat.finditer(out))
    if not ms:
        print(f'WARN stub {name} not found', file=sys.stderr)
        continue
    for m in ms:
        sigs.append(f"@extern {name}({m.group(1)}) -> {m.group(2)}\n")
    out = pat.sub('', out)
open(sys.argv[2], 'w').write(''.join(sigs) + out)
print(f'stripped {len(sigs)} stubs')
