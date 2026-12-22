#!/usr/bin/env python3
"""cscheck_rt.py runtime.s [names-file] : for every global entry (or those listed), walk the
reachable code (fallthrough, jumps, jcc, local calls; stop at ret/ud2/jmp-to-unknown) and collect
writes to callee-saved rbx/r12-r15 and pushes of them.  Prints entries that write a CS register
never pushed on any reachable path (definite violations) and entries whose CS write/push pairing
could not be proven by the simple rule (each written reg pushed somewhere reachable)."""
import re, sys
sys.path.insert(0, __file__.rsplit('/', 1)[0])
from cscheck import CS, dst_of

src = open(sys.argv[1], errors='replace').read().split('\n')
want = set(open(sys.argv[2]).read().split()) if len(sys.argv) > 2 else None
ins = []; labels = {}; globs = []
for ln in src:
    s = ln.split('#')[0].strip() if not ln.strip().startswith('.ascii') else ''
    if not s: continue
    if s.endswith(':') and ' ' not in s:
        labels[s[:-1]] = len(ins); continue
    if s.startswith('.globl'):
        globs.append(s.split()[1]); continue
    if s.startswith('.'):
        if s.startswith(('.section', '.pushsection', '.popsection', '.text', '.data', '.bss')):
            ins.append(('SEC', s))
        continue
    p = s.split(None, 1)
    ins.append((p[0], p[1] if len(p) > 1 else ''))

def walk(entry):
    seen = set(); work = [labels[entry]]; writes = {}; pushes = set(); unknown = []
    while work:
        i = work.pop()
        while i < len(ins) and i not in seen:
            seen.add(i)
            op, a = ins[i]
            if op == 'SEC': break
            if op == 'push' and a in CS: pushes.add(CS[a])
            for d in dst_of(op, a):
                d = d.replace('qword ptr', '').strip()
                if d in CS and op != 'pop': writes.setdefault(CS[d], f'{op} {a}')
            if op in ('ret', 'ud2'): break
            if op == 'syscall' and False: break
            if op.startswith('j') or op == 'call':
                t = a.strip()
                if t in labels:
                    if t.startswith('.L') or op != 'call':
                        work.append(labels[t])
                    # global call: assume that function is checked on its own
                elif op != 'call' or not re.match(r'^[A-Za-z_.][\w.]*$', t):
                    unknown.append(f'{op} {t}')
                if op == 'jmp': break
            i += 1
    return writes, pushes, unknown

bad = 0
for g in globs:
    if g not in labels or (want is not None and g not in want): continue
    w, p, u = walk(g)
    miss = {r: x for r, x in w.items() if r not in p}
    if miss or u:
        bad += 1
        print(f'{g}: unpushed CS writes {miss} unknown-targets {u[:3]}')
print(f'entries checked: {sum(1 for g in globs if g in labels and (want is None or g in want))}, flagged: {bad}')
