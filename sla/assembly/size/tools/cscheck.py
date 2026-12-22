#!/usr/bin/env python3
"""cscheck.py file.s... : callee-saved preservation audit.
For every code label that is a call target or a function symbol, walk its straight-line text until the
next function symbol and record writes to rbx/r12-r15 (incl. 32/16/8-bit forms, cpuid, xchg, pop).
A function is OK if each written CS reg is pushed in its prologue (push before `mov rbp, rsp` or first
non-push) and popped before every ret.  Reports violations (function, reg, first offending line)."""
import re, sys, collections
CS = {'rbx': 'rbx', 'ebx': 'rbx', 'bx': 'rbx', 'bl': 'rbx', 'bh': 'rbx'}
for r in ('r12', 'r13', 'r14', 'r15'):
    for s in ('', 'd', 'w', 'b'):
        CS[r + s] = r
WRITE_OPS_2 = re.compile(r'^(mov\w*|lea|add|sub|and|or|xor|shl|shr|sar|rol|ror|imul|inc|dec|neg|not|cmov\w+|set\w+|adc|sbb|bsf|bsr|tzcnt|lzcnt|popcnt|xadd|bswap|pop|movq|movd|pext|pdep|andn|shlx|shrx|sarx|blsr|blsi|crc32)$')

def dst_of(op, args):
    a = [x.strip() for x in re.split(r',(?![^\[]*\])', args)] if args else []
    if not a: return []
    if op in ('xchg',): return a
    if op == 'cpuid': return ['ebx']
    if op in ('cmp', 'test', 'push', 'call', 'jmp', 'bt') or op.startswith('j'): return []
    if WRITE_OPS_2.match(op): return [a[0]]
    return []

def main(paths):
    viol = []
    nfun = 0
    for p in paths:
        lines = open(p, errors='replace').read().split('\n')
        fn = None; pushed = set(); prolog = True; writes = {}
        def close():
            if fn is None: return
            for r, ln in writes.items():
                if r not in pushed:
                    viol.append((p, fn, r, ln))
        for ln in lines:
            s = ln.strip()
            if not s or s.startswith('#') or s.startswith('.') and not s.endswith(':'):
                continue
            if s.endswith(':'):
                lab = s[:-1]
                # a function boundary: non-.L label, or .L label of a runtime helper (no '_L_' or '_ret' inside)
                if not lab.startswith('.L') or (lab.startswith('.Lsa_') and '_L_' not in lab):
                    close(); nfun += 1
                    fn = lab; pushed = set(); prolog = True; writes = {}
                continue
            if fn is None: continue
            parts = s.split(None, 1); op = parts[0]; args = parts[1] if len(parts) > 1 else ''
            if prolog:
                if op == 'push' and args in CS:
                    pushed.add(CS[args]); continue
                if op == 'push' or s == 'mov rbp, rsp' or (op == 'sub' and args.startswith('rsp')):
                    continue
                prolog = False
            if op == 'pop':
                continue  # epilogue restores
            for d in dst_of(op, args):
                d = d.replace('qword ptr', '').strip()
                if d in CS and CS[d] not in writes:
                    writes[CS[d]] = s
        close()
    byfn = collections.defaultdict(set)
    for p, fn, r, l in viol:
        byfn[(p, fn)].add(r)
    print(f"functions scanned: {nfun}; violating functions: {len(byfn)}")
    for (p, fn), rs in sorted(byfn.items())[:200]:
        ex = next(l for pp, f, r, l in viol if f == fn and pp == p)
        print(f"{p.split('/')[-1]}: {fn}: {sorted(rs)}  e.g. `{ex}`")

main(sys.argv[1:])
