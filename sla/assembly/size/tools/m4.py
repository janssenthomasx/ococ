#!/usr/bin/env python3
"""M4 (report-only): outlined copy sites `call @__sla_deepcopy_T(dst, src)` / `__sla_vcopy_` in a
phase-1 SA dump whose source is dead afterwards.  Conservative textual liveness: the source's
root home (through ptr_add chains) must not be mentioned again later in the function, and the
site must not sit inside a loop (no jmp/br after it targets a label at or before it).
Weighted by the helper body size (= SA instructions the site would expand to inline)."""
import sys, re, collections
call_re=re.compile(r'call @(__sla_(?:deepcopy|vcopy)_\w+)\((\w+), (\w+)\)')
def funcs(p):
    cur=None; body=[]
    for l in open(p,errors='replace'):
        if l.startswith('@') and l.rstrip().endswith(':') and '(' in l:
            if cur: yield cur, body
            cur=l[1:l.index('(')]; body=[]; continue
        if cur is not None: body.append(l.rstrip('\n'))
    if cur: yield cur, body
for p in sys.argv[1:]:
    fs=list(funcs(p)); hsize={n:sum(1 for l in b if l.startswith('    ') and not l.strip().startswith('//')) for n,b in fs if n.startswith('__sla_')}
    tot=dead=0; wtot=wdead=0; bykind=collections.Counter()
    for n,b in fs:
        if n.startswith('__sla_'): continue
        labels={}; defs={}
        for i,l in enumerate(b):
            if l and not l.startswith(' ') and l.endswith(':'): labels[l[:-1]]=i
            m=re.match(r'\s+(\w+) = ptr_add (\w+),',l)
            if m: defs[m.group(1)]=m.group(2)
        jumps=[(i,t) for i,l in enumerate(b) for t in re.findall(r'(L_\w+)',l) if l.strip().startswith(('jmp','br'))]
        for i,l in enumerate(b):
            m=call_re.search(l)
            if not m: continue
            h,dst,src=m.groups(); w=hsize.get(h,0); tot+=1; wtot+=w
            root=src; seen=set()
            while root in defs and root not in seen: seen.add(root); root=defs[root]
            names={src,root}
            inloop=any(j>i and labels.get(t,10**9)<=i for j,t in jumps)
            later=any(re.search(r'\b(%s)\b'%'|'.join(map(re.escape,names)),x) for x in b[i+1:])
            if not inloop and not later: dead+=1; wdead+=w; bykind[h.split('_')[3]]+=1
    print(f"M4 {p}: outlined copy sites {tot}, source dead after {dead} ({100*dead/max(tot,1):.1f}%); weighted by inline size {100*wdead/max(wtot,1):.1f}%")
