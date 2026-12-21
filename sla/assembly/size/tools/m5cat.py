#!/usr/bin/env python3
"""Classify outlined copy calls (call @__sla_deepcopy_/__sla_vcopy_(dst, src)) in an SA dump:
ENTRY = src is a by-value parameter name (callee entry copy), RET = dst is __sla_out (return copy),
OTHER = everything else.  Weighted by helper body size."""
import sys, re, collections
call_re=re.compile(r'call @(__sla_(?:deepcopy|vcopy)_\w+)\(([\w.]+), ([\w.]+)\)')
hdr=re.compile(r'^@(\w+)\((.*)\) -> \S+:')
def funcs(p):
    cur=None; params=[]; body=[]
    for l in open(p,errors='replace'):
        m=hdr.match(l)
        if m:
            if cur: yield cur, params, body
            cur=m.group(1); params=[x.split(':')[0].strip().lstrip('&') for x in m.group(2).split(',') if x.strip()]; body=[]; continue
        if cur is not None: body.append(l.rstrip('\n'))
    if cur: yield cur, params, body
for p in sys.argv[1:]:
    fs=list(funcs(p))
    hsize={n:sum(1 for l in b if l.startswith('    ') and not l.strip().startswith('//')) for n,_,b in fs if n.startswith('__sla_')}
    c=collections.Counter(); w=collections.Counter()
    for n,params,b in fs:
        if n.startswith('__sla_'): continue
        for l in b:
            m=call_re.search(l)
            if not m: continue
            h,dst,src=m.groups()
            cat='RET' if dst=='__sla_out' else ('ENTRY' if src in params else 'OTHER')
            c[cat]+=1; w[cat]+=hsize.get(h,0)
    tot=sum(c.values()); wt=sum(w.values())
    print(p.split('/')[-1], 'sites',tot, ' '.join(f"{k}={c[k]}({100*c[k]/max(tot,1):.0f}%, w{100*w[k]/max(wt,1):.0f}%)" for k in ('ENTRY','RET','OTHER')))
