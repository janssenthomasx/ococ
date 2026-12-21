#!/usr/bin/env python3
"""SA instruction count per function (fn-size guard unit: non-label, non-comment body lines)."""
import sys
def fns(p):
    d={}; fn=None
    for l in open(p,errors='replace'):
        if l.startswith('@') and l.rstrip().endswith(':') and '(' in l: fn=l[1:l.index('(')]; d[fn]=0; continue
        if fn and l.startswith('    ') and not l.strip().startswith('//') and l.strip(): d[fn]+=1
    return d
for p in sys.argv[1:]:
    d=fns(p); v=sorted(d.values())
    q=lambda f: v[min(len(v)-1,int(f*len(v)))]
    print(f"{p}: fns {len(v)} total {sum(v)} p50 {q(.5)} p90 {q(.9)} p99 {q(.99)} max {v[-1]} >2000:{sum(x>2000 for x in v)} >4500:{sum(x>4500 for x in v)} >5000:{sum(x>5000 for x in v)} helpers:{sum(1 for k in d if k.startswith(('__sla_deepcopy_','__sla_vcopy_')))}")
