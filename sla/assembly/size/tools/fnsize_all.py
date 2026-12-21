#!/usr/bin/env python3
"""Aggregate SA per-function size distribution across all unit*.x.sa of a full build dir."""
import sys,glob
def fns(p,d):
    fn=None
    for l in open(p,errors='replace'):
        if l.startswith('@') and l.rstrip().endswith(':') and '(' in l: fn=l[1:l.index('(')]; d[fn]=d.get(fn,0); continue
        if fn and l.startswith('    ') and l.strip() and not l.strip().startswith('//'): d[fn]+=1
for w in sys.argv[1:]:
    d={}
    for p in sorted(glob.glob(w+'/obj/unit*.x.sa')): fns(p,d)
    v=sorted(d.values()); q=lambda f: v[min(len(v)-1,int(f*len(v)))]
    h=sum(1 for k in d if k.startswith('__sla_'))
    print(f"{w}: fns(unique) {len(v)} total_insts {sum(v)} p50 {q(.5)} p90 {q(.9)} p99 {q(.99)} max {v[-1]} >1000:{sum(x>1000 for x in v)} >2000:{sum(x>2000 for x in v)} >4500:{sum(x>4500 for x in v)} __sla_helpers:{h}")
