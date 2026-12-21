#!/usr/bin/env python3
"""M2: share of SA instructions inside copy/release expansions (SLA_COPY_MARK=1 dumps)."""
import sys, re, collections, json
def analyze(path):
    tot=0; kind=collections.Counter(); bytype=collections.Counter(); sites=collections.Counter()
    fn=None; fns={}; stack=[]; helper=0
    sitesz=[]  # (kind,type,ninsts)
    for line in open(path, errors='replace'):
        if line.startswith('@') and line.rstrip().endswith(':') and '(' in line:
            fn=line[1:line.index('(')]; fns[fn]=[0,0]; continue
        if not line.startswith('    '): continue
        t=line.strip()
        if t.startswith('// SLA_M_BEGIN'):
            _,_,k,ty=t.split(' ',3); stack.append([k,ty,0]); continue
        if t.startswith('// SLA_M_END'):
            k,ty,n=stack.pop(); sitesz.append((k,ty,n)); sites[k]+=1; continue
        if t.startswith('//') or not t: continue
        tot+=1
        if fn: fns[fn][0]+=1
        if fn and (fn.startswith('__sla_deepcopy_') or fn.startswith('__sla_release_') or fn.startswith('__sla_reldup_')):
            helper+=1
        if stack:
            stack[-1][2]+=1; kind[stack[-1][0]]+=1; bytype[(stack[-1][0],stack[-1][1])]+=1
            if fn: fns[fn][1]+=1
    return tot,kind,bytype,sites,fns,helper,sitesz
if __name__=='__main__':
    res={}
    for p in sys.argv[1:]:
        name=p.split('/')[-1].replace('.sa','')
        tot,kind,bytype,sites,fns,helper,sitesz=analyze(p)
        glue=sum(kind.values())
        big=[s for s in sitesz if s[2]>=64]
        print(f"== {name}: SA insts {tot}, glue {glue} ({100*glue/max(tot,1):.1f}%), helper-def {helper} ({100*helper/max(tot,1):.2f}%)")
        print("   by kind:", {k:(v, f'{100*v/max(tot,1):.1f}%', sites[k]) for k,v in kind.items()})
        szs=sorted(s[2] for s in sitesz)
        if szs:
            q=lambda f: szs[min(len(szs)-1,int(f*len(szs)))]
            print(f"   sites {len(szs)}: p50 {q(.5)} p90 {q(.9)} p99 {q(.99)} max {szs[-1]}; sites>=64 insts: {len(big)} carry {sum(s[2] for s in big)} insts; sites<16: {sum(1 for s in szs if s<16)} carry {sum(s for s in szs if s<16)}")
        print("   top types:", [(k[0],k[1][:40],v) for k,v in bytype.most_common(8)])
        res[name]=dict(tot=tot,glue=glue,kind=dict(kind),helper=helper,nsites=len(szs),big_sites=len(big),big_insts=sum(s[2] for s in big),
                       top=[(k[0],k[1],v) for k,v in bytype.most_common(20)],
                       fn_over_5000=sum(1 for f,(n,g) in fns.items() if n>5000), fn_max=max((n for n,g in fns.values()),default=0))
    json.dump(res,open('/workspace/work/sla-size/run/m2/m2.json','w'),indent=1)
