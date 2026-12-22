import re,sys,collections
# estimate __sla_move elision sites in an x.sa
L=open(sys.argv[1]).read().split('\n')
funcs=[];cur=None
for i,l in enumerate(L):
    if l.startswith('@') and l.rstrip().endswith(':'): cur=[i,[]];funcs.append(cur)
    elif cur is not None and l.startswith('    '): cur[1].append(l.strip())
mv=re.compile(r'call @__sla_move_(\d+)\((\S+), (\S+)\)$')
alloc=re.compile(r'(\S+) = stack_alloc (\d+)$')
tok=re.compile(r'[A-Za-z_][\w.]*')
st=collections.Counter()
for hdr,body in funcs:
    params=set(re.findall(r'(\w+): ptr',L[hdr]))
    defs={};allocs={};padd={}
    for j,t in enumerate(body):
        m=re.match(r'(\S+) = (.*)',t)
        if m:
            defs.setdefault(m.group(1),[]).append(j)
            a=alloc.match(t)
            if a: allocs[a.group(1)]=(j,int(a.group(2)))
            p=re.match(r'(\S+) = ptr_add (\S+), (\S+)$',t)
            if p: padd[m.group(1)]=(p.group(2),p.group(3))
    def root(r,seen=0):
        while r in padd and seen<20: r=padd[r][0]; seen+=1
        return r
    for j,t in enumerate(body):
        m=mv.match(t)
        if not m: continue
        st['moves']+=1
        N,D,T=int(m.group(1)),m.group(2),m.group(3)
        if T not in allocs or allocs[T][1]!=N or len(defs.get(T,[]))!=1: st['T_not_alloc']+=1; continue
        a0=allocs[T][0]
        region=body[a0+1:j]
        if any(x.endswith(':') or x.startswith('br') or x.startswith('jmp') or 'try' in x.split(' = ')[-1][:4] for x in region): st['branchy']+=1; continue
        # T uses after move
        tset={T}
        for x in region:
            p=re.match(r'(\S+) = ptr_add (\S+),',x)
            if p and p.group(2) in tset: tset.add(p.group(1))
        after=' '.join(body[j+1:])
        if any(re.search(r'\b'+re.escape(v)+r'\b',after) for v in tset): st['T_used_after']+=1; continue
        Droot=root(D)
        okD = D in params or (D in defs and len(defs[D])==1 and defs[D][0]<a0) or (D in padd and (root(D) in allocs and allocs[root(D)][0]<a0))
        if not okD: st['D_late']+=1; continue
        dm=[x for x in region if re.search(r'\b'+re.escape(D)+r'\b',x) and not x.startswith(D+' = ')]
        if dm or (Droot!=D and any(re.search(r'\b'+re.escape(Droot)+r'\b',x) and not x.startswith(D+' =') for x in region)): st['D_mentioned']+=1; continue
        # strict: all reg args in calls/stores are local-derived or T-derived
        bad=False
        for x in region:
            for v in tok.findall(x.split(' = ',1)[-1]):
                if v in ('call','store','load','ptr_add','as','stack_alloc','memcpy','memset') or v.startswith('i') and v[1:].isdigit() or v.startswith('u') and v[1:].isdigit() or v in('ptr','f64','f32'): continue
                if v in defs or v in params:
                    r=root(v)
                    if r in params or (r not in allocs and r not in tset): bad=True
        st['ok_relaxed']+=1; st['bytes_relaxed']+=N
        if not bad: st['ok_strict']+=1
        st['N<=64' if N<=64 else 'N>64']+=1
print(dict(st))
