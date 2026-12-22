#!/usr/bin/env python3
"""Estimate duplicate functions across modules: SA bodies hashed after normalising module prefixes,
temp register and label numbering and string-constant ids; sizes from the linked binary (gap method).
usage: dupfn.py <builddir> [bd.json]"""
import sys,glob,re,hashlib,subprocess,collections
B=sys.argv[1]
defre=re.compile(r'^@([A-Za-z_][A-Za-z0-9_]*)\(')
modre=re.compile(r'\b[a-z][a-z0-9_]*?__(?=[A-Za-z])')
regre=re.compile(r'\bsla_t\d+\b'); labre=re.compile(r'\b(L_[A-Za-z_]+?)_\d+\b'); strre=re.compile(r'SLA_STR_\d+')
strs={}
bodies={}
for p in sorted(glob.glob(B+'/obj/unit*.x.sa')):
    cur=None; buf=[]
    def flush():
        if cur: bodies.setdefault(cur, hashlib.md5('\n'.join(buf).encode()).hexdigest())
    for l in open(p):
        if l.startswith('@extern'): continue
        if l.startswith('@const SLA_STR_'):
            k,v=l[7:].split(' = ',1); strs[(p,k)]=v; continue
        m=defre.match(l)
        if m:
            flush(); cur=m.group(1); buf=[]; rm={}; lm={}
            sig=l[len(cur)+1:]; buf.append(modre.sub('M__',sig)); continue
        if cur is None: continue
        s=l.strip()
        if not s or s.startswith('//'): continue
        s=regre.sub(lambda m: rm.setdefault(m.group(0),'r%d'%len(rm)), s)
        s=labre.sub(lambda m: lm.setdefault(m.group(0),'L%d'%len(lm)), s)
        s=strre.sub(lambda m: strs.get((p,m.group(0)),'S'), s)
        s=modre.sub('M__',s)
        buf.append(s)
    flush()
out=subprocess.run(['x86_64-linux-gnu-nm','-n','--defined-only',B+'/opencode-sla'],capture_output=True,text=True).stdout
rows=[l.split() for l in out.splitlines()]; rows=[r for r in rows if len(r)==3 and r[1] in 'tTwW']
addrs=sorted({int(r[0],16) for r in rows}); nxt={a:addrs[i+1] for i,a in enumerate(addrs[:-1])}
size={}
for a,t,n in rows:
    a=int(a,16)
    if n.startswith('sa_f_') and a in nxt: size[n[5:]]=nxt[a]-a
groups=collections.defaultdict(list)
for n,h in bodies.items(): groups[h].append(n)
dupbytes=0; ngroups=0; top=[]
for h,ns in groups.items():
    if len(ns)>1:
        szs=[size.get(n,0) for n in ns]; save=sum(szs)-max(szs); dupbytes+=save; ngroups+=1; top.append((save,len(ns),ns[:3]))
top.sort(reverse=True)
print(f"functions {len(bodies)} dup groups {ngroups} removable bytes {dupbytes} ({dupbytes/1e6:.2f} MB)")
for t in top[:15]: print(' ',t)
