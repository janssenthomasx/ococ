#!/usr/bin/env python3
"""Per-function-kind machine-code bytes: helper glue (by prefix), constant-table builders
(functions whose SA body is dominated by Vec pushes of literals), test/stub, other user code.
Also per-family share of SA lines inside function bodies (label families).
usage: fnkind.py <builddir>"""
import sys,glob,re,subprocess,collections
B=sys.argv[1]
defre=re.compile(r'^@([A-Za-z_][A-Za-z0-9_]*)\(')
info={}
for p in glob.glob(B+'/obj/unit*.x.sa'):
    cur=None
    for l in open(p):
        if l.startswith('@extern') or l.startswith('@const'): continue
        m=defre.match(l)
        if m: cur=m.group(1); info[cur]=[0,0,0]; continue   # lines, pushes, params
        if cur is None: continue
        s=l.strip()
        if not s or s.startswith('//'): continue
        info[cur][0]+=1
        if s.startswith('L_SLA_VPUSH_GROW_'): info[cur][1]+=1
out=subprocess.run(['x86_64-linux-gnu-nm','-n','--defined-only',B+'/opencode-sla'],capture_output=True,text=True).stdout
rows=[l.split() for l in out.splitlines()]; rows=[r for r in rows if len(r)==3 and r[1] in 'tTwW']
addrs=sorted({int(r[0],16) for r in rows}); nxt={a:addrs[i+1] for i,a in enumerate(addrs[:-1])}
size={}
for a,t,n in rows:
    a=int(a,16)
    if n.startswith('sa_f_') and a in nxt: size[n[5:]]=nxt[a]-a
c=collections.Counter(); n=collections.Counter()
for f,(lines,push,_) in info.items():
    sz=size.get(f,0)
    if f.startswith('__sla_'): k='glue '+re.match(r'__sla_[a-z]+',f).group(0)
    elif lines>=300 and push*30>=0.6*lines: k='table-builder (push-dominated, >=300 SA lines)'
    else: k='other user code'
    c[k]+=sz; n[k]+=1
tot=sum(c.values())
for k,v in c.most_common(): print(f"{k:50s} {v/1e6:8.2f} MB {100*v/tot:5.1f}%  n={n[k]}")
