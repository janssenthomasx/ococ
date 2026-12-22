import sys,glob,re,collections
c=collections.Counter(); tot=0
lab=re.compile(r'^(L_[A-Za-z_]+?)_?\d*:$')
for p in glob.glob(sys.argv[1]+'/unit*.x.sa'):
    cur='entry'
    for l in open(p):
        s=l.strip()
        if not s or s.startswith('//'): continue
        if s.startswith('@'): cur='entry'; continue
        m=lab.match(s)
        if m: cur=m.group(1); continue
        tot+=1; c[cur]+=1
for k,v in c.most_common(30): print(f"{k:40s} {v:9d} {100*v/tot:5.1f}%")
