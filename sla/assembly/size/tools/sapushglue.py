import sys,glob,re,collections
tot=0; grow=0; npush=0; regions=collections.Counter()
for p in glob.glob(sys.argv[1]+'/unit*.x.sa'):
    ing=False
    for l in open(p):
        s=l.strip()
        if not s or s.startswith('//') or s.startswith('@'): continue
        tot+=1
        if s.startswith('L_SLA_VPUSH_GROW_'): ing=True; npush+=1
        elif s.startswith('L_SLA_VPUSH_STORE_'): ing=False
        if ing: grow+=1
print(f"SA lines {tot} push-grow lines {grow} ({100*grow/tot:.1f}%) pushes {npush} avg {grow/max(npush,1):.1f}")
