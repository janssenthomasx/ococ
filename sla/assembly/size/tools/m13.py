#!/usr/bin/env python3
"""M1 per-symbol text size (from nm -n address deltas; build-asm emits no .size) and
M3 identical-function-body ratio (objdump -d, addresses/targets normalised, sha1)."""
import sys, subprocess, re, hashlib, collections
o=sys.argv[1]; do_m3 = len(sys.argv)>2
nm=subprocess.run(['x86_64-linux-gnu-nm','-n',o],capture_output=True,text=True).stdout.split('\n')
syms=[(int(a,16),n) for a,t,n in (l.split() for l in nm if len(l.split())==3) if t in 'tT']
size=subprocess.run(['x86_64-linux-gnu-size','-A',o],capture_output=True,text=True).stdout
tsz=int(re.search(r'^\.text\s+(\d+)',size,re.M).group(1))
syms.sort(); fs=[]
for i,(a,n) in enumerate(syms):
    e=syms[i+1][0] if i+1<len(syms) else tsz
    fs.append((e-a,n))
fs.sort(reverse=True)
tot=sum(s for s,_ in fs)
def cls(n):
    n=n[5:] if n.startswith('sa_f_') else n
    if n.startswith('__sla_deepcopy_'): return 'deepcopy-helper'
    if n.startswith('__sla_rel'): return 'release-helper'
    if n.startswith('__sla_') or n.startswith('sa_'): return 'runtime/__sla'
    if n.startswith('h_') or n.startswith('t_') or 'harness' in n: return 'harness h_*'
    return 'crate fn'
byc=collections.Counter()
for s,n in fs: byc[cls(n)]+=s
szs=sorted(s for s,_ in fs)
q=lambda f: szs[min(len(szs)-1,int(f*len(szs)))]
print(f"M1 {o}: text {tsz} B, {len(fs)} fn symbols; p50 {q(.5)} p90 {q(.9)} p99 {q(.99)} max {szs[-1]}")
print("  by class:", {k:f"{v} ({100*v/tsz:.1f}%)" for k,v in byc.most_common()})
top10=sum(s for s,_ in fs[:10]); top50=sum(s for s,_ in fs[:50])
print(f"  top10 {100*top10/tsz:.1f}%  top50 {100*top50/tsz:.1f}% ; fns >=64KiB: {sum(1 for s,_ in fs if s>=65536)} carry {100*sum(s for s,_ in fs if s>=65536)/tsz:.1f}%")
print("  top8:", [(n[:40],s) for s,n in fs[:8]])
if do_m3:
    dis=subprocess.run(['x86_64-linux-gnu-objdump','-dr','--no-show-raw-insn','--no-addresses',o],capture_output=True,text=True).stdout
    cur=None; body=collections.defaultdict(list)
    for l in dis.split('\n'):
        m=re.match(r'^<(.+)>:$',l.strip()) or re.match(r'^[0-9a-f]+ <(.+)>:$',l)
        if m: cur=m.group(1); continue
        if cur and l.strip():
            if 'R_X86_64' in l: body[cur].append(l.split(None,1)[-1].strip()); continue
            t=re.sub(r'<[^>]*>','<S>',l.strip()); t=re.sub(r'0x[0-9a-f]+','0xN',t); t=re.sub(r'\b[0-9a-f]{4,}\b','N',t)
            body[cur].append(t)
    sz=dict((n,s) for s,n in fs); h=collections.defaultdict(list)
    for n,b in body.items(): h[hashlib.sha1('\n'.join(b).encode()).hexdigest()].append(n)
    dup=sum(sum(sz.get(n,0) for n in ns[1:]) for ns in h.values() if len(ns)>1)
    print(f"M3: {len(body)} bodies, {sum(1 for ns in h.values() if len(ns)>1)} hash groups with >1 member; foldable bytes {dup} ({100*dup/tsz:.2f}% of text)")
