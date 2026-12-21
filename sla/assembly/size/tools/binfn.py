#!/usr/bin/env python3
"""Machine-code function size distribution of a linked binary (nm -n, size = gap to next text symbol)."""
import sys,subprocess
for b in sys.argv[1:]:
    out=subprocess.run(['x86_64-linux-gnu-nm','-n','--defined-only',b],capture_output=True,text=True).stdout
    addrs=sorted({int(a[0],16) for a in (l.split() for l in out.splitlines()) if len(a)==3 and a[1] in 'tTwW'})
    # symbol size = distance to next text symbol (no .size directives in SA asm)
    v=sorted(addrs[i+1]-addrs[i] for i in range(len(addrs)-1)); q=lambda f: v[min(len(v)-1,int(f*len(v)))]
    print(f"{b}: fns {len(v)} bytes {sum(v)} p50 {q(.5)} p90 {q(.9)} p99 {q(.99)} max {v[-1]} >16KB:{sum(x>16384 for x in v)} >64KB:{sum(x>65536 for x in v)}")
