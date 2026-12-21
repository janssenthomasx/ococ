import re, statistics
rows={}
for arm in ['base','new','new2']:
    for l in open(f'{arm}/summary.txt'):
        m=re.match(r'(\w+) sa=(\d+) s=(\d+) text=(\d+) dump=([\d.]+) (\d+) basm=([\d.]+) (\d+) as=([\d.]+) (\d+) run=([\d.]+) (\d+) rc=(\d+) lines=(\d+)',l)
        if m:
            g=m.groups(); rows[(arm,g[0])]=dict(sa=int(g[1]),s=int(g[2]),text=int(g[3]),basm=float(g[6]),basm_rss=int(g[7]),as_=float(g[8]),as_rss=int(g[9]),run_rss=int(g[11]),lines=int(g[13]))
crates=['tui_wiring','runner_routing','config_load','sqlite_store','tui_input','generate_ops','json','fuzzy','qr','x25519','mime','filename_util','env_util']
print("| crate | text base | text 仅前端 | text 前端+后端 | 倍数 | .s MB | SA MB | build-asm s | as s | as RSS MB | 运行 RSS MB | 行数 base/new |")
print("|---|---|---|---|---|---|---|---|---|---|---|---|")
T=[0,0,0]
for c in crates:
    b,n,n2=rows[('base',c)],rows[('new',c)],rows[('new2',c)]
    T[0]+=b['text'];T[1]+=n['text'];T[2]+=n2['text']
    print(f"| {c} | {b['text']:,} | {n['text']:,} | {n2['text']:,} | {b['text']/n2['text']:.2f}× | {b['s']/1e6:.1f}→{n2['s']/1e6:.1f} | {b['sa']/1e6:.1f}→{n2['sa']/1e6:.1f} | {b['basm']}→{n2['basm']} | {b['as_']}→{n2['as_']} | {b['as_rss']//1024}→{n2['as_rss']//1024} | {b['run_rss']//1024}→{n2['run_rss']//1024} | {b['lines']}/{n2['lines']} |")
print(f"| **合计(13)** | {T[0]:,} | {T[1]:,} | {T[2]:,} | {T[0]/T[2]:.2f}× | | | | | | | |")
def fit(xs,ys):
    mx,my=statistics.mean(xs),statistics.mean(ys); sxx=sum((x-mx)**2 for x in xs); sxy=sum((x-mx)*(y-my) for x,y in zip(xs,ys))
    a=sxy/sxx; b=my-a*mx; ss=sum((y-(a*x+b))**2 for x,y in zip(xs,ys)); st=sum((y-my)**2 for y in ys); return a,b,1-ss/st
pts=[v for k,v in rows.items() if v['s']>3e6]
a,b,r=fit([p['s']/1e6 for p in pts],[p['as_'] for p in pts]); print(f"\nas: t = {a*1000:.1f} ms/MB(.s) + {b:.2f}s, R²={r:.3f} (n={len(pts)})")
a,b,r=fit([p['sa']/1e6 for p in pts],[p['basm'] for p in pts]); print(f"build-asm: t = {a*1000:.1f} ms/MB(SA) + {b:.2f}s, R²={r:.3f}")
a,b,r=fit([p['s']/1e6 for p in pts],[p['as_rss']/1024 for p in pts]); print(f"as RSS: {a:.1f} MB per MB .s + {b:.0f} MB, R²={r:.3f}")
for p in sorted(pts,key=lambda p:p['s']): print(f"  s={p['s']/1e6:7.1f}MB as={p['as_']:6.2f}s ({1000*p['as_']/(p['s']/1e6):.0f}ms/MB) sa={p['sa']/1e6:6.1f}MB basm={p['basm']:5.2f}s ({1000*p['basm']/(p['sa']/1e6):.0f}ms/MB)")
