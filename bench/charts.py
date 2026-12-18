import html
# (title_en,title_cn,unit,ococ,official,note_en,note_cn)
panels=[
 ("Binary size","程序体积","MB",21.7,269.7,"12.4x smaller","小 12.4 倍"),
 ("Cold start --version","冷启动 --version","ms",10,60,"~6x faster","约 6 倍快"),
 ("Memory, fresh start","刚启动内存","MB",73,543,"~7x less","少约 7 倍"),
 ("Memory, after 1h18m work","干活 1h18 后内存","MB",254,533,"2.1x less","少 2.1 倍"),
 ("Install dir on disk","安装目录占用","MB",21,316,"15x smaller","小 15 倍"),
 ("Idle CPU (official wins)","待命 CPU（官方赢）","%",5.3,1.3,"official quieter","官方更安静"),
]
def svg(lang):
    W,H=920,640; pw,ph=440,190
    out=[f'<svg xmlns="http://www.w3.org/2000/svg" width="{W}" height="{H}" viewBox="0 0 {W} {H}" font-family="sans-serif">',
         f'<rect width="{W}" height="{H}" fill="#0d1117"/>',
         f'<text x="20" y="32" fill="#e6edf3" font-size="20" font-weight="bold">{"ococ vs official opencode (WSL measured)" if lang=="en" else "ococ 对比官方 opencode（WSL 实测）"}</text>',
         f'<rect x="620" y="16" width="14" height="14" fill="#3fb950"/><text x="640" y="28" fill="#e6edf3" font-size="13">ococ</text>',
         f'<rect x="700" y="16" width="14" height="14" fill="#f85149"/><text x="720" y="28" fill="#e6edf3" font-size="13">{"official" if lang=="en" else "官方"}</text>']
    for i,(ten,tcn,unit,a,b,nen,ncn) in enumerate(panels):
        x=20+(i%2)*460; y=50+(i//2)*195; mx=max(a,b); bw=300
        title=ten if lang=="en" else tcn; note=nen if lang=="en" else ncn
        out.append(f'<text x="{x}" y="{y+18}" fill="#e6edf3" font-size="15" font-weight="bold">{html.escape(title)}</text>')
        for j,(v,c) in enumerate([(a,"#3fb950"),(b,"#f85149")]):
            by=y+32+j*42; w=max(3,bw*v/mx)
            out.append(f'<rect x="{x}" y="{by}" width="{w:.1f}" height="26" fill="{c}" rx="3"/>')
            out.append(f'<text x="{x+w+8:.1f}" y="{by+18}" fill="#e6edf3" font-size="13">{v:g} {unit}</text>')
        out.append(f'<text x="{x}" y="{y+132}" fill="#8b949e" font-size="13">{html.escape(note)}</text>')
    out.append('</svg>')
    return "\n".join(out)
import os; base=os.path.join(os.path.dirname(__file__),"..","docs","assets","")
open(base+"perf-en.svg","w").write(svg("en"))
open(base+"perf-cn.svg","w").write(svg("cn"))
print("ok")
