import sys,re,collections,subprocess
p=subprocess.Popen(["x86_64-linux-gnu-objdump","-d","-M","intel","--no-addresses" if False else "-w",sys.argv[1]],stdout=subprocess.PIPE,text=True)
c=collections.Counter(); n=collections.Counter()
for l in p.stdout:
    m=re.match(r"\s*[0-9a-f]+:\t((?:[0-9a-f]{2} )+)\s*\t?(.*)",l)
    if not m: continue
    b=len(m.group(1).split()); ins=m.group(2).strip()
    k=re.sub(r"0x[0-9a-f]+","N",ins); k=re.sub(r"\b\d+\b","N",k); k=re.sub(r"<[^>]*>","",k)
    k=re.sub(r"\[rbp-N\]","[S]",k)
    k=re.sub(r"\b(r[a-z0-9]+|e[a-z]{2})\b","R",k).strip()
    c[k]+=b; n[k]+=1
tot=sum(c.values()); print("total",tot)
for k,v in c.most_common(int(sys.argv[2]) if len(sys.argv)>2 else 40): print(f"{v:9d} {100*v/tot:5.1f}% {n[k]:7d}  {k}")
