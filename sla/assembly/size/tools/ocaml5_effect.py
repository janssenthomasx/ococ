#!/usr/bin/env python3
"""Rename the identifier `effect` (keyword since OCaml 5.3) to `effect__` outside string literals."""
import sys, re
for p in sys.argv[1:]:
    s=open(p).read(); out=[]; i=0; n=len(s)
    while i<n:
        c=s[i]
        if c=="'" and i+2<n and s[i+1]=='"' and s[i+2]=="'": out.append(s[i:i+3]); i+=3; continue
        if c=="'" and i+3<n and s[i+1]=='\\' and s[i+3]=="'": out.append(s[i:i+4]); i+=4; continue
        if c=='"':
            j=i+1
            while j<n and s[j]!='"': j+= 2 if s[j]=='\\' else 1
            out.append(s[i:j+1]); i=j+1; continue
        m=re.match(r'[A-Za-z_][A-Za-z0-9_\']*',s[i:i+64])
        if m and (i==0 or not (s[i-1].isalnum() or s[i-1] in "_'")):
            w=m.group(0); out.append('effect__' if w=='effect' else w); i+=len(w); continue
        out.append(c); i+=1
    open(p,'w').write(''.join(out))
