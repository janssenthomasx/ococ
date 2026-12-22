import re,sys,collections
# simulate frame re-layout potential on a .s (post regalloc)
W={'byte':1,'word':2,'dword':4,'qword':8,'xmmword':16}
R8=set('al bl cl dl sil dil bpl spl r8b r9b r10b r11b r12b r13b r14b r15b'.split())
R16=set('ax bx cx dx si di bp sp r8w r9w r10w r11w r12w r13w r14w r15w'.split())
R32=set('eax ebx ecx edx esi edi ebp esp r8d r9d r10d r11d r12d r13d r14d r15d'.split())
mem=re.compile(r'(?:(byte|word|dword|qword|xmmword) ptr )?\[(rbp|rsp)([+-]\d+)?\]')
def width(op,ops,i):
    m=mem.search(ops[i])
    if m.group(1): return W[m.group(1)]
    if op=='lea': return None
    if op.startswith('movups') or op.startswith('movaps') or op=='movdqu': return 16
    if op in('movq',) : return 8
    if op in('movd','movss'): return 4
    if op=='movsd': return 8
    for j,o in enumerate(ops):
        if j==i: continue
        o=o.strip()
        if re.fullmatch(r'r\w+|rax|rbx|rcx|rdx|rsi|rdi|rbp|rsp',o) and o not in R8|R16|R32: return 8
        if o in R32: return 4
        if o in R16: return 2
        if o in R8: return 1
        if o.startswith('xmm'): return 16 if op.startswith('movup') else 8
    return 'unk'
tot_now=tot_new=0; bail=0; nf=0
cur=None; body=[]
def proc(body):
    global tot_now,tot_new,bail,nf
    F=None
    for op,ops in body:
        if op=='sub' and ops[0]=='rsp': F=int(ops[1]); break
    if F is None: return
    nf+=1
    acc=[]
    for op,ops in body:
        for i,o in enumerate(ops):
            m=mem.search(o)
            if not m: continue
            d=int(m.group(3) or 0)
            off = -d if m.group(2)=='rbp' else F-d   # N: address rbp-N
            if m.group(2)=='rbp' and d>0: continue  # args above
            w=width(op,ops,i)
            acc.append((off,w,op))
    if not acc: return
    now=sum(1 for off,w,op in acc if not(off<=128 or F-off<=127))
    if any(w=='unk' for _,w,_ in acc): bail+=1; tot_now+=now; tot_new+=now; return
    iv=[]
    for off,w,op in acc:
        if w is None: w=8
        iv.append([off-w if False else off, off-w])  # address rbp-off .. rbp-off+w : as N range (off, off-w]
    # merge intervals in N space: object covers N in (lo,hi]
    segs=sorted(set((off-(w or 8),off) for off,w,_ in acc))
    objs=[]
    for lo,hi in segs:
        if objs and lo<objs[-1][1]: objs[-1][1]=max(objs[-1][1],hi)
        else: objs.append([lo,hi])
    cnt=collections.Counter()
    for off,w,_ in acc:
        for k,(lo,hi) in enumerate(objs):
            if lo<off<=hi: cnt[k]+=1;break
    # leas into the middle of unknown extents: area size unknown -> treat object as extending to next object (conservative size)
    order=sorted(range(len(objs)),key=lambda k:-cnt[k]/max(8,objs[k][1]-objs[k][0]))
    # greedy: fill rbp zone (N<=128) then rsp zone (N>=F-127)
    pos=0; new=0
    for k in order:
        lo,hi=objs[k]; sz=hi-lo
        pos+=sz; 
        if pos>128: new+=cnt[k]
    # rsp zone credit (approx): next 128 bytes by hotness
    tot_now+=now; tot_new+=new
for l in open(sys.argv[1]):
    if l.startswith('    .pushsection .text.'):
        if body: proc(body)
        body=[]
    elif l.startswith('    ') and not l.startswith('    .'):
        t=l.strip(); p=t.split(None,1); op=p[0]
        ops=[x.strip() for x in re.split(r',(?![^\[]*\])',p[1])] if len(p)>1 else []
        body.append((op,ops))
proc(body)
print('funcs',nf,'bail',bail,'disp32 now',tot_now,'after rbp-zone-only greedy',tot_new)
