#!/usr/bin/env python3
"""Prototype: block-local frame-slot -> register forwarding + dead slot store elimination
on SA build-asm output (Intel syntax).  Measures what keeping SA temporaries in registers
would save.  Usage: slotfwd.py in.s out.s"""
import re, sys

R64 = {}
for b in "abcd":
    for n in (f"r{b}x", f"e{b}x", f"{b}x", f"{b}l", f"{b}h"): R64[n] = f"r{b}x"
for b in ("si", "di", "bp", "sp"):
    for n in (f"r{b}", f"e{b}", b, b + "l"): R64[n] = f"r{b}"
for i in range(8, 16):
    for n in (f"r{i}", f"r{i}d", f"r{i}w", f"r{i}b"): R64[n] = f"r{i}"
FULL64 = set(v for v in R64.values())

import os
CALL_READS_ALL = os.environ.get("CALL_ALL") == "1"
SLOT = re.compile(r"\[rbp-(\d+)\]")
LEA_RBP = re.compile(r"\blea\s+\w+,\s*\[rbp-(\d+)\]")
WRITE_FIRST = {"mov", "lea", "add", "sub", "and", "or", "xor", "movzx", "movsx", "movsxd",
               "shl", "shr", "sar", "rol", "ror", "neg", "not", "inc", "dec", "imul", "adc", "sbb",
               "bswap", "popcnt", "lzcnt", "tzcnt", "bsf", "bsr", "movq", "movd"}
NOWRITE = {"cmp", "test", "bt", "push", "nop", "ud2"}
FLOW = {"jmp", "ret", "ud2"}

def parse(line):
    s = line.strip()
    if not s or s.startswith(".") and not s.endswith(":") or s.startswith("#"):
        return None
    if s.endswith(":"):
        return ("label", s[:-1])
    parts = s.split(None, 1)
    op = parts[0]
    ops = []
    if len(parts) > 1:
        depth = 0; cur = ""
        for ch in parts[1]:
            if ch == "[": depth += 1
            if ch == "]": depth -= 1
            if ch == "," and depth == 0:
                ops.append(cur.strip()); cur = ""
            else: cur += ch
        if cur.strip(): ops.append(cur.strip())
    return ("ins", op, ops)

def regs_in(o):
    return [R64[t] for t in re.findall(r"[a-z][a-z0-9]*", o) if t in R64]

def process(fn_lines):
    # candidate slots: direct [rbp-N] never lea'd and outside lea'd objects
    leas = {}
    for i, l in enumerate(fn_lines):
        m = LEA_RBP.search(l)
        if m:
            B = int(m.group(1)); size = 8
            # zero-init run after lea
            for j in range(i + 1, min(i + 200, len(fn_lines))):
                mm = re.match(r"\s*mov qword ptr \[rax(?:\+(\d+))?\], 0\s*$", fn_lines[j])
                if not mm: break
                size = max(size, int(mm.group(1) or 0) + 8)
            leas[B] = max(leas.get(B, 0), size)
    def cand(n):
        if n in leas: return False
        for B, sz in leas.items():
            if B - sz < n <= B: return False
        return True
    P = [parse(l) for l in fn_lines]
    # forward pass: slot->reg forwarding inside straight-line code
    out = list(fn_lines)
    fmap = {}  # slot -> reg64
    nfwd = 0
    for i, p in enumerate(P):
        if p is None: continue
        if p[0] == "label": fmap = {}; continue
        _, op, ops = p
        # forwarding of loads
        if op == "mov" and len(ops) == 2 and ops[0] in FULL64 and SLOT.fullmatch(ops[1] or ""):
            n = int(SLOT.fullmatch(ops[1]).group(1))
            if cand(n) and n in fmap:
                src = fmap[n]
                if src == ops[0]:
                    out[i] = None
                else:
                    out[i] = f"    mov {ops[0]}, {src}"
                nfwd += 1
                # dest written
                d = ops[0]
                fmap = {k: v for k, v in fmap.items() if v != d}
                continue
        # effects
        if op in ("call", "syscall", "leave", "rep", "cqo", "cdq", "div", "idiv", "mul", "xchg",
                  "cmpxchg", "lock", "cpuid", "rdtsc", "pop") or op.startswith("rep") or op.startswith("j") or op in FLOW:
            fmap = {}
            if op.startswith("j") or op in FLOW: pass
            continue
        if op == "imul" and len(ops) == 1: fmap = {}; continue
        written_regs = set(); slot_written = set()
        if ops:
            d = ops[0]
            m = SLOT.search(d)
            if m and op not in NOWRITE:
                slot_written.add(int(m.group(1)))
            elif d in R64 and op not in NOWRITE:
                written_regs.add(R64[d])
            if op.startswith("set") or op.startswith("cmov"):
                if d in R64: written_regs.add(R64[d])
            elif op not in WRITE_FIRST and op not in NOWRITE:
                fmap = {}; continue
        # memory writes through other pointers cannot alias candidate slots (no lea of them)
        for s in slot_written: fmap.pop(s, None)
        fmap = {k: v for k, v in fmap.items() if v not in written_regs}
        if op == "mov" and len(ops) == 2 and SLOT.fullmatch(ops[0]) and ops[1] in FULL64:
            n = int(SLOT.fullmatch(ops[0]).group(1))
            if cand(n) and ops[1] not in ("rsp", "rbp"):
                fmap[n] = ops[1]
    # liveness for dead-store elimination
    lines = [l for l in out if l is not None]
    P = [parse(l) for l in lines]
    labels = {p[1]: i for i, p in enumerate(P) if p and p[0] == "label"}
    ALL = "ALL"
    n = len(P)
    def slot_rw(p):
        _, op, ops = p
        r, w = set(), set()
        if (op in ("call", "syscall") and CALL_READS_ALL) or (op.startswith("j") and ops and ops[0] not in labels) or op == "jmp" and ops and ops[0] not in labels:
            return {ALL}, set()
        for k, o in enumerate(ops):
            m = SLOT.search(o)
            if not m: continue
            s = int(m.group(1))
            if not cand(s): continue
            full = (k == 0 and op == "mov" and (ops[1] in FULL64 or "qword" in o or re.fullmatch(r"-?\d+", ops[1] or "") and "qword" in o))
            if k == 0 and op in ("mov", "lea") and full:
                w.add(s)
            elif k == 0 and op in ("cmp", "test"):
                r.add(s)
            elif k == 0:
                r.add(s); w.discard(s)
            else:
                r.add(s)
        return r, w
    RW = [slot_rw(p) if p and p[0] == "ins" else (set(), set()) for p in P]
    def succs(i):
        p = P[i]
        if p is None or p[0] == "label": return [i + 1]
        op, ops = p[1], p[2]
        if op == "jmp": return [labels[ops[0]]] if ops and ops[0] in labels else []
        if op in ("ret", "ud2"): return []
        if op.startswith("j"):
            return ([labels[ops[0]]] if ops and ops[0] in labels else []) + [i + 1]
        return [i + 1]
    live = [frozenset()] * (n + 1)
    changed = True
    while changed:
        changed = False
        for i in range(n - 1, -1, -1):
            lo = set()
            for s in succs(i):
                if s < n: lo |= live[s]
            r, w = RW[i]
            li = (lo - w) | r
            li = frozenset(li)
            if li != live[i]:
                live[i] = li; changed = True
    res = []; ndse = 0
    for i, l in enumerate(lines):
        p = P[i]
        if p and p[0] == "ins" and p[1] == "mov" and len(p[2]) == 2 and SLOT.fullmatch(p[2][0]) and p[2][1] in FULL64:
            s = int(SLOT.fullmatch(p[2][0]).group(1))
            if cand(s):
                lo = set()
                for su in succs(i):
                    if su < n: lo |= live[su]
                if ALL not in lo and s not in lo:
                    ndse += 1; continue
        res.append(l)
    return res, nfwd, ndse


FAM = {}
_names = {"rax":("rax","eax","ax","al"),"rbx":("rbx","ebx","bx","bl"),"rcx":("rcx","ecx","cx","cl"),"rdx":("rdx","edx","dx","dl"),
          "rsi":("rsi","esi","si","sil"),"rdi":("rdi","edi","di","dil")}
for i in range(8,16): _names[f"r{i}"]=(f"r{i}",f"r{i}d",f"r{i}w",f"r{i}b")
for f,ns in _names.items():
    for k,nm in enumerate(ns): FAM[nm]=(f,k)
ALLREGS = set(_names) | {"rbp","rsp"}
ARGREGS = {"rdi","rsi","rdx","rcx","r8","r9","rax"}
CALLER = {"rax","rcx","rdx","rsi","rdi","r8","r9","r10","r11"}
ALU2 = {"add","sub","and","or","xor","adc","sbb","shl","shr","sar","rol","ror"}
MOVS = {"mov","movzx","movsx","movsxd","lea"}
UN1 = {"neg","not","inc","dec"}
SHIFTS = {"shl","shr","sar","rol","ror"}
TOK = re.compile(r"\b[a-z][a-z0-9]*\b")
def fam(t):
    if t in FAM: return FAM[t][0]
    if t in ("rbp","rsp","ebp","esp","bp","sp","spl","bpl"): return "rbp" if "b" in t else "rsp"
    if t in ("ah","bh","ch","dh"): return "r"+t[0]+"x"
    return None
def regs_of(o):
    return {fam(t) for t in TOK.findall(o) if fam(t)}
def reg_rw(p, labels):
    """returns (reads, writes, kind) kind: 'ok' whitelisted, 'unk' unknown"""
    _, op, ops = p
    if op == "call": return ARGREGS | {"rsp"}, CALLER, "call"
    if op == "syscall": return {"rax","rdi","rsi","rdx","r10","r8","r9"}, {"rax","rcx","r11"}, "call"
    if op in ("ret","ud2"): return ALLREGS, set(), "end"
    if op.startswith("j"):
        if op == "jmp" and ops and ops[0] in labels: return set(), set(), "jmp"
        if ops and ops[0] in labels: return set(), set(), "jcc"
        return ALLREGS, set(), "end"
    if not ops: return ALLREGS, set(), "unk"
    d = ops[0]; src = ops[1:]
    r = set()
    for o in src: r |= regs_of(o)
    dmem = "[" in d
    if dmem: r |= regs_of(d)
    if op in MOVS and len(ops) == 2:
        if dmem: return r, set(), "ok"
        f = fam(d); k = FAM.get(d, (None, 0))[1]
        if f is None: return ALLREGS, set(), "unk"
        if k >= 2: r.add(f)   # partial write
        return r, {f}, "ok"
    if op in ("cmp","test","bt") and len(ops) == 2:
        return r | regs_of(d), set(), "ok"
    if (op in ALU2 and len(ops) == 2) or (op in UN1 and len(ops) == 1) or (op == "imul" and len(ops) == 2) or (op.startswith("cmov") and len(ops)==2):
        if dmem: return r, set(), "ok"
        f = fam(d)
        if f is None: return ALLREGS, set(), "unk"
        return r | {f}, {f}, "ok"
    if op == "imul" and len(ops) == 3 and not dmem:
        f = fam(d); return r, {f}, "ok"
    if op.startswith("set") and len(ops) == 1:
        if dmem: return r, set(), "ok"
        f = fam(d); return {f}, {f}, "ok"
    if op == "push": return regs_of(d) | {"rsp"}, {"rsp"}, "unk"
    return ALLREGS, set(), "unk"

def sub_name(name, newfam):
    k = FAM[name][1]
    return _names[newfam][k]

def reg_pass(lines):
    P = [parse(l) for l in lines]
    labels = {p[1]: i for i, p in enumerate(P) if p and p[0] == "label"}
    out = list(lines)
    # copy propagation (straight line)
    copies = {}  # dst fam -> src fam
    ncp = 0
    for i, p in enumerate(P):
        if p is None: continue
        if p[0] == "label": copies = {}; continue
        r, w, kind = reg_rw(p, labels)
        _, op, ops = p
        if kind == "ok" and copies:
            # substitute in source operands (and address part of mem dest)
            newops = list(ops); changed = False
            for k, o in enumerate(ops):
                if k == 0 and "[" not in o and op not in ("cmp","test","bt"):
                    continue
                if op in SHIFTS and k == 1: continue
                def rep(m):
                    t = m.group(0)
                    if t in FAM and FAM[t][0] in copies:
                        return sub_name(t, copies[FAM[t][0]])
                    return t
                no = TOK.sub(rep, o)
                if no != o: newops[k] = no; changed = True
            if changed:
                # dest-as-source for RMW ops is not substituted (k==0 skipped) -> fine
                out[i] = "    " + op + " " + ", ".join(newops)
                p = ("ins", op, newops); P[i] = p; ncp += 1
        # kill
        if kind != "ok":
            copies = {}
        else:
            for f in w:
                copies.pop(f, None)
                copies = {a: b for a, b in copies.items() if b != f}
            if op == "mov" and len(p[2]) == 2 and p[2][0] in _names and p[2][1] in _names and p[2][0] != p[2][1]:
                copies[p[2][0]] = p[2][1]
    # dead def elimination with liveness
    lines = out
    P = [parse(l) for l in lines]
    n = len(P)
    RW = [reg_rw(p, labels) if p and p[0] == "ins" else (set(), set(), "lab") for p in P]
    def succs(i):
        p = P[i]
        if p is None or p[0] == "label": return [i + 1]
        k = RW[i][2]; ops = p[2]
        if k == "jmp": return [labels[ops[0]]]
        if k == "end": return []
        if k == "jcc": return [labels[ops[0]], i + 1]
        return [i + 1]
    live = [frozenset()] * n
    changed = True
    while changed:
        changed = False
        for i in range(n - 1, -1, -1):
            lo = set()
            for s in succs(i):
                if s < n: lo |= live[s]
                else: lo |= ALLREGS
            r, w, _ = RW[i]
            li = frozenset((lo - w) | r)
            if li != live[i]: live[i] = li; changed = True
    res = []; nd = 0
    for i, l in enumerate(lines):
        p = P[i]
        if p and p[0] == "ins" and p[1] in MOVS and RW[i][2] == "ok" and len(RW[i][1]) == 1 and "[" not in p[2][0]:
            f = next(iter(RW[i][1]))
            if f not in ("rsp","rbp"):
                lo = set()
                for s in succs(i):
                    lo |= live[s] if s < n else ALLREGS
                if f not in lo:
                    nd += 1; continue
        if p and p[0] == "ins" and p[1] == "mov" and len(p[2]) == 2 and p[2][0] == p[2][1]:
            nd += 1; continue
        res.append(l)
    return res, ncp, nd

ZRUN = re.compile(r"\s*mov qword ptr \[rax(?:\+(\d+))?\], 0\s*$")
LEAR = re.compile(r"\s*lea rax, \[rbp-(\d+)\]\s*$")
def zero_pass(lines):
    """lea rax,[rbp-N] + run of 'mov qword ptr [rax+k], 0' -> movups [rbp-N+k], xmm15 pairs"""
    if os.environ.get("NO_ZERO") == "1": return lines, 0
    out = []; i = 0; n = 0; L = len(lines)
    while i < L:
        m = LEAR.match(lines[i])
        if m:
            N = int(m.group(1)); ks = []; j = i + 1
            while j < L:
                mm = ZRUN.match(lines[j])
                if not mm: break
                ks.append(int(mm.group(1) or 0)); j += 1
            if len(ks) >= 2 and sorted(ks) == list(range(0, 8 * len(ks), 8)):
                out.append(lines[i]); out.append("    xorps xmm15, xmm15")
                k = 0
                while k + 16 <= 8 * len(ks):
                    out.append(f"    movups [rax+{k}], xmm15" if k else "    movups [rax], xmm15"); k += 16
                if k < 8 * len(ks): out.append(f"    mov qword ptr [rax+{k}], 0")
                n += 1; i = j; continue
        out.append(lines[i]); i += 1
    return out, n

def retarget_pass(lines):
    """'mov|lea|movzx rA, src' ; 'mov rB, rA' ; rA dead after  ->  'op rB, src' (liveness via reg_pass machinery)"""
    P = [parse(l) for l in lines]
    labels = {p[1]: i for i, p in enumerate(P) if p and p[0] == "label"}
    n = len(P)
    RW = [reg_rw(p, labels) if p and p[0] == "ins" else (set(), set(), "lab") for p in P]
    def succs(i):
        p = P[i]
        if p is None or p[0] == "label": return [i + 1]
        k = RW[i][2]; ops = p[2]
        if k == "jmp": return [labels[ops[0]]]
        if k == "end": return []
        if k == "jcc": return [labels[ops[0]], i + 1]
        return [i + 1]
    live = [frozenset()] * n
    ch = True
    while ch:
        ch = False
        for i in range(n - 1, -1, -1):
            lo = set()
            for s in succs(i): lo |= live[s] if s < n else ALLREGS
            r, w, _ = RW[i]
            li = frozenset((lo - w) | r)
            if li != live[i]: live[i] = li; ch = True
    out = list(lines); cnt = 0
    for i in range(n - 1):
        p, q = P[i], P[i + 1]
        if not (p and q and p[0] == "ins" and q[0] == "ins"): continue
        if q[1] != "mov" or len(q[2]) != 2 or q[2][1] not in _names or q[2][0] not in _names: continue
        if p[1] not in ("mov", "lea", "movzx", "movsx", "movsxd") or len(p[2]) != 2 or p[2][0] != q[2][1]: continue
        if out[i] is None: continue
        rA, rB = q[2][1], q[2][0]
        if rA == rB or rB in regs_of(p[2][1]) and False: continue
        lo = set()
        for s in succs(i + 1): lo |= live[s] if s < n else ALLREGS
        if rA in lo: continue
        if p[1] == "mov" and p[2][1] in _names and False: pass
        out[i] = f"    {p[1]} {rB}, {p[2][1]}"; out[i + 1] = None; cnt += 1
    return [l for l in out if l is not None], cnt

def main():
    src = open(sys.argv[1]).read().split("\n")
    out = []; fn = None; tf = td = 0
    for l in src:
        if re.match(r"^sa_f_[A-Za-z0-9_]+:$", l):
            fn = [l]; continue
        if fn is not None:
            if l.strip() == ".popsection" or l.strip().startswith(".globl") or l.strip().startswith(".pushsection"):
                fn, nz = zero_pass(fn)
                r, f, d = process(fn)
                for _ in range(2):
                    r, c1, d1 = reg_pass(r)
                    r, f2, d2 = process(r); f += f2 + c1; d += d2 + d1
                    r, c3 = retarget_pass(r); f += c3
                out += r; tf += f; td += d; fn = None
                out.append(l)
            else:
                fn.append(l)
            continue
        out.append(l)
    if fn: r, f, d = process(fn); out += r
    open(sys.argv[2], "w").write("\n".join(out))
    print(f"forwarded={tf} dead_stores={td}", file=sys.stderr)

main()
