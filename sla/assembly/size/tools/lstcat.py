#!/usr/bin/env python3
"""lstcat.py <unit.lst>... : byte breakdown of gas listings (as -aln --listing-lhs-width=6)
by instruction category (exclusive) plus overlapping region views (VIDX / VPUSH / pin flush+reload).
Prints JSON to stdout."""
import re, sys, json, collections

CS = {'rbx', 'r12', 'r13', 'r14', 'r15'}
ARG = {'rdi', 'rsi', 'rdx', 'rcx', 'r8', 'r9', 'edi', 'esi', 'edx', 'ecx', 'r8d', 'r9d', 'eax', 'rax'}
line_re = re.compile(r'^\s*\d+\s+([0-9a-f]{4})\s+([0-9A-F ]+?)\s{2,}\t(.*)$')
cont_re = re.compile(r'^\s*\d+\s+([0-9A-F ]+?)\s*$')
src_re = re.compile(r'^\s*\d+\s+\t(.*)$')


def parse(path):
    """yield (nbytes, text) items; labels as (0, 'LABEL:name'); section switches as (0,'SEC')"""
    out = []
    last = None
    with open(path, errors='replace') as f:
        for raw in f:
            raw = raw.rstrip('\n')
            m = line_re.match(raw)
            if m:
                hexs = m.group(2).replace(' ', '')
                txt = m.group(3).strip()
                out.append([len(hexs) // 2, txt])
                last = out[-1]
                continue
            m = cont_re.match(raw)
            if m and last is not None and m.group(1).strip():
                last[0] += len(m.group(1).replace(' ', '')) // 2
                continue
            m = src_re.match(raw)
            if m:
                txt = m.group(1).strip()
                last = None
                if txt.endswith(':'):
                    out.append([0, 'LABEL:' + txt[:-1]])
                elif txt.startswith('.pushsection') or txt.startswith('.section') or txt.startswith('.popsection'):
                    out.append([0, 'SEC ' + txt])
                elif txt and not txt.startswith('.') and not txt.startswith('#'):
                    out.append([0, txt])  # 0-byte instruction (shouldn't happen)
    return out


def classify(items):
    cat = collections.Counter(); cnt = collections.Counter()
    reg = collections.Counter()
    calls = collections.Counter()
    n = len(items)
    # instruction indices
    ins = [i for i, (b, t) in enumerate(items) if b > 0]
    # mark function starts: label lines not starting with .L following a SEC
    in_text = False
    prev_fn_start = False
    i = 0
    state = None  # region state
    # precompute "call windows"
    is_call = [False] * n
    for i, (b, t) in enumerate(items):
        if b and t.startswith('call'):
            is_call[i] = True
    pre_call = set(); post_call = set()
    for i in range(n):
        if not is_call[i]:
            continue
        j = i - 1
        while j >= 0:
            b, t = items[j]
            if b == 0:
                if t.startswith('LABEL'):
                    break
                j -= 1; continue
            if t.startswith('mov') or t.startswith('lea') or t.startswith('xor e') or t.startswith('movups') or t.startswith('xorps'):
                pre_call.add(j); j -= 1; continue
            break
        j = i + 1
        while j < n:
            b, t = items[j]
            if b == 0:
                if t.startswith('LABEL'):
                    break
                j += 1; continue
            if t.startswith('mov '):
                post_call.add(j); j += 1; continue
            break
    fstart = False
    region = None
    for i, (b, t) in enumerate(items):
        if b == 0:
            if t.startswith('LABEL:'):
                name = t[6:]
                if not name.startswith('.L'):
                    fstart = True
                if '_L_SLA_VIDX_HIT_' in name or '_L_SLA_VIDX_MISS_' in name:
                    region = 'vidx'
                elif '_L_SLA_VIDX_END_' in name:
                    region = None
                elif '_L_SLA_VPUSH_GROW_' in name or '_L_SLA_VPUSH_STORE_' in name:
                    region = 'vpush'
                elif region in ('vidx', 'vpush'):
                    region = None
            continue
        op = t.split()[0]
        args = t[len(op):].strip()
        c = None
        if fstart and (op == 'push' or t == 'mov rbp, rsp' or (op == 'sub' and args.startswith('rsp'))):
            c = 'prologue'
            if op == 'sub':
                fstart = False
        else:
            fstart = False
        if c is None:
            if op in ('leave', 'ret', 'pop'):
                c = 'epilogue'
            elif op == 'jmp':
                # jmp to next label?
                tgt = args
                j = i + 1; nxt = False
                while j < n and items[j][0] == 0:
                    if items[j][1] == 'LABEL:' + tgt:
                        nxt = True
                    j += 1
                c = 'jmp_next' if nxt else 'jmp'
            elif op == 'call':
                tg = args
                if 'alloc' in tg: c = 'call_alloc'
                elif 'sla_move' in tg or 'deepcopy' in tg or 'vcopy' in tg or 'memcpy' in tg or 'copy_bytes' in tg: c = 'call_copy'
                elif 'vgrow' in tg: c = 'call_vgrow'
                else: c = 'call_other'
                calls[c] += 1
            elif op in ('syscall', 'ud2'):
                c = 'panic_trap'
            elif 'xmm15' in args:
                c = 'frame_zero'
            elif '[rbp' in args:
                dst = args.split(',')[0].strip()
                if op == 'mov' and dst.startswith('['):
                    src = args.split(',')[1].strip()
                    if i in pre_call and src in CS: c = 'pin_flush'
                    else: c = 'slot_store'
                elif op == 'mov':
                    if i in post_call and dst in CS: c = 'pin_reload'
                    else: c = 'slot_load'
                elif op == 'lea':
                    c = 'lea_frame'
                else:
                    c = 'slot_alu'
            elif op in ('mov', 'movabs') and re.match(r'^\w+, -?\d+$', args):
                c = 'const_imm' if i not in pre_call else 'arg_setup'
            elif op == 'lea' and 'rip' in args:
                c = 'const_rip' if i not in pre_call else 'arg_setup'
            elif op == 'mov' and re.match(r'^\w+, \w+$', args):
                dst = args.split(',')[0]
                c = 'arg_setup' if (i in pre_call and dst in ARG) else 'reg_mov'
            elif op == 'mov' and re.match(r'^\[.*\], -?\d+$', args):
                c = 'store_imm'
            elif op == 'mov' or op.startswith('movzx') or op.startswith('movsx') or op == 'movsxd':
                c = 'mem_load' if args.split(',')[0].strip()[0] != '[' else 'mem_store'
            elif op in ('cmp', 'test') or op.startswith('set') or op.startswith('cmov'):
                c = 'cmp_test'
            elif op.startswith('j'):
                c = 'jcc'
            elif op == 'lea':
                c = 'lea_other'
            else:
                c = 'alu'
        cat[c] += b; cnt[c] += 1
        if region:
            reg[region] += b
        if c in ('pin_flush', 'pin_reload'):
            reg['pin_flush_reload'] += b
    # bounds check guard: cmp + jae MISS just before VIDX_HIT; count jae ... MISS lines
    for i, (b, t) in enumerate(items):
        if b and t.startswith('jae ') and 'SLA_VIDX_MISS' in t:
            reg['vidx'] += b
            # preceding cmp
            j = i - 1
            if j >= 0 and items[j][1].startswith('cmp'):
                reg['vidx'] += items[j][0]
        if b and t.startswith('jne ') and 'SLA_VPUSH_STORE' in t:
            reg['vpush'] += b
            # walk back the len/cap load+cmp (up to 6 instructions)
            j = i - 1; k = 0
            while j >= 0 and k < 6 and items[j][0]:
                tt = items[j][1]
                if tt.startswith('cmp') or (tt.startswith('mov') and ('+ 8]' in tt or '+ 16]' in tt or '[rbp' in tt)):
                    reg['vpush'] += items[j][0]
                j -= 1; k += 1
    return cat, cnt, reg, calls


if __name__ == '__main__':
    tot = collections.Counter(); tcnt = collections.Counter(); treg = collections.Counter(); tcalls = collections.Counter()
    for p in sys.argv[1:]:
        cat, cnt, reg, calls = classify(parse(p))
        tot.update(cat); tcnt.update(cnt); treg.update(reg); tcalls.update(calls)
    T = sum(tot.values())
    res = {'total_bytes': T, 'cat': {k: [v, tcnt[k], round(100.0 * v / T, 2)] for k, v in tot.most_common()},
           'regions': {k: [v, round(100.0 * v / T, 2)] for k, v in treg.items()}, 'calls': dict(tcalls)}
    print(json.dumps(res, indent=1))
