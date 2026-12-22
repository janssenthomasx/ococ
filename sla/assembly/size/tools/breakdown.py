#!/usr/bin/env python3
"""Size breakdown of a full opencode-sla build.
usage: breakdown.py <builddir> <ococ-repo> [out.json]
- machine-code size per function = gap to next text symbol in the linked binary (SA asm emits no .size)
- SA instruction count per function from obj/unit*.x.sa (non-label, non-comment body lines)
- reachability from @main over every @name reference in SA bodies (conservative: calls, fn addresses)
- categories: runtime (symbols defined in obj/runtime.o), helper glue by prefix, user code by crate
"""
import sys, re, glob, os, subprocess, json, collections
B, REPO = sys.argv[1], sys.argv[2]
OUT = sys.argv[3] if len(sys.argv) > 3 else None
NM = 'x86_64-linux-gnu-nm'

def nm(path, *flags):
    r = subprocess.run([NM, *flags, path], capture_output=True, text=True).stdout
    return [l.split() for l in r.splitlines()]

# --- binary function sizes
rows = [a for a in nm(B + '/opencode-sla', '-n', '--defined-only') if len(a) == 3]
text = [(int(a, 16), t, n) for a, t, n in rows if t in 'tTwW']
byaddr = collections.OrderedDict()
for a, t, n in text:
    byaddr.setdefault(a, []).append(n)
addrs = sorted(byaddr)
sec = {}
for l in subprocess.run(['x86_64-linux-gnu-size', '-A', B + '/opencode-sla'], capture_output=True, text=True).stdout.splitlines():
    p = l.split()
    if len(p) == 3 and p[0].startswith('.'):
        sec[p[0]] = (int(p[1]), int(p[2]))
text_end = sec['.text'][1] + sec['.text'][0]
fsize = {}
for i, a in enumerate(addrs):
    nxt = addrs[i + 1] if i + 1 < len(addrs) else text_end
    fsize[a] = nxt - a

runtime_syms = {a[2] for a in nm(B + '/obj/runtime.o', '--defined-only') if len(a) == 3}

# --- SA functions
defre = re.compile(r'^@([A-Za-z_][A-Za-z0-9_]*)\(')
refre = re.compile(r'@([A-Za-z_][A-Za-z0-9_]*)')
sa_ninst, sa_refs, sa_unit = {}, {}, {}
for path in sorted(glob.glob(B + '/obj/unit*.x.sa')):
    unit = os.path.basename(path).split('.')[0]
    cur = None
    with open(path) as f:
        for line in f:
            if line.startswith('@extern'):
                continue
            m = defre.match(line)
            if m:
                cur = m.group(1)
                if cur in sa_ninst:  # duplicate definition (helper in several units)
                    cur_dup = True
                sa_ninst.setdefault(cur, 0); sa_refs.setdefault(cur, set()); sa_unit.setdefault(cur, unit)
                continue
            if cur is None:
                continue
            s = line.strip()
            if not s or s.startswith('//') or s.endswith(':') and ' ' not in s:
                continue
            sa_ninst[cur] += 1
            for r in refre.findall(s):
                sa_refs[cur].add(r)
# reachability
roots = [n for n in sa_ninst if n == 'main']
seen = set(roots); stack = list(roots)
while stack:
    n = stack.pop()
    for r in sa_refs.get(n, ()):
        if r in sa_ninst and r not in seen:
            seen.add(r); stack.append(r)

# --- crate map: module name -> crate (file stem under sla/crates/<crate>/src)
mod2crate = {}
for p in glob.glob(REPO + '/sla/crates/*/src/**/*.sla', recursive=True):
    crate = p.split('/sla/crates/')[1].split('/')[0]
    mod2crate.setdefault(os.path.splitext(os.path.basename(p))[0], crate)
for p in glob.glob(REPO + '/sla/crates/*/*.sla'):
    crate = p.split('/sla/crates/')[1].split('/')[0]
    mod2crate.setdefault(os.path.splitext(os.path.basename(p))[0], crate)

GLUE = ['__sla_deepcopy_', '__sla_vcopy_', '__sla_release_', '__sla_reldup_', '__sla_relelems_', '__sla_move_']

def canon(names):
    for n in names:
        if n.startswith('sa_f_'):
            return n[5:], True
    return names[0], False

def kind(name, names):
    if any(n in runtime_syms for n in names):
        return 'runtime', 'runtime'
    for g in GLUE:
        if name.startswith(g):
            return 'glue:' + g.strip('_'), 'glue'
    if name.startswith('__sla_'):
        return 'glue:other__sla_', 'glue'
    if '__' in name:
        mod = name.split('__')[0]
        return mod, mod2crate.get(mod, '?unmapped')
    return name, '?nomod'

agg_cat = collections.Counter(); agg_crate = collections.Counter(); agg_mod = collections.Counter()
agg_glue = collections.Counter(); n_glue = collections.Counter()
reach_b = collections.Counter(); unreach_list = []
sa_by_cat = collections.Counter()
generic = collections.Counter()
total = 0
for a in addrs:
    sz = fsize[a]; total += sz
    name, _ = canon(byaddr[a])
    k, crate = kind(name, byaddr[a])
    if crate == 'runtime':
        agg_cat['runtime'] += sz; reach_b['runtime'] += sz; continue
    if crate == 'glue':
        agg_cat['glue'] += sz; agg_glue[k] += sz; n_glue[k] += 1
    else:
        agg_cat['user'] += sz; agg_crate[crate] += sz; agg_mod[k] += sz
    if name in sa_ninst:
        sa_by_cat[crate if crate != 'glue' else k] += sa_ninst[name]
        if name in seen:
            reach_b['reachable'] += sz
        else:
            reach_b['unreachable'] += sz; unreach_list.append((sz, name))
    else:
        reach_b['no_sa_def'] += sz
    # monomorphized generic instances: names with type-arg mangling markers
    if re.search(r'_(lt|LT)_|__mono_|_T_[A-Z]', name):
        generic['mono'] += sz

res = {
    'sections': sec, 'text_fn_total': total, 'n_text_addrs': len(addrs),
    'by_category': agg_cat.most_common(), 'glue': [(k, v, n_glue[k]) for k, v in agg_glue.most_common()],
    'by_crate': agg_crate.most_common(), 'top_modules': agg_mod.most_common(40),
    'reachability': reach_b.most_common(), 'n_sa_fns': len(sa_ninst), 'n_reachable_sa': len(seen),
    'top_unreachable': sorted(unreach_list, reverse=True)[:30], 'generic_guess': generic.most_common(),
    'sa_inst_by': sa_by_cat.most_common(40), 'sa_inst_total': sum(sa_ninst.values()),
}
if OUT:
    json.dump(res, open(OUT, 'w'), indent=1)
def mb(x): return f'{x/1e6:8.2f} MB'
print(f"text {mb(sec['.text'][0])} rodata {mb(sec['.rodata'][0])} data {sec['.data'][0]} bss {mb(sec['.bss'][0])}")
print('category:', ', '.join(f'{k} {mb(v)}' for k, v in agg_cat.most_common()))
print('reachability (bytes):', ', '.join(f'{k} {mb(v)}' for k, v in reach_b.most_common()), f'| SA fns {len(sa_ninst)} reachable {len(seen)}')
print('glue:'); [print(f'  {k:28s} {mb(v)}  n={n_glue[k]}') for k, v in agg_glue.most_common()]
print('crates (top 30):'); [print(f'  {k:28s} {mb(v)}') for k, v in agg_crate.most_common(30)]
print('modules (top 25):'); [print(f'  {k:40s} {mb(v)}') for k, v in agg_mod.most_common(25)]
print('top unreachable:'); [print(f'  {v:9d} {k}') for v, k in sorted(unreach_list, reverse=True)[:15]]
