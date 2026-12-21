#!/usr/bin/env python3
"""Parallel multi-unit assembly (build-time <=99s path).

Splits the prefixed whole program into K compilation units so that
dump-sa and build-asm --object run in parallel across cores.

Per unit SLA contains:
  - deduped @import "sa_std/..." lines from its own files
  - ALL struct/enum declarations (prefixed) from every file
  - panic-stub declarations for external fns it references
    (signature copied verbatim; frontend lowers them identically)
  - its own files' renamed text with type declarations stripped
  - deduped extern "C" decls (sa_std @extern conflicts dropped)
The main unit additionally carries the assembly main file.

Post-dump step (strip_stubs.py logic inline in build script):
stub fn definitions in the unit .sa are replaced by @extern lines
with the exact SA signature, then build-asm --object per unit.

Usage: assemble_units.py <outdir> <K> <crate>... --main <main.sla> [--main-crate cli]
Writes <outdir>/unit<i>.sla and <outdir>/units.json (unit -> crates,
stub names per unit).
"""
import os, re, sys, json, importlib.util

HERE = os.path.dirname(os.path.abspath(__file__))
spec = importlib.util.spec_from_file_location('assemble', os.path.join(HERE, 'assemble.py'))
A = importlib.util.module_from_spec(spec); spec.loader.exec_module(A)
ROOT = A.ROOT

def extract_type_blocks(text):
    """Return (blocks, rest): struct/enum declaration blocks removed from text."""
    blocks = []
    out = []
    i = 0
    pat = re.compile(r'^(?:pub\s+)?(?:struct|enum)\s+([A-Za-z_]\w*)', re.M)
    while True:
        m = pat.search(text, i)
        if not m:
            out.append(text[i:]); break
        out.append(text[i:m.start()])
        # find opening brace
        j = text.index('{', m.start())
        depth = 0; k = j
        while k < len(text):
            if text[k] == '{': depth += 1
            elif text[k] == '}':
                depth -= 1
                if depth == 0: break
            k += 1
        blocks.append(text[m.start():k + 1])
        i = k + 1
        if i < len(text) and text[i] == ';': i += 1
    return blocks, ''.join(out)

def fn_signatures(text):
    """Map prefixed fn name -> list of signature strings 'fn name(params) -> Ret'."""
    sigs = {}
    for m in re.finditer(r'^(?:pub\s+)?fn\s+([A-Za-z_]\w*)\s*\(', text, re.M):
        name = m.group(1)
        # balance parens from m.end()-1
        j = m.end() - 1; depth = 0; k = j
        while k < len(text):
            if text[k] == '(': depth += 1
            elif text[k] == ')':
                depth -= 1
                if depth == 0: break
            k += 1
        params = text[j + 1:k]
        rest = text[k + 1:k + 200]
        rm = re.match(r'\s*->\s*([A-Za-z_][\w<>,\s&]*)', rest)
        ret = rm.group(1).strip() if rm else None
        sig = f'fn {name}({params})' + (f' -> {ret}' if ret else '')
        sigs.setdefault(name, []).append(sig)
    return sigs

_CTX = None
def _work(p):
    texts, defs, imports_map, unique_owner, def_count, definers, reach = _CTX
    def prefix(q):
        return os.path.splitext(os.path.basename(q))[0] + '__'
    text = re.sub(r'@import\s+"(?!(?:sa_std)/)[^"]+"\s*;?\n?', '', texts[p])
    words = set(re.findall(r'[A-Za-z_]\w*', text))
    mapping = {}
    for s in defs[p]:
        if s in words: mapping[s] = prefix(p) + s
    for imp in imports_map[p]:
        for s in defs.get(imp, ()):
            if s in words: mapping.setdefault(s, prefix(imp) + s)
    for s in words:
        if s in mapping: continue
        q = unique_owner.get(s)
        if q is not None and q != p and def_count[s] == 1:
            mapping[s] = prefix(q) + s
            continue
        if s not in definers: continue
        cands = [qq for qq in definers[s] if qq == p or qq in reach[p]]
        if len(cands) == 1:
            mapping[s] = prefix(cands[0]) + s
    rn = A.rename_outside_strings(text, mapping)
    blocks, rest = extract_type_blocks(rn)
    return p, rn, blocks, rest, fn_signatures(rn), set(re.findall(r'[A-Za-z_]\w*', rest))

def main():
    outdir = sys.argv[1]; K = int(sys.argv[2])
    args = sys.argv[3:]
    main_path = None; main_crate = 'cli'
    if '--main' in args:
        i = args.index('--main'); main_path = args[i + 1]; args = args[:i]
    if '--main-crate' in args:
        i = args.index('--main-crate'); main_crate = args[i + 1]
        args = args[:i] + args[i + 2:]
    crates = args
    # closure (same as assemble.py)
    order, seen = [], set()
    def visit(p):
        if p in seen: return
        seen.add(p)
        text = open(p).read()
        for imp in A.imports_of(p, text):
            visit(imp)
        order.append(p)
    for c in crates:
        visit(A.crate_entry(c))
    texts = {p: open(p).read() for p in order}
    defs = {p: A.defined_symbols(texts[p]) for p in order}
    def prefix(p):
        return os.path.splitext(os.path.basename(p))[0] + '__'
    def_count = {}; unique_owner = {}; definers = {}
    for q in order:
        for s in defs[q]:
            def_count[s] = def_count.get(s, 0) + 1
            unique_owner[s] = q
            definers.setdefault(s, []).append(q)
    reach = {}
    def compute_reach(p):
        if p in reach: return reach[p]
        reach[p] = set()
        acc = set()
        for imp in A.imports_of(p, texts[p]):
            if imp in defs:
                acc.add(imp); acc |= compute_reach(imp)
        reach[p] = acc
        return acc
    for p in order: compute_reach(p)
    # renamed texts (parallel; mapping restricted to words in text)
    import multiprocessing as mp
    imports_map = {p: A.imports_of(p, texts[p]) for p in order}
    global _CTX
    _CTX = (texts, defs, imports_map, unique_owner, def_count, definers, reach)
    renamed = {}; stripped = {}; sigs_by_file = {}; words_by_file = {}
    all_types = []
    with mp.Pool(min(8, len(order))) as pool:
        for p, rn, blocks, rest, sigs, wds in pool.imap_unordered(_work, order):
            renamed[p] = rn; stripped[p] = rest; sigs_by_file[p] = sigs; words_by_file[p] = wds
    type_block_by_name = {}
    for p in order:
        blocks, _ = extract_type_blocks(renamed[p])
        all_types.extend(blocks)
        for b in blocks:
            m = re.search(r'(?:struct|enum)\s+([A-Za-z_]\w*)', b)
            if m: type_block_by_name[m.group(1)] = b
    types_text = '\n'.join(all_types)
    type_refs = {}
    for name, b in type_block_by_name.items():
        type_refs[name] = set(re.findall(r'[A-Za-z_]\w*', b)) & set(type_block_by_name.keys())
    def unit_types_text(seed_words):
        keep = set()
        stack = [w for w in seed_words if w in type_block_by_name]
        while stack:
            n = stack.pop()
            if n in keep: continue
            keep.add(n)
            stack.extend(type_refs.get(n, ()))
        return '\n'.join(type_block_by_name[n] for n in sorted(keep))
    # file -> crate (first path component under ROOT)
    def crate_of(p):
        return os.path.relpath(p, ROOT).split(os.sep)[0]
    # partition crates into K units by bytes (greedy)
    crate_bytes = {}
    for p in order:
        crate_bytes[crate_of(p)] = crate_bytes.get(crate_of(p), 0) + len(texts[p])
    units = [[] for _ in range(K)]
    unit_bytes = [0] * K
    for c, b in sorted(crate_bytes.items(), key=lambda kv: -kv[1]):
        i = min(range(K), key=lambda i: unit_bytes[i])
        units[i].append(c); unit_bytes[i] += b
    main_unit = next(i for i, u in enumerate(units) if main_crate in u)
    # sa_std extern names visible through the unit @import union
    # (frontend expands those .sai files; crate extern "C" decls of
    # the same name would redeclare). Whole-tree names NOT reachable
    # from the import union must keep their crate decl.
    sa_std_root = os.environ.get('SA_STD_PATH', '')
    std_extern_names = set()
    if sa_std_root:
        imported = set()
        for p in order:
            for m in re.finditer(r'@import\s+"(sa_std/[^"]+)"', texts[p]):
                imported.add(m.group(1)[len('sa_std/'):])
        queue = list(imported); seen_files = set()
        while queue:
            rel = queue.pop()
            if rel in seen_files: continue
            seen_files.add(rel)
            path = os.path.join(sa_std_root, 'sa_std', rel)
            if not os.path.exists(path): continue
            txt = open(path).read()
            for m in re.finditer(r'@extern\s+([A-Za-z_]\w*)', txt):
                std_extern_names.add(m.group(1))
            for m in re.finditer(r'@import\s+"([^"]+)"', txt):
                imp = m.group(1)
                queue.append(os.path.normpath(os.path.join(os.path.dirname(rel), imp)))
                queue.append(os.path.normpath(imp))
    all_imports = []
    seen_imp = set()
    for p in order:
        for m in re.finditer(r'@import\s+"(sa_std/[^"]+)"\s*;?', texts[p]):
            if m.group(1) not in seen_imp:
                seen_imp.add(m.group(1)); all_imports.append(f'@import "{m.group(1)}"')
    # union of extern decls across all files, deduped by name,
    # sa_std-visible names dropped (frontend redeclares them)
    all_extern_decls = []
    seen_extern = set()
    for p in order:
        for line in stripped[p].split('\n'):
            s = line.strip()
            m = re.match(r'extern\s+(?:"C"\s+)?fn ([A-Za-z_]\w*)', s) or re.match(r'@extern ([A-Za-z_]\w*)', s)
            if m and m.group(1) not in seen_extern and m.group(1) not in std_extern_names:
                seen_extern.add(m.group(1))
                all_extern_decls.append(s)
    all_extern_decls = '\n'.join(all_extern_decls)
    os.makedirs(outdir, exist_ok=True)
    meta = {'units': []}
    for ui, ucrates in enumerate(units):
        files = [p for p in order if crate_of(p) in ucrates]
        own_fns = set()
        for p in files:
            own_fns |= set(sigs_by_file[p].keys())
        # referenced external fn names
        ref_words = set()
        for p in files:
            ref_words |= words_by_file[p]
        if ui == main_unit and main_path:
            ref_words |= set(re.findall(r'[A-Za-z_]\w*', open(main_path).read()))
        stubs = []
        stub_names = []
        for p in order:
            if p in files: continue
            for name, siglist in sigs_by_file[p].items():
                if name in ref_words and name not in own_fns:
                    for sig in siglist:
                        stubs.append(sig + ' { panic(777); }')
                    stub_names.append(name)
        # sa_std imports: union over the whole closure (transitive
        # imports through stripped crate files must not be lost)
        imports = all_imports
        body = '\n'.join(stripped[p] for p in files)
        # strip extern decl lines from body; emit the deduped union of
        # ALL files' extern decls (callers may live in another unit
        # than the declaring file)
        lines = []
        for line in body.split('\n'):
            s = line.strip()
            if re.match(r'extern\s+(?:"C"\s+)?fn [A-Za-z_]\w*', s) or re.match(r'@extern [A-Za-z_]\w*', s):
                continue
            lines.append(line)
        body = '\n'.join(lines)
        extern_decls = all_extern_decls
        seed = set(ref_words)
        for s in stubs:
            seed |= set(re.findall(r'[A-Za-z_]\w*', s))
        chunks = ['\n'.join(imports), unit_types_text(seed), extern_decls, '\n'.join(stubs), body]
        if ui == main_unit and main_path:
            chunks.append(open(main_path).read())
        open(os.path.join(outdir, f'unit{ui}.sla'), 'w').write('\n'.join(chunks))
        meta['units'].append({'unit': ui, 'crates': sorted(ucrates),
                              'bytes': unit_bytes[ui], 'stubs': sorted(set(stub_names))})
        print(f'unit{ui}: {len(ucrates)} crates, {unit_bytes[ui]} bytes, {len(stubs)} stubs')
    json.dump(meta, open(os.path.join(outdir, 'units.json'), 'w'), indent=1)

if __name__ == '__main__':
    main()
