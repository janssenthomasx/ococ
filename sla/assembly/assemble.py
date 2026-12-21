#!/usr/bin/env python3
"""Assembly-time symbol isolation (plan B).

Merges SLA crate sources into one program, prefixing every symbol
defined in a file with that file's module name and rewriting
references in the file itself and in files that import it.
Crate sources are not modified.
Usage: assemble.py <out.sla> <crate>... --main <main.sla>
"""
import os, re, sys

ROOT = os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'crates')

def crate_entry(c):
    return os.path.normpath(os.path.join(ROOT, c, 'src', c + '.sla'))

def imports_of(path, text):
    out = []
    for m in re.finditer(r'@import\s+"([^"]+)"\s*;?', text):
        if m.group(1).startswith('sa_std/'): continue
        out.append(os.path.normpath(os.path.join(os.path.dirname(path), m.group(1))))
    return out

def defined_symbols(text):
    syms = set(re.findall(r'^\s*(?:pub\s+)?fn\s+([A-Za-z_]\w*)', text, re.M))
    syms |= set(re.findall(r'^\s*(?:pub\s+)?(?:struct|enum)\s+([A-Za-z_]\w*)', text, re.M))
    return syms

def rename_outside_strings(text, mapping):
    # split keeping string literals and line comments intact
    if not mapping:
        return text
    pat = re.compile(r'\b(' + '|'.join(re.escape(s) for s in sorted(mapping, key=len, reverse=True)) + r')\b')
    parts = re.split(r'("(?:[^"\\]|\\.)*"|//[^\n]*)', text)
    for i, p in enumerate(parts):
        if p.startswith('"') or p.startswith('//'):
            continue
        parts[i] = pat.sub(lambda m: mapping[m.group(1)], p)
    return ''.join(parts)

def main():
    out_path = sys.argv[1]
    args = sys.argv[2:]
    main_path = None
    if '--main' in args:
        i = args.index('--main'); main_path = args[i + 1]; args = args[:i]
    # closure
    order, seen = [], set()
    def visit(p):
        if p in seen: return
        seen.add(p)
        text = open(p).read()
        for imp in imports_of(p, text):
            visit(imp)
        order.append(p)
    for c in args:
        visit(crate_entry(c))
    texts = {p: open(p).read() for p in order}
    defs = {p: defined_symbols(texts[p]) for p in order}
    def prefix(p):
        return os.path.splitext(os.path.basename(p))[0] + '__'
    chunks = []
    # symbol -> defining files (precomputed once; was O(n^2) per file)
    def_count = {}
    unique_owner = {}
    definers = {}
    for q in order:
        for s in defs[q]:
            def_count[s] = def_count.get(s, 0) + 1
            unique_owner[s] = q
            definers.setdefault(s, []).append(q)
    # transitive import closure per file (for multi-definer resolution)
    reach = {}
    def compute_reach(p):
        if p in reach: return reach[p]
        reach[p] = set()  # cycle guard
        acc = set()
        for imp in imports_of(p, texts[p]):
            if imp in defs:
                acc.add(imp)
                acc |= compute_reach(imp)
        reach[p] = acc
        return acc
    for p in order:
        compute_reach(p)
    for p in order:
        text = re.sub(r'@import\s+"(?!(?:sa_std)/)[^"]+"\s*;?\n?', '', texts[p])
        mapping = {}
        # own symbols
        for s in defs[p]:
            mapping[s] = prefix(p) + s
        # symbols from direct imports (not shadowed by own)
        for imp in imports_of(p, texts[p]):
            for s in defs.get(imp, ()):
                mapping.setdefault(s, prefix(imp) + s)
        # transitive: symbols defined exactly once in the closure
        for s, q in unique_owner.items():
            if q != p and def_count[s] == 1:
                mapping.setdefault(s, prefix(q) + s)
        # multi-definer symbols: resolve to the definer reachable from
        # this file's transitive imports (crate-local semantics); if
        # several are reachable, leave bare and report.
        words = set(re.findall(r'[A-Za-z_]\w*', text))
        for s in words:
            if s in mapping or s not in definers: continue
            cands = [q for q in definers[s] if q == p or q in reach[p]]
            if len(cands) == 1:
                mapping[s] = prefix(cands[0]) + s
            elif len(cands) > 1:
                print(f'WARN ambiguous {s} in {os.path.relpath(p, ROOT)}: '
                      f'{[os.path.relpath(c, ROOT) for c in cands]}', file=sys.stderr)
        mapping = {s: n for s, n in mapping.items() if s in words}
        chunks.append('// ---- ' + os.path.relpath(p, ROOT) + ' ----\n' +
                      rename_outside_strings(text, mapping))
    # dedupe identical extern declarations across files (keep first):
    # several crates declare the same extern "C" fn / @extern contract.
    seen_extern = set()
    deduped = []
    for chunk in chunks:
        lines = []
        for line in chunk.split('\n'):
            s = line.strip()
            m = re.match(r'extern\s+(?:"C"\s+)?fn ([A-Za-z_]\w*)', s) or re.match(r'@extern ([A-Za-z_]\w*)', s)
            if m:
                if m.group(1) in seen_extern:
                    continue
                seen_extern.add(m.group(1))
            lines.append(line)
        deduped.append('\n'.join(lines))
    chunks = deduped
    # drop `extern "C" fn NAME` lines whose NAME is already declared via
    # @extern in an imported sa_std .sai (frontend rejects the pair as a
    # redeclaration even though each crate compiles alone).
    sa_std_root = os.environ.get('SA_STD_PATH', '')
    std_extern_names = set()
    if sa_std_root:
        imported = set()
        for chunk in chunks:
            for m in re.finditer(r'@import\s+"(sa_std/[^"]+)"', chunk):
                imported.add(m.group(1)[len('sa_std/'):])
        # transitive @imports inside .sai files
        queue = list(imported)
        seen_files = set()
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
                queue.append(os.path.normpath(os.path.join(os.path.dirname(rel), m.group(1))))
    if std_extern_names:
        kept = []
        for chunk in chunks:
            lines = []
            for line in chunk.split('\n'):
                m = re.match(r'\s*extern "C" fn ([A-Za-z_]\w*)', line)
                if m and m.group(1) in std_extern_names:
                    continue
                lines.append(line)
            kept.append('\n'.join(lines))
        chunks = kept
    if main_path:
        chunks.append(open(main_path).read())
    open(out_path, 'w').write('\n'.join(chunks))
    print(f'assembled {len(order)} files -> {out_path}')

if __name__ == '__main__':
    main()
