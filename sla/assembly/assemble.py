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
    parts = re.split(r'("(?:[^"\\]|\\.)*"|//[^\n]*)', text)
    for i, p in enumerate(parts):
        if p.startswith('"') or p.startswith('//'):
            continue
        for sym, new in mapping.items():
            p = re.sub(r'\b' + re.escape(sym) + r'\b', new, p)
        parts[i] = p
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
        for q in order:
            if q == p: continue
            for s in defs[q]:
                if sum(s in defs[r] for r in order) == 1:
                    mapping.setdefault(s, prefix(q) + s)
        chunks.append('// ---- ' + os.path.relpath(p, ROOT) + ' ----\n' +
                      rename_outside_strings(text, mapping))
    if main_path:
        chunks.append(open(main_path).read())
    open(out_path, 'w').write('\n'.join(chunks))
    print(f'assembled {len(order)} files -> {out_path}')

if __name__ == '__main__':
    main()
