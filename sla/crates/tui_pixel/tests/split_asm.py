#!/usr/bin/env python3
"""Split a whole-program SA assembly file into parts that `as` can
assemble within memory limits, then the caller assembles each part
and links them together.

Layout of build-asm output: runtime prelude (with .Lsa_*/.Lnd_*
local labels), then sa_f_* user functions (function-local labels
are .L<fnname>_*, intra-function only), then a trailer with
sa_const_* definitions and .bss globals. Only three prelude-local
labels are referenced from user functions (.Lsa_heap_alloc,
.Lsa_heap_free_root, .Lsa_oom_die); they are renamed to globals.
Every label definition gets a .globl so cross-part references
resolve at link time.
"""
import os
import re
import sys

src = sys.argv[1]
outdir = sys.argv[2]
os.makedirs(outdir, exist_ok=True)
lines = open(src, encoding='utf-8', errors='replace').read().split('\n')
fn_starts = [i for i, l in enumerate(lines) if re.match(r'^sa_f_[A-Za-z_0-9]+:', l)]
first_fn = fn_starts[0]
last_fn = fn_starts[-1]
trailer = None
for i in range(last_fn, len(lines)):
    l = lines[i]
    if l.startswith('sa_const_') or re.match(r'^\s*\.(section|bss|data|rodata)\b', l):
        trailer = i
        break
assert trailer is not None, 'trailer not found'
renames = {
    '.Lsa_heap_alloc': 'sa_rt_heap_alloc',
    '.Lsa_heap_free_root': 'sa_rt_heap_free_root',
    '.Lsa_oom_die': 'sa_rt_oom_die',
}


def fix(text):
    for a, b in renames.items():
        text = text.replace(a, b)
    return text


def add_globls(text):
    labels = []
    for line in text.split('\n'):
        m = re.match(r'^([A-Za-z_][A-Za-z_0-9]*):', line)
        if m:
            labels.append(m.group(1))
    globls = ''.join('.globl %s\n' % l for l in labels)
    idx = text.find('.intel_syntax')
    if idx >= 0:
        eol = text.find('\n', idx)
        return text[:eol + 1] + globls + text[eol + 1:]
    return globls + text


prelude = fix('\n'.join(lines[:first_fn]))
trailer_text = fix('\n'.join(lines[trailer:]))
part0 = add_globls(prelude + '\n' + trailer_text)
open(os.path.join(outdir, 'part0.s'), 'w', encoding='utf-8').write(part0)

bounds = fn_starts + [trailer]
chunks = []
cur = []
cur_lines = 0
for k in range(len(fn_starts)):
    flen = bounds[k + 1] - bounds[k]
    if cur and cur_lines + flen > 700000:
        chunks.append(cur)
        cur = []
        cur_lines = 0
    cur.append(k)
    cur_lines += flen
if cur:
    chunks.append(cur)
header = '    .intel_syntax noprefix\n    .text\n'
for ci, chunk in enumerate(chunks):
    text = header + fix('\n'.join(lines[bounds[chunk[0]]:bounds[chunk[-1] + 1]])) + '\n'
    text = add_globls(text)
    open(os.path.join(outdir, 'part%d.s' % (ci + 1)), 'w', encoding='utf-8').write(text)
print(len(chunks) + 1)
