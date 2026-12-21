#!/usr/bin/env python3
# Split a whole-mode SA unit.s into chunks at top-level label
# boundaries so GNU as can assemble each chunk within memory.
# Usage: split_asm.py unit.s outdir nchunks
import re, sys, os

src, outdir, nchunks = sys.argv[1], sys.argv[2], int(sys.argv[3])
os.makedirs(outdir, exist_ok=True)

label_re = re.compile(r'^([A-Za-z_][A-Za-z0-9_]*):')
llabel_re = re.compile(r'^\.L([A-Za-z0-9_]+):')
section_re = re.compile(r'^\s*\.(section|rodata|data|bss)\b')

# First pass: locate top-level labels in .text and the data tail.
text_labels = []   # (lineno, name)
data_start = None
with open(src) as f:
    for i, line in enumerate(f):
        if data_start is None and section_re.match(line):
            data_start = i
            break
        m = label_re.match(line)
        if m:
            text_labels.append((i, m.group(1)))
        m2 = llabel_re.match(line)
        if m2:
            text_labels.append((i, 'Lsla_' + m2.group(1)))

total_text = data_start if data_start is not None else i + 1
# chunk boundaries: every nchunks-th share of labels
per = max(1, len(text_labels) // nchunks)
bounds = [text_labels[k * per][0] for k in range(nchunks)]
bounds[0] = 0
bounds.append(total_text)

# data tail labels
data_labels = []
if data_start is not None:
    with open(src) as f:
        for i, line in enumerate(f):
            if i < data_start:
                continue
            m = label_re.match(line)
            if m:
                data_labels.append(m.group(1))

# Second pass: write chunks.
chunk_of_line = {}
for c in range(nchunks):
    for ln in range(bounds[c], bounds[c + 1]):
        chunk_of_line[ln] = c

outs = []
for c in range(nchunks):
    labels = [name for (ln, name) in text_labels if bounds[c] <= ln < bounds[c + 1]]
    path = os.path.join(outdir, f'chunk{c}.s')
    fh = open(path, 'w')
    fh.write('    .intel_syntax noprefix\n    .equ SA_HEAP_BYTES, 268435456\n    .text\n')
    for name in labels:
        fh.write(f'    .globl {name}\n')
    if c == 0:
        for name in data_labels:
            fh.write(f'    .globl {name}\n')
    outs.append(fh)

with open(src) as f:
    for i, line in enumerate(f):
        # .L labels are file-local in GNU as; rename to global
        # Lsla_ names so cross-chunk references link.
        line = line.replace('.L', 'Lsla_')
        if i < total_text:
            if i < 4:
                continue  # original header lines (comment/intel/equ/.text)
            outs[chunk_of_line[i]].write(line)
        else:
            outs[0].write(line)

for fh in outs:
    fh.close()
print(f'chunks={nchunks} labels={len(text_labels)} data_labels={len(data_labels)}')
