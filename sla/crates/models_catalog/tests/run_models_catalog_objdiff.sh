#!/usr/bin/env bash
# models_catalog differential: OCaml oracle (home ocamlc over the lib closure)
# vs SLA harness on the whole native route (dump-sa -> SA build-asm -> as/ld).
# 0 diff = PASS.
set -u

ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ad3-evidence/models_catalog}"
WORK="$EVIDENCE/work"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
export SA_MAX_SOURCE_BYTES=200000000

HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="$HOME_TC/bin/ocamlc.opt"
OCAMLRUN="$HOME_TC/bin/ocamlrun"
export OCAMLLIB="$HOME_TC/lib/ocaml"
export CAML_LD_LIBRARY_PATH="$OCAMLLIB/stublibs:$OCAMLLIB"

rm -rf "$WORK"
mkdir -p "$WORK/oracle"

fail() { echo "FAIL: $1"; exit 1; }

# ---- oracle side ----
for m in json model_ref provider_env provider_packages aisdk_native variant config models_catalog; do
  cp "$ROOT/lib/$m.ml" "$WORK/oracle/$m.ml" || fail "copy $m.ml"
done
# service.ml is heavy (Http_server etc.); models_catalog only needs sha1_hex.
# Use the free_models stub (verbatim sha1_hex from service.ml) as service.ml.
cp "$ROOT/sla/crates/free_models/tests/service_stub.ml" "$WORK/oracle/service.ml" || fail "copy service stub"
cp "$ROOT/sla/crates/models_catalog/tests/models_catalog_oracle.ml" "$WORK/oracle/" || fail "copy oracle"

timeout 120 "$OCAMLC" -thread -I "$WORK/oracle" -o "$WORK/oracle/oracle" \
  unix.cma threads.cma \
  "$WORK/oracle/json.ml" "$WORK/oracle/model_ref.ml" "$WORK/oracle/provider_env.ml" \
  "$WORK/oracle/provider_packages.ml" "$WORK/oracle/aisdk_native.ml" "$WORK/oracle/variant.ml" \
  "$WORK/oracle/config.ml" "$WORK/oracle/service.ml" "$WORK/oracle/models_catalog.ml" \
  "$WORK/oracle/models_catalog_oracle.ml" > "$EVIDENCE/oracle_build.log" 2>&1 \
  || fail "oracle build (see $EVIDENCE/oracle_build.log)"

timeout 120 "$OCAMLRUN" "$WORK/oracle/oracle" > "$EVIDENCE/oracle.txt" 2> "$EVIDENCE/oracle_err.log" \
  || fail "oracle run (see $EVIDENCE/oracle_err.log)"

# ---- SLA side (whole native route) ----
timeout 120 "$TEST_SLA" --dump-sa "$ROOT/sla/crates/models_catalog/tests/models_catalog_harness.sla" \
  > "$WORK/unit.sa" 2> "$EVIDENCE/dump.err" \
  || fail "dump-sa (see $EVIDENCE/dump.err)"

timeout 300 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" > "$EVIDENCE/build_asm.log" 2>&1 \
  || fail "build-asm (see $EVIDENCE/build_asm.log)"

# Heap 1.5e9 (not 2e9): with a 2e9 heap the .bss symbols after sa_heap sit
# more than 2GiB from .text and PC32 relocations truncate at link time.
sed -i 's/SA_HEAP_BYTES, [0-9]*/SA_HEAP_BYTES, 1500000000/' "$WORK/unit.s"

# unit.s is ~140MB; a single `as` run OOMs on this machine. Split the .text
# body at top-level label boundaries into parts, export the labels, rename
# the runtime .Lsa_* labels to global saL_* (they are referenced from every
# part), assemble each part, then link the parts in order.
python3 - "$WORK" <<'PYEOF' || fail "split asm"
import re, sys
work = sys.argv[1]
src = open(f'{work}/unit.s').read().splitlines()
header = src[:4]
label_re = re.compile(r'^([A-Za-z_][A-Za-z0-9_.]*):')
end_idx = next(i for i, l in enumerate(src) if l.startswith('sa_text_end:'))
body = src[4:end_idx]
tail = src[end_idx:]
chunks = []; cur = []; cur_labels = []
for l in body:
    m = label_re.match(l)
    if m and len(cur) > 800000:
        chunks.append((cur, cur_labels)); cur = []; cur_labels = []
    if m: cur_labels.append(m.group(1))
    cur.append(l)
chunks.append((cur, cur_labels))
for i, (lines, labels) in enumerate(chunks):
    text = '\n'.join(lines).replace('.Lsa_', 'saL_')
    with open(f'{work}/part{i}.s', 'w') as f:
        f.write('\n'.join(header) + '\n')
        for lab in labels:
            f.write(f'    .globl {lab}\n')
        if i == 0:
            rt = sorted(set(re.findall(r'^(saL_[A-Za-z0-9_.]*):', text, re.M)))
            for lab in rt:
                f.write(f'    .globl {lab}\n')
        f.write(text + '\n')
        if i == len(chunks) - 1:
            tail_text = '\n'.join(tail).replace('.Lsa_', 'saL_')
            tail_labels = [label_re.match(l).group(1) for l in tail if label_re.match(l)]
            for lab in tail_labels:
                f.write(f'    .globl {lab}\n')
            f.write(tail_text + '\n')
print(len(chunks))
PYEOF

parts=""
i=0
while [ -f "$WORK/part$i.s" ]; do
  timeout 120 as "$WORK/part$i.s" -o "$WORK/part$i.o" > "$EVIDENCE/as_part$i.log" 2>&1 \
    || fail "as part$i (see $EVIDENCE/as_part$i.log)"
  parts="$parts $WORK/part$i.o"
  i=$((i + 1))
done

timeout 120 ld $parts -o "$WORK/unit.bin" > "$EVIDENCE/ld.log" 2>&1 \
  || fail "ld (see $EVIDENCE/ld.log)"

( ulimit -s unlimited; timeout 120 "$WORK/unit.bin" ) > "$EVIDENCE/sla.txt" 2> "$EVIDENCE/sla_err.log"
sla_rc=$?
if [ "$sla_rc" -ne 0 ]; then
  echo "SLA run rc=$sla_rc (see $EVIDENCE/sla_err.log); comparing partial output"
fi

oracle_lines="$(wc -l < "$EVIDENCE/oracle.txt")"
if diff -u "$EVIDENCE/oracle.txt" "$EVIDENCE/sla.txt" > "$EVIDENCE/diff.txt"; then
  echo "PASS models_catalog: $oracle_lines lines, 0 diff"
  exit 0
else
  echo "FAIL models_catalog: diff follows (full diff in $EVIDENCE/diff.txt)"
  head -n 200 "$EVIDENCE/diff.txt"
  exit 1
fi
