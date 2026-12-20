#!/usr/bin/env bash
# provider_openai whole-mode native differential.
# Oracle: real lib/provider_openai.ml + real json/message/
# provider_error/stream/ai_tool_stream/ai_freeform/mime +
# verbatim-slice stubs (oracle_src/ai_core.ml, oracle_src/turn.ml).
# SLA: dump-sa -> SA build-asm (whole) -> as/ld -> native run.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/provider_openai"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ae3-evidence/provider_openai}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
WORK="$EVIDENCE/work"
rm -rf "$WORK"
mkdir -p "$WORK"
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/message.ml" \
   "$REPO_ROOT/lib/provider_error.ml" "$REPO_ROOT/lib/stream.ml" \
   "$REPO_ROOT/lib/ai_tool_stream.ml" "$REPO_ROOT/lib/ai_freeform.ml" \
   "$REPO_ROOT/lib/mime.ml" "$REPO_ROOT/lib/provider_openai.ml" "$WORK/"
cp "$CRATE/tests/oracle_src/ai_core.ml" "$CRATE/tests/oracle_src/turn.ml" \
   "$CRATE/tests/provider_openai_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma str.cma threads.cma \
  "$WORK/json.ml" "$WORK/message.ml" "$WORK/mime.ml" "$WORK/ai_core.ml" \
  "$WORK/provider_error.ml" "$WORK/stream.ml" "$WORK/turn.ml" \
  "$WORK/ai_tool_stream.ml" "$WORK/ai_freeform.ml" \
  "$WORK/provider_openai.ml" "$WORK/provider_openai_oracle.ml" \
  > "$EVIDENCE/provider_openai_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/provider_openai_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/provider_openai_ocaml.txt" \
  2> "$EVIDENCE/provider_openai_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/provider_openai_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/provider_openai_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/provider_openai_harness.sla" \
  > "$WORK/harness.sa" 2> "$EVIDENCE/provider_openai_dump.err" \
  || { echo "DUMP FAILED"; tail -10 "$EVIDENCE/provider_openai_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/harness.sa" -o "$WORK/harness.s" \
  > "$EVIDENCE/provider_openai_build.err" 2>&1 \
  || { echo "BUILD FAILED"; tail -10 "$EVIDENCE/provider_openai_build.err"; exit 1; }
sed -i 's/SA_HEAP_BYTES, [0-9]*/SA_HEAP_BYTES, 2100000000/' "$WORK/harness.s"
# The whole-program .s is ~96MB; a single `as` invocation can be
# OOM-killed on memory-tight hosts. Split the build-asm output at
# sa_f_ function boundaries (runtime+rodata in part0, .Lsa_ runtime
# labels renamed global) and assemble the parts separately; the
# linked program is identical to the single-file assembly.
step "split asm"
timeout 120 python3 - "$WORK" <<'PYEOF' \
  || { echo "SPLIT FAILED"; exit 1; }
import re, sys
from pathlib import Path
work = Path(sys.argv[1])
lines = (work / "harness.s").read_text().split("\n")
first_fn = next(i for i, l in enumerate(lines) if re.match(r"^sa_f_\w+:$", l))
text_end = next(i for i, l in enumerate(lines) if l.startswith("sa_text_end:"))
runtime, fn_region, tail = lines[:first_fn], lines[first_fn:text_end], lines[text_end:]
bounds = [i for i, l in enumerate(fn_region) if re.match(r"^sa_f_\w+:$", l)]
chunks, start = [], 0
for k in range(1, 4):
    b = min(bounds, key=lambda x: abs(x - len(fn_region) * k // 4))
    chunks.append(fn_region[start:b]); start = b
chunks.append(fn_region[start:])
def rename(t): return t.replace(".Lsa_", "sa_rt_")
rt = rename("\n".join(runtime))
tail_txt = rename("\n".join(tail))
globl = set(re.findall(r"^(sa_\w+):", rt, re.M)) | set(re.findall(r"^(sa_rt_\w+):", rt, re.M))
globl |= set(re.findall(r"^(sa_\w+):", tail_txt, re.M))
(work / "part0.s").write_text(rt + "\n" + "\n".join("    .globl " + g for g in sorted(globl)) + "\n" + tail_txt)
for ci, ch in enumerate(chunks):
    txt = rename("\n".join(ch))
    fns = re.findall(r"^(sa_f_\w+):$", txt, re.M)
    preamble = "# split part\n    .intel_syntax noprefix\n    .equ SA_HEAP_BYTES, 2100000000\n    .text\n" + "\n".join("    .globl " + f for f in fns) + "\n"
    (work / ("part%d.s" % (ci + 1))).write_text(preamble + txt)
PYEOF
for p in 0 1 2 3 4; do
  timeout 120 as -o "$WORK/part$p.o" "$WORK/part$p.s" 2> "$EVIDENCE/provider_openai_as$p.log" \
    || { echo "ASSEMBLE part$p FAILED"; tail -10 "$EVIDENCE/provider_openai_as$p.log"; exit 1; }
done
timeout 120 ld -o "$WORK/harness" "$WORK/part0.o" "$WORK/part1.o" "$WORK/part2.o" "$WORK/part3.o" "$WORK/part4.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/harness" > "$EVIDENCE/provider_openai_sla.txt" \
  2> "$EVIDENCE/provider_openai_run.err") \
  || { echo "RUN FAILED"; tail -10 "$EVIDENCE/provider_openai_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/provider_openai_sla.txt")"

if diff -u "$EVIDENCE/provider_openai_ocaml.txt" "$EVIDENCE/provider_openai_sla.txt" \
     > "$EVIDENCE/provider_openai_diff.txt"; then
  echo "PASS provider_openai whole native differential: $(wc -l < "$EVIDENCE/provider_openai_ocaml.txt") lines, 0 diff" \
    | tee "$EVIDENCE/provider_openai_verdict.txt"
else
  echo "FAIL provider_openai whole native differential" | tee "$EVIDENCE/provider_openai_verdict.txt"
  head -80 "$EVIDENCE/provider_openai_diff.txt"
  exit 1
fi
step "done"
