#!/usr/bin/env bash
# tui_dialogs object-mode differential. The oracle drives the
# real lib/tui_dialogs.ml with real lib/tui_theme.ml,
# lib/tui_util.ml, lib/fuzzy.ml, lib/fuzzy_accents.ml; Tui and
# Tui_dialog are verbatim-extraction stubs of the closure
# tui_dialogs reaches (tui_stub.ml, tui_dialog_stub.ml).
# Host injection: config_dialog's stored callback is an
# association list keyed by setting_id, mirrored on the SLA
# side as Vec<TdStored> with the same entries.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tui_dialogs"
EVIDENCE="${EVIDENCE:-$HOME/workspace/v_extends/ococ-ad/tui_dialogs}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/ocaml-sci-merge/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/ocaml-sci-merge/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/sci_local}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/tui_theme.ml" "$REPO_ROOT/lib/tui_util.ml" \
   "$REPO_ROOT/lib/fuzzy.ml" "$REPO_ROOT/lib/fuzzy_accents.ml" \
   "$REPO_ROOT/lib/tui_dialogs.ml" "$WORK/"
cp "$CRATE/tests/tui_stub.ml" "$WORK/tui.ml"
cp "$CRATE/tests/tui_dialog_stub.ml" "$WORK/tui_dialog.ml"
cp "$CRATE/tests/tui_dialogs_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -I "$WORK" -o "$WORK/oracle" unix.cma \
  "$WORK/tui_theme.ml" "$WORK/tui_util.ml" "$WORK/fuzzy_accents.ml" \
  "$WORK/fuzzy.ml" "$WORK/tui.ml" "$WORK/tui_dialog.ml" \
  "$WORK/tui_dialogs.ml" "$WORK/tui_dialogs_oracle.ml" \
  > "$EVIDENCE/tui_dialogs_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/tui_dialogs_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/tui_dialogs_ocaml.txt" 2> "$EVIDENCE/tui_dialogs_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/tui_dialogs_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/tui_dialogs_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/tui_dialogs_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/tui_dialogs_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/tui_dialogs_dump.err"; exit 1; }
python3 - "$WORK/unit.sa" "$WORK/runtime.sa" <<'PYEOF'
import re, sys
src = open(sys.argv[1]).read()
externs, seen = [], set()
for line in src.splitlines():
    if line.startswith("@extern "):
        name = line.split("(")[0].split()[-1]
        if name not in seen: seen.add(name); externs.append(line)
m = re.search(r"@main\(\)\s*->\s*(\w+)", src)
sig = m.group(1) if m else "void"
out = ["// generated: runtime externs + main real signature (73097)",
       f"@extern main() -> {sig}"] + externs
open(sys.argv[2], "w").write("\n".join(out) + "\n")
PYEOF
rkey=$(sha256sum "$WORK/runtime.sa" | cut -c1-16)
if [ ! -f "$EVIDENCE/runtime_${rkey}.o" ]; then
  step "build runtime $rkey"
  timeout 120 "$SA" build-asm "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
    && sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi
# The dumped unit is ~177k SA lines; a single build-asm is
# superlinear in unit size and does not finish locally, so
# split functions into ~20k-line chunks (cross-chunk calls
# become @extern declarations) and build them in parallel.
step "split unit.sa into chunks"
python3 - "$WORK/unit.sa" "$WORK/chunks" 20000 <<'PYEOF'
import re, sys, os
src = open(sys.argv[1]).read().split("\n")
starts = [i for i, l in enumerate(src)
          if re.match(r"^@[a-z_][a-z0-9_]*\(", l) and not l.startswith("@extern")]
head = "\n".join(src[:starts[0]])
fns = []
for idx, st in enumerate(starts):
    e = starts[idx + 1] if idx + 1 < len(starts) else len(src)
    name = re.match(r"^@([a-z0-9_]+)\(", src[st]).group(1)
    sig = src[st].rstrip()
    assert sig.endswith(":"), sig
    fns.append((name, sig[:-1], "\n".join(src[st:e])))
groups, cur, cur_lines = [], [], 0
for fn in fns:
    n = fn[2].count("\n") + 1
    if cur and cur_lines + n > int(sys.argv[3]):
        groups.append(cur); cur, cur_lines = [], 0
    cur.append(fn); cur_lines += n
if cur: groups.append(cur)
os.makedirs(sys.argv[2], exist_ok=True)
for gi, g in enumerate(groups):
    mine = {f[0] for f in g}
    externs = [f"@extern {f[1][1:]}" for f in fns
               if f[0] not in mine and f[0] != "main"]
    body = "\n".join([head] + externs + [f[2] for f in g])
    open(f"{sys.argv[2]}/part{gi}.sa", "w").write(body)
print(f"{len(groups)} chunks")
PYEOF
step "build-asm --object chunks"
timeout 120 "$SA" build-asm "$WORK"/chunks/part*.sa --object --jobs 4 \
  --out-dir "$WORK/chunkout" 2> "$EVIDENCE/tui_dialogs_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/tui_dialogs_build.err"; exit 1; }
OBJS=""
for s in "$WORK"/chunkout/*.s; do
  o="${s%.s}.o"
  as -o "$o" "$s" || { echo "AS FAILED $s"; exit 1; }
  OBJS="$OBJS $o"
done
ld -o "$WORK/unit.bin" $OBJS "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/tui_dialogs_sla.txt" 2> "$EVIDENCE/tui_dialogs_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/tui_dialogs_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/tui_dialogs_sla.txt")"

if diff -u "$EVIDENCE/tui_dialogs_ocaml.txt" "$EVIDENCE/tui_dialogs_sla.txt" > "$EVIDENCE/tui_dialogs_diff.txt"; then
  echo "PASS tui_dialogs object-mode differential: $(wc -l < "$EVIDENCE/tui_dialogs_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/tui_dialogs_verdict.txt"
else
  echo "FAIL tui_dialogs object-mode differential" | tee "$EVIDENCE/tui_dialogs_verdict.txt"
  head -60 "$EVIDENCE/tui_dialogs_diff.txt"
  exit 1
fi
step "done"
