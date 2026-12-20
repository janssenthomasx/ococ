#!/usr/bin/env bash
# tool_hooks whole-mode differential. The oracle compiles
# the real lib/tool_hooks.ml with lib/json.ml verbatim and
# verbatim extracts of its dependency surfaces
# (instructions skill/uri/instructions_text/origin table,
# tool_task failure, tool_web Websearch types, credential
# value, connect console server) from oracle_src/, and
# dumps skill/wait/cancel/env-secret/redactor/websearch
# results against scripted mocks; the SLA harness mirrors
# it case for case and is compiled natively (dump-sa ->
# bear build-asm whole -> as/ld -> run).
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tool_hooks"
SIBLING="$(dirname "$REPO_ROOT")"
EVIDENCE="${EVIDENCE:-$SIBLING/ae3-evidence-tool_hooks}"
# Toolchain resolution: explicit env wins (TEST_SLA/SA/
# OCAMLC/OCAMLRUN/SA_STD_PATH), then sibling toolchain
# trees next to this repo, then PATH. No machine-specific
# absolute defaults beyond the sibling layout.
pick() { # pick ENVVAL CANDIDATE... FALLBACK
  if [ -n "$1" ]; then echo "$1"; return; fi
  shift
  for c in "$@"; do if [ -e "$c" ]; then echo "$c"; return; fi; done
}
TEST_SLA="$(pick "${TEST_SLA:-}" "$SIBLING/sla-frontend/_build/default/test/test_sla.exe" "test_sla")"
SA="$(pick "${SA:-}" "$SIBLING/bear-sa/_build/default/bin/main.exe" "sa")"
OCAMLC="$(pick "${OCAMLC:-}" "$SIBLING/toolchain142/usr/bin/ocamlc" "ocamlc")"
OCAMLRUN="$(pick "${OCAMLRUN:-}" "$SIBLING/toolchain142/usr/bin/ocamlrun" "ocamlrun")"
if [ -d "$SIBLING/toolchain142/usr/lib/ocaml" ]; then
  export OCAMLLIB="${OCAMLLIB:-$SIBLING/toolchain142/usr/lib/ocaml}"
  export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
fi
if [ -z "${SA_STD_PATH:-}" ] && [ -d "$SIBLING/sci-std" ]; then SA_STD_PATH="$SIBLING/sci-std"; fi
export SA_STD_PATH="${SA_STD_PATH:-}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
for f in json instructions tool_task tool_web credential connect tool_hooks; do
  cp "$CRATE/tests/oracle_src/$f.ml" "$WORK/"
done
cp "$CRATE/tests/oracle_tool_hooks.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/instructions.ml" "$WORK/tool_task.ml" \
  "$WORK/tool_web.ml" "$WORK/credential.ml" "$WORK/connect.ml" \
  "$WORK/tool_hooks.ml" "$WORK/oracle_tool_hooks.ml" \
  > "$EVIDENCE/tool_hooks_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/tool_hooks_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/tool_hooks_ocaml.txt" \
  2> "$EVIDENCE/tool_hooks_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/tool_hooks_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/tool_hooks_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/tool_hooks_harness.sla" \
  > "$WORK/unit.sa" 2> "$EVIDENCE/tool_hooks_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/tool_hooks_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" \
  2> "$EVIDENCE/tool_hooks_build.err" \
  || { echo "BUILD FAILED"; grep -v warning "$EVIDENCE/tool_hooks_build.err" | tail -8; exit 1; }
sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 2100000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" \
  > "$EVIDENCE/tool_hooks_sla.txt" 2> "$EVIDENCE/tool_hooks_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/tool_hooks_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/tool_hooks_sla.txt")"

if diff -u "$EVIDENCE/tool_hooks_ocaml.txt" "$EVIDENCE/tool_hooks_sla.txt" \
    > "$EVIDENCE/tool_hooks_diff.txt"; then
  echo "PASS tool_hooks whole-mode differential: $(wc -l < "$EVIDENCE/tool_hooks_ocaml.txt") lines, 0 diff" \
    | tee "$EVIDENCE/tool_hooks_verdict.txt"
else
  echo "FAIL tool_hooks whole-mode differential" \
    | tee "$EVIDENCE/tool_hooks_verdict.txt"
  head -60 "$EVIDENCE/tool_hooks_diff.txt"
  exit 1
fi
step "done"
