#!/usr/bin/env bash
# worktree whole-mode differential. The oracle runs the
# real lib/worktree.ml (+ real lib/json.ml, mirror
# Sqlite_store stub) against real temp directories, a
# fake `git` first on PATH implementing scripted rules,
# real bash start commands and scripted strategy/settings
# closures. The SLA side ports worktree with the same
# host facts scripted on WtWorld (G270-G274).
# Route: TEST_SLA --dump-sa -> SA build-asm whole ->
# as/ld -> native run. Every step capped at 120s.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/worktree"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ac2-evidence/worktree}"
WORK="$EVIDENCE/work"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
rm -rf "$WORK"
mkdir -p "$WORK/bin"
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/worktree.ml" "$WORK/"
cp "$CRATE/tests/sqlite_store_stub.ml" "$WORK/sqlite_store.ml"
cp "$CRATE/tests/fake_git.ml" "$CRATE/tests/worktree_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/bin/git" unix.cma threads.cma \
  "$WORK/fake_git.ml" \
  > "$EVIDENCE/worktree_fake_git_build.log" 2>&1 \
  || { echo "FAKE GIT BUILD FAILED"; tail -20 "$EVIDENCE/worktree_fake_git_build.log"; exit 1; }
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/sqlite_store.ml" \
  "$WORK/worktree.ml" "$WORK/worktree_oracle.ml" \
  > "$EVIDENCE/worktree_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/worktree_oracle_build.log"; exit 1; }
rm -rf /tmp/wt_oracle_root
(timeout 120 "$OCAMLRUN" "$WORK/oracle" "$WORK/bin" > "$EVIDENCE/worktree_ocaml.txt" 2> "$EVIDENCE/worktree_oracle_err.log") \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/worktree_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/worktree_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/worktree_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/worktree_dump.err" \
  || { echo "DUMP FAILED"; tail -20 "$EVIDENCE/worktree_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/worktree_build.err" \
  || { echo "BUILD FAILED"; grep -m5 "error" "$EVIDENCE/worktree_build.err"; tail -10 "$EVIDENCE/worktree_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/worktree_sla.txt" 2> "$EVIDENCE/worktree_run.err") \
  || { echo "RUN FAILED"; tail -10 "$EVIDENCE/worktree_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/worktree_sla.txt")"

if diff -u "$EVIDENCE/worktree_ocaml.txt" "$EVIDENCE/worktree_sla.txt" > "$EVIDENCE/worktree_diff.txt"; then
  echo "PASS worktree whole-mode differential: $(wc -l < "$EVIDENCE/worktree_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/worktree_verdict.txt"
else
  echo "FAIL worktree whole-mode differential" | tee "$EVIDENCE/worktree_verdict.txt"
  head -100 "$EVIDENCE/worktree_diff.txt"
  exit 1
fi
step "done"
