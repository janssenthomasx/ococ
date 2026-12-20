#!/usr/bin/env bash
# snapshot whole-mode differential. The oracle compiles
# the real lib/snapshot.ml verbatim (oracle_src/, plus the
# Tool_edit status/file_diff type extract) and runs it
# over a real temp filesystem at /tmp/snap_oracle with a
# fake `git` first on PATH (fake_git.ml) implementing
# scripted rules keyed by cwd|env|argv|stdin with
# filesystem side effects; the SLA harness mirrors it case
# for case with the same facts/rules on SnWorld and is
# compiled natively (dump-sa -> bear build-asm whole ->
# as/ld -> run). Each case compares the result, the git
# call log, the filesystem tree and the module counter.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/snapshot"
SIBLING="$(dirname "$REPO_ROOT")"
EVIDENCE="${EVIDENCE:-$SIBLING/ae4-evidence-snapshot}"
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
for f in tool_edit snapshot; do
  cp "$CRATE/tests/oracle_src/$f.ml" "$WORK/"
done
cp "$CRATE/tests/oracle_snapshot.ml" "$CRATE/tests/fake_git.ml" "$WORK/"
mkdir -p "$WORK/bin"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/bin/git" \
  unix.cma threads.cma "$WORK/fake_git.ml" \
  > "$EVIDENCE/snapshot_fake_git_build.log" 2>&1 \
  || { echo "FAKE GIT BUILD FAILED"; tail -20 "$EVIDENCE/snapshot_fake_git_build.log"; exit 1; }
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma threads.cma \
  "$WORK/tool_edit.ml" "$WORK/snapshot.ml" \
  "$WORK/oracle_snapshot.ml" \
  > "$EVIDENCE/snapshot_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/snapshot_oracle_build.log"; exit 1; }
rm -rf /tmp/snap_oracle /tmp/snap_oracle_scenario /tmp/snap_oracle_gitlog
timeout 120 "$OCAMLRUN" "$WORK/oracle" "$WORK/bin" \
  > "$EVIDENCE/snapshot_ocaml.txt" \
  2> "$EVIDENCE/snapshot_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/snapshot_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/snapshot_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/snapshot_harness.sla" \
  > "$WORK/unit.sa" 2> "$EVIDENCE/snapshot_dump.err" \
  || { echo "DUMP FAILED"; tail -20 "$EVIDENCE/snapshot_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" \
  2> "$EVIDENCE/snapshot_build.err" \
  || { echo "BUILD FAILED"; grep -v warning "$EVIDENCE/snapshot_build.err" | tail -8; exit 1; }
sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 2100000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" \
  > "$EVIDENCE/snapshot_sla.txt" 2> "$EVIDENCE/snapshot_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/snapshot_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/snapshot_sla.txt")"

if diff -u "$EVIDENCE/snapshot_ocaml.txt" "$EVIDENCE/snapshot_sla.txt" \
    > "$EVIDENCE/snapshot_diff.txt"; then
  echo "PASS snapshot whole-mode differential: $(wc -l < "$EVIDENCE/snapshot_ocaml.txt") lines, 0 diff" \
    | tee "$EVIDENCE/snapshot_verdict.txt"
else
  echo "FAIL snapshot whole-mode differential" \
    | tee "$EVIDENCE/snapshot_verdict.txt"
  head -80 "$EVIDENCE/snapshot_diff.txt"
  exit 1
fi
step "done"
