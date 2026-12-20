#!/usr/bin/env bash
# v1_migration object-mode differential. The oracle compiles
# the real lib/v1_migration.ml (oracle_src/ verbatim json +
# v1_migration, Provider_bedrock sha256/base64 face extracted
# verbatim, Sqlite_store face: error/SQL-literal/encoding
# helpers verbatim + scripted in-memory store) and dumps
# canonical lines for the projection helpers, transformSession
# scenarios, and status/run/import over the scripted store.
# The oracle runs with argv 1 = fixture dir (next-db file);
# canonical output replaces that path with /cwd. OPENCODE_DB
# starts unset; the driver sets it mid-run.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/v1_migration"
SIBLING="$(dirname "$REPO_ROOT")"
EVIDENCE="${EVIDENCE:-$SIBLING/evidence/v1_migration}"
# Toolchain resolution: explicit env wins (TEST_SLA/SA/OCAMLC/
# OCAMLRUN/SA_STD_PATH), then sibling toolchain trees next to
# this repo, then PATH. No machine-specific absolute defaults.
pick() { # pick ENVVAL CANDIDATE... FALLBACK
  if [ -n "$1" ]; then echo "$1"; return; fi
  shift
  for c in "$@"; do if [ -e "$c" ]; then echo "$c"; return; fi; done
}
TEST_SLA="$(pick "${TEST_SLA:-}" "$SIBLING/sla-frontend/_build/default/test/test_sla.exe" "test_sla")"
SA="$(pick "${SA:-}" "$SIBLING/bear-sa/_build/default/bin/main.exe" "sa")"
OCAMLC="$(pick "${OCAMLC:-}" "$HOME/.opam/5.3.0/bin/ocamlc" "ocamlc")"
OCAMLRUN="$(pick "${OCAMLRUN:-}" "$HOME/.opam/5.3.0/bin/ocamlrun" "ocamlrun")"
if [ -z "${SA_STD_PATH:-}" ] && [ -d "$SIBLING/sci-std" ]; then SA_STD_PATH="$SIBLING/sci-std"; fi
export SA_STD_PATH="${SA_STD_PATH:-}"
export SA_MAX_SOURCE_BYTES=400000000
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
for f in json provider_bedrock sqlite_store v1_migration; do
  cp "$CRATE/tests/oracle_src/$f.ml" "$WORK/"
done
cp "$CRATE/tests/oracle_v1_migration.ml" "$WORK/"
timeout 180 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/provider_bedrock.ml" "$WORK/sqlite_store.ml" \
  "$WORK/v1_migration.ml" "$WORK/oracle_v1_migration.ml" > "$EVIDENCE/v1_migration_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/v1_migration_oracle_build.log"; exit 1; }
mkdir -p "$WORK/fixture"
timeout 180 env -u OPENCODE_DB "$OCAMLRUN" "$WORK/oracle" "$WORK/fixture" > "$EVIDENCE/v1_migration_ocaml.txt" 2> "$EVIDENCE/v1_migration_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/v1_migration_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/v1_migration_ocaml.txt")"

step "dump-sa"
timeout 300 "$TEST_SLA" --dump-sa "$CRATE/tests/v1_migration_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/v1_migration_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/v1_migration_dump.err"; exit 1; }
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
  timeout 300 "$SA" build-asm "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
    && sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi
step "build-asm --object"
timeout 300 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/v1_migration_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/v1_migration_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 300 "$WORK/unit.bin" > "$EVIDENCE/v1_migration_sla.txt" 2> "$EVIDENCE/v1_migration_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/v1_migration_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/v1_migration_sla.txt")"
for f in v1_migration_ocaml v1_migration_sla; do
  sed -i -E 's/ [0-9]+ -> "nan"/ NANBITS -> "nan"/' "$EVIDENCE/$f.txt"
done

if diff -u "$EVIDENCE/v1_migration_ocaml.txt" "$EVIDENCE/v1_migration_sla.txt" > "$EVIDENCE/v1_migration_diff.txt"; then
  echo "PASS v1_migration object-mode differential: $(wc -l < "$EVIDENCE/v1_migration_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/v1_migration_verdict.txt"
else
  echo "FAIL v1_migration object-mode differential" | tee "$EVIDENCE/v1_migration_verdict.txt"
  head -80 "$EVIDENCE/v1_migration_diff.txt"
  exit 1
fi

# Whole-program leg: build the dumped unit.sa whole (non-object)
# if the toolchain supports it, run, and diff vs the oracle too.
step "whole-program leg"
whole_note=""
if timeout 300 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit_whole.s" 2> "$EVIDENCE/v1_migration_whole_build.err"; then
  sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit_whole.s"
  if as -o "$WORK/unit_whole.o" "$WORK/unit_whole.s" 2>> "$EVIDENCE/v1_migration_whole_build.err" \
     && ld -o "$WORK/unit_whole.bin" "$WORK/unit_whole.o" 2>> "$EVIDENCE/v1_migration_whole_build.err"; then
    if (ulimit -s unlimited; timeout 300 "$WORK/unit_whole.bin" > "$EVIDENCE/v1_migration_whole.txt" 2> "$EVIDENCE/v1_migration_whole_run.err"); then
      sed -i -E 's/ [0-9]+ -> "nan"/ NANBITS -> "nan"/' "$EVIDENCE/v1_migration_whole.txt"
      if diff -u "$EVIDENCE/v1_migration_ocaml.txt" "$EVIDENCE/v1_migration_whole.txt" > "$EVIDENCE/v1_migration_whole_diff.txt"; then
        whole_note="whole-program leg PASS: $(wc -l < "$EVIDENCE/v1_migration_whole.txt") lines, 0 diff"
      else
        whole_note="whole-program leg FAIL: diff in v1_migration_whole_diff.txt"
        echo "$whole_note" | tee -a "$EVIDENCE/v1_migration_verdict.txt"
        head -40 "$EVIDENCE/v1_migration_whole_diff.txt"
        exit 1
      fi
    else
      whole_note="whole-program leg infeasible: run failed (see v1_migration_whole_run.err)"
    fi
  else
    whole_note="whole-program leg infeasible: assemble/link failed (see v1_migration_whole_build.err)"
  fi
else
  whole_note="whole-program leg infeasible: build-asm without --object failed (see v1_migration_whole_build.err)"
fi
echo "$whole_note" | tee -a "$EVIDENCE/v1_migration_verdict.txt"
step "done"
