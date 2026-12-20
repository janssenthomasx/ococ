#!/usr/bin/env bash
# ai_core whole-mode differential: OCaml oracle (real
# lib/ai_core.ml closure: json, message, mime, stream, turn,
# which_util, global_paths) vs SLA port compiled natively
# (dump-sa -> build-asm whole -> as/ld -> native run). Every
# step capped at 120s. Exit 0 iff canonical outputs are
# identical. RequestEncoding subprocess face: the oracle runs
# with PATH pointing at scripted fake gzip/zstd programs
# (deterministic prefix transforms); the SLA harness models
# the same script as AcCompressScript rows.
# Env: OCAMLC, TEST_SLA, SA, EVIDENCE.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/ai_core"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ad3-evidence/ai_core}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
export SA_MAX_SOURCE_BYTES=200000000
mkdir -p "$EVIDENCE"
WORK="$EVIDENCE/work"
rm -rf "$WORK"
mkdir -p "$WORK"
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "fake compressors"
mkdir -p "$WORK/fakebin" "$WORK/emptybin"
cat > "$WORK/fakebin/gzip" <<'EOF'
#!/bin/sh
case "$*" in
  "-cn") printf 'GZ:'; /bin/cat ;;
  "-1 -cn") printf 'GZ1:'; /bin/cat ;;
  "-dc")
    data=$(/bin/cat)
    case "$data" in
      GZ1:*) printf '%s' "${data#GZ1:}" ;;
      GZ:*) printf '%s' "${data#GZ:}" ;;
      *) exit 1 ;;
    esac ;;
  *) exit 1 ;;
esac
EOF
cat > "$WORK/fakebin/zstd" <<'EOF'
#!/bin/sh
case "$*" in
  "-q -c") printf 'ZS:'; /bin/cat ;;
  "-q -dc")
    data=$(/bin/cat)
    case "$data" in
      ZS:*) printf '%s' "${data#ZS:}" ;;
      *) exit 1 ;;
    esac ;;
  *) exit 1 ;;
esac
EOF
chmod +x "$WORK/fakebin/gzip" "$WORK/fakebin/zstd"
export AC_FAKEBIN="$WORK/fakebin"
export AC_EMPTYBIN="$WORK/emptybin"

step "build oracle"
ORACLE_ML="global_paths json message mime stream turn which_util ai_core"
for f in $ORACLE_ML; do cp "$REPO_ROOT/lib/$f.ml" "$WORK/"; done
cp "$CRATE/tests/ai_core_oracle.ml" "$WORK/"
ORACLE_FILES=""
for f in $ORACLE_ML; do ORACLE_FILES="$ORACLE_FILES $WORK/$f.ml"; done
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  $ORACLE_FILES "$WORK/ai_core_oracle.ml" \
  > "$EVIDENCE/oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/oracle_build.log"; exit 1; }
timeout 120 bash -c 'cd "$1" && "$2" "$1/oracle"' _ "$WORK" "$OCAMLRUN" > "$EVIDENCE/oracle.txt" 2> "$EVIDENCE/oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/oracle.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/ai_core_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/dump.err" \
  || { echo "DUMP FAILED"; tail -20 "$EVIDENCE/dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/build.err" \
  || { echo "BUILD FAILED"; tail -20 "$EVIDENCE/build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/sla.txt" 2> "$EVIDENCE/run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/sla.txt")"

if diff -u "$EVIDENCE/oracle.txt" "$EVIDENCE/sla.txt" > "$EVIDENCE/diff.txt"; then
  echo "PASS ai_core whole-mode differential: $(wc -l < "$EVIDENCE/oracle.txt") lines, 0 diff" | tee "$EVIDENCE/verdict.txt"
else
  echo "FAIL ai_core whole-mode differential" | tee "$EVIDENCE/verdict.txt"; head -80 "$EVIDENCE/diff.txt"; exit 1
fi
step "done"
