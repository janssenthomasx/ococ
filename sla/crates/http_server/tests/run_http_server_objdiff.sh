#!/usr/bin/env bash
# http_server whole-mode differential: OCaml oracle (real
# lib/http_server.ml + real json/protocol/server_auth/server9,
# scripted stubs) vs SLA port compiled natively (dump-sa -> bear
# build-asm whole -> as/ld -> run). Every step capped at 120s.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/http_server"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ae3-evidence/http_server}"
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
mkdir -p "$WORK/oracle"
t0=$(date +%s); step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

normalize() {
  sed -E \
    -e 's/err_[0-9a-f]{8}/err_REF/g' \
    -e 's/date: [A-Za-z]{3}, [0-9]{2} [A-Za-z]{3} [0-9]{4} [0-9]{2}:[0-9]{2}:[0-9]{2} GMT/date: DATE/g' \
    "$1" > "$1.norm"
}

# Deterministic stored-block gzip script (the SLA port computes the
# identical bytes locally; see GAPS G386).
cat > "$WORK/fake_gzip.py" <<'PY'
import sys, zlib
data = sys.stdin.buffer.read()
out = bytearray()
out += bytes([0x1f, 0x8b, 0x08, 0x00, 0, 0, 0, 0, 0x00, 0x03])
pos = 0
while True:
    block = data[pos:pos+65535]
    pos += len(block)
    final = 1 if pos >= len(data) else 0
    out.append(final)
    ln = len(block)
    out += bytes([ln & 0xff, (ln >> 8) & 0xff])
    nln = (~ln) & 0xffff
    out += bytes([nln & 0xff, (nln >> 8) & 0xff])
    out += block
    if final:
        break
crc = zlib.crc32(data) & 0xffffffff
out += crc.to_bytes(4, "little")
out += (len(data) & 0xffffffff).to_bytes(4, "little")
sys.stdout.buffer.write(bytes(out))
PY
cat > "$WORK/fake_gzip.sh" <<SH
#!/bin/sh
exec python3 "$WORK/fake_gzip.py"
SH
chmod +x "$WORK/fake_gzip.sh"
cat > "$WORK/fake_gzip_fail.sh" <<'SH'
#!/bin/sh
cat > /dev/null
exit 3
SH
chmod +x "$WORK/fake_gzip_fail.sh"

step "build oracle"
rm -rf "$WORK/oracle"; mkdir -p "$WORK/oracle"
for f in json protocol server_auth server9 http_server; do
  cp "$REPO_ROOT/lib/$f.ml" "$WORK/oracle/"
done
cp "$CRATE/tests/stubs/"*.ml "$WORK/oracle/"
cp "$CRATE/tests/http_server_oracle.ml" "$WORK/oracle/"
export HS_TMP="$WORK/hstmp"
export HS_FAKE_GZIP="$WORK/fake_gzip.sh"
export HS_FAKE_GZIP_FAIL="$WORK/fake_gzip_fail.sh"
rm -rf "$HS_TMP"; mkdir -p "$HS_TMP"
FILES="$WORK/oracle/provider_bedrock.ml $WORK/oracle/json.ml $WORK/oracle/protocol.ml $WORK/oracle/server_auth.ml $WORK/oracle/server9.ml $WORK/oracle/openapi.ml $WORK/oracle/web_bundle.ml $WORK/oracle/global_paths.ml $WORK/oracle/which_util.ml $WORK/oracle/http_server.ml"
timeout 120 "$OCAMLC" -I "$WORK/oracle" -o "$WORK/oracle/oracle" -thread unix.cma threads.cma $FILES "$WORK/oracle/http_server_oracle.ml" > "$EVIDENCE/oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle/oracle" > "$EVIDENCE/oracle.out" 2> "$EVIDENCE/oracle.err" \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/oracle.err"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/oracle.out")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/http_server_harness.sla" > "$WORK/harness.sa" 2> "$EVIDENCE/harness_dump.err" \
  || { echo "DUMP FAILED"; tail -10 "$EVIDENCE/harness_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/harness.sa" -o "$WORK/harness.s" 2> "$EVIDENCE/harness_build.err" \
  || { echo "BUILD FAILED"; tail -10 "$EVIDENCE/harness_build.err"; exit 1; }
sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 2100000000/' "$WORK/harness.s"
timeout 120 as -o "$WORK/harness.o" "$WORK/harness.s" && timeout 120 ld -o "$WORK/harness" "$WORK/harness.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/harness" > "$EVIDENCE/sla.out" 2> "$EVIDENCE/sla.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/sla.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/sla.out")"

normalize "$EVIDENCE/oracle.out"
normalize "$EVIDENCE/sla.out"
if diff -u "$EVIDENCE/oracle.out.norm" "$EVIDENCE/sla.out.norm" > "$EVIDENCE/diff.txt"; then
  echo "PASS http_server whole-mode differential: $(wc -l < "$EVIDENCE/oracle.out.norm") lines, 0 diff" | tee "$EVIDENCE/verdict.txt"
else
  echo "FAIL http_server whole-mode differential" | tee "$EVIDENCE/verdict.txt"
  head -80 "$EVIDENCE/diff.txt"
  exit 1
fi
step "done"
