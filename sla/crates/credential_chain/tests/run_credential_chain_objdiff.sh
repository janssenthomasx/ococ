#!/usr/bin/env bash
# credential_chain whole+object differential. The oracle
# compiles the real lib/credential_chain.ml with
# lib/json.ml verbatim, verbatim extracts of the
# Provider_bedrock signing face and Http_server.write_all,
# and a scripted Http_engine stub from oracle_src/, and
# dumps AWS-chain / Google-ADC / http-parse results
# against a real temp HOME, real /bin/sh
# credential_process commands and a fake openssl; the SLA
# harness mirrors it case for case against the injected
# CcWorld and is compiled natively in both whole and
# object modes (dump-sa -> bear build-asm -> as/ld -> run).
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/credential_chain"
SIBLING="$(dirname "$REPO_ROOT")"
EVIDENCE="${EVIDENCE:-$SIBLING/ae4-evidence-credential_chain}"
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
for f in json provider_bedrock http_server http_engine credential_chain; do
  cp "$CRATE/tests/oracle_src/$f.ml" "$WORK/"
done
cp "$CRATE/tests/oracle_credential_chain.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/provider_bedrock.ml" \
  "$WORK/http_server.ml" "$WORK/http_engine.ml" \
  "$WORK/credential_chain.ml" "$WORK/oracle_credential_chain.ml" \
  > "$EVIDENCE/credential_chain_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/credential_chain_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/credential_chain_ocaml.txt" \
  2> "$EVIDENCE/credential_chain_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/credential_chain_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/credential_chain_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/credential_chain_harness.sla" \
  > "$WORK/unit.sa" 2> "$EVIDENCE/credential_chain_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/credential_chain_dump.err"; exit 1; }

# Object mode links a separately built runtime object
# (externs extracted from unit.sa, as in auth_login).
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
out = ["// generated: runtime externs + main real signature",
       f"@extern main() -> {sig}"] + externs
open(sys.argv[2], "w").write("\n".join(out) + "\n")
PYEOF
rkey=$(sha256sum "$WORK/runtime.sa" | cut -c1-16)
if [ ! -f "$EVIDENCE/runtime_${rkey}.o" ]; then
  step "build runtime $rkey"
  timeout 120 "$SA" build-asm "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" \
    2> "$EVIDENCE/runtime_${rkey}.err" \
    && sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 2100000000/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi

for mode in whole object; do
  if [ "$mode" = object ]; then OBJECT_FLAG="--object"; else OBJECT_FLAG=""; fi
  step "build-asm $mode"
  timeout 120 "$SA" build-asm "$WORK/unit.sa" $OBJECT_FLAG -o "$WORK/unit_$mode.s" \
    2> "$EVIDENCE/credential_chain_build_$mode.err" \
    || { echo "BUILD FAILED $mode"; grep -v warning "$EVIDENCE/credential_chain_build_$mode.err" | tail -8; exit 1; }
  sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 2100000000/' "$WORK/unit_$mode.s"
  if [ "$mode" = object ]; then
    as -o "$WORK/unit_$mode.o" "$WORK/unit_$mode.s" && ld -o "$WORK/unit_$mode.bin" "$WORK/unit_$mode.o" "$EVIDENCE/runtime_${rkey}.o" \
      || { echo "LINK FAILED $mode"; exit 1; }
  else
    as -o "$WORK/unit_$mode.o" "$WORK/unit_$mode.s" && ld -o "$WORK/unit_$mode.bin" "$WORK/unit_$mode.o" \
      || { echo "LINK FAILED $mode"; exit 1; }
  fi
  step "native run $mode"
  (ulimit -s unlimited; timeout 120 "$WORK/unit_$mode.bin" \
    > "$EVIDENCE/credential_chain_sla_$mode.txt" 2> "$EVIDENCE/credential_chain_run_$mode.err") \
    || { echo "RUN FAILED $mode"; tail -5 "$EVIDENCE/credential_chain_run_$mode.err"; exit 1; }
  step "sla $mode lines: $(wc -l < "$EVIDENCE/credential_chain_sla_$mode.txt")"
  if diff -u "$EVIDENCE/credential_chain_ocaml.txt" "$EVIDENCE/credential_chain_sla_$mode.txt" \
      > "$EVIDENCE/credential_chain_diff_$mode.txt"; then
    echo "PASS credential_chain $mode-mode differential: $(wc -l < "$EVIDENCE/credential_chain_ocaml.txt") lines, 0 diff" \
      | tee "$EVIDENCE/credential_chain_verdict_$mode.txt"
  else
    echo "FAIL credential_chain $mode-mode differential" \
      | tee "$EVIDENCE/credential_chain_verdict_$mode.txt"
    head -60 "$EVIDENCE/credential_chain_diff_$mode.txt"
    exit 1
  fi
done
step "done"
