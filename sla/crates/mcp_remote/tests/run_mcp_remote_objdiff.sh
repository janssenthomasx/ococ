#!/usr/bin/env bash
# mcp_remote whole-mode differential: OCaml oracle (real
# lib/mcp_remote.ml closure: json, message, stream,
# fuzzy_accents, credential, auth_models, auth_login,
# jsonc_edit, model_ref, config, sqrequest, http_engine,
# mcp; stubs debug_log, provider_bedrock (sha256 extract),
# fuzzy (locale_compare extract); fake curl host face) vs
# SLA port compiled natively (dump-sa -> build-asm whole ->
# as/ld -> native run). Every step capped at 120s. Exit 0
# iff canonical outputs are identical.
# Env: OCAMLC, TEST_SLA, SA, EVIDENCE.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/mcp_remote"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ad3-evidence/mcp_remote}"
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
mkdir -p "$WORK/run"
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
ORACLE_ML="json message stream fuzzy_accents credential auth_models auth_login jsonc_edit model_ref config sqrequest http_engine mcp mcp_remote"
for f in $ORACLE_ML; do cp "$REPO_ROOT/lib/$f.ml" "$WORK/"; done
cp "$CRATE/tests/stubs/debug_log.ml" "$CRATE/tests/stubs/provider_bedrock.ml" "$CRATE/tests/stubs/fuzzy.ml" "$WORK/"
cp "$CRATE/tests/fake_curl_proto.ml" "$CRATE/tests/fake_curl.ml" "$CRATE/tests/mcp_remote_oracle.ml" "$WORK/"
ORACLE_FILES=""
for f in json message stream fuzzy_accents fuzzy credential auth_models auth_login jsonc_edit model_ref config debug_log sqrequest http_engine provider_bedrock mcp mcp_remote fake_curl_proto; do
  ORACLE_FILES="$ORACLE_FILES $WORK/$f.ml"
done
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/curl" unix.cma threads.cma \
  "$WORK/fake_curl_proto.ml" "$WORK/fake_curl.ml" \
  > "$EVIDENCE/curl_build.log" 2>&1 \
  || { echo "FAKE CURL BUILD FAILED"; tail -20 "$EVIDENCE/curl_build.log"; exit 1; }
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  $ORACLE_FILES "$WORK/mcp_remote_oracle.ml" \
  > "$EVIDENCE/oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/oracle_build.log"; exit 1; }
step "run oracle"
timeout 120 env \
  FAKE_CURL_LOG="$WORK/run/log.txt" \
  FAKE_CURL_RULES="$WORK/run/rules.bin" \
  FAKE_CURL_STATE="$WORK/run/state.bin" \
  OPENCODE_TRANSPORT=curl \
  PATH="$WORK:$PATH" \
  bash -c 'cd "$1" && "$2" "$1/oracle"' _ "$WORK" "$OCAMLRUN" > "$EVIDENCE/oracle.txt" 2> "$EVIDENCE/oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/oracle.txt")"

# The SA bump arena is capped near 2G by imm32 encoding of
# SA_HEAP_BYTES, and the whole differential's allocation
# churn exceeds one arena, so the harness runs as two
# variants (pure sections, then transport sections) whose
# outputs concatenate to the canonical stream.
for variant in pure transport; do
  step "dump-sa $variant"
  if [ "$variant" = pure ]; then drop=RUNNER-TRANSPORT; else drop=RUNNER-PURE; fi
  sed -e "/$drop/d" \
      -e "s|@import \"../src/mcp_remote.sla\"|@import \"$CRATE/src/mcp_remote.sla\"|" \
      "$CRATE/tests/mcp_remote_harness.sla" > "$WORK/harness_$variant.sla"
  timeout 120 "$TEST_SLA" --dump-sa "$WORK/harness_$variant.sla" > "$WORK/$variant.sa" 2> "$EVIDENCE/dump_$variant.err" \
    || { echo "DUMP FAILED $variant"; tail -20 "$EVIDENCE/dump_$variant.err"; exit 1; }
  step "build-asm whole $variant"
  timeout 120 "$SA" build-asm "$WORK/$variant.sa" -o "$WORK/$variant.s" 2> "$EVIDENCE/build_$variant.err" \
    || { echo "BUILD FAILED $variant"; tail -20 "$EVIDENCE/build_$variant.err"; exit 1; }
  sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/$variant.s"
  as -o "$WORK/$variant.o" "$WORK/$variant.s" && ld -o "$WORK/$variant.bin" "$WORK/$variant.o" \
    || { echo "LINK FAILED $variant"; exit 1; }
  step "native run $variant"
  (ulimit -s unlimited; timeout 120 "$WORK/$variant.bin" > "$WORK/sla_$variant.txt" 2> "$EVIDENCE/run_$variant.err") \
    || { echo "RUN FAILED $variant"; tail -5 "$EVIDENCE/run_$variant.err"; exit 1; }
done
cat "$WORK/sla_pure.txt" "$WORK/sla_transport.txt" > "$EVIDENCE/sla.txt"
step "sla lines: $(wc -l < "$EVIDENCE/sla.txt")"

if diff -u "$EVIDENCE/oracle.txt" "$EVIDENCE/sla.txt" > "$EVIDENCE/diff.txt"; then
  echo "PASS mcp_remote whole-mode differential: $(wc -l < "$EVIDENCE/oracle.txt") lines, 0 diff" | tee "$EVIDENCE/verdict.txt"
else
  echo "FAIL mcp_remote whole-mode differential" | tee "$EVIDENCE/verdict.txt"; head -80 "$EVIDENCE/diff.txt"; exit 1
fi
step "done"
