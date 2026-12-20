#!/usr/bin/env bash
# server_events whole-mode differential: OCaml oracle (real
# lib/server_events.ml + real json/session_usage against
# scripted host stubs in oracle_src) vs the SLA port compiled
# natively (dump-sa -> build-asm whole -> as/ld -> run).
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/server_events"
EVIDENCE="${EVIDENCE:-$HOME/workspace/ae3-evidence-server_events}"
HOME_TC="${HOME_TC:-$HOME/workspace/toolchain142/usr}"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/sla-frontend/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/bear-sa/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
mkdir -p "$EVIDENCE"
WORK="$EVIDENCE/work"
rm -rf "$WORK"; mkdir -p "$WORK"
t0=$(date +%s); step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$CRATE/tests/oracle_src/"*.ml "$WORK/"
cp "$CRATE/tests/oracle_server_events.ml" "$WORK/"
(cd "$WORK" && timeout 120 "$OCAMLC" -thread -I . -o oracle unix.cma threads.cma \
  json.ml host_log.ml message.ml message_json.ml session_cmd.ml \
  session_usage.ml protocol.ml http_server.ml server_sse.ml \
  push_sender.ml sqlite_store.ml pty_socket.ml server_gap.ml \
  session.ml permission.ml session_deep.ml session_runner.ml \
  runner_multistep.ml compaction_exec.ml turn.ml session_store.ml \
  worktree.ml server_handlers.ml server_events.ml \
  oracle_server_events.ml) > "$EVIDENCE/server_events_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/server_events_oracle_build.log"; exit 1; }
(cd "$WORK" && timeout 120 "$OCAMLRUN" oracle > "$EVIDENCE/server_events_ocaml.txt" 2> "$EVIDENCE/server_events_oracle_err.log") \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/server_events_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/server_events_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/server_events_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/server_events_dump.err" \
  || { echo "DUMP FAILED"; tail -20 "$EVIDENCE/server_events_dump.err"; exit 1; }
step "build-asm whole"
timeout 180 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/server_events_build.err" \
  || { echo "BUILD FAILED"; grep -v "fn-size-guard: warning" "$EVIDENCE/server_events_build.err" | tail -20; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2100000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/server_events_sla.txt" 2> "$EVIDENCE/server_events_run.err") \
  || { echo "RUN FAILED"; tail -10 "$EVIDENCE/server_events_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/server_events_sla.txt")"

if diff -u "$EVIDENCE/server_events_ocaml.txt" "$EVIDENCE/server_events_sla.txt" > "$EVIDENCE/server_events_diff.txt"; then
  echo "PASS server_events whole-mode differential: $(wc -l < "$EVIDENCE/server_events_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/server_events_verdict.txt"
else
  echo "FAIL server_events whole-mode differential" | tee "$EVIDENCE/server_events_verdict.txt"
  head -80 "$EVIDENCE/server_events_diff.txt"
  exit 1
fi
step "done"
