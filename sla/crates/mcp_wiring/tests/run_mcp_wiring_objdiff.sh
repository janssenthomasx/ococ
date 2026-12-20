#!/usr/bin/env bash
# mcp_wiring whole-mode differential. The oracle runs the
# real lib/mcp_wiring.ml (+ real lib/json.ml) against mirror
# stubs for Mcp / Mcp_remote / Mcp_resilience / Credential /
# Identity / Auth_login / Oauth_refresh / Kv / Sqlite_store /
# Shared_cache / Instructions / Tool_loop / Message /
# Provider_openai / Session_deep / Managed_policy /
# Permission / Ai_freeform / Config / Provider_bedrock whose
# surfaces carry the same scripted behavior the SLA side
# models as injected facts (G360-G369). Route: TEST_SLA
# --dump-sa -> SA build-asm whole -> as/ld -> native run.
# Every step capped at 120s.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/mcp_wiring"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-af2-evidence/mcp_wiring}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLOPT="${OCAMLOPT:-$HOME_TC/bin/ocamlopt.opt}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
WORK="$EVIDENCE/work"
rm -rf "$WORK"
mkdir -p "$WORK"
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/mcp_wiring.ml" "$WORK/"
cp "$CRATE/tests/mwlog.ml" "$WORK/mwlog.ml"
cp "$CRATE/tests/provider_bedrock_stub.ml" "$WORK/provider_bedrock.ml"
cp "$CRATE/tests/message_stub.ml" "$WORK/message.ml"
cp "$CRATE/tests/credential_stub.ml" "$WORK/credential.ml"
cp "$CRATE/tests/identity_stub.ml" "$WORK/identity.ml"
cp "$CRATE/tests/auth_login_stub.ml" "$WORK/auth_login.ml"
cp "$CRATE/tests/sqlite_store_stub.ml" "$WORK/sqlite_store.ml"
cp "$CRATE/tests/kv_stub.ml" "$WORK/kv.ml"
cp "$CRATE/tests/shared_cache_stub.ml" "$WORK/shared_cache.ml"
cp "$CRATE/tests/instructions_stub.ml" "$WORK/instructions.ml"
cp "$CRATE/tests/permission_stub.ml" "$WORK/permission.ml"
cp "$CRATE/tests/managed_policy_stub.ml" "$WORK/managed_policy.ml"
cp "$CRATE/tests/ai_freeform_stub.ml" "$WORK/ai_freeform.ml"
cp "$CRATE/tests/provider_openai_stub.ml" "$WORK/provider_openai.ml"
cp "$CRATE/tests/oauth_refresh_stub.ml" "$WORK/oauth_refresh.ml"
cp "$CRATE/tests/session_deep_stub.ml" "$WORK/session_deep.ml"
cp "$CRATE/tests/config_stub.ml" "$WORK/config.ml"
cp "$CRATE/tests/mcp_stub.ml" "$WORK/mcp.ml"
cp "$CRATE/tests/mcp_remote_stub.ml" "$WORK/mcp_remote.ml"
cp "$CRATE/tests/mcp_resilience_stub.ml" "$WORK/mcp_resilience.ml"
cp "$CRATE/tests/tool_loop_stub.ml" "$WORK/tool_loop.ml"
cp "$CRATE/tests/mcp_wiring_oracle.ml" "$WORK/"
timeout 120 "$OCAMLOPT" -thread -I "$WORK" -o "$WORK/oracle" unix.cmxa threads.cmxa \
  "$WORK/mwlog.ml" "$WORK/json.ml" "$WORK/provider_bedrock.ml" \
  "$WORK/message.ml" "$WORK/credential.ml" "$WORK/identity.ml" \
  "$WORK/auth_login.ml" "$WORK/sqlite_store.ml" "$WORK/kv.ml" \
  "$WORK/shared_cache.ml" "$WORK/instructions.ml" "$WORK/permission.ml" \
  "$WORK/managed_policy.ml" "$WORK/ai_freeform.ml" "$WORK/provider_openai.ml" \
  "$WORK/oauth_refresh.ml" "$WORK/session_deep.ml" "$WORK/config.ml" \
  "$WORK/mcp.ml" "$WORK/mcp_remote.ml" "$WORK/mcp_resilience.ml" \
  "$WORK/tool_loop.ml" "$WORK/mcp_wiring.ml" "$WORK/mcp_wiring_oracle.ml" \
  > "$EVIDENCE/mcp_wiring_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -40 "$EVIDENCE/mcp_wiring_oracle_build.log"; exit 1; }
(cd "$WORK" && timeout 120 "$WORK/oracle" > "$EVIDENCE/mcp_wiring_ocaml.txt" 2> "$EVIDENCE/mcp_wiring_oracle_err.log") \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/mcp_wiring_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/mcp_wiring_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/mcp_wiring_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/mcp_wiring_dump.err" \
  || { echo "DUMP FAILED"; tail -10 "$EVIDENCE/mcp_wiring_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/mcp_wiring_build.err" \
  || { echo "BUILD FAILED"; grep -m5 "error" "$EVIDENCE/mcp_wiring_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/mcp_wiring_sla.txt" 2> "$EVIDENCE/mcp_wiring_run.err") \
  || { echo "RUN FAILED"; tail -10 "$EVIDENCE/mcp_wiring_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/mcp_wiring_sla.txt")"

if diff -u "$EVIDENCE/mcp_wiring_ocaml.txt" "$EVIDENCE/mcp_wiring_sla.txt" > "$EVIDENCE/mcp_wiring_diff.txt"; then
  echo "PASS mcp_wiring whole-mode differential: $(wc -l < "$EVIDENCE/mcp_wiring_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/mcp_wiring_verdict.txt"
else
  echo "FAIL mcp_wiring whole-mode differential" | tee "$EVIDENCE/mcp_wiring_verdict.txt"
  head -80 "$EVIDENCE/mcp_wiring_diff.txt"
  exit 1
fi
step "done"
