#!/usr/bin/env bash
# Native differential for the oauth_exec crate: SLA harness vs
# OCaml oracle, one process per scenario (bounds the SA heap and
# isolates module-level state such as the GitLab refresh cache).
# Route: dump-sa -> build-asm --object --emit-obj + runtime object
# (whole-program `as` OOMs on this crate's ~110MB assembly in the
# 6GB cell; see GAPS.md G410 note). Oracle runs under the home
# ocamlrun with a fake curl pinned via OPENCODE_TRANSPORT=curl.
set -u
REPO="${REPO:-$(cd "$(dirname "$0")/../../../.." && pwd)}"
CRATE="$REPO/sla/crates/oauth_exec"
EV="$HOME/workspace/goals/goal/hidden_files/ococ-port-ah2-evidence/oauth_exec"
WORK="$EV/work"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="$HOME_TC/bin/ocamlc.opt"; OCAMLRUN="$HOME_TC/bin/ocamlrun"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export SA_STD_PATH="$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local"
export TMPDIR="$WORK"
mkdir -p "$WORK/fix" "$WORK/fakebin"
t0=$(date +%s); step() { echo "[$(date +%T)] oauth_exec $1 (elapsed $(( $(date +%s) - t0 ))s)"; }
cd "$REPO"

# fake curl: logs argv (one per line, \x1e between invocations),
# drains stdin, prints the canned raw response, exits canned code.
cat > "$WORK/fakebin/curl" <<'CURL'
#!/bin/sh
printf '%s\n' "$@" >> "$OE_CURL_LOG.argv"
printf '\036' >> "$OE_CURL_LOG.argv"
cat > "$OE_CURL_LOG.stdin"
cat "$OE_CURL_LOG.raw"
exit "$(cat "$OE_CURL_LOG.exit")"
CURL
chmod +x "$WORK/fakebin/curl"

# --- oracle build ---
step "oracle build"
# Dependency closure of oauth_exec.ml (ocamldep -modules at base
# 077f5e3); ocamldep -sort gives the compile order.
CLOSURE="ai_core.ml ai_freeform.ml ai_tool_stream.ml aisdk_native.ml auth_login.ml auth_models.ml config.ml connect.ml credential.ml debug_log.ml effort_updates.ml fuzzy.ml fuzzy_accents.ml global_paths.ml http_engine.ml http_server.ml json.ml jsonc_edit.ml mcp.ml mcp_remote.ml message.ml mime.ml model_ref.ml models_catalog.ml oauth_exec.ml oauth_page.ml oauth_refresh.ml openapi.ml openapi_snapshot.ml protocol.ml provider_anthropic.ml provider_bedrock.ml provider_env.ml provider_error.ml provider_mistral.ml provider_openai.ml provider_packages.ml provider_plugins.ml server9.ml server_auth.ml service.ml session.ml sqrequest.ml stream.ml tui.ml tui_dialog.ml tui_keybind.ml tui_theme.ml tui_util.ml turn.ml variant.ml web_bundle.ml web_shell_snapshot.ml which_util.ml"
for f in $CLOSURE; do
  cp "lib/$f" "$WORK/$f" || { echo "MISSING lib/$f"; exit 1; }
done
cp "$CRATE/tests/oauth_exec_oracle.ml" "$WORK/oauth_exec_oracle.ml"
# Notty is not in the home toolchain; the closure only needs
# Notty_unix.winsize (tui.ml terminal_size fallback path).
cat > "$WORK/notty_unix.ml" <<'STUB'
let winsize _fd = None
STUB
cd "$WORK"
SORTED=$("$HOME_TC/bin/ocamldep" -sort $CLOSURE notty_unix.ml oauth_exec_oracle.ml 2> "$EV/oracle_dep.log") \
  || { echo "OCAMLDEP FAILED"; tail -5 "$EV/oracle_dep.log"; exit 1; }
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma threads.cma $SORTED > "$EV/oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EV/oracle_build.log"; exit 1; }
cd "$REPO"

step "oracle run"
: > "$EV/oracle.txt"
for i in $(seq 1 60); do
  rm -rf "$WORK/fix"; mkdir -p "$WORK/fix"
  FIXDIR="$WORK/fix" TMPDIR="$WORK/fix" OE_RSA_PEM="$EV/test_rsa.pem" \
  OE_CURL_LOG="$WORK/fix/curl" OPENCODE_TRANSPORT=curl \
  PATH="$WORK/fakebin:$PATH" CAML_LD_LIBRARY_PATH="$HOME_TC/lib/ocaml/stublibs" \
  timeout 60 "$OCAMLRUN" "$WORK/oracle" "$i" > "$WORK/oracle_$i.txt" 2> "$WORK/oracle_$i.err" \
    || { echo "ORACLE SCENARIO $i FAILED"; tail -5 "$WORK/oracle_$i.err"; exit 1; }
  grep -v "^DONE$" "$WORK/oracle_$i.txt" >> "$EV/oracle.txt"
done
echo DONE >> "$EV/oracle.txt"
step "oracle lines: $(wc -l < "$EV/oracle.txt")"

# --- SLA native build ---
step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/oauth_exec_harness.sla" \
  > "$WORK/unit.sa" 2> "$EV/dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EV/dump.err"; exit 1; }
python3 - "$WORK/unit.sa" "$WORK/runtime.sa" <<'PY'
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
PY
rkey=$(sha256sum "$WORK/runtime.sa" | cut -c1-16)
if [ ! -f "$WORK/runtime_${rkey}.o" ]; then
  timeout 120 "$SA" build-asm "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EV/runtime.err" \
    && sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/runtime.s" \
    && timeout 120 as -o "$WORK/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME FAILED"; tail -5 "$EV/runtime.err"; exit 1; }
fi
step "build-asm --object --emit-obj"
timeout 120 "$SA" build-asm "$WORK/unit.sa" --object --emit-obj -o "$WORK/unit.o" 2> "$EV/build.err" \
  || { echo "BUILD FAILED"; grep -m3 FnSizeLimitExceeded "$EV/build.err"; tail -3 "$EV/build.err"; exit 1; }
timeout 60 ld -o "$WORK/unit.bin" "$WORK/unit.o" "$WORK/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }

step "native run"
: > "$EV/sla.txt"
for i in $(seq 1 60); do
  (ulimit -s unlimited; OE_SCENARIO=$i timeout 60 "$WORK/unit.bin" > "$WORK/sla_$i.txt" 2> "$WORK/sla_$i.err") \
    || { echo "SLA SCENARIO $i FAILED"; tail -5 "$WORK/sla_$i.err"; exit 1; }
  grep -v "^DONE$" "$WORK/sla_$i.txt" >> "$EV/sla.txt"
done
echo DONE >> "$EV/sla.txt"
step "sla lines: $(wc -l < "$EV/sla.txt")"

if diff -u "$EV/oracle.txt" "$EV/sla.txt" > "$EV/diff.txt"; then
  echo "PASS oauth_exec native differential: $(wc -l < "$EV/oracle.txt") lines, 0 diff" | tee "$EV/verdict.txt"
else
  echo "FAIL oauth_exec differential" | tee "$EV/verdict.txt"
  head -60 "$EV/diff.txt"
  exit 1
fi
step "done"
