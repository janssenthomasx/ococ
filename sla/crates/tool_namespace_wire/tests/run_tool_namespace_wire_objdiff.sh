#!/usr/bin/env bash
# tool_namespace_wire whole-mode differential. The oracle runs
# the real lib/tool_namespace_wire.ml (with real lib/json.ml,
# lib/tool_namespace.ml and lib/file_access.ml; mirror stubs for
# the remaining surfaces, see sla/GAPS.md G350-G359) against
# scripted host state and a real scripted filesystem tree. The
# SLA side ports tool_namespace_wire with the same surfaces
# mirrored locally and the tree as injected facts.
# Route: TEST_SLA --dump-sa -> SA build-asm whole ->
# as/ld -> native run. Every step capped at 120s.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tool_namespace_wire"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-af2-evidence/tool_namespace_wire}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
export TW_TREE="${TW_TREE:-/tmp/tw-tree-af2}"
mkdir -p "$EVIDENCE"
WORK="$EVIDENCE/work"
rm -rf "$WORK"
mkdir -p "$WORK"
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build tree"
T="$TW_TREE"
rm -rf "$T"
mkdir -p "$T/home/sub" "$T/proj/.git" "$T/proj/sub/deep" "$T/outside/dir2" \
  "$T/dest/existing" "$T/dest/gitproj/.git" "$T/dest/gitproj/inner" "$T/ws" \
  "$T/art/plain/sub" "$T/art/plain/node_modules/pkg" \
  "$T/art/nested/a/b" "$T/art/empty" "$T/art/only-dotfiles" \
  "$T/art/with-manifest/dist" "$T/art/with-manifest/migrations" \
  "$T/art/manifest-bad" "$T/art/manifest-nonobj" \
  "$T/art/manifest-declared-abs/dist" "$T/art/manifest-declared-dot/dist" \
  "$T/art/manifest-declared-backslash/dist/sub" \
  "$T/art/manifest-declared-bad" "$T/art/manifest-declared-empty-seg" \
  "$T/art/manifest-nul" "$T/art/manifest-missing-declared" \
  "$T/art/manifest-symlink" "$T/art/manifest-dir/artifact.json" \
  "$T/art/symlink-file" "$T/art/symlink-dir" "$T/art/big1" \
  "$T/art/big-total" "$T/art/fifo" "$T/machine-src/dir" "$T/machine-dst"
printf 'home file\n' > "$T/home/home.txt"
printf 'hello\n' > "$T/proj/file.txt"
printf 'secret\n' > "$T/outside/secret.txt"
printf 'x\n' > "$T/outside/dir2/x.txt"
printf '<h1>outside</h1>\n' > "$T/outside/index.html"
printf 'not a dir\n' > "$T/dest/file.txt"
ln -s ../outside "$T/proj/link-out"
ln -s ../outside "$T/proj/artlink-out"
ln -s ../art/plain "$T/proj/artlink-in"
mkdir -p "$T/proj/artplain"
printf '<h1>inside</h1>\n' > "$T/proj/artplain/index.html"
ln -s file.txt "$T/proj/link-file"
ln -s /nonexistent-xyz "$T/proj/dangling"
printf '<h1>plain</h1>\n' > "$T/art/plain/index.html"
printf 'plain-js\n' > "$T/art/plain/app.js"
printf 'css\n' > "$T/art/plain/sub/style.css"
printf 'hidden\n' > "$T/art/plain/.hidden"
printf 'pkg\n' > "$T/art/plain/node_modules/pkg/index.js"
printf 'c\n' > "$T/art/nested/a/b/c.txt"
printf 'a\n' > "$T/art/nested/a/a.txt"
printf 'ab\n' > "$T/art/nested/a/b/a.txt"
printf 'z\n' > "$T/art/nested/z.txt"
printf 'a\n' > "$T/art/only-dotfiles/.a"
printf 'b\n' > "$T/art/only-dotfiles/.b"
printf '%s' '{"assets":"dist","server":"server.js","bindings":[{"name":"DB","kind":"sqlite","migrations":["migrations"]}],"crons":[{"schedule":"0 * * * *","path":"/tasks/hourly"}]}' > "$T/art/with-manifest/artifact.json"
printf '<h1>dist</h1>\n' > "$T/art/with-manifest/dist/index.html"
printf 'dist-js\n' > "$T/art/with-manifest/dist/app.js"
printf 'server-code\n' > "$T/art/with-manifest/server.js"
printf 'sql\n' > "$T/art/with-manifest/migrations/001.sql"
printf 'stray\n' > "$T/art/with-manifest/stray.txt"
printf '%s' '{bad json' > "$T/art/manifest-bad/artifact.json"
printf 'x\n' > "$T/art/manifest-bad/index.html"
printf '%s' '[1,2]' > "$T/art/manifest-nonobj/artifact.json"
printf 'x\n' > "$T/art/manifest-nonobj/index.html"
printf '%s' '{"assets":"/dist"}' > "$T/art/manifest-declared-abs/artifact.json"
printf 'abs\n' > "$T/art/manifest-declared-abs/dist/index.html"
printf '%s' '{"assets":"./dist"}' > "$T/art/manifest-declared-dot/artifact.json"
printf 'dot\n' > "$T/art/manifest-declared-dot/dist/index.html"
printf '%s' '{"assets":"dist\\sub"}' > "$T/art/manifest-declared-backslash/artifact.json"
printf 'bs\n' > "$T/art/manifest-declared-backslash/dist/sub/index.html"
printf '%s' '{"assets":"../evil"}' > "$T/art/manifest-declared-bad/artifact.json"
printf 'x\n' > "$T/art/manifest-declared-bad/index.html"
printf '%s' '{"assets":"a//b"}' > "$T/art/manifest-declared-empty-seg/artifact.json"
printf 'x\n' > "$T/art/manifest-declared-empty-seg/index.html"
printf '%s' '{"assets":"a\u0000b"}' > "$T/art/manifest-nul/artifact.json"
printf 'x\n' > "$T/art/manifest-nul/index.html"
printf '%s' '{"assets":"nope"}' > "$T/art/manifest-missing-declared/artifact.json"
printf 'x\n' > "$T/art/manifest-missing-declared/index.html"
ln -s ../plain/index.html "$T/art/manifest-symlink/artifact.json"
printf 'x\n' > "$T/art/manifest-symlink/index.html"
printf 'x\n' > "$T/art/manifest-dir/index.html"
printf 'x\n' > "$T/art/symlink-file/index.html"
ln -s ../plain/app.js "$T/art/symlink-file/link.txt"
printf 'x\n' > "$T/art/symlink-dir/index.html"
ln -s ../plain/sub "$T/art/symlink-dir/sub"
truncate -s 27262976 "$T/art/big1/big.bin"
printf 'x\n' > "$T/art/big1/index.html"
for n in 1 2 3 4 5; do truncate -s 22020096 "$T/art/big-total/f$n.bin"; done
printf 'x\n' > "$T/art/fifo/index.html"
mkfifo "$T/art/fifo/pipe" 2>/dev/null || true
ln -s ../outside "$T/art/linkdir-out"
ln -s plain "$T/art/linkdir-in"
printf 'copy me\n' > "$T/machine-src/copy1.txt"
printf 'move me\n' > "$T/machine-src/move1.txt"
printf 'inner\n' > "$T/machine-src/dir/inner.txt"

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/tool_namespace.ml" \
   "$REPO_ROOT/lib/file_access.ml" "$REPO_ROOT/lib/tool_namespace_wire.ml" "$WORK/"
cp "$CRATE/tests/log_stub.ml" "$WORK/log.ml"
cp "$CRATE/tests/message_stub.ml" "$WORK/message.ml"
cp "$CRATE/tests/session_stub.ml" "$WORK/session.ml"
cp "$CRATE/tests/sqlite_store_stub.ml" "$WORK/sqlite_store.ml"
cp "$CRATE/tests/kv_stub.ml" "$WORK/kv.ml"
cp "$CRATE/tests/project_id_stub.ml" "$WORK/project_id.ml"
cp "$CRATE/tests/session_store_stub.ml" "$WORK/session_store.ml"
cp "$CRATE/tests/session_deep_stub.ml" "$WORK/session_deep.ml"
cp "$CRATE/tests/model_ref_stub.ml" "$WORK/model_ref.ml"
cp "$CRATE/tests/agent_stub.ml" "$WORK/agent.ml"
cp "$CRATE/tests/models_catalog_stub.ml" "$WORK/models_catalog.ml"
cp "$CRATE/tests/worktree_stub.ml" "$WORK/worktree.ml"
cp "$CRATE/tests/tool_task_stub.ml" "$WORK/tool_task.ml"
cp "$CRATE/tests/permission_stub.ml" "$WORK/permission.ml"
cp "$CRATE/tests/tool_read_stub.ml" "$WORK/tool_read.ml"
cp "$CRATE/tests/http_server_stub.ml" "$WORK/http_server.ml"
cp "$CRATE/tests/machine_link_stub.ml" "$WORK/machine_link.ml"
cp "$CRATE/tests/server_gap_stub.ml" "$WORK/server_gap.ml"
cp "$CRATE/tests/artifact_provider_stub.ml" "$WORK/artifact_provider.ml"
cp "$CRATE/tests/session_search_stub.ml" "$WORK/session_search.ml"
cp "$CRATE/tests/identity_stub.ml" "$WORK/identity.ml"
cp "$CRATE/tests/mcp_stub.ml" "$WORK/mcp.ml"
cp "$CRATE/tests/mcp_wiring_stub.ml" "$WORK/mcp_wiring.ml"
cp "$CRATE/tests/tool_namespace_wire_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma str.cma threads.cma \
  "$WORK/log.ml" "$WORK/json.ml" "$WORK/message.ml" "$WORK/session.ml" \
  "$WORK/sqlite_store.ml" "$WORK/kv.ml" "$WORK/project_id.ml" \
  "$WORK/session_store.ml" "$WORK/session_deep.ml" "$WORK/model_ref.ml" \
  "$WORK/agent.ml" "$WORK/models_catalog.ml" "$WORK/worktree.ml" \
  "$WORK/tool_task.ml" "$WORK/permission.ml" "$WORK/file_access.ml" \
  "$WORK/tool_read.ml" "$WORK/tool_namespace.ml" "$WORK/http_server.ml" \
  "$WORK/machine_link.ml" "$WORK/server_gap.ml" \
  "$WORK/artifact_provider.ml" "$WORK/session_search.ml" \
  "$WORK/identity.ml" "$WORK/mcp.ml" "$WORK/mcp_wiring.ml" \
  "$WORK/tool_namespace_wire.ml" "$WORK/tool_namespace_wire_oracle.ml" \
  > "$EVIDENCE/tool_namespace_wire_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -40 "$EVIDENCE/tool_namespace_wire_oracle_build.log"; exit 1; }
(cd "$TW_TREE" && timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/tool_namespace_wire_ocaml.txt" 2> "$EVIDENCE/tool_namespace_wire_oracle_err.log") \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/tool_namespace_wire_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/tool_namespace_wire_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/tool_namespace_wire_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/tool_namespace_wire_dump.err" \
  || { echo "DUMP FAILED"; tail -10 "$EVIDENCE/tool_namespace_wire_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/tool_namespace_wire_build.err" \
  || { echo "BUILD FAILED"; grep -m5 "error" "$EVIDENCE/tool_namespace_wire_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/tool_namespace_wire_sla.txt" 2> "$EVIDENCE/tool_namespace_wire_run.err") \
  || { echo "RUN FAILED"; tail -10 "$EVIDENCE/tool_namespace_wire_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/tool_namespace_wire_sla.txt")"

if diff -u "$EVIDENCE/tool_namespace_wire_ocaml.txt" "$EVIDENCE/tool_namespace_wire_sla.txt" > "$EVIDENCE/tool_namespace_wire_diff.txt"; then
  echo "PASS tool_namespace_wire whole-mode differential: $(wc -l < "$EVIDENCE/tool_namespace_wire_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/tool_namespace_wire_verdict.txt"
else
  echo "FAIL tool_namespace_wire whole-mode differential" | tee "$EVIDENCE/tool_namespace_wire_verdict.txt"
  head -80 "$EVIDENCE/tool_namespace_wire_diff.txt"
  exit 1
fi
step "done"
