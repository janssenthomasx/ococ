#!/usr/bin/env bash
# server_handlers whole-mode native differential.
# Oracle: real lib/server_handlers.ml + real lib/json.ml +
# real lib/message_json.ml + real lib/session_view.ml + real
# lib/live_overlay.ml + real lib/shell_result.ml over scripted
# host stubs in tests/oracle_src/ (Session/Session_store/
# Session_deep/Session_cmd/Message/Permission/Shell_registry/
# Server_gap/Sqlite_store/Instructions/Snapshot/Http_server/
# Protocol/...), cases in tests/server_handlers_oracle.ml.
# SLA: dump-sa -> SA build-asm (whole) -> as/ld -> native run.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/server_handlers"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ah2-evidence/server_handlers}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
export TMPDIR="$EVIDENCE"
mkdir -p "$EVIDENCE"
WORK="$EVIDENCE/work"
rm -rf "$WORK"
mkdir -p "$WORK"
FIX="/tmp/shfix"
rm -rf "$FIX"
mkdir -p "$FIX"
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
# real modules used verbatim
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/message_json.ml" \
   "$REPO_ROOT/lib/session.ml" "$REPO_ROOT/lib/session_cmd.ml" \
   "$REPO_ROOT/lib/session_deep.ml" "$REPO_ROOT/lib/session_view.ml" \
   "$REPO_ROOT/lib/live_overlay.ml" "$REPO_ROOT/lib/shell_result.ml" \
   "$REPO_ROOT/lib/server_handlers.ml" "$WORK/"
# message.ml verbatim except scripted Identifier + now_ms
timeout 120 python3 - "$REPO_ROOT/lib/message.ml" "$WORK/message.ml" <<'PYEOF' \
  || { echo "MESSAGE PATCH FAILED"; exit 1; }
import sys
src = open(sys.argv[1]).read()
old_id = """  let create ~descending =
    let timestamp =
      Int64.of_float (Unix.gettimeofday () *. 1000.)
    in
    if timestamp <> !last_timestamp then begin
      last_timestamp := timestamp;
      counter := 0
    end;
    incr counter;
    let current =
      Int64.add (Int64.shift_left timestamp 12) (Int64.of_int !counter)
    in
    let value = if descending then Int64.lognot current else current in
    let time =
      String.init 12 (fun i ->
          let byte_index = i / 2 in
          let byte =
            Int64.to_int
              (Int64.logand
                 (Int64.shift_right_logical value (40 - (8 * byte_index)))
                 0xffL)
          in
          let nibble = if i mod 2 = 0 then byte lsr 4 else byte land 0xf in
          "0123456789abcdef".[nibble])
    in
    let random =
      String.init 14 (fun _ -> chars.[Random.int 62])
    in
    time ^ random"""
new_id = """  let scripted_counter = ref 1

  let create ~descending:_ =
    let n = !scripted_counter in
    incr scripted_counter;
    Printf.sprintf "%026d" n"""
assert old_id in src
src = src.replace(old_id, new_id)
src = src.replace("let () = Random.self_init ()", "(* scripted oracle: no Random.self_init *)")
old_now = "let now_ms () = Int64.of_float (Unix.gettimeofday () *. 1000.)"
new_now = """let scripted_now = ref 1700000000000L

let now_ms () =
  let v = !scripted_now in
  scripted_now := Int64.add v 1000L;
  v"""
assert old_now in src
src = src.replace(old_now, new_now)
open(sys.argv[2], "w").write(src)
PYEOF
cp "$CRATE/tests/oracle_src/"*.ml "$WORK/"
cp "$CRATE/tests/server_handlers_oracle.ml" "$WORK/"
# filesystem fixture (mirrored by the SLA harness world.fs)
mkdir -p "$FIX/work" "$FIX/home" "$FIX/proj/.git" "$FIX/proj/sub" "$FIX/proj2/.git" \
  "$FIX/plain" "$FIX/skills/alpha/scripts" "$FIX/skills/alpha/ref" \
  "$FIX/skills/beta" "$FIX/skills/node_modules/x"
touch "$FIX/proj/.git/HEAD" "$FIX/proj2/.git/HEAD" "$FIX/plain/file.txt" \
  "$FIX/skills/alpha/SKILL.md" "$FIX/skills/alpha/scripts/run.sh" \
  "$FIX/skills/alpha/ref/note.md" "$FIX/skills/beta/SKILL.md" \
  "$FIX/skills/node_modules/x/SKILL.md"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma str.cma threads.cma \
  "$WORK/host_log.ml" "$WORK/json.ml" "$WORK/protocol.ml" "$WORK/http_server.ml" "$WORK/message.ml" "$WORK/fuzzy.ml" "$WORK/session.ml" \
  "$WORK/message_json.ml" "$WORK/permission.ml" "$WORK/managed_policy.ml" \
  "$WORK/session_execution.ml" "$WORK/session_environment.ml" \
  "$WORK/background_jobs.ml" "$WORK/session_store.ml" "$WORK/session_cmd.ml" \
  "$WORK/shell_registry.ml" "$WORK/tool_edit.ml" "$WORK/snapshot.ml" "$WORK/instructions.ml" \
  "$WORK/sqlite_store.ml" "$WORK/push_sender.ml" "$WORK/server_gap.ml" "$WORK/session_view.ml" \
  "$WORK/live_overlay.ml" "$WORK/codemode_agents_wire.ml" "$WORK/shell_result.ml" \
  "$WORK/tool_bash.ml" "$WORK/provider_openai.ml" \
  "$WORK/compaction.ml" "$WORK/project_id.ml" \
  "$WORK/goal_wire.ml" "$WORK/worktree_wire.ml" "$WORK/session_deep.ml" \
  "$WORK/server_handlers.ml" "$WORK/server_handlers_oracle.ml" \
  > "$EVIDENCE/server_handlers_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/server_handlers_oracle_build.log"; exit 1; }
(cd "$FIX/work" && HOME="$FIX/home" TZ=UTC timeout 120 "$OCAMLRUN" "$WORK/oracle" "$FIX" \
  > "$EVIDENCE/server_handlers_ocaml.txt" 2> "$EVIDENCE/server_handlers_oracle_err.log") \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/server_handlers_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/server_handlers_ocaml.txt")"

step "dump-sa"
OCAMLRUNPARAM="o=30,s=512k" timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/server_handlers_harness.sla" \
  > "$WORK/harness.sa" 2> "$EVIDENCE/server_handlers_dump.err" \
  || { echo "DUMP FAILED"; tail -10 "$EVIDENCE/server_handlers_dump.err"; exit 1; }
step "build-asm whole"
OCAMLRUNPARAM="o=10,s=256k" SA_MAX_SOURCE_BYTES=300000000 timeout 240 "$SA" build-asm "$WORK/harness.sa" -o "$WORK/harness.s" \
  > "$EVIDENCE/server_handlers_build.err" 2>&1 \
  || { echo "BUILD FAILED"; tail -10 "$EVIDENCE/server_handlers_build.err"; exit 1; }
sed -i 's/SA_HEAP_BYTES, [0-9]*/SA_HEAP_BYTES, 2100000000/' "$WORK/harness.s"
step "split asm"
timeout 120 python3 - "$WORK" <<'PYEOF' \
  || { echo "SPLIT FAILED"; exit 1; }
import re, sys
from pathlib import Path
work = Path(sys.argv[1])
lines = (work / "harness.s").read_text().split("\n")
first_fn = next(i for i, l in enumerate(lines) if re.match(r"^sa_f_\w+:$", l))
text_end = next(i for i, l in enumerate(lines) if l.startswith("sa_text_end:"))
runtime, fn_region, tail = lines[:first_fn], lines[first_fn:text_end], lines[text_end:]
bounds = [i for i, l in enumerate(fn_region) if re.match(r"^sa_f_\w+:$", l)]
chunks, start = [], 0
for k in range(1, 4):
    b = min(bounds, key=lambda x: abs(x - len(fn_region) * k // 4))
    chunks.append(fn_region[start:b]); start = b
chunks.append(fn_region[start:])
def rename(t): return t.replace(".Lsa_", "sa_rt_")
rt = rename("\n".join(runtime))
tail_txt = rename("\n".join(tail))
globl = set(re.findall(r"^(sa_\w+):", rt, re.M)) | set(re.findall(r"^(sa_rt_\w+):", rt, re.M))
globl |= set(re.findall(r"^(sa_\w+):", tail_txt, re.M))
(work / "part0.s").write_text(rt + "\n" + "\n".join("    .globl " + g for g in sorted(globl)) + "\n" + tail_txt)
for ci, ch in enumerate(chunks):
    txt = rename("\n".join(ch))
    fns = re.findall(r"^(sa_f_\w+):$", txt, re.M)
    preamble = "# split part\n    .intel_syntax noprefix\n    .equ SA_HEAP_BYTES, 2100000000\n    .text\n" + "\n".join("    .globl " + f for f in fns) + "\n"
    (work / ("part%d.s" % (ci + 1))).write_text(preamble + txt)
PYEOF
for p in 0 1 2 3 4; do
  timeout 120 as -o "$WORK/part$p.o" "$WORK/part$p.s" 2> "$EVIDENCE/server_handlers_as$p.log" \
    || { echo "ASSEMBLE part$p FAILED"; tail -10 "$EVIDENCE/server_handlers_as$p.log"; exit 1; }
done
timeout 120 ld -o "$WORK/harness" "$WORK/part0.o" "$WORK/part1.o" "$WORK/part2.o" "$WORK/part3.o" "$WORK/part4.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/harness" "$FIX" > "$EVIDENCE/server_handlers_sla.txt" \
  2> "$EVIDENCE/server_handlers_run.err") \
  || { echo "RUN FAILED"; tail -10 "$EVIDENCE/server_handlers_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/server_handlers_sla.txt")"

if diff -u "$EVIDENCE/server_handlers_ocaml.txt" "$EVIDENCE/server_handlers_sla.txt" \
     > "$EVIDENCE/server_handlers_diff.txt"; then
  echo "PASS server_handlers whole native differential: $(wc -l < "$EVIDENCE/server_handlers_ocaml.txt") lines, 0 diff" \
    | tee "$EVIDENCE/server_handlers_verdict.txt"
else
  echo "FAIL server_handlers whole native differential" | tee "$EVIDENCE/server_handlers_verdict.txt"
  head -80 "$EVIDENCE/server_handlers_diff.txt"
  exit 1
fi
step "done"
