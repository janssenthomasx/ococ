#!/bin/bash
# Whole native differential for tui_live:
# oracle (real lib modules + verbatim stubs) vs SLA harness.
set -e
REPO="$(cd "$(dirname "$0")/../../../.." && pwd)"
E="$HOME/workspace/goals/goal/hidden_files/ococ-port-ad2-evidence/tui_live"
WORK="$E/work"
HOME_OCAML="$HOME/workspace/toolchain-ocaml-4.14.1"
TEST_SLA="$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe"
SA="$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe"
export SA_STD_PATH="$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local"
source "$HOME_OCAML/env.sh"
rm -rf "$WORK"
mkdir -p "$WORK"
cp "$REPO/lib/json.ml" "$REPO/lib/message.ml" "$REPO/lib/session.ml" \
   "$REPO/lib/stream.ml" "$REPO/lib/turn.ml" "$REPO/lib/tui_theme.ml" \
   "$REPO/lib/tui_util.ml" "$REPO/lib/tui_live.ml" "$WORK/"
cp "$REPO/sla/crates/tui_live/tests/oracle_src/seam.ml" \
   "$REPO/sla/crates/tui_live/tests/oracle_src/permission.ml" \
   "$REPO/sla/crates/tui_live/tests/oracle_src/mini_service.ml" \
   "$REPO/sla/crates/tui_live/tests/oracle_src/provider_transport.ml" \
   "$REPO/sla/crates/tui_live/tests/oracle_src/tui.ml" \
   "$REPO/sla/crates/tui_live/tests/oracle_src/tui_dialog.ml" \
   "$REPO/sla/crates/tui_live/tests/oracle_src/tui_message.ml" \
   "$REPO/sla/crates/tui_live/tests/oracle_src/notty_unix.ml" \
   "$REPO/sla/crates/tui_live/tests/oracle_src/tui_notty.ml" \
   "$REPO/sla/crates/tui_live/tests/oracle_tui_live.ml" "$WORK/"
# deterministic host seams in the real modules
sed -i 's|let now_ms () = Int64.of_float (Unix.gettimeofday () \*. 1000.)|let now_ms () = Seam.now_ms ()|' "$WORK/message.ml"
sed -i 's|let create_id () = "msg_" ^ Identifier.ascending ()|let create_id () = Seam.gen_msg_id ()|' "$WORK/message.ml"
sed -i 's|let create_session_id () = "ses_" ^ Identifier.descending ()|let create_session_id () = Seam.gen_ses_id ()|' "$WORK/message.ml"
sed -i 's|Sys.getcwd ()|Seam.getcwd ()|g' "$WORK/session.ml" "$WORK/tui_live.ml"
sed -i 's|Unix.gettimeofday ()|Seam.gettimeofday ()|g' "$WORK/tui_live.ml"
sed -i 's|Unix.isatty Unix.stdin|Seam.isatty ()|g' "$WORK/tui_live.ml"
sed -i 's|input_line stdin|Seam.input_line ()|g' "$WORK/tui_live.ml"
python3 - "$WORK/tui_util.ml" <<'PYEOF'
import sys
src = open(sys.argv[1]).read()
old = '''let timing_log label started =
  match Sys.getenv_opt "OPENCODE_DEBUG_TIMING" with
  | None -> ()
  | Some path ->
      (try
         let oc =
           open_out_gen [ Open_append; Open_creat; Open_text ] 0o644 path
         in
         Printf.fprintf oc "%s %.1fms\\n" label
           ((Unix.gettimeofday () -. started) *. 1000.);
         close_out oc
       with _ -> ())'''
assert old in src
open(sys.argv[1], "w").write(src.replace(old, "let timing_log _label _started = ()"))
PYEOF
( cd "$WORK" && timeout 120 ocamlc -thread -o oracle unix.cma threads.cma \
    seam.ml json.ml message.ml session.ml stream.ml turn.ml \
    tui_theme.ml tui_util.ml permission.ml mini_service.ml \
    provider_transport.ml tui.ml tui_dialog.ml tui_message.ml \
    notty_unix.ml tui_notty.ml tui_live.ml oracle_tui_live.ml ) \
  > "$WORK/oracle_build.log" 2>&1
( cd "$WORK" && timeout 120 "$HOME_OCAML/root/usr/bin/ocamlrun" ./oracle ) > "$E/oracle.txt" 2> "$WORK/oracle_run.log"
timeout 120 "$TEST_SLA" --dump-sa "$REPO/sla/crates/tui_live/tests/tui_live_harness.sla" > "$WORK/harness.sa" 2> "$WORK/dump.log"
timeout 120 "$SA" build-asm "$WORK/harness.sa" -o "$WORK/harness.s" > "$WORK/asm.log" 2>&1
sed -i 's/SA_HEAP_BYTES, [0-9]*/SA_HEAP_BYTES, 2000000000/' "$WORK/harness.s"
as -o "$WORK/harness.o" "$WORK/harness.s"
ld -o "$WORK/harness" "$WORK/harness.o"
( ulimit -s unlimited; timeout 120 "$WORK/harness" ) > "$E/tui_live_sla.txt" 2> "$WORK/run.log"
if diff -u "$E/oracle.txt" "$E/tui_live_sla.txt" > "$E/tui_live.diff"; then
  echo "tui_live DIFF PASS ($(wc -l < "$E/oracle.txt") lines)"
else
  echo "tui_live DIFF FAIL"
  head -80 "$E/tui_live.diff"
  exit 1
fi
