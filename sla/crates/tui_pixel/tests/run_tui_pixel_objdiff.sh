#!/usr/bin/env bash
# tui_pixel whole-mode differential: OCaml oracle (real
# lib/tui_pixel.ml closure: Tui_dialog/Tui_dialogs/Tui_screens/
# Tui_theme/Tui_util/Tui_graphics/Qr/Fuzzy/Image_resize/Json with
# stub faces for Notty/Tui/Message/Tui_keybind/Tui_feature/
# Worktree/Connect/Global_paths/Which_util and a fake ffmpeg
# decoding the fixture PNG/BMP bytes) vs SLA port compiled
# natively (dump-sa -> build-asm whole -> as/ld -> native run).
# Every step capped at 120s. Exit 0 iff canonical outputs are
# identical.
# Env: OCAMLC, OCAMLRUN, TEST_SLA, SA, EVIDENCE.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tui_pixel"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ag2-evidence/tui_pixel}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
export SA_MAX_SOURCE_BYTES=200000000
export TZ=UTC
mkdir -p "$EVIDENCE"
WORK="$EVIDENCE/work"
rm -rf "$WORK"
mkdir -p "$WORK"
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "fake ffmpeg"
cp "$CRATE/tests/stubs/fake_ffmpeg.py" "$WORK/fake-ffmpeg"
chmod +x "$WORK/fake-ffmpeg"
export OPENCODE_FFMPEG_PATH="$WORK/fake-ffmpeg"

step "build oracle"
REAL_ML="json tui_theme tui_util fuzzy_accents fuzzy qr tui_graphics tui_dialog tui_dialogs tui_screens image_resize tui_pixel"
STUB_ML="notty tui message tui_keybind tui_feature stats_debug worktree global_paths which_util connect"
for f in $REAL_ML; do cp "$REPO_ROOT/lib/$f.ml" "$WORK/"; done
for f in $STUB_ML; do cp "$CRATE/tests/stubs/$f.ml" "$WORK/"; done
cp "$CRATE/tests/tui_pixel_oracle.ml" "$WORK/"
ORDER="json tui_theme tui_util fuzzy_accents fuzzy qr tui_graphics notty tui message tui_keybind tui_dialog tui_dialogs stats_debug tui_feature worktree tui_screens global_paths which_util image_resize connect tui_pixel"
FILES=""
for f in $ORDER; do FILES="$FILES $WORK/$f.ml"; done
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  $FILES "$WORK/tui_pixel_oracle.ml" \
  > "$EVIDENCE/oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/oracle_build.log"; exit 1; }
timeout 120 bash -c 'cd "$1" && "$2" "$1/oracle"' _ "$WORK" "$OCAMLRUN" > "$EVIDENCE/oracle.txt" 2> "$EVIDENCE/oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/oracle.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/tui_pixel_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/dump.err" \
  || { echo "DUMP FAILED"; tail -20 "$EVIDENCE/dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/build.err" \
  || { echo "BUILD FAILED"; tail -20 "$EVIDENCE/build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 1900000000/' "$WORK/unit.s"
# The whole-program assembly is too large for a single `as` run
# (OOM); split it into parts, assemble each, and link together.
step "split assembly"
NPARTS="$(python3 "$CRATE/tests/split_asm.py" "$WORK/unit.s" "$WORK/parts")" \
  || { echo "SPLIT FAILED"; exit 1; }
OBJS=""
i=0
while [ "$i" -lt "$NPARTS" ]; do
  timeout 120 as "$WORK/parts/part$i.s" -o "$WORK/parts/part$i.o" 2> "$EVIDENCE/as_part$i.err" \
    || { echo "AS part$i FAILED"; tail -5 "$EVIDENCE/as_part$i.err"; exit 1; }
  OBJS="$OBJS $WORK/parts/part$i.o"
  i=$((i + 1))
done
timeout 120 ld $OBJS -o "$WORK/unit.bin" 2> "$EVIDENCE/ld.err" \
  || { echo "LINK FAILED"; tail -5 "$EVIDENCE/ld.err"; exit 1; }
step "native run (21 case-group slices)"
# The whole harness in one process exhausts the SA heap arena
# (size-class fragmentation over ~250 image dumps at the 1.9 GB
# linkable heap cap), so the same whole-program binary runs once
# per case group (TP_GROUP) and the outputs concatenate into the
# whole differential. Group order and case order are unchanged.
: > "$EVIDENCE/sla.txt"
: > "$EVIDENCE/run.err"
g=1
while [ "$g" -le 21 ]; do
  (ulimit -s unlimited; TP_GROUP=$g timeout 120 "$WORK/unit.bin" >> "$EVIDENCE/sla.txt" 2>> "$EVIDENCE/run.err") \
    || { echo "RUN FAILED (group $g)"; tail -10 "$EVIDENCE/run.err"; exit 1; }
  g=$((g + 1))
done
step "sla lines: $(wc -l < "$EVIDENCE/sla.txt")"

if diff -u "$EVIDENCE/oracle.txt" "$EVIDENCE/sla.txt" > "$EVIDENCE/diff.txt"; then
  echo "PASS tui_pixel whole-mode differential: $(wc -l < "$EVIDENCE/oracle.txt") lines, 0 diff" | tee "$EVIDENCE/verdict.txt"
else
  echo "FAIL tui_pixel whole-mode differential" | tee "$EVIDENCE/verdict.txt"; head -80 "$EVIDENCE/diff.txt"; exit 1
fi
step "done"
