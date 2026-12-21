#!/usr/bin/env bash
# tui_message differential: OCaml oracle (lib/tui_message.ml) vs SLA
# native build (dump-sa -> SA build-asm whole -> as/ld -> run).
# Two passes: TZ=UTC (SLA tz offset 0) and TZ=Asia/Shanghai (480).
set -u
ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$ROOT/sla/crates/tui_message"
WORK="${WORK:-$ROOT/sla/crates/tui_message/tests/work}"
mkdir -p "$WORK"
export TMPDIR="${TMPDIR:-$WORK}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
fail() { echo "FAIL: $1"; exit 1; }

# --- oracle ---
OSRC="$WORK/oracle_src"
mkdir -p "$OSRC"
cp "$ROOT/lib/tui_theme.ml" "$ROOT/lib/tui_util.ml" "$ROOT/lib/tui_message.ml" "$OSRC/"
# host clock injection: pin Message.now_ms
sed 's/Int64\.of_float (Unix\.gettimeofday () \*\. 1000\.)/1700000000000L/g' "$ROOT/lib/message.ml" > "$OSRC/message.ml"
grep -q "1700000000000L" "$OSRC/message.ml" || fail "now_ms patch"
cat > "$OSRC/tui.ml" <<'EOF'
let text_width = Tui_util.string_width

let truncate width s =
  if text_width s <= width then s else Tui_util.take_width s width
EOF
cat > "$OSRC/tui_screens.ml" <<'EOF'
let format_reset_time ms =
  let tm = Unix.localtime (ms /. 1000.) in
  let hour = tm.Unix.tm_hour in
  let suffix = if hour < 12 then "AM" else "PM" in
  let hour12 = match hour mod 12 with 0 -> 12 | h -> h in
  Printf.sprintf "%d:%02d %s" hour12 tm.Unix.tm_min suffix
EOF
cp "$CRATE/tests/tui_message_oracle.ml" "$OSRC/"
(
  source "$HOME/workspace/toolchain-ocaml-4.14.1/env.sh"
  cd "$OSRC"
  ocamlc.opt -o oracle unix.cma message.ml tui_theme.ml tui_util.ml tui.ml tui_screens.ml tui_message.ml tui_message_oracle.ml > ocamlc.log 2>&1
) || fail "oracle build"
(
  source "$HOME/workspace/toolchain-ocaml-4.14.1/env.sh"
  cd "$OSRC"
  TZ=UTC ocamlrun ./oracle > "$WORK/oracle_utc.txt" 2> "$WORK/oracle_utc.err"
) || fail "oracle utc run"
(
  source "$HOME/workspace/toolchain-ocaml-4.14.1/env.sh"
  cd "$OSRC"
  TZ=Asia/Shanghai ocamlrun ./oracle > "$WORK/oracle_sh.txt" 2> "$WORK/oracle_sh.err"
) || fail "oracle sh run"

# --- SLA native build (whole) ---
build_sla() {
  local harness="$1" tag="$2"
  "$TEST_SLA" --dump-sa "$harness" > "$WORK/$tag.sa" 2> "$WORK/$tag.dump.err" || fail "dump-sa $tag"
  "$SA" build-asm "$WORK/$tag.sa" -o "$WORK/$tag.s" > "$WORK/$tag.asm.log" 2>&1 || fail "build-asm $tag"
  sed -i 's/SA_HEAP_BYTES, 210000000/SA_HEAP_BYTES, 2100000000/' "$WORK/$tag.s"
  as -o "$WORK/$tag.o" "$WORK/$tag.s" 2> "$WORK/$tag.as.err" || fail "as $tag"
  ld -o "$WORK/${tag}_prog" "$WORK/$tag.o" || fail "ld $tag"
}
build_sla "$CRATE/tests/tui_message_harness.sla" h_utc
(ulimit -s unlimited; timeout 120 "$WORK/h_utc_prog" > "$WORK/sla_utc.txt" 2> "$WORK/sla_utc.err") || fail "sla utc run"
python3 - "$CRATE/tests/tui_message_harness.sla" "$CRATE/tests/harness_sh.sla" <<'PY'
import sys
s=open(sys.argv[1]).read()
s=s.replace('fn h_tz() -> i64 {\n    return 0;\n}','fn h_tz() -> i64 {\n    return 480;\n}',1)
open(sys.argv[2],'w').write(s)
PY
build_sla "$CRATE/tests/harness_sh.sla" h_sh
rm -f "$CRATE/tests/harness_sh.sla"
(ulimit -s unlimited; timeout 120 "$WORK/h_sh_prog" > "$WORK/sla_sh.txt" 2> "$WORK/sla_sh.err") || fail "sla sh run"

rc=0
for pass in utc sh; do
  if diff -u "$WORK/oracle_$pass.txt" "$WORK/sla_$pass.txt" > "$WORK/diff_$pass.txt"; then
    echo "PASS $pass ($(wc -l < "$WORK/oracle_$pass.txt") lines, 0 diff)"
  else
    echo "FAIL $pass: $(wc -l < "$WORK/diff_$pass.txt") diff lines"
    head -40 "$WORK/diff_$pass.txt"
    rc=1
  fi
done
exit $rc
