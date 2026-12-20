#!/usr/bin/env bash
# config_observers object-mode differential: dump-sa -> bear build-asm --object
# + runtime -> ld -> native run. Every step capped at 120s.
set -u
CRATE="config_observers"
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
EV="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-o-evidence}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLOPT="$HOME_TC/bin/ocamlopt.opt"
TEST_SLA="$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe"
SA="$HOME/workspace/goals/goal/hidden_files/bear-bin-6cc121b/_build/default/bin/main.exe"
export SA_STD_PATH="$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local"
WORK="$(mktemp -d)"; trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cat > "$WORK/oracle_sources.txt" <<'SOURCES'
lib/json.ml
sla/crates/config_observers/tests/stub_config.ml config.ml
sla/crates/config_observers/tests/stub_shell_select.ml shell_select.ml
sla/crates/config_observers/tests/stub_tool_output.ml tool_output.ml
sla/crates/config_observers/tests/stub_snapshot.ml snapshot.ml
lib/config_observers.ml
sla/crates/config_observers/tests/config_observers_oracle.ml
SOURCES
while read -r src dst; do
  [ -z "$src" ] && continue
  cp "$REPO_ROOT/$src" "$WORK/${dst:-$(basename "$src")}"
done < "$WORK/oracle_sources.txt"
SRCS=""
while read -r src dst; do
  [ -z "$src" ] && continue
  SRCS="$SRCS ${dst:-$(basename "$src")}"
done < "$WORK/oracle_sources.txt"
(cd "$WORK" && OCAMLLIB="$HOME_TC/lib/ocaml" CAML_LD_LIBRARY_PATH="$HOME_TC/lib/ocaml/stublibs:$HOME_TC/lib/ocaml" \
  timeout 120 "$OCAMLOPT" -thread -I "$WORK" unix.cmxa threads.cmxa $SRCS -o oracle) \
  > "$EV/${CRATE}_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EV/${CRATE}_oracle_build.log"; exit 1; }
timeout 120 "$WORK/oracle" > "$EV/${CRATE}_ocaml.txt" || { echo "ORACLE RUN FAILED"; exit 1; }
step "oracle lines: $(wc -l < "$EV/${CRATE}_ocaml.txt")"

: > "$EV/${CRATE}_sla.txt"
for part in config_observers_harness; do
  step "dump-sa $part"
  timeout 120 "$TEST_SLA" --dump-sa "$REPO_ROOT/sla/crates/$CRATE/tests/${part}.sla" > "$WORK/${part}.sa" 2> "$EV/${part}_dump.err" \
    || { echo "DUMP FAILED $part"; grep -v 'fn-size-guard' "$EV/${part}_dump.err" | tail -5; exit 1; }
  python3 - "$WORK/${part}.sa" "$WORK/${part}_runtime.sa" <<'PY'
import re, sys
src = open(sys.argv[1]).read()
externs, seen = [], set()
for line in src.splitlines():
    if line.startswith("@extern "):
        name = line.split("(")[0].split()[-1]
        if name not in seen: seen.add(name); externs.append(line)
m = re.search(r"@main\(\)\s*->\s*(\w+)", src)
sig = m.group(1) if m else "void"
out = ["// generated: runtime externs + main real signature", f"@extern main() -> {sig}"] + externs
open(sys.argv[2], "w").write("\n".join(out) + "\n")
PY
  rkey=$(sha256sum "$WORK/${part}_runtime.sa" | cut -c1-16)
  if [ ! -f "$EV/runtime_${rkey}.o" ]; then
    step "build runtime $rkey"
    timeout 120 "$SA" build-asm "$WORK/${part}_runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EV/runtime_${rkey}.err" \
      && as -o "$EV/runtime_${rkey}.o" "$WORK/runtime.s" \
      || { echo "RUNTIME BUILD FAILED"; tail -5 "$EV/runtime_${rkey}.err"; exit 1; }
  fi
  step "build-asm --object $part"
  timeout 120 "$SA" build-asm "$WORK/${part}.sa" --object -o "$WORK/${part}.s" 2> "$EV/${part}_build.err" \
    || { echo "BUILD FAILED $part"; tail -8 "$EV/${part}_build.err"; exit 1; }
  as -o "$WORK/${part}.o" "$WORK/${part}.s" && ld -o "$WORK/${part}.bin" "$WORK/${part}.o" "$EV/runtime_${rkey}.o" \
    || { echo "LINK FAILED $part"; exit 1; }
  step "native run $part"
  timeout 120 "$WORK/${part}.bin" > "$EV/${part}_sla.txt" 2> "$EV/${part}_run.err" \
    || { echo "RUN FAILED $part"; tail -5 "$EV/${part}_run.err"; exit 1; }
  cat "$EV/${part}_sla.txt" >> "$EV/${CRATE}_sla.txt"
done
step "sla lines: $(wc -l < "$EV/${CRATE}_sla.txt")"

if diff -u "$EV/${CRATE}_ocaml.txt" "$EV/${CRATE}_sla.txt" > "$EV/${CRATE}_diff.txt"; then
  echo "PASS $CRATE object-mode differential: $(wc -l < "$EV/${CRATE}_ocaml.txt") lines, 0 diff" | tee "$EV/${CRATE}_verdict.txt"
else
  echo "FAIL $CRATE object-mode differential" | tee "$EV/${CRATE}_verdict.txt"
  head -40 "$EV/${CRATE}_diff.txt"
  exit 1
fi
step "done"
