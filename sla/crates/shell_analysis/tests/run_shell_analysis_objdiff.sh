#!/usr/bin/env bash
# shell_analysis whole/object differential. The oracle
# compiles the real lib/shell_analysis.ml with the verbatim
# Permission.wildcard_match extract from oracle_src/ and
# dumps scan/scan_powershell/parse/requests/shell_name
# results over the case list; the SLA harness mirrors it
# case for case and is compiled natively in both whole and
# object mode (dump-sa -> bear build-asm -> as/ld -> run).
# The oracle reads the real /etc/passwd and environment;
# the same tables are injected into the harness as
# SA_PASSWD / SA_ENV specs.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/shell_analysis"
SIBLING="$(dirname "$REPO_ROOT")"
EVIDENCE="${EVIDENCE:-$SIBLING/ae4-evidence-shell_analysis}"
# Toolchain resolution: explicit env wins (TEST_SLA/SA/
# OCAMLC/OCAMLRUN/SA_STD_PATH), then sibling toolchain
# trees next to this repo, then PATH. No machine-specific
# absolute defaults beyond the sibling layout.
pick() { # pick ENVVAL CANDIDATE... FALLBACK
  if [ -n "$1" ]; then echo "$1"; return; fi
  shift
  for c in "$@"; do if [ -e "$c" ]; then echo "$c"; return; fi; done
}
TEST_SLA="$(pick "${TEST_SLA:-}" "$SIBLING/sla-frontend/_build/default/test/test_sla.exe" "test_sla")"
SA="$(pick "${SA:-}" "$SIBLING/bear-sa/_build/default/bin/main.exe" "sa")"
OCAMLC="$(pick "${OCAMLC:-}" "$SIBLING/toolchain142/usr/bin/ocamlc" "ocamlc")"
OCAMLRUN="$(pick "${OCAMLRUN:-}" "$SIBLING/toolchain142/usr/bin/ocamlrun" "ocamlrun")"
if [ -d "$SIBLING/toolchain142/usr/lib/ocaml" ]; then
  export OCAMLLIB="${OCAMLLIB:-$SIBLING/toolchain142/usr/lib/ocaml}"
  export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
fi
if [ -z "${SA_STD_PATH:-}" ] && [ -d "$SIBLING/sci-std" ]; then SA_STD_PATH="$SIBLING/sci-std"; fi
export SA_STD_PATH="${SA_STD_PATH:-}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

# Host tables: passwd rows exactly as passwd_homes parses
# them (name/home non-empty), env vars the cases read.
SA_PASSWD="$(python3 - <<'PYEOF'
rows = []
try:
    with open("/etc/passwd") as f:
        for line in f:
            parts = line.rstrip("\n").split(":")
            if len(parts) >= 6 and parts[0] and parts[5]:
                assert ";" not in parts[0] + parts[5] and "=" not in parts[0]
                rows.append(parts[0] + "=" + parts[5])
except OSError:
    pass
print(";".join(rows))
PYEOF
)"
export SA_TEST_DIR="/env/testdir"
export SA_EMPTY=""
SA_ENV="SA_TEST_DIR=/env/testdir;SA_EMPTY=;HOME=${HOME:-};TEMP=${TEMP:-}"
export SA_PASSWD SA_ENV

step "build oracle"
for f in permission shell_analysis; do
  cp "$CRATE/tests/oracle_src/$f.ml" "$WORK/"
done
cp "$CRATE/tests/oracle_shell_analysis.ml" "$WORK/"
timeout 120 "$OCAMLC" -I "$WORK" -o "$WORK/oracle" \
  "$WORK/permission.ml" "$WORK/shell_analysis.ml" \
  "$WORK/oracle_shell_analysis.ml" \
  > "$EVIDENCE/shell_analysis_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/shell_analysis_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/shell_analysis_ocaml.txt" \
  2> "$EVIDENCE/shell_analysis_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/shell_analysis_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/shell_analysis_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/shell_analysis_harness.sla" \
  > "$WORK/unit.sa" 2> "$EVIDENCE/shell_analysis_dump.err" \
  || { echo "DUMP FAILED"; tail -20 "$EVIDENCE/shell_analysis_dump.err"; exit 1; }

# Object mode links against a separately built runtime
# object (externs harvested from unit.sa, as in auth_login).
python3 - "$WORK/unit.sa" "$WORK/runtime.sa" <<'PYEOF'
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
PYEOF
rkey=$(sha256sum "$WORK/runtime.sa" | cut -c1-16)
if [ ! -f "$EVIDENCE/runtime_${rkey}.o" ]; then
  step "build runtime $rkey"
  timeout 180 "$SA" build-asm "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
    && sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 1800000000/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi

for mode in whole object; do
  step "build-asm $mode"
  if [ "$mode" = object ]; then
    timeout 180 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit_$mode.s" \
      2> "$EVIDENCE/shell_analysis_build_$mode.err" \
      || { echo "BUILD $mode FAILED"; grep -v warning "$EVIDENCE/shell_analysis_build_$mode.err" | tail -8; exit 1; }
  else
    timeout 180 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit_$mode.s" \
      2> "$EVIDENCE/shell_analysis_build_$mode.err" \
      || { echo "BUILD $mode FAILED"; grep -v warning "$EVIDENCE/shell_analysis_build_$mode.err" | tail -8; exit 1; }
  fi
  sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 1800000000/' "$WORK/unit_$mode.s"
  as -o "$WORK/unit_$mode.o" "$WORK/unit_$mode.s" || { echo "ASM $mode FAILED"; exit 1; }
  if [ "$mode" = object ]; then
    ld -o "$WORK/unit_$mode.bin" "$WORK/unit_$mode.o" "$EVIDENCE/runtime_${rkey}.o" \
      || { echo "LINK $mode FAILED"; exit 1; }
  else
    ld -o "$WORK/unit_$mode.bin" "$WORK/unit_$mode.o" \
      || { echo "LINK $mode FAILED"; exit 1; }
  fi
  step "native run $mode"
  (ulimit -s unlimited; timeout 180 "$WORK/unit_$mode.bin" \
    > "$EVIDENCE/shell_analysis_sla_$mode.txt" 2> "$EVIDENCE/shell_analysis_run_$mode.err") \
    || { echo "RUN $mode FAILED"; tail -5 "$EVIDENCE/shell_analysis_run_$mode.err"; exit 1; }
  step "sla $mode lines: $(wc -l < "$EVIDENCE/shell_analysis_sla_$mode.txt")"
  if diff -u "$EVIDENCE/shell_analysis_ocaml.txt" "$EVIDENCE/shell_analysis_sla_$mode.txt" \
      > "$EVIDENCE/shell_analysis_diff_$mode.txt"; then
    echo "PASS shell_analysis $mode-mode differential: $(wc -l < "$EVIDENCE/shell_analysis_ocaml.txt") lines, 0 diff" \
      | tee "$EVIDENCE/shell_analysis_verdict_$mode.txt"
  else
    echo "FAIL shell_analysis $mode-mode differential" \
      | tee "$EVIDENCE/shell_analysis_verdict_$mode.txt"
    head -80 "$EVIDENCE/shell_analysis_diff_$mode.txt"
    exit 1
  fi
done
step "done"
