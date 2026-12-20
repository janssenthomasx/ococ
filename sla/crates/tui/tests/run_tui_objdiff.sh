#!/usr/bin/env bash
# tui whole+object differential. The oracle compiles the real
# lib/tui.ml with lib/tui_theme.ml, lib/tui_util.ml,
# lib/session.ml, lib/message.ml, lib/json.ml verbatim and a
# scripted Notty_unix.winsize surface from oracle_src/, builds
# a fixed filesystem fixture under /tmp/ae5-tui-oracle and
# dumps placeholder/label/logo/prompt/footer/message/render/
# step/terminal_size/read_key results, plus Tui.run over piped
# stdin (lines1..3) and over a pty (tty1..3, driven below);
# the SLA harness mirrors it case for case over the host table
# for the same tree and is compiled natively in both whole
# mode (dump-sa -> bear build-asm -> as/ld -> run) and object
# mode (build-asm --object + runtime object).
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tui"
SIBLING="$(dirname "$REPO_ROOT")"
EVIDENCE="${EVIDENCE:-$SIBLING/ae5-evidence-tui}"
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

step "build oracle"
for f in json message session tui_theme tui_util notty_unix tui; do
  cp "$CRATE/tests/oracle_src/$f.ml" "$WORK/"
done
cp "$CRATE/tests/oracle_tui.ml" "$WORK/"
timeout 180 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/message.ml" "$WORK/session.ml" \
  "$WORK/tui_theme.ml" "$WORK/tui_util.ml" "$WORK/notty_unix.ml" \
  "$WORK/tui.ml" "$WORK/oracle_tui.ml" \
  > "$EVIDENCE/tui_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/tui_oracle_build.log"; exit 1; }
timeout 180 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/tui_ocaml.txt" \
  2> "$EVIDENCE/tui_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/tui_oracle_err.log"; exit 1; }
step "oracle main lines: $(wc -l < "$EVIDENCE/tui_ocaml.txt")"

step "oracle run lines modes"
printf 'hello\n\n  spaced  \nlast-no-newline' \
  | timeout 60 "$OCAMLRUN" "$WORK/oracle" lines1 \
  | sed 's/^/run_lines1./' >> "$EVIDENCE/tui_ocaml.txt"
[ "${PIPESTATUS[1]}" -eq 0 ] || { echo "ORACLE lines1 FAILED"; exit 1; }
printf '\r\n\ttabbed\t\r\n   \n' \
  | timeout 60 "$OCAMLRUN" "$WORK/oracle" lines2 \
  | sed 's/^/run_lines2./' >> "$EVIDENCE/tui_ocaml.txt"
[ "${PIPESTATUS[1]}" -eq 0 ] || { echo "ORACLE lines2 FAILED"; exit 1; }
printf '' \
  | timeout 60 "$OCAMLRUN" "$WORK/oracle" lines3 \
  | sed 's/^/run_lines3./' >> "$EVIDENCE/tui_ocaml.txt"
[ "${PIPESTATUS[1]}" -eq 0 ] || { echo "ORACLE lines3 FAILED"; exit 1; }

step "oracle run tty modes (pty)"
ORACLE_BIN="$WORK/oracle" OCAMLRUN_BIN="$OCAMLRUN" timeout 120 python3 - \
  >> "$EVIDENCE/tui_ocaml.txt" 2> "$EVIDENCE/tui_tty_err.log" <<'PYEOF' \
  || { echo "ORACLE TTY FAILED"; tail -5 "$EVIDENCE/tui_tty_err.log"; exit 1; }
import os, pty, select, sys, time

oracle = os.environ["ORACLE_BIN"]
ocamlrun = os.environ["OCAMLRUN_BIN"]

def esc(data):
    out = []
    for c in data:
        if c == 92: out.append("\\\\")
        elif c == 10: out.append("\\n")
        elif c == 13: out.append("\\r")
        elif c == 9: out.append("\\t")
        elif c < 32 or c > 126: out.append("\\x%02x" % c)
        else: out.append(chr(c))
    return "".join(out)

def run_tty(n, keys, cols, lines):
    env = dict(os.environ, COLUMNS=str(cols), LINES=str(lines),
               HOME="/home/tester", TERM="xterm")
    pid, fd = pty.fork()
    if pid == 0:
        os.execve(ocamlrun, [ocamlrun, oracle, "tty%d" % n], env)
    out = b""
    sent = False
    deadline = time.time() + 30
    status = None
    while time.time() < deadline:
        r, _, _ = select.select([fd], [], [], 0.5)
        if fd in r:
            try:
                data = os.read(fd, 65536)
            except OSError:
                data = b""
            if data:
                out += data
                if not sent and b"[?1049h" in out:
                    if keys:
                        os.write(fd, keys)
                    sent = True
        wpid, st = os.waitpid(pid, os.WNOHANG)
        if wpid == pid:
            status = st
            while True:
                r, _, _ = select.select([fd], [], [], 0.2)
                if fd not in r:
                    break
                try:
                    data = os.read(fd, 65536)
                except OSError:
                    break
                if not data:
                    break
                out += data
            break
    if status is None:
        os.kill(pid, 9)
        os.waitpid(pid, 0)
        sys.stderr.write("tty%d timed out\n" % n)
        sys.exit(1)
    # placeholder example is random in the oracle (Random
    # self_init) and may be truncated at narrow widths:
    # normalize the whole placeholder line span both sides.
    import re
    out = re.sub(rb"Ask anything[^\n]*",
                 b"Ask anything\xe2\x80\xa6 \"PH\"", out)
    out = re.sub(rb"Run a command[^\n]*",
                 b"Run a command\xe2\x80\xa6 \"PH\"", out)
    out = out.replace(b"\r\n", b"\n")
    print("run_tty%d.capture=%s" % (n, esc(out)))

run_tty(1, b"hi\r\x03", 80, 24)
run_tty(2, b"!\x1bls\r\x04", 40, 12)
run_tty(3, b"", 80, 24)
PYEOF
step "oracle lines: $(wc -l < "$EVIDENCE/tui_ocaml.txt")"

step "dump-sa"
timeout 180 "$TEST_SLA" --dump-sa "$CRATE/tests/tui_harness.sla" \
  > "$WORK/unit.sa" 2> "$EVIDENCE/tui_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/tui_dump.err"; exit 1; }

step "build-asm whole"
timeout 300 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit_whole.s" \
  2> "$EVIDENCE/tui_build_whole.err" \
  || { echo "WHOLE BUILD FAILED"; grep -v warning "$EVIDENCE/tui_build_whole.err" | tail -8; exit 1; }
sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 2100000000/' "$WORK/unit_whole.s"
as -o "$WORK/unit_whole.o" "$WORK/unit_whole.s" && ld -o "$WORK/unit_whole.bin" "$WORK/unit_whole.o" \
  || { echo "WHOLE LINK FAILED"; exit 1; }
step "native run whole"
(ulimit -s unlimited; timeout 180 "$WORK/unit_whole.bin" \
  > "$EVIDENCE/tui_sla_whole.txt" 2> "$EVIDENCE/tui_run_whole.err") \
  || { echo "WHOLE RUN FAILED"; tail -5 "$EVIDENCE/tui_run_whole.err"; exit 1; }
step "sla whole lines: $(wc -l < "$EVIDENCE/tui_sla_whole.txt")"

step "build-asm object"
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
  timeout 300 "$SA" build-asm "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
    && sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 2100000000/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi
timeout 300 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit_object.s" \
  2> "$EVIDENCE/tui_build_object.err" \
  || { echo "OBJECT BUILD FAILED"; grep -v warning "$EVIDENCE/tui_build_object.err" | tail -8; exit 1; }
sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 2100000000/' "$WORK/unit_object.s"
as -o "$WORK/unit_object.o" "$WORK/unit_object.s" && ld -o "$WORK/unit_object.bin" "$WORK/unit_object.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "OBJECT LINK FAILED"; exit 1; }
step "native run object"
(ulimit -s unlimited; timeout 180 "$WORK/unit_object.bin" \
  > "$EVIDENCE/tui_sla_object.txt" 2> "$EVIDENCE/tui_run_object.err") \
  || { echo "OBJECT RUN FAILED"; tail -5 "$EVIDENCE/tui_run_object.err"; exit 1; }
step "sla object lines: $(wc -l < "$EVIDENCE/tui_sla_object.txt")"

fail=0
for mode in whole object; do
  if diff -u "$EVIDENCE/tui_ocaml.txt" "$EVIDENCE/tui_sla_${mode}.txt" \
      > "$EVIDENCE/tui_diff_${mode}.txt"; then
    echo "PASS tui ${mode}-mode differential: $(wc -l < "$EVIDENCE/tui_ocaml.txt") lines, 0 diff"
  else
    echo "FAIL tui ${mode}-mode differential"
    head -60 "$EVIDENCE/tui_diff_${mode}.txt"
    fail=1
  fi
done
if [ "$fail" -eq 0 ]; then
  echo "PASS tui whole+object differential: $(wc -l < "$EVIDENCE/tui_ocaml.txt") lines, 0 diff" \
    | tee "$EVIDENCE/tui_verdict.txt"
else
  echo "FAIL tui whole+object differential" \
    | tee "$EVIDENCE/tui_verdict.txt"
  exit 1
fi
step "done"
