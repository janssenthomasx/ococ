#!/usr/bin/env bash
# mini_live differential: OCaml original (lib/mini_live.ml
# whole, plus real lib/json.ml and lib/form_present.ml; other
# dependencies replaced by tests/oracle_* host faces with
# deterministic counters and scripted transport/runner) vs SLA
# port, native whole (dump-sa -> build-asm -> as/ld). The
# native build is serial single-unit with SA_NO_INLINE=1 (the
# AD build-asm wall fix). The harness is staged into a crates/
# layout because src/mini_live.sla imports
# ../../str_util and ../../form_present relative to its final
# sla/crates/mini_live home.
# Exit 0 iff native canonical output is identical to the
# oracle. The interpreted diff is opt-in (SKIP_INTERP=0):
# test_sla --run-file truncates stdout around 116KB, so the
# 4222-line canonical output cannot be compared whole that
# way (and it takes ~7.5 minutes). Env: REPO_ROOT, OCAMLC,
# OCAMLRUN,
# TEST_SLA, SA, EVIDENCE, SKIP_INTERP.
set -u
CRATE="$(cd "$(dirname "$0")/.." && pwd)"
if [ -z "${REPO_ROOT:-}" ]; then
  if [ -d "$CRATE/../wt-sla-ac/lib" ]; then
    REPO_ROOT="$(cd "$CRATE/../wt-sla-ac" && pwd)"
  else
    REPO_ROOT="$(cd "$CRATE/../../.." && pwd)"
  fi
fi
# Toolchain: house layout first, then bear's local toolchain.
TC_BIN=""
TC_LIB=""
for cand in "$HOME/workspace/toolchain-ocaml-4.14.1/root/usr" \
            "$HOME/workspace/bear-ocaml/toolchain/tc/usr"; do
  if [ -x "$cand/bin/ocamlc.opt" ] || [ -d "$cand/lib/ocaml" ]; then
    TC_LIB="$cand/lib/ocaml"
    if [ -x "$cand/bin/ocamlc.opt" ]; then TC_BIN="$cand/bin"; fi
    break
  fi
done
if [ -z "$TC_BIN" ] && [ -x "$HOME/workspace/bear-ocaml/toolchain/tcbin/ocamlc.opt" ]; then
  TC_BIN="$HOME/workspace/bear-ocaml/toolchain/tcbin"
fi
if [ -z "${OCAMLC:-}" ]; then
  if [ -n "$TC_BIN" ] && [ -x "$TC_BIN/ocamlc.opt" ]; then
    OCAMLC="$TC_BIN/ocamlc.opt"
  elif command -v ocamlc >/dev/null 2>&1; then
    OCAMLC="$(command -v ocamlc)"
  else
    OCAMLC=/usr/bin/ocamlc
  fi
fi
if [ -z "${OCAMLRUN:-}" ]; then
  if [ -n "$TC_BIN" ] && [ -x "$TC_BIN/ocamlrun" ]; then
    OCAMLRUN="$TC_BIN/ocamlrun"
  elif [ -x "$(dirname "$OCAMLC")/ocamlrun" ]; then
    OCAMLRUN="$(dirname "$OCAMLC")/ocamlrun"
  elif command -v ocamlrun >/dev/null 2>&1; then
    OCAMLRUN="$(command -v ocamlrun)"
  else
    OCAMLRUN=/usr/bin/ocamlrun
  fi
fi
if [ -n "$TC_LIB" ] && [ -d "$TC_LIB" ]; then
  export OCAMLLIB="${OCAMLLIB:-$TC_LIB}"
  export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
fi
TEST_SLA="${TEST_SLA:-$HOME/workspace/bear-ocaml/wt-sla-9406/_build/default/test/test_sla.exe}"
if [ -z "${SA:-}" ]; then
  SA="$HOME/workspace/bear-ocaml/ocaml-sci/_build/default/bin/main.exe"
  if [ ! -x "$SA" ]; then
    SA="$HOME/workspace/bear-ocaml/wt-wide/_build/default/bin/main.exe"
  fi
fi
EVIDENCE="${EVIDENCE:-$(mktemp -d)}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
echo "evidence: $EVIDENCE"

cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/form_present.ml" \
   "$REPO_ROOT/lib/mini_live.ml" "$WORK/"
for stub in message mini mini_service permission runner_routing \
            session session_execution session_runner tui_input \
            tui_util turn; do
  cp "$CRATE/tests/oracle_$stub.ml" "$WORK/$stub.ml"
done
cp "$CRATE/tests/mini_live_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/tui_util.ml" "$WORK/form_present.ml" \
  "$WORK/message.ml" "$WORK/session.ml" "$WORK/tui_input.ml" \
  "$WORK/permission.ml" "$WORK/mini.ml" "$WORK/mini_service.ml" \
  "$WORK/turn.ml" "$WORK/session_runner.ml" \
  "$WORK/runner_routing.ml" "$WORK/session_execution.ml" \
  "$WORK/mini_live.ml" "$WORK/mini_live_oracle.ml" \
  > "$EVIDENCE/oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/oracle_build.log"; exit 1; }
TZ=UTC timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/ocaml.txt" \
  2> "$EVIDENCE/oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/oracle_err.log"; exit 1; }
echo "oracle lines: $(wc -l < "$EVIDENCE/ocaml.txt")"

# Stage the crate in crates/ layout with its SLA deps.
mkdir -p "$WORK/crates"
cp -r "$CRATE" "$WORK/crates/mini_live"
for dep in str_util form_present json form_elicitation \
           float_bits_util; do
  ln -sfn "$REPO_ROOT/sla/crates/$dep" "$WORK/crates/$dep"
done
HARNESS="$WORK/crates/mini_live/tests/mini_live_harness.sla"
timeout 180 "$TEST_SLA" --dump-sa "$HARNESS" \
  > "$WORK/unit.sa" 2> "$EVIDENCE/dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/dump.err"; exit 1; }
echo "unit.sa lines: $(wc -l < "$WORK/unit.sa")"
SA_NO_INLINE=1 timeout 900 "$SA" build-asm "$WORK/unit.sa" \
  -o "$WORK/unit.s" > "$EVIDENCE/build.log" 2>&1 \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/build.log"; exit 1; }
# House objdiff pattern: the deep-copy glue exhausts the
# default 256MiB SA heap arena in this harness.
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" \
  && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" \
  > "$EVIDENCE/sla_native.txt" 2> "$EVIDENCE/native_run.err") \
  || { echo "NATIVE RUN FAILED"; tail -5 "$EVIDENCE/native_run.err"; exit 1; }
echo "native lines: $(wc -l < "$EVIDENCE/sla_native.txt")"

status=0
if diff -u "$EVIDENCE/ocaml.txt" "$EVIDENCE/sla_native.txt" \
    > "$EVIDENCE/diff_native.txt"; then
  echo "PASS mini_live native whole differential: $(wc -l < "$EVIDENCE/ocaml.txt") lines, 0 diff"
else
  echo "FAIL mini_live native whole differential"
  head -80 "$EVIDENCE/diff_native.txt"
  status=1
fi

if [ "${SKIP_INTERP:-1}" != "1" ]; then
  if timeout 900 "$TEST_SLA" --run-file "$HARNESS" \
      > "$EVIDENCE/sla_interp_raw.txt" 2> "$EVIDENCE/interp.err"; then
    python3 - "$EVIDENCE/sla_interp_raw.txt" "$EVIDENCE/sla_interp.txt" <<'PY'
import sys
raw = open(sys.argv[1], "rb").read()
marker = b"stdout: "
pos = raw.find(marker)
if pos < 0:
    sys.exit("no stdout marker in runner output")
body = raw[pos + len(marker):]
if body.endswith(b"\n"):
    body = body[:-1]
out = bytearray()
i = 0
while i < len(body):
    c = body[i]
    if c == 0x5c and i + 1 < len(body):
        n = body[i + 1:i + 2]
        if n == b"n":
            out.append(0x0a); i += 2; continue
        if n == b"t":
            out.append(0x09); i += 2; continue
        if n == b"\\":
            out.append(0x5c); i += 2; continue
        if n == b'"':
            out.append(0x22); i += 2; continue
        if n == b"r":
            out.append(0x0d); i += 2; continue
        if 0x30 <= body[i + 1] <= 0x39 and i + 3 < len(body):
            out.append(int(body[i + 1:i + 4], 10) & 0xff)
            i += 4; continue
    out.append(c); i += 1
open(sys.argv[2], "wb").write(bytes(out))
PY
    if diff -u "$EVIDENCE/ocaml.txt" "$EVIDENCE/sla_interp.txt" \
        > "$EVIDENCE/diff_interp.txt"; then
      echo "PASS mini_live interpreted differential: 0 diff"
    else
      echo "FAIL mini_live interpreted differential"
      head -80 "$EVIDENCE/diff_interp.txt"
      status=1
    fi
  else
    echo "INTERP RUN FAILED/TIMEOUT (see $EVIDENCE/interp.err)"
    status=1
  fi
fi
exit $status
