#!/usr/bin/env bash
# responses_ws differential: OCaml original
# (lib/responses_ws.ml, Provider_transport/Sqrequest replaced
# by tests/*_stub.ml, execute scenarios against the fake
# sqrequest host) vs SLA port, interpreted (--run-file) and
# native whole (dump-sa -> build-asm -> as/ld).
# Exit 0 iff native canonical output is identical to the
# oracle; the interpreted diff is reported too (SKIP_INTERP=1
# skips it). Env: REPO_ROOT, OCAMLC, OCAMLRUN, TEST_SLA, SA,
# EVIDENCE. OCAMLC/OCAMLRUN default to the house toolchain
# ($HOME/workspace/toolchain-ocaml-4.14.1) when present, else
# PATH; bytecode is always run through OCAMLRUN explicitly
# (oracle and, via a wrapper, the fake host), never through
# the shebang baked in by ocamlc, which may not exist here.
set -u
CRATE="$(cd "$(dirname "$0")/.." && pwd)"
if [ -z "${REPO_ROOT:-}" ]; then
  if [ -d "$CRATE/../../wt-sla-ac/lib" ]; then
    REPO_ROOT="$(cd "$CRATE/../../wt-sla-ac" && pwd)"
  else
    REPO_ROOT="$(cd "$CRATE/../../.." && pwd)"
  fi
fi
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
if [ -z "${OCAMLC:-}" ]; then
  if [ -x "$HOME_TC/bin/ocamlc.opt" ]; then
    OCAMLC="$HOME_TC/bin/ocamlc.opt"
  elif command -v ocamlc >/dev/null 2>&1; then
    OCAMLC="$(command -v ocamlc)"
  else
    OCAMLC=/usr/bin/ocamlc
  fi
fi
if [ -z "${OCAMLRUN:-}" ]; then
  if [ -x "$HOME_TC/bin/ocamlrun" ]; then
    OCAMLRUN="$HOME_TC/bin/ocamlrun"
  elif [ -x "$(dirname "$OCAMLC")/ocamlrun" ]; then
    OCAMLRUN="$(dirname "$OCAMLC")/ocamlrun"
  elif command -v ocamlrun >/dev/null 2>&1; then
    OCAMLRUN="$(command -v ocamlrun)"
  else
    OCAMLRUN=/usr/bin/ocamlrun
  fi
fi
if [ -d "$HOME_TC/lib/ocaml" ]; then
  export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
  export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
fi
TEST_SLA="${TEST_SLA:-$HOME/workspace/bear-ocaml/wt-sla-9406/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/bear-ocaml/wt-wide/_build/default/bin/main.exe}"
EVIDENCE="${EVIDENCE:-$(mktemp -d)}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
echo "evidence: $EVIDENCE"

cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/responses_ws.ml" "$WORK/"
cp "$CRATE/tests/provider_transport_stub.ml" "$WORK/provider_transport.ml"
cp "$CRATE/tests/sqrequest_stub.ml" "$WORK/sqrequest.ml"
cp "$CRATE/tests/responses_ws_oracle.ml" "$CRATE/tests/fake_sqrequest.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/provider_transport.ml" "$WORK/sqrequest.ml" \
  "$WORK/responses_ws.ml" "$WORK/responses_ws_oracle.ml" \
  > "$EVIDENCE/oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/oracle_build.log"; exit 1; }
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/fake_sqrequest.byte" \
  unix.cma threads.cma "$WORK/fake_sqrequest.ml" \
  >> "$EVIDENCE/oracle_build.log" 2>&1 \
  || { echo "FAKE HOST BUILD FAILED"; tail -20 "$EVIDENCE/oracle_build.log"; exit 1; }
printf '#!/bin/sh\nexec "%s" "%s" "$@"\n' \
  "$OCAMLRUN" "$WORK/fake_sqrequest.byte" > "$WORK/fake_sqrequest"
chmod +x "$WORK/fake_sqrequest"
FAKE_SCRIPT="$WORK/script.txt" FAKE_STATE="$WORK/state.txt" \
FAKE_RECEIVED="$WORK/received.txt" FAKE_SQREQUEST_BIN="$WORK/fake_sqrequest" \
FAKE_SQREQUEST="$WORK/fake_sqrequest" \
  timeout 600 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/ocaml.txt" 2> "$EVIDENCE/oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/oracle_err.log"; exit 1; }
echo "oracle lines: $(wc -l < "$EVIDENCE/ocaml.txt")"

timeout 180 "$TEST_SLA" --dump-sa "$CRATE/tests/responses_ws_harness.sla" \
  > "$WORK/unit.sa" 2> "$EVIDENCE/dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/dump.err"; exit 1; }
timeout 300 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" \
  > "$EVIDENCE/build.log" 2>&1 \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/build.log"; exit 1; }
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
  echo "PASS responses_ws native whole differential: $(wc -l < "$EVIDENCE/ocaml.txt") lines, 0 diff"
else
  echo "FAIL responses_ws native whole differential"
  head -80 "$EVIDENCE/diff_native.txt"
  status=1
fi

if [ "${SKIP_INTERP:-0}" != "1" ]; then
  if timeout 900 "$TEST_SLA" --run-file \
      "$CRATE/tests/responses_ws_harness.sla" \
      > "$EVIDENCE/sla_interp_raw.txt" 2> "$EVIDENCE/interp.err"; then
    python3 - "$EVIDENCE/sla_interp_raw.txt" "$EVIDENCE/sla_interp.txt" <<'PY'
import sys
raw = open(sys.argv[1], "rb").read().decode("utf-8", "surrogateescape")
marker = "stdout: "
pos = raw.find(marker)
if pos < 0:
    sys.exit("no stdout marker in runner output")
body = raw[pos + len(marker):]
if body.endswith("\n"):
    body = body[:-1]
out = []
i = 0
while i < len(body):
    c = body[i]
    if c == "\\" and i + 1 < len(body):
        n = body[i + 1]
        if n == "n":
            out.append("\n"); i += 2; continue
        if n == "t":
            out.append("\t"); i += 2; continue
        if n == "\\":
            out.append("\\"); i += 2; continue
        if n == '"':
            out.append('"'); i += 2; continue
        if n == "r":
            out.append("\r"); i += 2; continue
    out.append(c); i += 1
open(sys.argv[2], "w", encoding="utf-8", newline="").write("".join(out))
PY
    if diff -u "$EVIDENCE/ocaml.txt" "$EVIDENCE/sla_interp.txt" \
        > "$EVIDENCE/diff_interp.txt"; then
      echo "PASS responses_ws interpreted differential: 0 diff"
    else
      echo "FAIL responses_ws interpreted differential"
      head -80 "$EVIDENCE/diff_interp.txt"
      status=1
    fi
  else
    echo "INTERP RUN FAILED/TIMEOUT (see $EVIDENCE/interp.err)"
    status=1
  fi
fi
exit $status
