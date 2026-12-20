#!/usr/bin/env bash
# server_media differential: OCaml original
# (lib/server_media.ml, Http_server/Protocol/Message/
# Sqlite_store replaced by tests/oracle_*_stub surfaces with
# deterministic event ids and a scripted DB host) vs SLA
# port, interpreted (--run-file) and native whole
# (dump-sa -> build-asm -> as/ld). The native build is
# serial single-unit with SA_NO_INLINE=1 (the AD
# build-asm wall fix, relay 74229).
# Exit 0 iff native canonical output is identical to the
# oracle; the interpreted diff is reported too
# (SKIP_INTERP=1 skips it). Env: REPO_ROOT, OCAMLC,
# OCAMLRUN, TEST_SLA, SA, EVIDENCE.
set -u
CRATE="$(cd "$(dirname "$0")/.." && pwd)"
if [ -z "${REPO_ROOT:-}" ]; then
  if [ -d "$CRATE/../../wt-sla-ac/lib" ]; then
    REPO_ROOT="$(cd "$CRATE/../../wt-sla-ac" && pwd)"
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
SA="${SA:-$HOME/workspace/bear-ocaml/wt-wide/_build/default/bin/main.exe}"
EVIDENCE="${EVIDENCE:-$(mktemp -d)}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
echo "evidence: $EVIDENCE"

cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/server_media.ml" "$WORK/"
cp "$CRATE/tests/oracle_http_server.ml" "$WORK/http_server.ml"
cp "$CRATE/tests/oracle_protocol.ml" "$WORK/protocol.ml"
cp "$CRATE/tests/oracle_message.ml" "$WORK/message.ml"
cp "$CRATE/tests/oracle_sqlite_store.ml" "$WORK/sqlite_store.ml"
cp "$CRATE/tests/server_media_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/message.ml" "$WORK/protocol.ml" \
  "$WORK/http_server.ml" "$WORK/sqlite_store.ml" \
  "$WORK/server_media.ml" "$WORK/server_media_oracle.ml" \
  > "$EVIDENCE/oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/ocaml.txt" \
  2> "$EVIDENCE/oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/oracle_err.log"; exit 1; }
echo "oracle lines: $(wc -l < "$EVIDENCE/ocaml.txt")"

timeout 180 "$TEST_SLA" --dump-sa "$CRATE/tests/server_media_harness.sla" \
  > "$WORK/unit.sa" 2> "$EVIDENCE/dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/dump.err"; exit 1; }
echo "unit.sa lines: $(wc -l < "$WORK/unit.sa")"
SA_NO_INLINE=1 timeout 300 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" \
  > "$EVIDENCE/build.log" 2>&1 \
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
  echo "PASS server_media native whole differential: $(wc -l < "$EVIDENCE/ocaml.txt") lines, 0 diff"
else
  echo "FAIL server_media native whole differential"
  head -80 "$EVIDENCE/diff_native.txt"
  status=1
fi

if [ "${SKIP_INTERP:-0}" != "1" ]; then
  if timeout 900 "$TEST_SLA" --run-file \
      "$CRATE/tests/server_media_harness.sla" \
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
      echo "PASS server_media interpreted differential: 0 diff"
    else
      echo "FAIL server_media interpreted differential"
      head -80 "$EVIDENCE/diff_interp.txt"
      status=1
    fi
  else
    echo "INTERP RUN FAILED/TIMEOUT (see $EVIDENCE/interp.err)"
    status=1
  fi
fi
exit $status
