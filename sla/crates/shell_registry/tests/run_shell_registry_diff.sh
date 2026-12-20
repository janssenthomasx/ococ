#!/bin/bash
# shell_registry differential runner: SLA harness vs OCaml oracle
# (real lib/json.ml + lib/message.ml + lib/which_util.ml +
# lib/shell_select.ml + Pty face lib/pty.ml:35,59-92 + Tool_bash
# face lib/tool_bash.ml:300-301,699-739 + lib/shell_registry.ml).
set -u
ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
EVIDENCE="${EVIDENCE:-/tmp}"
TEST_SLA="$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe"
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export LD_LIBRARY_PATH="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/x86_64-linux-gnu${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
OCAMLRUN="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlrun"
WORK="$(mktemp -d /tmp/shell_registry_diff.XXXXXX)"
trap 'rm -rf "$WORK"' EXIT

# SLA side
"$TEST_SLA" --run-file "$ROOT/sla/crates/shell_registry/tests/shell_registry_harness.sla" \
  > "$EVIDENCE/shell_registry_sla_raw.txt" 2> "$EVIDENCE/shell_registry_sla_stderr.txt"
python3 - "$EVIDENCE/shell_registry_sla_raw.txt" "$EVIDENCE/shell_registry_sla.txt" << 'PY'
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

# OCaml oracle side
cp "$ROOT/lib/json.ml" "$WORK/json.ml"
cp "$ROOT/lib/message.ml" "$WORK/message.ml"
cp "$ROOT/lib/which_util.ml" "$WORK/which_util.ml"
cp "$ROOT/lib/shell_select.ml" "$WORK/shell_select.ml"
{ sed -n '35p' "$ROOT/lib/pty.ml"; sed -n '59,85p' "$ROOT/lib/pty.ml"; } > "$WORK/pty.ml"
{ sed -n '300,301p' "$ROOT/lib/tool_bash.ml"; sed -n '699,738p' "$ROOT/lib/tool_bash.ml"; } > "$WORK/tool_bash.ml"
cp "$ROOT/lib/shell_registry.ml" "$WORK/shell_registry.ml"
cp "$ROOT/sla/crates/shell_registry/tests/shell_registry_oracle.ml" "$WORK/oracle.ml"
# shell_select's uname_field external (lib/pty_stubs.c:240) needs a
# C primitive at bytecode link time; provide the same uname(2) face.
cat > "$WORK/uname_stub.c" << 'CEOF'
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <sys/utsname.h>
CAMLprim value ocaml_uname_field(value which) {
  CAMLparam1(which);
  struct utsname uts;
  const char *field = "";
  if (uname(&uts) == 0) {
    switch (Int_val(which)) {
    case 0: field = uts.sysname; break;
    case 1: field = uts.machine; break;
    case 2: field = uts.release; break;
    default: break;
    }
  }
  CAMLreturn(caml_copy_string(field));
}
CEOF
(cd "$WORK" && "$OCAMLC" -custom -thread -o oracle unix.cma threads.cma json.ml message.ml which_util.ml shell_select.ml pty.ml tool_bash.ml shell_registry.ml oracle.ml uname_stub.c) \
  > "$EVIDENCE/shell_registry_oracle_build.log" 2>&1
if [ ! -x "$WORK/oracle" ]; then
  echo "shell_registry differential: ORACLE BUILD FAILED"
  tail -20 "$EVIDENCE/shell_registry_oracle_build.log"
  exit 1
fi
"$WORK/oracle" > "$EVIDENCE/shell_registry_ocaml.txt" 2> "$EVIDENCE/shell_registry_ocaml_stderr.txt"

if [ ! -s "$EVIDENCE/shell_registry_sla.txt" ] || [ ! -s "$EVIDENCE/shell_registry_ocaml.txt" ]; then
  echo "shell_registry differential: FAIL (empty side output)"
  grep -v 'fn-size-guard' "$EVIDENCE/shell_registry_sla_stderr.txt" | head -10
  cat "$EVIDENCE/shell_registry_ocaml_stderr.txt" | head -10
  exit 1
fi
if diff -u "$EVIDENCE/shell_registry_ocaml.txt" "$EVIDENCE/shell_registry_sla.txt" > "$EVIDENCE/shell_registry_diff.txt"; then
  N=$(wc -l < "$EVIDENCE/shell_registry_ocaml.txt")
  echo "shell_registry differential: PASS ($N canonical lines, 0 diff)"
else
  echo "shell_registry differential: FAIL"
  head -80 "$EVIDENCE/shell_registry_diff.txt"
  exit 1
fi
