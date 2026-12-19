#!/usr/bin/env bash
# Differential run: OCaml Global_paths vs SLA global_paths.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence-i}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp lib/global_paths.ml sla/crates/global_paths/tests/global_paths_oracle.ml "$WORK/"
"$OCAMLC" -I "$WORK" -o "$WORK/oracle" unix.cma "$WORK/global_paths.ml" "$WORK/global_paths_oracle.ml"
mkdir -p "$WORK/fix/cwd"
PASSWD_HOME="$(python3 -c 'import os,pwd; print(pwd.getpwuid(os.getuid()).pw_dir)')"
(cd "$WORK/fix/cwd" && FIXDIR="$WORK/fix" "$WORK/oracle") > "$EVIDENCE/global_paths_ocaml.txt"

FIXDIR="$WORK/fix" PASSWD_HOME="$PASSWD_HOME" "$SLA_TEST_SLA" --run-file sla/crates/global_paths/tests/global_paths_harness.sla > "$EVIDENCE/global_paths_sla_raw.txt" 2> "$EVIDENCE/global_paths_sla_stderr.txt"
python3 - "$EVIDENCE/global_paths_sla_raw.txt" "$EVIDENCE/global_paths_sla.txt" "$WORK/fix/gp_sla" <<'PY'
import os, sys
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
text = "".join(out)
lines = [l for l in text.split("\n") if l != "ensure_done=1" and l != ""]
root = sys.argv[3]
dirs = []
for dirpath, dirnames, _ in os.walk(root):
    for d in dirnames:
        dirs.append(os.path.relpath(os.path.join(dirpath, d), root))
dirs.sort()
lines.append("ensure_dirs=" + ";".join(dirs))
open(sys.argv[2], "w", encoding="utf-8", newline="").write("\n".join(lines) + "\n")
PY

if diff -u "$EVIDENCE/global_paths_ocaml.txt" "$EVIDENCE/global_paths_sla.txt" > "$EVIDENCE/global_paths_diff.txt"; then
  echo "global_paths differential: PASS ($(wc -l < "$EVIDENCE/global_paths_ocaml.txt") canonical lines, 0 diff)"
else
  echo "global_paths differential: FAIL"
  cat "$EVIDENCE/global_paths_diff.txt"
  exit 1
fi
