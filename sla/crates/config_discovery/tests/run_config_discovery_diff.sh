#!/usr/bin/env bash
# Differential run: OCaml Config_discovery vs SLA config_discovery.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
OCAMLRUN="${OCAMLRUN:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlrun}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml/stublibs}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence-i}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp lib/global_paths.ml lib/config_discovery.ml sla/crates/config_discovery/tests/config_discovery_oracle.ml "$WORK/"
"$OCAMLC" -I "$WORK" -o "$WORK/oracle" unix.cma "$WORK/global_paths.ml" "$WORK/config_discovery.ml" "$WORK/config_discovery_oracle.ml"

FIX="$EVIDENCE/fix"
rm -rf "$FIX"
mkdir -p "$FIX/home/.config/opencode" "$FIX/home/.claude" "$FIX/home/.agents"
mkdir -p "$FIX/proj/a/b/c" "$FIX/proj/.opencode" "$FIX/proj/.claude" "$FIX/proj/a/.agents" "$FIX/elsewhere/opencode-dir"
touch "$FIX/proj/a/.opencode" "$FIX/proj/a/opencode.json" "$FIX/proj/opencode.jsonc" "$FIX/home/.config/opencode/opencode.json"
ln -s "$FIX/proj/a" "$FIX/proj/linkdir"
ln -s "$FIX/elsewhere/opencode-dir" "$FIX/proj/b-link"
mkdir -p "$FIX/proj/b"
ln -s "$FIX/elsewhere/opencode-dir" "$FIX/proj/b/.opencode"
ln -s "$FIX/proj/nowhere" "$FIX/proj/dangling"
ln -s "$FIX/proj/loop2" "$FIX/proj/loop1"
ln -s "$FIX/proj/loop1" "$FIX/proj/loop2"
ln -s "$FIX/proj/nowhere-claude" "$FIX/proj/a/.claude"

(cd "$FIX/proj" && FIXDIR="$FIX" "$OCAMLRUN" "$WORK/oracle") > "$EVIDENCE/config_discovery_ocaml.txt"

: > "$EVIDENCE/config_discovery_sla.txt"
for part in p1 p2a p2b p3a p3b; do
if [ -s "$EVIDENCE/config_discovery_sla_${part}.txt" ]; then cat "$EVIDENCE/config_discovery_sla_${part}.txt" >> "$EVIDENCE/config_discovery_sla.txt"; continue; fi # SKIP_DONE
FIXDIR="$FIX" "$SLA_TEST_SLA" --run-file sla/crates/config_discovery/tests/config_discovery_harness_${part}.sla > "$EVIDENCE/config_discovery_sla_raw_${part}.txt" 2> "$EVIDENCE/config_discovery_sla_stderr_${part}.txt"
python3 - "$EVIDENCE/config_discovery_sla_raw_${part}.txt" "$EVIDENCE/config_discovery_sla_${part}.txt" <<'PY'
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
cat "$EVIDENCE/config_discovery_sla_${part}.txt" >> "$EVIDENCE/config_discovery_sla.txt"
done

sed -E 's|/tmp/tmp\.[A-Za-z0-9]+|FIXROOT|g' "$EVIDENCE/config_discovery_ocaml.txt" > "$EVIDENCE/config_discovery_ocaml_norm.txt"
sed -E 's|/tmp/tmp\.[A-Za-z0-9]+|FIXROOT|g' "$EVIDENCE/config_discovery_sla.txt" > "$EVIDENCE/config_discovery_sla_norm.txt"
if diff -u "$EVIDENCE/config_discovery_ocaml_norm.txt" "$EVIDENCE/config_discovery_sla_norm.txt" > "$EVIDENCE/config_discovery_diff.txt"; then
  echo "config_discovery differential: PASS ($(wc -l < "$EVIDENCE/config_discovery_ocaml.txt") canonical lines, 0 diff)"
else
  echo "config_discovery differential: FAIL"
  cat "$EVIDENCE/config_discovery_diff.txt"
  exit 1
fi
