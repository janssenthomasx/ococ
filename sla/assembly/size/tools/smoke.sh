#!/bin/bash
# smoke.sh <binary>: --version/--help/run --help byte-compare against the OCaml original outputs (smoke_ref)
B=$1; R=/workspace/work/sla-size/full/smoke_ref; ok=0
for a in "--version" "--help" "run --help"; do n=$(echo $a | tr -d ' -'); timeout 60 qemu-x86_64 $B $a > /tmp/smoke.$n 2>&1; rc=$?
  if cmp -s $R/$n.txt /tmp/smoke.$n; then echo "SAME rc=$rc: $a ($(wc -c < /tmp/smoke.$n) B)"; else echo "DIFF rc=$rc: $a"; diff $R/$n.txt /tmp/smoke.$n | head -5; ok=1; fi; done; exit $ok
