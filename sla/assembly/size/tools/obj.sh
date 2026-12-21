#!/usr/bin/env bash
# obj.sh <tag> <unit.sa> <sa> : object mode + runtime object, COMDAT helper dedupe check
set -u; tag=$1; U=$2; SA=$3; o=obj
python3 - "$U" "$o/$tag.runtime.sa" <<'PYEOF'
import re, sys
src = open(sys.argv[1]).read(); externs, seen = [], set()
for line in src.splitlines():
    if line.startswith("@extern "):
        name = line.split("(")[0].split()[-1]
        if name not in seen: seen.add(name); externs.append(line)
m = re.search(r"@main\(\)\s*->\s*(\w+)", src); sig = m.group(1) if m else "void"
open(sys.argv[2], "w").write("\n".join(["@extern main() -> "+sig] + externs) + "\n")
PYEOF
$SA build-asm --fn-size-error 600000 $o/$tag.runtime.sa --runtime -o $o/$tag.runtime.s 2>/dev/null || { echo RT FAIL; exit 1; }
sed -i -E "s/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 268435456/" $o/$tag.runtime.s
x86_64-linux-gnu-as -o $o/$tag.runtime.o $o/$tag.runtime.s
$SA build-asm --fn-size-error 600000 $U --object -o $o/$tag.unit.s 2>/dev/null || { echo OBJ FAIL; exit 1; }
x86_64-linux-gnu-as -o $o/$tag.unit.o $o/$tag.unit.s 2>/dev/null
x86_64-linux-gnu-ld -o $o/$tag.bin $o/$tag.unit.o $o/$tag.runtime.o || { echo LINK FAIL; exit 1; }
(ulimit -s unlimited; timeout 120 qemu-x86_64 -s 1073741824 $o/$tag.bin > $o/$tag.out 2>$o/$tag.err; echo "rc=$?")
echo "comdat groups: $(x86_64-linux-gnu-readelf -g $o/$tag.unit.o | grep -c 'COMDAT group')"
# dedupe: helpers again in a separate object
awk '/\.pushsection .text.sa_f___sla_/{p=1} p{print} /\.popsection/{p=0}' $o/$tag.unit.s > $o/$tag.helpers.s
sed -i '1i\    .intel_syntax noprefix' $o/$tag.helpers.s
x86_64-linux-gnu-as -o $o/$tag.helpers.o $o/$tag.helpers.s 2>&1 | grep -v Warn | head -3
x86_64-linux-gnu-ld -o $o/$tag.dup.bin $o/$tag.helpers.o $o/$tag.unit.o $o/$tag.runtime.o && echo "dup-link OK" || echo "dup-link FAIL"
(ulimit -s unlimited; timeout 120 qemu-x86_64 -s 1073741824 $o/$tag.dup.bin > $o/$tag.dup.out 2>/dev/null; echo "dup rc=$?")
