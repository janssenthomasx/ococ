#!/usr/bin/env bash
# oracle_order.sh <crate> : build+run the OCaml oracle (ORDER-style runner) with OCaml 5.3
c=$1; C=/workspace/work/sla-size/ococ/sla/crates/$c; W=/tmp/or_$c; rm -rf $W; mkdir $W
cp $C/tests/oracle_src/*.ml $C/tests/oracle_$c.ml $W/ 2>/dev/null
sed -i -E 's/= "unix_/= "caml_unix_/' $W/*.ml; python3 /workspace/work/sla-size/tools/ocaml5_effect.py $W/*.ml
ORDER=$(grep '^ORDER=' $C/tests/run_*objdiff.sh | cut -d'"' -f2)
F=""; for f in $ORDER; do F="$F $f.ml"; done
LIBS="-dllib -lunixbyt"; [ -e $W/unix.ml ] || LIBS="-I +unix unix.cma"; [ -e $W/thread.ml ] || LIBS="$LIBS -I +threads threads.cma"
(cd $W && timeout 110 ocamlc -w -a -I . $LIBS -o oracle $F) > oracle/$c.build.log 2>&1 || { echo "$c ORACLE BUILD FAIL"; tail -4 oracle/$c.build.log; exit 1; }
(cd $W && timeout 110 ./oracle) > oracle/$c.out 2> oracle/$c.err; echo "$c oracle rc=$? lines=$(wc -l < oracle/$c.out)"
