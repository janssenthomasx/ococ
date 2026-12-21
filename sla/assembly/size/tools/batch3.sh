#!/usr/bin/env bash
# extra crates, both arms serially: base (frontend outline off + orig backend) vs new2
C=/workspace/work/sla-size/ococ/sla/crates
O=/workspace/work/sla-size/ocaml-sci-orig/_build/default/bin/main.exe
N=/workspace/work/sla-size/ocaml-sci/_build/default/bin/main.exe
mkdir -p xbase xnew
while read c; do
  export FNS=600000 RUNTO=600
  ./pipe.sh $c $C/$c/tests/${c}_harness.sla xbase ./test_sla.off $O >> xbase/summary.txt 2>&1
  ./pipe.sh $c $C/$c/tests/${c}_harness.sla xnew ./test_sla.new $N >> xnew/summary.txt 2>&1
  rm -f xbase/$c.s xnew/$c.s xbase/$c.bin xnew/$c.bin
done < crates2.txt
echo DONE >> xnew/summary.txt
