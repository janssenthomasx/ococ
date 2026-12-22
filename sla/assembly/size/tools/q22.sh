#!/bin/bash
# queue: C (ours rebased, function sections) -> relink gc -> smoke; then A upstream; B upstream+SLA_DC_HELPER=1
S=/workspace/work/sla-size; F=$S/full; R=$S/ococ
unset http_proxy https_proxy
cd $S
build() { # name ts sa env...
  local n=$1 ts=$2 sa=$3; shift 3
  echo "== $n start $(date +%T)" >> $F/q22.log
  env "$@" bash $S/tools/full_build.sh $R $F/$n 32 $ts $sa > $F/$n.log 2>&1
  echo "== $n rc=$? $(date +%T)" >> $F/q22.log
  bash $S/tools/smoke.sh $F/$n/opencode-sla >> $F/q22.log 2>&1
}
TSC=$S/sla-frontend/_build/default/test/test_sla.exe; SAC=$S/ocaml-sci/_build/default/bin/main.exe
TSU=$S/sla-front-up/_build/default/test/test_sla.exe; SAU=$S/ocaml-sci-up/_build/default/bin/main.exe
for job in "$@"; do
 case $job in
  C) cp $TSC $F/ts_C.exe; cp $SAC $F/sa_C.exe
     build r22C $F/ts_C.exe $F/sa_C.exe HEAP_MB=954 BASM_ENV="SA_NO_INLINE=1 SA_FUNCTION_SECTIONS=1"
     ( cd $F/r22C && /usr/bin/time -f "%e %M" -o ld_gc.time x86_64-linux-gnu-ld --gc-sections -o opencode-sla.gc obj/unit*.o obj/runtime.o 2> ld_gc.err; echo "gc link rc=$?" ; ls -l opencode-sla.gc; x86_64-linux-gnu-size opencode-sla.gc ) >> $F/q22.log 2>&1
     bash $S/tools/smoke.sh $F/r22C/opencode-sla.gc >> $F/q22.log 2>&1 ;;
  A) build r22A $TSU $SAU HEAP_MB=954 ;;
  B) build r22B $TSU $SAU HEAP_MB=954 SLA_DC_HELPER=1 ;;
 esac
done
echo QDONE >> $F/q22.log
