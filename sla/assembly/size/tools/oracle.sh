#!/bin/bash
cd /workspace/work/sla-size/run/p3
export AK2_REPO=/workspace/work/sla-size/ococ AK2_EV=/workspace/work/sla-size/run/p3/oracle
/usr/bin/time -f "%e %M" -o oracle/build.time timeout 1500 python3 /workspace/work/sla-size/tools/build_cli_oracle5.py > oracle/build.log 2>&1; echo "build rc=$?" >> oracle/status
if [ -x oracle/oracle-work/oracle ]; then (cd oracle; HOME=/tmp/clifix/home /usr/bin/time -f "%e %M" -o run.time timeout 1500 ocamlrun -I +unix oracle-work/oracle > oracle.txt 2> oracle_err.log; echo "run rc=$?" >> status); fi
echo DONE >> oracle/status
