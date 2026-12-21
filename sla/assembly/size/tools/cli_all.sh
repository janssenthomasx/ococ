#!/bin/bash
cd /workspace/work/sla-size/run/p3
./cli.sh nr /workspace/work/sla-size/ococ/sla/crates/cli/tests/cli_harness.sla 1900000000 1300000000 1000000000
./cli.sh p3 /workspace/work/sla-size/ococ/sla/crates/cli/tests/cli_harness_p3.sla 1900000000 512000000 256000000 128000000 64000000 32000000
echo ALLDONE > all.done
