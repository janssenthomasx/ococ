#!/usr/bin/env bash
# Differential runner for server_seed: OCaml oracle (real lib
# json/repository/server_seed + stub dependency surfaces + fs/git
# fixtures) vs SLA harness, whole native route.
set -u
ROOT=$(cd "$(dirname "$0")/../../../.." && pwd)
CRATE="$ROOT/sla/crates/server_seed"
EVID="$HOME/workspace/goals/goal/hidden_files/ococ-port-aa2-evidence/server_seed"
WORK="$EVID/work"
rm -rf "$WORK"; mkdir -p "$WORK"
HOME_OCAML="$HOME/workspace/toolchain-ocaml-4.14.1"
source "$HOME_OCAML/env.sh"
export CAML_LD_LIBRARY_PATH="$HOME_OCAML/root/usr/lib/ocaml/stublibs:$CAML_LD_LIBRARY_PATH"
TEST_SLA="$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe"
SA="$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe"
export SA_STD_PATH="$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local"
set -e
# fixtures
mkdir -p "$WORK/fixdir/command/nested" "$WORK/fixdir/commands" "$WORK/fixdir/command/sub"
printf -- '---\ndescription: Greet someone\nagent: build\n---\nHello $ARGUMENTS\n' > "$WORK/fixdir/command/greet.md"
printf -- '---\ndescription: Deep one\n---\nDeep body\n' > "$WORK/fixdir/command/nested/deep.md"
printf -- '---\ndescription: Deploy it\nsubagent: true\nmodel: openai/gpt-5\nvariant: high\n---\nDeploy $1\n' > "$WORK/fixdir/commands/deploy.md"
printf -- '---\ndescription: a\ndescription: b\n---\nBroken\n' > "$WORK/fixdir/commands/broken.md"
printf -- 'Plain body only\n' > "$WORK/fixdir/commands/plain.md"
printf -- 'not markdown\n' > "$WORK/fixdir/commands/notmd.txt"
printf -- 'skip me\n' > "$WORK/fixdir/command/sub/skip.txt"
mkdir -p "$WORK/gitrepo"
( cd "$WORK/gitrepo" && git init -q -b main && git config user.email t@t && git config user.name t && echo x > f.txt && git add f.txt && git commit -qm init && git worktree add -q ../gitrepo-wt )
cp "$ROOT/lib/json.ml" "$ROOT/lib/repository.ml" "$ROOT/lib/server_seed.ml" "$WORK/"
cp "$CRATE/tests/config.ml" "$CRATE/tests/config_load.ml" "$CRATE/tests/instructions.ml" "$CRATE/tests/mcp.ml" "$CRATE/tests/mcp_wiring.ml" "$CRATE/tests/plugin.ml" "$CRATE/tests/permission.ml" "$CRATE/tests/auth_models.ml" "$CRATE/tests/auth_login.ml" "$CRATE/tests/server_gap.ml" "$CRATE/tests/oracle_server_seed.ml" "$WORK/"
( cd "$WORK" && ocamlc -thread -o oracle unix.cma threads.cma json.ml config.ml config_load.ml instructions.ml repository.ml mcp.ml mcp_wiring.ml plugin.ml permission.ml auth_models.ml auth_login.ml server_gap.ml server_seed.ml oracle_server_seed.ml ) > "$WORK/oracle_build.log" 2>&1
( cd "$WORK" && timeout 60 "$HOME_OCAML/root/usr/bin/ocamlrun" ./oracle "$WORK" ) > "$WORK/oracle_raw.txt" 2> "$WORK/oracle_run.log"
sed "s|$WORK|W|g" "$WORK/oracle_raw.txt" > "$EVID/server_seed_ocaml.txt"
cd "$CRATE"
timeout 120 "$TEST_SLA" --dump-sa tests/server_seed_harness.sla > "$WORK/harness.sa" 2> "$WORK/dump_sa.err"
timeout 120 "$SA" build-asm "$WORK/harness.sa" --target x86_64 -o "$WORK/harness.s" > "$WORK/build_asm.log" 2>&1
sed -i 's/SA_HEAP_BYTES, [0-9]*/SA_HEAP_BYTES, 2000000000/' "$WORK/harness.s"
as -o "$WORK/harness.o" "$WORK/harness.s"
ld -o "$WORK/harness" "$WORK/harness.o"
( ulimit -s unlimited; timeout 60 "$WORK/harness" ) > "$EVID/server_seed_sla.txt" 2> "$WORK/harness_run.log"
if diff -u "$EVID/server_seed_ocaml.txt" "$EVID/server_seed_sla.txt" > "$EVID/server_seed.diff"; then
    echo "server_seed DIFF PASS ($(wc -l < "$EVID/server_seed_ocaml.txt") lines)"
else
    echo "server_seed DIFF FAIL"
    head -120 "$EVID/server_seed.diff"
    exit 1
fi
