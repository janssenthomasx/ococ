#!/usr/bin/env bash
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/cli"
EVIDENCE="${EVIDENCE:-$HOME/workspace/ococ-evidence/cli}"
OCAMLC="${OCAMLC:-ocamlc}"
OCAMLRUN="${OCAMLRUN:-ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/sla-frontend-tc/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/bear-asm-tc/_build/default/bin/main.exe}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/sci-latest}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }
step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$WORK/"
cp "$CRATE/tests/message_stub.ml" "$WORK/message.ml"
cp "$CRATE/tests/model_ref_stub.ml" "$WORK/model_ref.ml"
cp "$CRATE/tests/ai_freeform_stub.ml" "$WORK/ai_freeform.ml"
cp "$CRATE/tests/provider_error_stub.ml" "$WORK/provider_error.ml"
cp "$CRATE/tests/turn_stub.ml" "$WORK/turn.ml"
cp "$CRATE/tests/agent_stub.ml" "$WORK/agent.ml"
cp "$CRATE/tests/credential_stub.ml" "$WORK/credential.ml"
cp "$CRATE/tests/session_runner_stub.ml" "$WORK/session_runner.ml"
cp "$CRATE/tests/provider_openai_stub.ml" "$WORK/provider_openai.ml"
cp "$CRATE/tests/provider_anthropic_stub.ml" "$WORK/provider_anthropic.ml"
cp "$CRATE/tests/provider_mistral_stub.ml" "$WORK/provider_mistral.ml"
cp "$CRATE/tests/provider_cohere_stub.ml" "$WORK/provider_cohere.ml"
cp "$CRATE/tests/provider_alibaba_stub.ml" "$WORK/provider_alibaba.ml"
cp "$CRATE/tests/provider_meta_stub.ml" "$WORK/provider_meta.ml"
cp "$CRATE/tests/models_catalog_stub.ml" "$WORK/models_catalog.ml"
cp "$CRATE/tests/provider_env_stub.ml" "$WORK/provider_env.ml"
cp "$CRATE/tests/provider_plugins_stub.ml" "$WORK/provider_plugins.ml"
cp "$CRATE/tests/provider_transport_stub.ml" "$WORK/provider_transport.ml"
cp "$CRATE/tests/provider3_wire_stub.ml" "$WORK/provider3_wire.ml"
cp "$CRATE/tests/tool_loop_stub.ml" "$WORK/tool_loop.ml"
cp "$CRATE/tests/tool_namespace_stub.ml" "$WORK/tool_namespace.ml"
cp "$CRATE/tests/instructions_stub.ml" "$WORK/instructions.ml"
cp "$CRATE/tests/codemode_stub.ml" "$WORK/codemode.ml"
cp "$CRATE/tests/tool_wire_stub.ml" "$WORK/tool_wire.ml"
cp "$CRATE/tests/tool_bash_stub.ml" "$WORK/tool_bash.ml"
cp "$CRATE/tests/shell_select_stub.ml" "$WORK/shell_select.ml"
cp "$CRATE/tests/tool_task_stub.ml" "$WORK/tool_task.ml"
cp "$CRATE/tests/tool_web_stub.ml" "$WORK/tool_web.ml"
cp "$CRATE/tests/tool_hooks_stub.ml" "$WORK/tool_hooks.ml"
cp "$CRATE/tests/tool_media_stub.ml" "$WORK/tool_media.ml"
cp "$CRATE/tests/tool_cd_classify_stub.ml" "$WORK/tool_cd_classify.ml"
cp "$CRATE/tests/compaction_stub.ml" "$WORK/compaction.ml"
cp "$CRATE/tests/system_prompt_stub.ml" "$WORK/system_prompt.ml"
cp "$CRATE/tests/media_lowering_stub.ml" "$WORK/media_lowering.ml"
cp "$CRATE/tests/media_limit_wire_stub.ml" "$WORK/media_limit_wire.ml"
cp "$CRATE/tests/identity_stub.ml" "$WORK/identity.ml"
cp "$CRATE/tests/identity_wire_stub.ml" "$WORK/identity_wire.ml"
cp "$CRATE/tests/oauth_refresh_stub.ml" "$WORK/oauth_refresh.ml"
cp "$CRATE/tests/schema_contracts_stub.ml" "$WORK/schema_contracts.ml"
cp "$CRATE/tests/subscription_models_stub.ml" "$WORK/subscription_models.ml"
cp "$CRATE/tests/server_seed_stub.ml" "$WORK/server_seed.ml"
cp "$CRATE/tests/global_paths_stub.ml" "$WORK/global_paths.ml"
cp "$CRATE/tests/ai_async_tools_stub.ml" "$WORK/ai_async_tools.ml"
cp "$CRATE/tests/effort_updates_stub.ml" "$WORK/effort_updates.ml"
cp "$CRATE/tests/provider_responses_stub.ml" "$WORK/provider_responses.ml"
cp "$CRATE/tests/provider_gemini_stub.ml" "$WORK/provider_gemini.ml"
cp "$CRATE/tests/provider_bedrock_stub.ml" "$WORK/provider_bedrock.ml"
cp "$CRATE/tests/provider_google_inter_stub.ml" "$WORK/provider_google_inter.ml"
cp "$CRATE/tests/provider_zai_venice_stub.ml" "$WORK/provider_zai_venice.ml"
cp "$CRATE/tests/stream_stub.ml" "$WORK/stream.ml"
cp "$CRATE/tests/credential_chain_stub.ml" "$WORK/credential_chain.ml"
cp "$CRATE/tests/responses_ws_stub.ml" "$WORK/responses_ws.ml"
cp "$CRATE/tests/provider_compact_stub.ml" "$WORK/provider_compact.ml"
cp "$CRATE/tests/verbosity_stub.ml" "$WORK/verbosity.ml"
cp "$CRATE/tests/mime_stub.ml" "$WORK/mime.ml"
cp "$CRATE/tests/which_util_stub.ml" "$WORK/which_util.ml"
cp "$CRATE/tests/config_stub.ml" "$WORK/config.ml"
cp "$CRATE/tests/config_discovery_stub.ml" "$WORK/config_discovery.ml"
cp "$CRATE/tests/project_id_stub.ml" "$WORK/project_id.ml"
cp "$REPO_ROOT/lib/ai_core.ml" "$WORK/"
for stub in notty_unix debug_log jsonc_edit plugin_js tui_effects tui_data tui_live prompt_attach mini mini_service mini_live run_cmd tui_app session_usage runner_routing file_access provider_media server_media generate_ops artifact_provider tool_namespace_wire form_elicitation form_present server_sse server_events skill_discovery plugin_transform skill_builtins mcp mcp_skill mcp_wiring repository_cache reference flag_service runner_provider goal tui_plugin_js connect_exec plugin tui_wiring free_models sqrequest tool_output auth_models kv wellknown simulated_provider config_wire compaction_exec plugin_wiring formatter store_wiring deps logging cli_wire tool_glob tool_patch worktree locale qr tui_dialog tui_dialogs tui_feature tui_keybind connect mcp_remote auth_login oauth_page tui tui_theme push_sender snapshot session_view session_environment shell_result managed_policy goal_wire codemode_agents_wire session session_store session_deep server_gap session_cmd form model location live_overlay prompt_input inbox skill project provider worktree_wire protocol session_execution message_json prompt background_jobs pty http_server tui_util file_mutation codemode_ocaml codemode_fetch sqlite_store http_engine handoff_signal shell_registry tool_edit codemode_path catalog_fetch tool_read permission; do cp "$CRATE/tests/${stub}_stub.ml" "$WORK/${stub}.ml"; done
cp "$REPO_ROOT/lib/config_load.ml" "$WORK/"
cp "$REPO_ROOT/lib/codemode_exec.ml" "$WORK/"
cp "$REPO_ROOT/lib/server_handlers.ml" "$WORK/"
cp "$REPO_ROOT/lib/tui_sidebar.ml" "$WORK/"
cp "$REPO_ROOT/lib/codemode_schema.ml" "$WORK/"
cp "$CRATE/tests/oauth_page_stub.ml" "$WORK/oauth_page.ml"
cp "$REPO_ROOT/lib/oauth_exec.ml" "$WORK/"
cp "$REPO_ROOT/lib/tui_theme.ml" "$WORK/"
cp "$REPO_ROOT/lib/migrations.ml" "$WORK/"
cp "$REPO_ROOT/lib/tui_message.ml" "$WORK/"
cp "$REPO_ROOT/lib/tui_screens.ml" "$WORK/"
cp "$REPO_ROOT/lib/fuzzy_accents.ml" "$WORK/"
cp "$REPO_ROOT/lib/fuzzy.ml" "$WORK/"
cp "$REPO_ROOT/lib/tui_input.ml" "$WORK/"
cp "$REPO_ROOT/lib/acp.ml" "$WORK/"
cp "$REPO_ROOT/lib/service.ml" "$WORK/"
cp "$REPO_ROOT/lib/tool_grep.ml" "$WORK/"
cp "$REPO_ROOT/lib/cli.ml" "$WORK/"
cp "$REPO_ROOT/lib/stats_debug.ml" "$WORK/"
cp "$REPO_ROOT/lib/config_watch.ml" "$WORK/"
cp "$REPO_ROOT/lib/machine.ml" "$WORK/"
cp "$REPO_ROOT/lib/completions.ml" "$WORK/"
cp "$CRATE/tests/cli_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -keywords 4.14 -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/mini_service.ml" \
  "$WORK/oauth_page.ml" \
  "$WORK/auth_login.ml" \
  "$WORK/connect.ml" \
  "$WORK/message.ml" \
  "$WORK/model_ref.ml" \
  "$WORK/ai_freeform.ml" \
  "$WORK/provider_error.ml" \
  "$WORK/turn.ml" \
  "$WORK/permission.ml" \
  "$WORK/agent.ml" \
  "$WORK/credential.ml" \
  "$WORK/mcp_remote.ml" \
  "$WORK/mime.ml" "$WORK/which_util.ml" "$WORK/global_paths.ml" \
  "$WORK/ai_core.ml" \
  "$WORK/provider_openai.ml" "$WORK/provider_responses.ml" "$WORK/provider_gemini.ml" \
  "$WORK/provider_anthropic.ml" \
  "$WORK/provider_mistral.ml" \
  "$WORK/provider_cohere.ml" \
  "$WORK/provider_alibaba.ml" \
  "$WORK/provider_meta.ml" \
  "$WORK/models_catalog.ml" \
  "$WORK/provider_env.ml" \
  "$WORK/provider_plugins.ml" \
  "$WORK/provider_transport.ml" \
  "$WORK/provider3_wire.ml" \
  "$WORK/tool_namespace.ml" \
  "$WORK/instructions.ml" \
  "$WORK/codemode.ml" \
  "$WORK/tool_wire.ml" \
  "$WORK/tool_bash.ml" \
  "$WORK/shell_select.ml" \
  "$WORK/tool_task.ml" \
  "$WORK/tool_web.ml" \
  "$WORK/tool_hooks.ml" \
  "$WORK/tool_media.ml" \
  "$WORK/tool_cd_classify.ml" \
  "$WORK/compaction.ml" \
  "$WORK/system_prompt.ml" \
  "$WORK/media_lowering.ml" \
  "$WORK/media_limit_wire.ml" \
  "$WORK/oauth_refresh.ml" \
  "$WORK/schema_contracts.ml" \
  "$WORK/subscription_models.ml" \
  "$WORK/ai_async_tools.ml" \
  "$WORK/effort_updates.ml" \
  "$WORK/provider_bedrock.ml" "$WORK/provider_google_inter.ml" "$WORK/provider_zai_venice.ml" "$WORK/stream.ml" "$WORK/credential_chain.ml" "$WORK/responses_ws.ml" "$WORK/provider_compact.ml" "$WORK/verbosity.ml" "$WORK/config.ml" "$WORK/config_discovery.ml" "$WORK/project_id.ml" "$WORK/form.ml" "$WORK/model.ml" "$WORK/location.ml" "$WORK/live_overlay.ml" "$WORK/prompt_input.ml" "$WORK/inbox.ml" "$WORK/skill.ml" "$WORK/project.ml" "$WORK/provider.ml" "$WORK/worktree.ml" "$WORK/worktree_wire.ml" "$WORK/protocol.ml" "$WORK/session_execution.ml" "$WORK/message_json.ml" "$WORK/prompt.ml" "$WORK/background_jobs.ml" "$WORK/pty.ml" "$WORK/http_server.ml" "$WORK/tui_util.ml" "$WORK/file_mutation.ml" "$WORK/codemode_ocaml.ml" "$WORK/codemode_fetch.ml" "$WORK/sqlite_store.ml" "$WORK/sqrequest.ml" "$WORK/http_engine.ml" "$WORK/handoff_signal.ml" "$WORK/shell_registry.ml" "$WORK/tool_glob.ml" "$WORK/tool_patch.ml" "$WORK/locale.ml" "$WORK/qr.ml" "$WORK/tui_dialog.ml" "$WORK/tui_dialogs.ml" "$WORK/tui_feature.ml" "$WORK/tui_keybind.ml" "$WORK/tui.ml" "$WORK/tui_theme.ml" "$WORK/push_sender.ml" "$WORK/snapshot.ml" "$WORK/session_view.ml" "$WORK/session_environment.ml" "$WORK/shell_result.ml" "$WORK/managed_policy.ml" "$WORK/goal_wire.ml" "$WORK/session.ml" "$WORK/session_store.ml" "$WORK/session_deep.ml" "$WORK/server_gap.ml" "$WORK/session_cmd.ml" "$WORK/tool_edit.ml" "$WORK/codemode_path.ml" "$WORK/catalog_fetch.ml" "$WORK/tool_read.ml" "$WORK/tool_loop.ml" "$WORK/session_runner.ml" "$WORK/codemode_schema.ml" "$WORK/config_load.ml" "$WORK/codemode_exec.ml" "$WORK/codemode_agents_wire.ml" "$WORK/server_handlers.ml" "$WORK/tui_sidebar.ml" "$WORK/oauth_exec.ml" "$WORK/identity.ml" "$WORK/identity_wire.ml" "$WORK/migrations.ml" "$WORK/fuzzy_accents.ml" "$WORK/fuzzy.ml" "$WORK/tui_input.ml" "$WORK/acp.ml" "$WORK/tool_output.ml" "$WORK/auth_models.ml" "$WORK/kv.ml" "$WORK/wellknown.ml" "$WORK/simulated_provider.ml" "$WORK/config_wire.ml" "$WORK/plugin_transform.ml" "$WORK/notty_unix.ml" "$WORK/debug_log.ml" "$WORK/jsonc_edit.ml" "$WORK/plugin_js.ml" "$WORK/plugin_wiring.ml" "$WORK/formatter.ml" "$WORK/store_wiring.ml" "$WORK/deps.ml" "$WORK/logging.ml" "$WORK/cli_wire.ml" "$WORK/tui_effects.ml" "$WORK/tui_live.ml" "$WORK/prompt_attach.ml" "$WORK/mini.ml" "$WORK/mini_live.ml" "$WORK/run_cmd.ml" "$WORK/tui_app.ml" "$WORK/session_usage.ml" "$WORK/runner_routing.ml" "$WORK/compaction_exec.ml" "$WORK/file_access.ml" "$WORK/provider_media.ml" "$WORK/server_media.ml" "$WORK/generate_ops.ml" "$WORK/artifact_provider.ml" "$WORK/mcp.ml" "$WORK/mcp_wiring.ml" "$WORK/tool_namespace_wire.ml" "$WORK/form_elicitation.ml" "$WORK/form_present.ml" "$WORK/server_sse.ml" "$WORK/server_events.ml" "$WORK/skill_discovery.ml" "$WORK/skill_builtins.ml" "$WORK/mcp_skill.ml" "$WORK/repository_cache.ml" "$WORK/reference.ml" "$WORK/flag_service.ml" "$WORK/runner_provider.ml" "$WORK/goal.ml" "$WORK/tui_plugin_js.ml" "$WORK/connect_exec.ml" "$WORK/plugin.ml" "$WORK/server_seed.ml" "$WORK/tui_wiring.ml" "$WORK/free_models.ml" "$WORK/service.ml" "$WORK/tool_grep.ml" "$WORK/tui_screens.ml" "$WORK/tui_message.ml" "$WORK/tui_data.ml" "$WORK/stats_debug.ml" "$WORK/config_watch.ml" "$WORK/machine.ml" "$WORK/completions.ml" "$WORK/cli.ml" \
  "$WORK/cli_oracle.ml" \
  > "$EVIDENCE/cli_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/cli_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/cli_ocaml.txt" 2> "$EVIDENCE/cli_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/cli_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/cli_ocaml.txt")"
step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/cli_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/cli_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/cli_dump.err"; exit 1; }
python3 - "$WORK/unit.sa" "$WORK/runtime.sa" <<'PYEOF'
import re, sys
src = open(sys.argv[1]).read()
externs, seen = [], set()
for line in src.splitlines():
    if line.startswith("@extern "):
        name = line.split("(")[0].split()[-1]
        if name not in seen: seen.add(name); externs.append(line)
m = re.search(r"@main\(\)\s*->\s*(\w+)", src)
sig = m.group(1) if m else "void"
out = ["// generated: runtime externs + main real signature", f"@extern main() -> {sig}"] + externs
open(sys.argv[2], "w").write("\n".join(out) + "\n")
PYEOF
rkey=$(sha256sum "$WORK/runtime.sa" | cut -c1-16)
if [ ! -f "$EVIDENCE/runtime_${rkey}.o" ]; then
  step "build runtime $rkey"
  timeout 120 "$SA" build-asm "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
    && sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi
step "build-asm --object"
timeout 120 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/cli_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/cli_build.err"; exit 1; }
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/cli_sla.txt" 2> "$EVIDENCE/cli_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/cli_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/cli_sla.txt")"
if diff -u "$EVIDENCE/cli_ocaml.txt" "$EVIDENCE/cli_sla.txt" > "$EVIDENCE/cli_diff.txt"; then
  echo "PASS cli object-mode differential: $(wc -l < "$EVIDENCE/cli_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/cli_verdict.txt"
else
  echo "FAIL cli object-mode differential" | tee "$EVIDENCE/cli_verdict.txt"
  head -60 "$EVIDENCE/cli_diff.txt"
  exit 1
fi
step "done"
