type t = { id : string; tools : Provider_openai.tool list }
let create ~catalog:_ ~credentials:_ ~getenv:_ ?tools ?oauth_env:_ ~credential_lock_dir:_ ~persist_credential:_ ?identity_service:_ ?configured_model:_ ?recent_model:_ ~app_name:_ ~app_version:_ ~app_channel:_ ~project_id:_ ?catalog_gates:_ ?catalog_mode:_ ?catalog_image:_ ?catalog_video:_ ?catalog_artifact_description:_ ?catalog_state_on_change:_ ?parent_session_id:_ ?catalog_state:_ ?on_catalog_state:_ ?request_kind:_ ?output_cap:_ ~config_entries:_ () = { id = ""; tools = Option.value tools ~default:[] }
let json_field _name _json = None
let merge_json_options _options = None
let model_tools ~mode:_ ~wait:_ ~simulated:_ ?model:_ ~todo_enabled:_ ~websearch:_ ~env_secrets:_ ~subagent_join:_ ~subagent_description:_ ~delegate:_ ~denied_actions:_ ?structured_schema:_ ~gates:_ ~artifact_description:_ ~execute_denied:_ ~image:_ ~video:_ ~machines:_ ~decision:_ ~codemode_shell_timeout:_ ~shell_name:_ ~local:_ ~local_id:_ () = []
let session_error_type _error = ""
let tool_output_schemas = []
let tool_schemas = []

