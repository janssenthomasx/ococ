type flag_state = { enabled : bool }
let resolve_flags ?getenv:_ ~channel:_ _entries = [("media_blob", { enabled=false })]
let commands _config = []
let references ~directory:_ ~home:_ ~repos:_ _entries = []
let entries_json _entries = []
let commands_with ~plugin_commands:_ ~entries:_ ~mcp_prompts:_ _config = []
let config _entries = Json.Object []
let evaluate_template ~run_shell:_ _template _args = Ok ""
type markdown_command = { name : string; template : string; agent : string option; model : string option; subagent : bool option; description : string option }
let markdown_command _path = None
let scan_markdown_commands _directory : markdown_command list = []
type seed = {
  config : Config.t; entries : Config_load.entry list; directory : string;
  home : string; repos : string; project_id : string; channel : string;
  skills : Instructions.skill list;
  mcp_statuses : (Mcp.server_status * string option) list;
  plugin_infos : Plugin.info list;
  integrations : Auth_login.integration list;
  permission_saved : Json.t list; permission_requests : Json.t list;
  forms : Json.t list; shells : Json.t list; ptys : Json.t list;
}
let seed_with_mcp_prompts ~plugin_commands:_ _state _seed _prompts = ()
let skills _skills = []
