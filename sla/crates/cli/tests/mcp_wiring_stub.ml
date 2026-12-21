type server_state = { name : string; status : Mcp.status; title : string option; integration_id : string option; config : Mcp.server_config }
type t = { id : string; servers : server_state list }
let read_skill _t ~server:_ _entry ?ref:_ () = Error (`Failed "")
let get_skill _t ~server:_ ~uri:_ = None
let skills _t = []
let guidance_summaries ~policy:_ _t = []
let of_config ~directory:_ ~version:_ ~managed:_ ~apps:_ ~form_state:_ ?kv_db:_ ?workspace_id:_ ~credentials:_ ?identity_service:_ ~identities:_ _config = { id = ""; servers=[] }
let connect_all _t = ()
let prompts _t : Mcp.prompt list = []

let prompt_command_name _prompt = ""
let parse_arguments _text = []

let prompt _t ~server:_ ~name:_ ~args:_ : (Mcp.prompt_result option, string) result = Ok None

let events_list _t ~server:_ = Ok []
let events_stream _t ~server:_ ~name:_ ?arguments:_ ~cursor:_ ~on_message:_ () = Ok ()
type auth_plan = { server : server_state; method_id : string; warning : string option; confirm : string option }

type auth_start = Auth_no_servers of string | Auth_plan of auth_plan | Auth_pick of Mcp_remote.auth_choice list
let start_auth ~interactive:_ _t _name = Error ""
let plan_auth ~interactive:_ _t _name = Error ""
let complete_auth _t _plan ~authorize:_ = Ok ()
let logout _t _name = Error ""
