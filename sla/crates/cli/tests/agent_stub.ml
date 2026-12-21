type mode = Subagent | Primary | All
type instructions = Text of string | Selected_unselected of { selected : string; unselected : string }
type request = { settings : Json.t; headers : (string * string) list; body : Json.t }
let empty_request = { settings = Json.Object []; headers = []; body = Json.Object [] }
type info = { id : string; name : string; model : Model_ref.t option; request : request; system : string option; instructions : instructions option; description : string option; mode : mode; hidden : bool; color : string option; steps : int option; permissions : Permission.rule list }
let default_info id = { id; name = id; model = None; request = empty_request; system = None; instructions = None; description = None; mode = Primary; hidden = false; color = None; steps = None; permissions = [] }
type registry = { agents : info list }
let registry_of agents = { agents }
let builtins ~home:_ ~full_codemode:_ () = []
let list registry = registry.agents
let get registry id = List.find_opt (fun a -> a.id = id) registry.agents
let active registry = registry.agents
let select registry _id = match registry.agents with a :: _ -> a | [] -> default_info "build"
let selected_default registry = List.nth_opt registry.agents 0
let resolve registry id = match id with Some id -> get registry id | None -> None
let apply_documents ~home:_ registry _docs = registry
let documents_of_directory _dir = []
type instruction_texts = { active : string }
let instruction_texts _info = None
let mode_to_string = function Subagent -> "subagent" | Primary -> "primary" | All -> "all"
let system_parts ~default_prompt:_ _agent ~initial_instructions = initial_instructions

type selection = { id : string; info : info option }
let select _registry agent_id = { id=Option.value agent_id ~default:"build"; info=None }
