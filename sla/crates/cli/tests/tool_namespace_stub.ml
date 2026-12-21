type definition = { namespace : string; name : string; id : string; description : string; permission_action : string; idempotent : bool; pinned : bool; async_ : bool option; native : Message.json option }
type gates = { machines : bool; automations : bool; artifacts : bool; session_search : bool }
let all_gates = { machines=true; automations=true; artifacts=true; session_search=true }
let effective_name d = String.map (fun c -> if c='.' then '_' else c) d.namespace ^ "_" ^ d.name
let find_effective _name = None
let enabled ?(local=true) ?(local_id=true) gates d = match d.namespace with
  | "machine" -> gates.machines && local_id
  | "automation" -> gates.automations && local_id
  | _ -> if String.length d.name>=9 && String.sub d.name 0 9="artifact_" then gates.artifacts
         else if d.namespace="opencode.session" && (d.name="search"||d.name="read") then gates.session_search
         else if (d.namespace="opencode.session" && List.mem d.name ["move";"create";"prompt"]) || (d.namespace="opencode" && String.length d.name>=9 && String.sub d.name 0 9="worktree_") then local
         else true
let namespace_descriptions = []
let find_path _path = None
