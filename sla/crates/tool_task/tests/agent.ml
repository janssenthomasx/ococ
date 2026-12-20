(* Differential stub for lib/agent.ml: info/mode/registry surface
   tool_task touches, with the real get/list/selected_default. *)

type mode = Subagent | Primary | All

type info = {
  id : string;
  name : string;
  model : Model_ref.t option;
  description : string option;
  mode : mode;
  hidden : bool;
  permissions : Permission.ruleset;
}

let default_id = "build"

type registry = { agents : info list; default : string option }

let get registry id = List.find_opt (fun (agent : info) -> agent.id = id) registry.agents

let selectable agent =
  match agent with
  | Some agent when agent.mode <> Subagent && not agent.hidden -> Some agent
  | _ -> None

let selected_default registry =
  let configured =
    Option.bind registry.default (fun id -> selectable (get registry id))
  in
  match configured with
  | Some _ as found -> found
  | None -> (
      match selectable (get registry default_id) with
      | Some _ as found -> found
      | None -> List.find_map (fun (agent : info) -> selectable (Some agent)) registry.agents)

let list registry =
  match selected_default registry with
  | None -> registry.agents
  | Some selected ->
      selected
      :: List.filter (fun (agent : info) -> agent.id <> selected.id) registry.agents
