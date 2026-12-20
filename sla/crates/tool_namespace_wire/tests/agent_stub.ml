(* Stub: lib/agent.ml surface tool_namespace_wire uses (info
   id/mode/hidden, registry, get, selected_default with the real
   selection semantics). *)

type mode = Subagent | Primary | All

type info = { id : string; mode : mode; hidden : bool }

type registry = { agents : info list; default : string option }

let default_id = "build"

let get registry id =
  List.find_opt (fun (agent : info) -> agent.id = id) registry.agents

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
      | None ->
          List.find_map
            (fun (agent : info) -> selectable (Some agent))
            registry.agents)
