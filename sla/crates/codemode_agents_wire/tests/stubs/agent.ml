(* Mirror stub: Agent registry surface (id/mode/model + get). *)

type mode = Subagent | Primary | All

type info = { id : string; mode : mode; model : Model_ref.t option }

type registry = { agents : info list; default : string option }

let registry_of agents = { agents; default = None }

let get registry id =
  List.find_opt (fun (agent : info) -> agent.id = id) registry.agents
