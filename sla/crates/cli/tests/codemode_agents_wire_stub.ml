let require_open _session = true
type env = {
  store : Session_store.t;
  agents : Agent.registry;
  catalog : Models_catalog.catalog;
  parent_id : string;
  depth_limit : int;
  authorize : string -> bool;
  run_turn : Session.t -> (unit, Codemode_exec.call_error) result;
  generate : model:Message.model_ref option -> system:string option -> prompt:string -> output:Codemode_exec.output_schema option -> (Message.json, Codemode_exec.call_error) result;
  persist : Session.t -> unit;
  stop : string -> unit;
}
let deliver_notice ~store:_ ~persist:_ ~resume:_ ~session_id:_ ~job_id:_ ~status:_ ?output:_ ?error:_ () = ()
let is_limit _message = false
let json_of_message _json = Json.Object []
let handler _env : Codemode_exec.agents_handler = { agent=(fun _ -> Ok Message.Null); llm=(fun _ -> Ok Message.Null); agent_start=(fun _ -> Ok Message.Null); worker=(fun _ _ -> Ok Message.Null) }
let agent_durable _env : Codemode_exec.agent_durable = { agent_start=(fun _ -> Ok Message.Null); agent_wait=(fun _ _ -> Ok Message.Null); agent_cancel=(fun _ -> ()) }
let expected_output _session = None
let structured_output_handler _env = fun _input -> Ok Message.Null
