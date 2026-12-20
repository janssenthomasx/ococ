(* Stub: the Agent surface mini_service reads (mode + info
   id/name/description/mode/hidden), verbatim shapes from
   lib/agent.ml. *)
type mode = Subagent | Primary | All

type info = {
  id : string;
  name : string;
  description : string option;
  mode : mode;
  hidden : bool;
}
