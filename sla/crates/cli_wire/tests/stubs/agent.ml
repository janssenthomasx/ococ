type mode = Subagent | Primary | All

let mode_to_string = function
  | Subagent -> "subagent"
  | Primary -> "primary"
  | All -> "all"

type info = {
  id : string;
  name : string;
  model : Model_ref.t option;
  system : string option;
  instructions : string option;
  description : string option;
  mode : mode;
  hidden : bool;
  color : string option;
  steps : int option;
  permissions : string list;
}

type registry = { agents : info list; default : string option }

let default_info id =
  {
    id;
    name = id;
    model = None;
    system = None;
    instructions = None;
    description = None;
    mode = Primary;
    hidden = false;
    color = None;
    steps = None;
    permissions = [];
  }

let get registry id =
  List.find_opt (fun (agent : info) -> agent.id = id) registry.agents

let rest_json agent =
  let fields =
    (match agent.color with
     | Some color -> [ ("color", Json.String color) ]
     | None -> [])
    @ (match agent.steps with
       | Some steps -> [ ("steps", Json.Number (string_of_int steps)) ]
       | None -> [])
    @ (match agent.instructions with
       | Some instructions -> [ ("instructions", Json.String instructions) ]
       | None -> [])
    @
    if agent.permissions = [] then []
    else
      [
        ( "permissions",
          Json.Array (List.map (fun p -> Json.String p) agent.permissions) );
      ]
  in
  if fields = [] then "null" else Json.to_string (Json.Object fields)
