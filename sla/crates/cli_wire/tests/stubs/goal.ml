let storage_prefix = "session:"
let storage_key session_id = storage_prefix ^ session_id

type status = Active | Paused | Complete

let status_to_string = function
  | Active -> "active"
  | Paused -> "paused"
  | Complete -> "complete"

let status_of_string = function
  | "active" -> Some Active
  | "paused" -> Some Paused
  | "complete" -> Some Complete
  | _ -> None

type state = {
  id : string;
  objective : string;
  status : status;
  reason : string option;
  rounds : int;
  max_rounds : int;
  stalls : int option;
  boot : string;
  updated_at : float;
}

let state_to_json s =
  Json.Object
    ([
       ("id", Json.String s.id);
       ("objective", Json.String s.objective);
       ("status", Json.String (status_to_string s.status));
     ]
    @ (match s.reason with
       | Some r -> [ ("reason", Json.String r) ]
       | None -> [])
    @ [
        ("rounds", Json.Number (string_of_int s.rounds));
        ("maxRounds", Json.Number (string_of_int s.max_rounds));
      ]
    @ (match s.stalls with
       | Some n -> [ ("stalls", Json.Number (string_of_int n)) ]
       | None -> [])
    @ [
        ("boot", Json.String s.boot);
        ("updatedAt", Json.Number (Printf.sprintf "%.0f" s.updated_at));
      ])

let state_of_json json =
  let str k = Option.bind (Json.find k json) Json.as_string in
  let num k = Option.bind (Json.find k json) Json.as_float in
  let int k = Option.bind (Json.find k json) Json.as_int in
  match
    ( str "id",
      str "objective",
      Option.bind (str "status") status_of_string,
      int "rounds",
      int "maxRounds",
      str "boot",
      num "updatedAt" )
  with
  | Some id, Some objective, Some status, Some rounds, Some max_rounds,
    Some boot, Some updated_at ->
      Some
        {
          id;
          objective;
          status;
          reason = str "reason";
          rounds;
          max_rounds;
          stalls = int "stalls";
          boot;
          updated_at;
        }
  | _ -> None

let replace_applies ~expected ~current =
  match current with
  | Some current ->
      current.id = expected.id
      && current.updated_at = expected.updated_at
      && current.status = expected.status
  | None -> false

let settle goal status reason now =
  { goal with status; reason = Some reason; updated_at = now }

let restart_pause_reason = "The server restarted while the goal was active"

type sweep_action = Sweep_keep | Sweep_drop | Sweep_pause

let sweep ~session_exists ~goal ~boot =
  if not session_exists then Sweep_drop
  else
    match goal with
    | Some { status = Active; boot = goal_boot; _ } when goal_boot <> boot ->
        Sweep_pause
    | _ -> Sweep_keep
