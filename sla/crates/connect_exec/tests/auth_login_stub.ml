(* Stub of lib/auth_login.ml: only the surfaces connect_exec and
   the Connect stub use. Types and connect_methods are verbatim
   from the original. *)

type method_ =
  | Key_method of { label : string option; form : string list }
  | OAuth_method of { id : string; label : string; form : string list }
  | Command_method of { id : string; label : string; command : string }
  | External_method of { id : string; label : string; form : string list }
  | Env_method of { names : string list }

type integration = {
  id : string;
  name : string;
  metadata_source : string option;
  methods : method_ list;
  connections : Auth_models.connection list;
  experimental_status : Auth_models.status option;
}

let connect_methods integration =
  integration.methods
  |> List.filter (function Env_method _ -> false | _ -> true)
  |> List.stable_sort (fun a b ->
         compare
           (match a with Key_method _ -> 1 | _ -> 0)
           (match b with Key_method _ -> 1 | _ -> 0))

type attempt = {
  attempt_id : string;
  url : string;
  instructions : string;
  mode : string;
  paste : bool;
  notice : string option;
  created_ms : int;
  expires_ms : int;
}

type attempt_status =
  | Pending
  | Complete
  | Failed of string
  | Expired

type command_attempt = {
  command_attempt_id : string;
  command_created_ms : int;
  command_expires_ms : int;
}

type command_status =
  | Command_pending of string option
  | Command_complete
  | Command_failed of string
  | Command_expired

type client = {
  connect_key :
    integration_id:string ->
    key:string ->
    answer:(string * Json.t) list option ->
    (unit, string) result;
  connect_external :
    integration_id:string ->
    method_id:string ->
    answer:(string * Json.t) list option ->
    (unit, string) result;
  oauth_connect :
    integration_id:string ->
    method_id:string ->
    answer:(string * Json.t) list option ->
    label:string option ->
    (attempt, string) result;
  oauth_status :
    integration_id:string ->
    attempt_id:string ->
    (attempt_status, string) result;
  oauth_complete :
    integration_id:string ->
    attempt_id:string ->
    code:string ->
    (unit, string) result;
  oauth_cancel : integration_id:string -> attempt_id:string -> unit;
  command_connect :
    integration_id:string ->
    method_id:string ->
    (command_attempt, string) result;
  command_status :
    integration_id:string ->
    attempt_id:string ->
    (command_status, string) result;
  command_cancel : integration_id:string -> attempt_id:string -> unit;
}
