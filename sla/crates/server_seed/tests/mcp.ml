(* Stub Mcp: types Server_seed touches (verbatim shapes from
   lib/mcp.ml). *)

type status =
  | Connected
  | Pending
  | Disabled
  | Failed of string
  | Needs_auth of string

type server_status = { name : string; status : status; title : string option }

type prompt_argument = {
  name : string;
  title : string option;
  description : string option;
  required : bool option;
}

type prompt = {
  server : string;
  name : string;
  title : string option;
  description : string option;
  arguments : prompt_argument list;
  raw : Json.t;
}
