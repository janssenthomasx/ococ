type json = Null | Bool of bool | Int of int | Float of float | String of string | Array of json list | Object of (string * json) list
type model_ref = { id : string; providerID : string; variant : string option }
type error = { type_ : string; message : string; status : int option; retryAfterMs : int option }
type tokens = { input : float; output : float; reasoning : float; cache_read : float; cache_write : float }
type tool_content = ToolText of { text : string } | ToolFile of { uri : string; mime : string; name : string option }
type tool_state =
  | Streaming of { input : string }
  | Running of { input : (string * json) list; metadata : (string * json) list; data : json option }
  | Completed of { input : (string * json) list; content : tool_content list; metadata : (string * json) list option }
  | Error of { input : (string * json) list; error : error; content : tool_content list option; metadata : (string * json) list option }
type assistant_content =
  | Text of { text : string; native : (string * json) list option }
  | Reasoning of { text : string; native : (string * json) list option; time_created : int64 option; time_completed : int64 option }
  | Compaction_part of { provider : string; id : string option; encrypted : string option; text : string option }
  | Tool of { id : string; name : string; executed : bool option; native : (string * json) list option; state : tool_state; time_created : int64; time_ran : int64 option; time_completed : int64 option }
type base = { id : string; metadata : (string * json) list option; time_created : int64 }
type location_ref = { directory : string; workspaceID : string option }
type shell_output = { output : string; cursor : int; size : int; truncated : bool }
type compaction_status =
  | Compaction_running of { summary : string }
  | Compaction_completed of { model : model_ref option; credentialID : string option; native_messages : json list option; native_extra : (string * json) list; summary : string; cost : float option; tokens : tokens option }
  | Compaction_failed of { error : error; cost : float option; tokens : tokens option }
type assistant_snapshot = { start : string option; end_ : string option; files : string list option }
type assistant_retry = { attempt : int; at : int64; error : error }
type t =
  | User of { base : base; text : string; files : json list option; agents : json list option; skills : json list option }
  | Assistant of { base : base; agent : string; model : model_ref; credentialID : string option; content : assistant_content list; snapshot : assistant_snapshot option; finish : string option; rawFinish : string option; native : (string * json) list option; cost : float option; tokens : tokens option; error : error option; retry : assistant_retry option; time_first_token : int64 option; time_streamed : int64 option; time_completed : int64 option }
  | System of { base : base; text : string; description : string option }
  | Synthetic of { base : base; text : string; description : string option }
  | AgentSelected of { base : base; agent : string; previous : string option }
  | ModelSelected of { base : base; model : model_ref; previous : model_ref option }
  | Idle of { base : base; outcome : string; error : error option }
  | Compaction of { base : base; reason : string; status : compaction_status }
  | LocationSwitched of { base : base; location : location_ref; projectID : string option; subpath : string option; previous : (location_ref * string option * string option) option }
  | Skill of { base : base; skill : string; name : string; text : string }
  | Shell of { base : base; shellID : string; command : string; status : string; exit : float option; output : shell_output option; time_completed : int64 option }
let llm_user_text = function
  | LocationSwitched { location; _ } -> Some ("The working directory has been changed to " ^ location.directory ^ ".")
  | Skill { text; _ } -> Some text
  | Shell { base; command; output; _ } ->
      let background = match base.metadata with Some fields -> List.assoc_opt "background" fields = Some (Bool true) | None -> false in
      if background then None else Some ("The following shell command was executed by the user:\n\nCommand:\n" ^ command ^ "\n\nOutput:\n" ^ (match output with Some o -> o.output | None -> ""))
  | User _ | Assistant _ | System _ | Synthetic _ | AgentSelected _ | ModelSelected _ | Idle _ | Compaction _ -> None
let now_ms () = 1700000000000L
module Identifier = struct let counter = ref 0 let ascending () = incr counter; string_of_int !counter end
