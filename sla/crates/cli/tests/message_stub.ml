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
let create_id () = "msg_1"
let parse_model_ref text = match String.split_on_char '/' text with provider :: model :: _ -> { id=model; providerID=provider; variant=None } | _ -> failwith "bad model ref"

let base_of = function User {base;_} | Assistant {base;_} | System {base;_} | Synthetic {base;_} | AgentSelected {base;_} | ModelSelected {base;_} | Idle {base;_} | Compaction {base;_} | LocationSwitched {base;_} | Skill {base;_} | Shell {base;_} -> base
let id message = (base_of message).id
let time_created message = (base_of message).time_created
let text_of = function User {text;_} | System {text;_} | Synthetic {text;_} | Skill {text;_} -> text | _ -> ""
let type_name = function User _ -> "user" | Assistant _ -> "assistant" | System _ -> "system" | Synthetic _ -> "synthetic" | AgentSelected _ -> "agent-switched" | ModelSelected _ -> "model-switched" | Idle _ -> "idle" | Compaction _ -> "compaction" | LocationSwitched _ -> "location-switched" | Skill _ -> "skill" | Shell _ -> "shell"
let tool_state_status = function Streaming _ -> "streaming" | Running _ -> "running" | Completed _ -> "completed" | Error _ -> "error"
let skill ~skill ~name text = Skill { base={id=create_id (); metadata=None; time_created=now_ms ()}; skill; name; text }
let shell ?id ?metadata ?time_created ~shellID ~command ~status ?exit ?output ?time_completed () = Shell { base={id=Option.value id ~default:(create_id ()); metadata; time_created=Option.value time_created ~default:(now_ms ())}; shellID; command; status; exit; output; time_completed }
let system ?id ?metadata ?description text = System { base={id=Option.value id ~default:(create_id ()); metadata=Some (Option.value metadata ~default:[]); time_created=now_ms ()}; text; description }
let synthetic ?id ?metadata ?description text = Synthetic { base={id=Option.value id ~default:(create_id ()); metadata=Some (Option.value metadata ~default:[]); time_created=now_ms ()}; text; description }
let user ?id ?metadata ?files ?agents ?skills text = User { base={id=Option.value id ~default:(create_id ()); metadata; time_created=now_ms ()}; text; files; agents; skills }
let create_session_id () = "ses_1"
let assistant_text ~agent ~model text = Assistant { base={id=create_id (); metadata=None; time_created=now_ms ()}; agent; model; credentialID=None; content=[Text {text; native=None}]; snapshot=None; finish=None; rawFinish=None; native=None; cost=None; tokens=None; error=None; retry=None; time_first_token=None; time_streamed=None; time_completed=None }
let error_of_message message = { type_="unknown"; message; status=None; retryAfterMs=None }
let fail_unsettled_tools message = message
let truncate_title title = title
let assistant ?id ?error ?time_first_token ?time_streamed ~agent ~model ~time_completed ~finish ?tokens content =
  Assistant { base={id=Option.value id ~default:(create_id ()); metadata=None; time_created=now_ms ()}; agent; model; credentialID=None; content; snapshot=None; finish=Some finish; rawFinish=None; native=None; cost=None; tokens; error; retry=None; time_first_token; time_streamed; time_completed=Some time_completed }
