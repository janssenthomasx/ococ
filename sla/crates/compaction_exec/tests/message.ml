(* Oracle stub for lib/message.ml: the surface compaction_exec
   and the Compaction mirror use. Types and normalize_error are
   verbatim from lib/message.ml; now_ms / create_id are the
   scripted host clock / id counter (the differential sets
   [clock] and reads ids deterministically). *)

type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list

type model_ref = { id : string; providerID : string; variant : string option }

type error = {
  type_ : string;
  message : string;
  status : int option;
  retryAfterMs : int option;
}

let normalize_error (error : error) : error =
  let starts prefix =
    String.length error.type_ >= String.length prefix
    && String.sub error.type_ 0 (String.length prefix) = prefix
  in
  if
    starts "provider." || starts "compaction." || starts "tool."
    || List.mem error.type_ [ "unknown"; "aborted"; "output-limit" ]
  then error
  else
    let type_ =
      match error.type_ with
      | "rate-limit" -> "provider.rate-limit"
      | "quota" -> "provider.quota"
      | "context-overflow" | "payload-too-large" | "media-limit"
      | "invalid-reasoning" | "invalid-request" ->
          "provider.invalid-request"
      | "auth" -> "provider.auth"
      | "content-policy" | "content-filter" -> "provider.content-filter"
      | "internal" -> "provider.internal"
      | "unknown-provider" -> "provider.unknown"
      | "invalid-output" | "incomplete-stream" ->
          "provider.invalid-output"
      | "timeout" | "network" -> "provider.transport"
      | "unsupported" -> "provider.unsupported-operation"
      | "provider-configuration" -> "unknown"
      | other -> "provider." ^ other
    in
    { error with type_ }

type tokens = {
  input : float;
  output : float;
  reasoning : float;
  cache_read : float;
  cache_write : float;
}

type tool_content =
  | ToolText of { text : string }
  | ToolFile of { uri : string; mime : string; name : string option }

type tool_state =
  | Streaming of { input : string }
  | Running of { input : (string * json) list }
  | Completed of { input : (string * json) list; content : tool_content list }
  | Error of {
      input : (string * json) list;
      error : error;
      content : tool_content list option;
    }

type assistant_content =
  | Text of { text : string; native : (string * json) list option }
  | Reasoning of { text : string }
  | Compaction_part of { text : string option }
  | Tool of {
      id : string;
      name : string;
      state : tool_state;
      executed : bool option;
    }

type base = {
  id : string;
  metadata : (string * json) list option;
  time_created : int64;
}

(* Scripted host clock / id counter. *)
let clock = ref 0L
let id_counter = ref 0

let now_ms () = !clock

let create_id () =
  incr id_counter;
  "msg_gen" ^ string_of_int !id_counter

let base ?id ?metadata ?time_created () =
  {
    id = Option.value id ~default:(create_id ());
    metadata;
    time_created = Option.value time_created ~default:(now_ms ());
  }

type location_ref = { directory : string; workspaceID : string option }

type shell_output = {
  output : string;
  cursor : int;
  size : int;
  truncated : bool;
}

type compaction_status =
  | Compaction_running of { summary : string }
  | Compaction_completed of {
      model : model_ref option;
      credentialID : string option;
      native_messages : json list option;
      native_extra : (string * json) list;
      summary : string;
      cost : float option;
      tokens : tokens option;
    }
  | Compaction_failed of {
      error : error;
      cost : float option;
      tokens : tokens option;
    }

type t =
  | User of {
      base : base;
      text : string;
      files : json list option;
      agents : json list option;
      skills : json list option;
    }
  | Assistant of {
      base : base;
      agent : string;
      model : model_ref;
      credentialID : string option;
      content : assistant_content list;
      cost : float option;
      tokens : tokens option;
      error : error option;
    }
  | System of { base : base; text : string; description : string option }
  | Synthetic of { base : base; text : string; description : string option }
  | AgentSelected of { base : base; agent : string; previous : string option }
  | ModelSelected of {
      base : base;
      model : model_ref;
      previous : model_ref option;
    }
  | Idle of { base : base; outcome : string; error : error option }
  | Compaction of { base : base; reason : string; status : compaction_status }
  | LocationSwitched of {
      base : base;
      location : location_ref;
      projectID : string option;
      subpath : string option;
      previous : (location_ref * string option * string option) option;
    }
  | Skill of { base : base; skill : string; name : string; text : string }
  | Shell of {
      base : base;
      shellID : string;
      command : string;
      status : string;
      exit : float option;
      output : shell_output option;
      time_completed : int64 option;
    }

let base_of = function
  | User m -> m.base
  | Assistant m -> m.base
  | System m -> m.base
  | Synthetic m -> m.base
  | AgentSelected m -> m.base
  | ModelSelected m -> m.base
  | Idle m -> m.base
  | Compaction m -> m.base
  | LocationSwitched m -> m.base
  | Skill m -> m.base
  | Shell m -> m.base

let id message = (base_of message).id

let time_created message = (base_of message).time_created

let user ?id ?metadata ?files ?agents ?skills ?time_created text =
  User { base = base ?id ?metadata ?time_created (); text; files; agents; skills }

let system ?id ?metadata ?description ?time_created text =
  System { base = base ?id ?metadata ?time_created (); text; description }

let synthetic ?id ?metadata ?description ?time_created text =
  Synthetic { base = base ?id ?metadata ?time_created (); text; description }
