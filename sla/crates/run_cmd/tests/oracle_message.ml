(* Deterministic Message stub for the run_cmd differential.
   Types and constructors transcribed from lib/message.ml;
   only the clock/id faces differ: now_ms starts at
   1700000000000 and advances 1000 per call, ids are
   msg_000001.../ses_000001... (the SLA port injects the
   same faces in RcState). Call order/count is the
   original's, so timestamps and ids in canonical output
   pin the consumption sequence. *)

let clock = ref 1700000000000L
let msg_seq = ref 0
let ses_seq = ref 0

let reset () =
  clock := 1700000000000L;
  msg_seq := 0;
  ses_seq := 0

let now_ms () =
  let value = !clock in
  clock := Int64.add value 1000L;
  value

let create_id () =
  incr msg_seq;
  Printf.sprintf "msg_%06d" !msg_seq

let create_session_id () =
  incr ses_seq;
  Printf.sprintf "ses_%06d" !ses_seq

type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list

type model_ref = { id : string; providerID : string; variant : string option }

let parse_model_ref input =
  match String.index_opt input '/' with
  | None | Some 0 -> invalid_arg ("Invalid model reference: " ^ input)
  | Some provider_end ->
      let providerID = String.sub input 0 provider_end in
      let rest =
        String.sub input (provider_end + 1)
          (String.length input - provider_end - 1)
      in
      let id, variant =
        match String.index_opt rest '#' with
        | None -> (rest, None)
        | Some i ->
            ( String.sub rest 0 i,
              Some (String.sub rest (i + 1) (String.length rest - i - 1)) )
      in
      if
        id = "" || String.contains providerID '#'
        || (match variant with
            | Some v -> v = "" || String.contains v '#'
            | None -> false)
      then invalid_arg ("Invalid model reference: " ^ input);
      { id; providerID; variant }

let model_ref_to_string ref =
  ref.providerID ^ "/" ^ ref.id
  ^ (match ref.variant with None -> "" | Some v -> "#" ^ v)

type error = {
  type_ : string;
  message : string;
  status : int option;
  retryAfterMs : int option;
}

let error_of_message message =
  let contains needle =
    let n = String.length message and m = String.length needle in
    let rec go i =
      i + m <= n && (String.sub message i m = needle || go (i + 1))
    in
    go 0
  in
  let type_ =
    if
      contains "FreeUsageLimitError"
      || contains "Free usage limit reached"
    then "provider.free-limit"
    else "unknown"
  in
  { type_; message; status = None; retryAfterMs = None }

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
  | Running of {
      input : (string * json) list;
      metadata : (string * json) list;
      data : json option;
    }
  | Completed of {
      input : (string * json) list;
      content : tool_content list;
      metadata : (string * json) list option;
    }
  | Error of {
      input : (string * json) list;
      error : error;
      content : tool_content list option;
      metadata : (string * json) list option;
    }

type assistant_content =
  | Text of { text : string; native : (string * json) list option }
  | Reasoning of {
      text : string;
      native : (string * json) list option;
      time_created : int64 option;
      time_completed : int64 option;
    }
  | Compaction_part of {
      provider : string;
      id : string option;
      encrypted : string option;
      text : string option;
    }
  | Tool of {
      id : string;
      name : string;
      executed : bool option;
      native : (string * json) list option;
      state : tool_state;
      time_created : int64;
      time_ran : int64 option;
      time_completed : int64 option;
    }

type base = {
  id : string;
  metadata : (string * json) list option;
  time_created : int64;
}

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

type assistant_snapshot = {
  start : string option;
  end_ : string option;
  files : string list option;
}

type assistant_retry = { attempt : int; at : int64; error : error }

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
      snapshot : assistant_snapshot option;
      finish : string option;
      rawFinish : string option;
      native : (string * json) list option;
      cost : float option;
      tokens : tokens option;
      error : error option;
      retry : assistant_retry option;
      time_first_token : int64 option;
      time_streamed : int64 option;
      time_completed : int64 option;
    }
  | System of { base : base; text : string; description : string option }
  | Synthetic of { base : base; text : string; description : string option }
  | AgentSelected of {
      base : base;
      agent : string;
      previous : string option;
    }
  | ModelSelected of {
      base : base;
      model : model_ref;
      previous : model_ref option;
    }
  | Idle of { base : base; outcome : string; error : error option }
  | Compaction of {
      base : base;
      reason : string;
      status : compaction_status;
    }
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

let type_name = function
  | User _ -> "user"
  | Assistant _ -> "assistant"
  | System _ -> "system"
  | Synthetic _ -> "synthetic"
  | AgentSelected _ -> "agent-switched"
  | ModelSelected _ -> "model-switched"
  | Idle _ -> "idle"
  | Compaction _ -> "compaction"
  | LocationSwitched _ -> "location-switched"
  | Skill _ -> "skill"
  | Shell _ -> "shell"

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

let model_selected ?previous model =
  ModelSelected { base = base (); model; previous }

let system ?metadata ?description text =
  System { base = base ?metadata (); text; description }

let synthetic ?metadata ?description text =
  Synthetic { base = base ?metadata (); text; description }

let assistant ?id ?metadata ?credentialID ?snapshot ?finish ?rawFinish
    ?native ?cost ?tokens ?error ?retry ?time_created ?time_first_token
    ?time_streamed ?time_completed ~agent ~model content =
  Assistant
    {
      base = base ?id ?metadata ?time_created ();
      agent;
      model;
      credentialID;
      content;
      snapshot;
      finish;
      rawFinish;
      native;
      cost;
      tokens;
      error;
      retry;
      time_first_token;
      time_streamed;
      time_completed;
    }

let assistant_text ?metadata ?credentialID ?finish ?cost ?tokens
    ?time_completed ~agent ~model text =
  assistant ?metadata ?credentialID ?finish ?cost ?tokens ?time_completed
    ~agent ~model [ Text { text; native = None } ]

let idle ?metadata ?error outcome =
  Idle { base = base ?metadata (); outcome; error }

let location_switched ?metadata ?projectID ?subpath ?previous location =
  LocationSwitched
    { base = base ?metadata (); location; projectID; subpath; previous }

let skill ?metadata ~skill ~name text =
  Skill { base = base ?metadata (); skill; name; text }

let shell ?id ?metadata ?exit ?output ?time_completed ?time_created ~shellID
    ~command ~status () =
  Shell
    {
      base = base ?id ?metadata ?time_created ();
      shellID;
      command;
      status;
      exit;
      output;
      time_completed;
    }
