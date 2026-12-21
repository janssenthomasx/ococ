(* Minimal faithful stub of lib/message.ml surface used by
   mini_live: deterministic id/now counters (reset per scenario),
   error classification/normalization copied from the original,
   fail_unsettled_tools copied. *)
type json = Json.t
type model_ref = { id : string; providerID : string; variant : string option }
type error = { type_ : string; message : string; status : int option; retryAfterMs : int option }
let id_counter = ref 0
let now_counter = ref 999
let reset_counters () = id_counter := 0; now_counter := 999
let create_id () = incr id_counter; "msg_" ^ string_of_int !id_counter
let create_session_id () = incr id_counter; "ses_" ^ string_of_int !id_counter
let now_ms () = incr now_counter; Int64.of_int !now_counter
let error_of_message message =
  let contains needle =
    let n = String.length message and m = String.length needle in
    let rec go i = i + m <= n && (String.sub message i m = needle || go (i+1)) in go 0 in
  let type_ = if contains "FreeUsageLimitError" || contains "Free usage limit reached"
    then "provider.free-limit" else "unknown" in
  { type_; message; status = None; retryAfterMs = None }
let normalize_error (error : error) : error =
  let starts prefix = String.length error.type_ >= String.length prefix
    && String.sub error.type_ 0 (String.length prefix) = prefix in
  if starts "provider." || starts "compaction." || starts "tool."
     || List.mem error.type_ ["unknown";"aborted";"output-limit"] then error
  else let type_ = match error.type_ with
    | "rate-limit" -> "provider.rate-limit" | "quota" -> "provider.quota"
    | "context-overflow"|"payload-too-large"|"media-limit"|"invalid-reasoning"|"invalid-request" -> "provider.invalid-request"
    | "auth" -> "provider.auth" | "content-policy"|"content-filter" -> "provider.content-filter"
    | "internal" -> "provider.internal" | "unknown-provider" -> "provider.unknown"
    | "invalid-output"|"incomplete-stream" -> "provider.invalid-output"
    | "timeout"|"network" -> "provider.transport" | "unsupported" -> "provider.unsupported-operation"
    | "provider-configuration" -> "unknown" | other -> "provider." ^ other in
  { error with type_ }
type tool_content = ToolText of { text : string } | ToolFile of { uri : string; mime : string; name : string option }
type tool_state =
  | Streaming of { input : string }
  | Running of { input : (string*json) list; metadata : (string*json) list; data : json option }
  | Completed of { input : (string*json) list; content : tool_content list; metadata : (string*json) list option }
  | Error of { input : (string*json) list; error : error; content : tool_content list option; metadata : (string*json) list option }
type assistant_content =
  | Text of { text : string; native : (string*json) list option }
  | Reasoning of { text : string; native : (string*json) list option; time_created : int64 option; time_completed : int64 option }
  | Compaction_part of { provider : string; id : string option; encrypted : string option; text : string option }
  | Tool of { id : string; name : string; executed : bool option; native : (string*json) list option; state : tool_state; time_created : int64; time_ran : int64 option; time_completed : int64 option }
type base = { id : string; metadata : (string*json) list option; time_created : int64 }
let base ?id ?time_created () =
  { id = Option.value id ~default:(create_id ()); metadata = None;
    time_created = Option.value time_created ~default:(now_ms ()) }
let tools_interrupted_error = { type_="aborted"; message="Tool execution interrupted"; status=None; retryAfterMs=None }
let fail_unsettled_tools content =
  List.map (function
    | Tool ({ state = Streaming _; _ } as tool) ->
        Tool { tool with state = Error { input=[]; error=tools_interrupted_error; content=None; metadata=None };
                         time_completed = Some (now_ms ()) }
    | Tool ({ state = Running { input; metadata; _ }; _ } as tool) ->
        Tool { tool with state = Error { input; error=tools_interrupted_error; content=None;
              metadata = (if metadata=[] then None else Some metadata) };
              time_completed = Some (now_ms ()) }
    | other -> other) content
type t =
  | User of { base : base; text : string; files : json list option }
  | Assistant of { base : base; agent : string; model : model_ref; content : assistant_content list;
                   error : error option; time_completed : int64 option }
  | Other of { base : base; text : string }
let base_of = function User m -> m.base | Assistant m -> m.base | Other m -> m.base
let id m = (base_of m).id
let user ?id ?time_created ?files text =
  User { base = base ?id ?time_created (); text; files }
let assistant ?id ?time_created ?time_completed ~agent ~model content =
  Assistant { base = { id = Option.value id ~default:(create_id ()); metadata=None;
                time_created = Option.value time_created ~default:(Option.value time_completed ~default:0L) };
              agent; model; content; error=None; time_completed }
