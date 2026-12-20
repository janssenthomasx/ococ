(* Mirror stub for lib/tool_loop.ml: fixed builtin registry
   (search/question/read), scripted builtin outcomes, real
   settle/failed settlement, sequential decline model of
   execute_calls_with (G297). *)

type codemode_option = Direct | Codemode | Full_codemode

type definition = {
  name : string;
  id : string;
  description : string;
  codemode_description : string option;
  permission_action : string;
  codemode : codemode_option;
  namespace : string option;
  leaf_name : string;
  idempotent : bool;
  pinned : bool;
  async_ : bool option;
  native : Message.json option;
  freeform : Ai_freeform.format option;
}

let definition ~name ~description ~codemode =
  {
    name;
    id = name;
    description;
    codemode_description = None;
    permission_action = name;
    codemode;
    namespace = None;
    leaf_name = name;
    idempotent = false;
    pinned = false;
    async_ = None;
    native = None;
    freeform = None;
  }

let registry =
  [
    definition ~name:"search" ~description:"builtin search" ~codemode:Direct;
    definition ~name:"question" ~description:"builtin question" ~codemode:Direct;
    definition ~name:"read" ~description:"builtin read" ~codemode:Full_codemode;
  ]

let names = List.map (fun definition -> definition.name) registry

let tools_interrupted : Message.error =
  { type_ = "aborted"; message = "Tool execution interrupted"; status = None; retryAfterMs = None }

let result_missing : Message.error =
  {
    type_ = "tool.result-missing";
    message = "Provider did not return a tool result";
    status = None;
    retryAfterMs = None;
  }

let declined_error : Message.error =
  {
    type_ = "aborted";
    message = "The user declined this tool call";
    status = None;
    retryAfterMs = None;
  }

let dismissed_error : Message.error =
  {
    type_ = "aborted";
    message = "The user dismissed this question";
    status = None;
    retryAfterMs = None;
  }

type context = {
  cwd : string;
  session_id : string;
  declined : bool ref;
  last_step : bool;
  ends_turn_tool : string option;
}

type call = {
  id : string;
  name : string;
  input : Message.json;
  provider_executed : bool;
}

let call ?(provider_executed = false) ~id ~name input =
  { id; name; input; provider_executed }

type outcome =
  | Completed of {
      content : Message.tool_content list;
      metadata : (string * Message.json) list option;
      output : Message.json option;
    }
  | Failed of Message.error
  | Declined

type settled = {
  call : call;
  outcome : outcome;
  error_metadata : (string * Message.json) list option;
  content : Message.assistant_content;
}

let input_record = function Message.Object fields -> fields | _ -> []

let declined_error_for (call : call) =
  if call.name = "question" then dismissed_error else declined_error

let settled_content ?error_metadata call outcome =
  let state =
    match outcome with
    | Completed { content; metadata; _ } ->
        Message.Completed { input = input_record call.input; content; metadata }
    | Failed error ->
        Message.Error
          { input = input_record call.input; error; content = None; metadata = error_metadata }
    | Declined ->
        Message.Error
          {
            input = input_record call.input;
            error = declined_error_for call;
            content = None;
            metadata = None;
          }
  in
  let now = Message.now_ms () in
  Message.Tool
    {
      id = call.id;
      name = call.name;
      executed = (if call.provider_executed then Some true else None);
      native = None;
      state;
      time_created = now;
      time_ran = Some now;
      time_completed = Some now;
    }

let settle ?error_metadata call outcome =
  { call; outcome; error_metadata; content = settled_content ?error_metadata call outcome }

let failed call type_ message =
  settle call (Failed { Message.type_; message; status = None; retryAfterMs = None })

(* ---------- scripted builtin outcomes ---------- *)

type builtin_step = {
  b_name : string;
  mutable b_used : bool;
  b_outcome : outcome;
}

let builtin_steps : builtin_step list ref = ref []

let builtin_add name outcome =
  builtin_steps := !builtin_steps @ [ { b_name = name; b_used = false; b_outcome = outcome } ]

let rec json_of_message : Message.json -> Json.t = function
  | Message.Null -> Json.Null
  | Message.Bool value -> Json.Bool value
  | Message.Int value -> Json.Number (string_of_int value)
  | Message.Float value -> Json.Number (Printf.sprintf "%g" value)
  | Message.String value -> Json.String value
  | Message.Array items -> Json.Array (List.map json_of_message items)
  | Message.Object fields ->
      Json.Object (List.map (fun (key, value) -> (key, json_of_message value)) fields)

let outcome_tag = function
  | Completed _ -> "completed"
  | Failed error -> "failed " ^ error.type_ ^ " " ^ error.message
  | Declined -> "declined"

let execute_call context call =
  let step =
    List.find_opt (fun s -> s.b_name = call.name && not s.b_used) !builtin_steps
  in
  let outcome =
    match step with
    | Some step ->
        step.b_used <- true;
        step.b_outcome
    | None ->
        Failed
          {
            Message.type_ = "tool.execution";
            message = "unscripted builtin: " ^ call.name;
            status = None;
            retryAfterMs = None;
          }
  in
  Pwlog.add
    (Printf.sprintf "builtin name=%s id=%s input=%s -> %s" call.name call.id
       (Json.to_string (json_of_message call.input))
       (outcome_tag outcome));
  (match outcome with Declined -> context.declined := true | _ -> ());
  settle call outcome

let execute_calls_with execute calls =
  let results = List.map execute calls in
  let rec find_decline index = function
    | [] -> None
    | settled :: _ when settled.outcome = Declined -> Some index
    | _ :: rest -> find_decline (index + 1) rest
  in
  match find_decline 0 results with
  | None -> results
  | Some decline_at ->
      List.mapi
        (fun index settled ->
          if index > decline_at && settled.outcome <> Declined then
            settle settled.call (Failed tools_interrupted)
          else settled)
        results

let reset_declined context =
  Pwlog.add "reset-declined";
  context.declined := false

let execute_calls context calls =
  reset_declined context;
  execute_calls_with (execute_call context) calls
