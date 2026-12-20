(* Tool_loop stub (local mirror; the real tool_loop port is in
   flight in this batch): definition / call / settled shapes,
   settle/failed settlement, scripted authorize outcomes per
   call name, scripted built-in execute_call settlements, and
   execute_calls_with modeled sequentially (execute in order;
   non-Declined outcomes after the first Declined re-settle as
   Failed tools_interrupted), matching the observable settled
   list of the concurrent original. *)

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

let tools_interrupted : Message.error =
  {
    type_ = "aborted";
    message = "Tool execution interrupted";
    status = None;
    retryAfterMs = None;
  }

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

type authorize_outcome =
  | Authorize_ok
  | Authorize_blocked of Permission.blocked
  | Authorize_corrected of string
  | Authorize_declined

type context = {
  session_id : string;
  last_step : bool;
  ends_turn_tool : string option;
  codemode : bool;
  declined : bool ref;
  authorize_script : (string, authorize_outcome list ref) Hashtbl.t;
  builtin_script : (string, outcome list ref) Hashtbl.t;
}

and call = {
  id : string;
  name : string;
  input : Message.json;
  provider_executed : bool;
}

and outcome =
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

let make_context ?(last_step = false) ?ends_turn_tool ?(codemode = false)
    ~session_id () =
  {
    session_id;
    last_step;
    ends_turn_tool;
    codemode;
    declined = ref false;
    authorize_script = Hashtbl.create 8;
    builtin_script = Hashtbl.create 8;
  }

let script_authorize context name outcomes =
  Hashtbl.replace context.authorize_script name (ref outcomes)

let script_builtin context name outcomes =
  Hashtbl.replace context.builtin_script name (ref outcomes)

let call ?(provider_executed = false) ~id ~name input =
  { id; name; input; provider_executed }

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
          {
            input = input_record call.input;
            error;
            content = None;
            metadata = error_metadata;
          }
    | Declined ->
        Message.Error
          {
            input = input_record call.input;
            error = declined_error_for call;
            content = None;
            metadata = None;
          }
  in
  Message.Tool
    {
      id = call.id;
      name = call.name;
      executed = (if call.provider_executed then Some true else None);
      native = None;
      state;
      time_created = 0;
      time_ran = Some 0;
      time_completed = Some 0;
    }

let settle ?error_metadata call outcome =
  {
    call;
    outcome;
    error_metadata;
    content = settled_content ?error_metadata call outcome;
  }

let failed call type_ message =
  settle call
    (Failed { Message.type_; message; status = None; retryAfterMs = None })

exception Blocked_call of Permission.blocked
exception Corrected_call of string
exception Declined_call

let authorize context call ~action ~resources ~save =
  Mwlog.add
    (Printf.sprintf "tool_loop.authorize %s action=%s resources=%s save=%s"
       call.name action
       (String.concat "," resources)
       (match save with
        | Some values -> String.concat "," values
        | None -> "-"));
  let outcome =
    match Hashtbl.find_opt context.authorize_script call.name with
    | Some queue -> (
        match !queue with
        | outcome :: rest ->
            queue := rest;
            outcome
        | [] -> Authorize_ok)
    | None -> Authorize_ok
  in
  match outcome with
  | Authorize_ok -> ()
  | Authorize_blocked blocked -> raise (Blocked_call blocked)
  | Authorize_corrected feedback -> raise (Corrected_call feedback)
  | Authorize_declined ->
      context.declined := true;
      raise Declined_call

let execute_call context call =
  Mwlog.add ("tool_loop.execute_call " ^ call.name);
  match Hashtbl.find_opt context.builtin_script call.name with
  | Some queue -> (
      match !queue with
      | outcome :: rest ->
          queue := rest;
          settle call outcome
      | [] -> failed call "tool.execution" ("unscripted builtin " ^ call.name))
  | None -> failed call "tool.execution" ("unscripted builtin " ^ call.name)

let execute_calls_with execute calls =
  let results = List.map execute calls in
  let rec settle_after_declined seen_declined = function
    | [] -> []
    | settled :: rest ->
        if seen_declined && settled.outcome <> Declined then
          settle settled.call (Failed tools_interrupted)
          :: settle_after_declined true rest
        else
          settled
          :: settle_after_declined (seen_declined || settled.outcome = Declined)
               rest
  in
  settle_after_declined false results

let reset_declined context =
  Mwlog.add "tool_loop.reset_declined";
  context.declined := false
