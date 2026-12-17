(* Port of opencode packages/ai/src/loop.ts (read as text only):
   pendingCalls / stepAssistant / stepMessages / nextRequest /
   addUsage / collect. The schema shapes are the ai package's
   Message / ToolCallPart / Usage / LLMRequest, kept as plain records;
   the Effect Stream in collect becomes a list fold with the same
   step-boundary semantics. *)

type tool_call = {
  id : string;
  name : string;
  namespace : string option;
  input : Json.t;
  provider_executed : bool option;
  native : Json.t option;
}

type part =
  | Text of string
  | Tool_call of tool_call
  | Other of Json.t

type tool_changes = { add : Tool_updates.entry list; remove : string list }

type message = {
  role : string; (* "system" | "user" | "assistant" | "tool" *)
  content : part list;
  tools : tool_changes option;
  (* tool result messages *)
  tool_id : string option;
  tool_name : string option;
  tool_namespace : string option;
  tool_result : Json.t option;
  tool_native : Json.t option;
}

let message ?tools ?tool_id ?tool_name ?tool_namespace ?tool_result
    ?tool_native role content =
  {
    role;
    content;
    tools;
    tool_id;
    tool_name;
    tool_namespace;
    tool_result;
    tool_native;
  }

let user text = message "user" [ Text text ]
let system text = message "system" [ Text text ]
let assistant content = message "assistant" content

(* Message.tools: an empty system message carrying the changes.
   Removals may name tools or entries; only names are stored. *)
let tools_message ?(add = []) ?(remove = []) () =
  message ~tools:{ add; remove } "system" []

let tool_message ~id ~name ?namespace ?native result =
  message ~tool_id:id ~tool_name:name ?tool_namespace:namespace
    ~tool_result:result ?tool_native:native "tool" []

let tool_calls_of msg =
  List.filter_map
    (function Tool_call call -> Some call | _ -> None)
    msg.content

type tool_choice = {
  kind : string; (* "auto" | "none" | "required" | "tool" *)
  disable_parallel : bool option;
}

type request = {
  model_id : string;
  provider : string;
  tools : Tool_updates.entry list;
  messages : message list;
  tool_choice : tool_choice option;
  (* model capabilities.tools.updates, for planToolUpdates *)
  tool_updates : string list option;
  (* protocol tool-update encoding kinds; None = no encoding *)
  encoding_kinds : string list option;
  declarable : (Tool_updates.entry -> bool) option;
  placeable : (request -> int -> bool) option;
}

let request ?(tools = []) ?tool_choice ?tool_updates ?encoding_kinds
    ?declarable ?placeable ~model_id ~provider messages =
  {
    model_id;
    provider;
    tools;
    messages;
    tool_choice;
    tool_updates;
    encoding_kinds;
    declarable;
    placeable;
  }

(* Usage (schema): every meter addUsage combines. *)
type meter = (string * float option) list
type flow = { input : meter option; output : meter option }

type usage = {
  context_tokens : float option;
  input_tokens : float option;
  output_tokens : float option;
  non_cached_input_tokens : float option;
  cache_read_input_tokens : float option;
  cache_write_input_tokens : float option;
  reasoning_tokens : float option;
  total_tokens : float option;
  web_searches : float option;
  image : flow option;
  audio : flow option;
  video : flow option;
  experimental : meter option;
  cost : (float * string) option; (* usd, source *)
  native : Json.t option;
}

let empty_usage =
  {
    context_tokens = None;
    input_tokens = None;
    output_tokens = None;
    non_cached_input_tokens = None;
    cache_read_input_tokens = None;
    cache_write_input_tokens = None;
    reasoning_tokens = None;
    total_tokens = None;
    web_searches = None;
    image = None;
    audio = None;
    video = None;
    experimental = None;
    cost = None;
    native = None;
  }

type response = {
  message : message;
  finish_reason : string;
  usage : usage option;
}

type pending_call = { call : tool_call; error : string option }

type tool_input_error = {
  id : string;
  name : string;
  namespace : string option;
  raw : string;
}

let invalid_call (event : tool_input_error) : tool_call =
  {
    id = event.id;
    name = event.name;
    namespace = event.namespace;
    input = Json.Object [];
    provider_executed = None;
    native = None;
  }

(* Client calls to answer after a step. None are left when the step
   hits the output token limit, which may have cut its calls off. *)
let pending_calls (response : response) (invalid : tool_input_error list) :
    pending_call list =
  if response.finish_reason = "length" then []
  else
    let calls =
      List.filter
        (fun call -> call.provider_executed <> Some true)
        (tool_calls_of response.message)
    in
    List.map (fun call -> { call; error = None }) calls
    @ List.map
        (fun event ->
          {
            call = invalid_call event;
            error =
              Some
                ("Invalid tool arguments: the input is not valid JSON. \
                  Received: " ^ event.raw);
          })
        invalid

let with_invalid_calls msg calls =
  match calls with
  | [] -> msg
  | _ ->
      { msg with content = msg.content @ List.map (fun c -> Tool_call c) calls }

let step_assistant (response : response) (calls : pending_call list) =
  with_invalid_calls response.message
    (List.filter_map
       (fun item -> if item.error = None then None else Some item.call)
       calls)

type dispatch_result = { result : Json.t; events : Json.t list }

let step_messages (response : response) (calls : pending_call list)
    (results : dispatch_result list) : message list =
  step_assistant response calls
  :: List.mapi
       (fun i item ->
         tool_message ~id:item.call.id ~name:item.call.name
           ?namespace:item.call.namespace ?native:item.call.native
           (List.nth results i).result)
       calls

(* The request for the step after [response]. A caller's forced
   toolChoice applies to the first step only. *)
let next_request (req : request) (response : response)
    (calls : pending_call list) (results : dispatch_result list) : request =
  let tool_choice =
    match req.tool_choice with
    | Some ({ kind = "required" | "tool"; disable_parallel } as _choice) ->
        Some { kind = "auto"; disable_parallel }
    | other -> other
  in
  {
    req with
    tool_choice;
    messages = req.messages @ step_messages response calls results;
  }

let add_count left right =
  match (left, right) with
  | None, None -> None
  | _ -> Some (Option.value left ~default:0. +. Option.value right ~default:0.)

let add_counts (left : meter option) (right : meter option) : meter option =
  match (left, right) with
  | None, _ -> right
  | _, None -> left
  | Some left, Some right ->
      let keys =
        List.fold_left
          (fun acc (key, _) -> if List.mem key acc then acc else acc @ [ key ])
          (List.map fst left) right
      in
      Some
        (List.map
           (fun key ->
             ( key,
               add_count
                 (Option.join (List.assoc_opt key left))
                 (Option.join (List.assoc_opt key right)) ))
           keys)

let add_flow (left : flow option) (right : flow option) : flow option =
  match (left, right) with
  | None, _ -> right
  | _, None -> left
  | Some left, Some right ->
      Some
        {
          input = add_counts left.input right.input;
          output = add_counts left.output right.output;
        }

(* A total is the host's charge only when every step's is. *)
let add_cost left right =
  match (left, right) with
  | None, _ -> right
  | _, None -> left
  | Some (a, source_a), Some (b, source_b) ->
      Some
        ( a +. b,
          if source_a = "provider" && source_b = "provider" then "provider"
          else "estimate" )

(* Sum usage across steps. Context size is the latest call's, and
   provider-native payloads do not carry over. *)
let add_usage (total : usage option) (step : usage option) : usage option =
  match (total, step) with
  | None, _ -> step
  | _, None -> total
  | Some total, Some step ->
      Some
        {
          context_tokens =
            (match step.context_tokens with
            | Some _ as latest -> latest
            | None -> total.context_tokens);
          input_tokens = add_count total.input_tokens step.input_tokens;
          output_tokens = add_count total.output_tokens step.output_tokens;
          non_cached_input_tokens =
            add_count total.non_cached_input_tokens
              step.non_cached_input_tokens;
          cache_read_input_tokens =
            add_count total.cache_read_input_tokens
              step.cache_read_input_tokens;
          cache_write_input_tokens =
            add_count total.cache_write_input_tokens
              step.cache_write_input_tokens;
          reasoning_tokens =
            add_count total.reasoning_tokens step.reasoning_tokens;
          total_tokens = add_count total.total_tokens step.total_tokens;
          web_searches = add_count total.web_searches step.web_searches;
          image = add_flow total.image step.image;
          audio = add_flow total.audio step.audio;
          video = add_flow total.video step.video;
          experimental = add_counts total.experimental step.experimental;
          cost = add_cost total.cost step.cost;
          native = None;
        }

(* collect: fold a stream/loop event list into steps + messages. *)
type event =
  | Step_start
  | Text_delta of string
  | Tool_call_event of tool_call
  | Tool_input_error_event of tool_input_error
  | Tool_result_event of {
      id : string;
      name : string;
      namespace : string option;
      result : Json.t;
      native : Json.t option;
    }
  | Step_finish of { reason : string; usage : usage option }
  | Finish of { reason : string; usage : usage option }
  | Other_event

type collected = {
  message : message;
  steps : response list;
  messages : message list;
  usage : usage option;
  finish_reason : string;
}

let collect (events : event list) : (collected, string) result =
  let steps = ref [] in
  let messages = ref [] in
  let content = ref [] in
  let invalid = ref [] in
  let invalid_calls = ref [] in
  let step_usage = ref None in
  let between_steps = ref false in
  let assistant_index = ref (-1) in
  let finish = ref None in
  let close reason usage =
    let msg = assistant (List.rev !content) in
    steps :=
      !steps
      @ [
          {
            message = msg;
            finish_reason = reason;
            usage = (match usage with Some _ -> usage | None -> !step_usage);
          };
        ];
    messages := !messages @ [ msg ];
    assistant_index := List.length !messages - 1;
    invalid_calls := List.map invalid_call (List.rev !invalid);
    invalid := [];
    content := [];
    step_usage := None
  in
  List.iter
    (fun event ->
      match event with
      | Finish { reason; usage } ->
          if not !between_steps then close reason usage;
          finish := Some (reason, usage)
      | Tool_result_event { id; name; namespace; result; native }
        when !between_steps ->
          (match List.find_opt (fun (c : tool_call) -> c.id = id) !invalid_calls with
          | Some call ->
              messages :=
                List.mapi
                  (fun i msg ->
                    if i = !assistant_index && msg.role = "assistant" then
                      with_invalid_calls msg [ call ]
                    else msg)
                  !messages
          | None -> ());
          messages :=
            !messages
            @ [ tool_message ~id ~name ?namespace ?native result ]
      | Step_start ->
          between_steps := false
      | Text_delta text -> content := Text text :: !content
      | Tool_call_event call -> content := Tool_call call :: !content
      | Tool_input_error_event event -> invalid := event :: !invalid
      | Step_finish { reason; usage } ->
          close reason usage;
          between_steps := true
      | Tool_result_event _ | Other_event -> ())
    events;
  match !finish with
  | None -> Error "The stream ended without a finish event."
  | Some (reason, usage) ->
      let last = List.nth !steps (List.length !steps - 1) in
      Ok
        {
          message = last.message;
          steps = !steps;
          messages = !messages;
          usage;
          finish_reason = reason;
        }

(* ---- planToolUpdates (tool-updates.ts) ---- *)

let tools_update (msg : message) : tool_changes option =
  if msg.role = "system" then msg.tools else None

let adds_tools (req : request) =
  List.exists
    (fun msg ->
      match tools_update msg with
      | Some changes -> changes.add <> []
      | None -> false)
    req.messages

(* The changes this route sends in place: the model's tools.updates
   that the protocol's encoding covers. *)
let tool_update_kinds (req : request) : string list =
  match (req.tool_updates, req.encoding_kinds) with
  | Some updates, Some kinds ->
      List.filter (fun kind -> List.mem kind kinds) updates
  | _ -> []

type plan_step = {
  index : int;
  native : bool;
  tools : Tool_updates.entry list;
  changes : tool_changes;
}

(* Fold the declarations up to the last one this route can't send in
   place into the leading one (the request's tools), and keep later
   markers in place, trimmed to their effective changes. A marker is
   sent in place only after the conversation starts, when the
   model's tools.updates and the protocol's encoding both cover what
   it does: add a new name, replace a name declared before (even if
   removed since), remove a current tool. Removing a name that
   matches no current tool does nothing. Returns the request itself
   (physically) when there are no markers. *)
let plan (req : request) (supported : string list) : request =
  let changes =
    List.filter_map
      (fun (index, msg) ->
        if msg.role = "system" then
          match msg.tools with
          | Some changes -> Some (index, changes)
          | None -> None
        else None)
      (List.mapi (fun i msg -> (i, msg)) req.messages)
  in
  if changes = [] then req
  else
    let declarable tool =
      match req.declarable with Some f -> f tool | None -> true
    in
    let first_turn =
      let rec go i = function
        | [] -> -1
        | msg :: _ when msg.role <> "system" -> i
        | _ :: rest -> go (i + 1) rest
      in
      go 0 req.messages
    in
    let _, _, steps =
      List.fold_left
        (fun (tools, declared, steps) (index, (change : tool_changes)) ->
          let added = List.map Tool_updates.entry_name change.add in
          let removed =
            List.filter
              (fun tool ->
                let name = Tool_updates.entry_name tool in
                List.mem name change.remove && not (List.mem name added))
              tools
          in
          let next_tools =
            Tool_updates.fold_tools tools change.add change.remove
          in
          let kinds =
            (if
               removed <> []
               || Tool_updates.withdrawn_tools tools next_tools <> []
             then [ "remove" ]
             else [])
            @ List.map
                (fun name ->
                  if List.mem name declared then "replace" else "add")
                added
          in
          let native =
            first_turn <> -1 && index > first_turn
            && List.for_all (fun kind -> List.mem kind supported) kinds
            && List.for_all declarable (change.add @ removed)
            &&
            match req.placeable with
            | Some placeable -> placeable req index
            | None -> true
          in
          let step =
            {
              index;
              native;
              tools = next_tools;
              changes =
                {
                  add = change.add;
                  remove = List.map Tool_updates.entry_name removed;
                };
            }
          in
          (next_tools, declared @ added, steps @ [ step ]))
        (req.tools, List.map Tool_updates.entry_name req.tools, [])
        changes
    in
    let cut =
      List.fold_left
        (fun acc (i, step) -> if step.native then acc else i)
        (-1)
        (List.mapi (fun i step -> (i, step)) steps)
    in
    let kept =
      steps
      |> List.mapi (fun i step -> (i, step))
      |> List.filter (fun (i, _) -> i > cut)
      |> List.map (fun (_, step) -> (step.index, step.changes))
    in
    let tools =
      if cut >= 0 then (List.nth steps cut).tools else req.tools
    in
    let messages =
      List.concat_map
        (fun (index, msg) ->
          if msg.role <> "system" || msg.tools = None then [ msg ]
          else
            match List.assoc_opt index kept with
            | Some changes when changes.add <> [] || changes.remove <> [] ->
                [ { msg with tools = Some changes } ]
            | _ ->
                if msg.content = [] then []
                else [ { msg with tools = None; tool_id = None } ])
        (List.mapi (fun i msg -> (i, msg)) req.messages)
    in
    { req with tools; messages }

let plan_tool_updates req = plan req (tool_update_kinds req)

(* Fold every marker into the top-level tools. *)
let fold_tool_updates req = plan req []

(* Rewrite the tools each marker adds, keeping the request identity
   when there are no markers. *)
let map_tool_updates (req : request)
    (f : Tool_updates.entry list -> Tool_updates.entry list) : request =
  if not (List.exists (fun msg -> tools_update msg <> None) req.messages)
  then req
  else
    {
      req with
      messages =
        List.map
          (fun msg ->
            if msg.role = "system" then
              match msg.tools with
              | Some changes ->
                  { msg with tools = Some { changes with add = f changes.add } }
              | None -> msg
            else msg)
          req.messages;
    }

(* ---- ai.loop / ai.text pure runner (loop.ts) ---- *)

type loop_tool = {
  tool_name : string;
  namespace : string option;
  execute : Json.t -> (Json.t, string) result;
  (* toModelOutput projection; None = result as-is *)
  to_model_output : (Json.t -> Json.t) option;
  output_valid : (Json.t -> bool) option;
}

let loop_tool ?namespace ?to_model_output ?output_valid name execute =
  { tool_name = name; namespace; execute; to_model_output; output_valid }

(* Duplicate tool names fail the request; a top-level tool and a
   namespace may share a name, duplicates inside a namespace may not. *)
let validate_tools (tools : Tool_updates.entry list) : (unit, string) result =
  let rec check_names prefix seen = function
    | [] -> Ok ()
    | Tool_updates.Definition d :: rest ->
        let name = prefix ^ d.Tool_updates.name in
        if List.mem name seen then Error ("Duplicate tool name: " ^ name)
        else check_names prefix (name :: seen) rest
    | Tool_updates.Namespace { name; tools = nested } :: rest -> (
        match check_names (prefix ^ name ^ ".") [] nested with
        | Error _ as e -> e
        | Ok () -> check_names prefix seen rest)
  in
  check_names "" [] tools

let validate_prompt_messages ~prompt ~messages : (unit, string) result =
  match (prompt, messages) with
  | Some _, None | None, Some _ -> Ok ()
  | _ -> Error "Pass exactly one of `prompt` or `messages`, not both or neither"

type step_input = {
  events : event list;
  finish_reason : string;
  usage : usage option;
  invalid : tool_input_error list;
  stream_error : string option;
}

type loop_outcome = {
  events_out : event list;
  requests : request list;
  finish_reason : string;
  total_usage : usage option;
  steps_done : response list;
}

(* Run scripted steps: tool calls execute and their results go back
   in the next request; until stops before running that step's
   tools; length stops without running tools; a stream failure
   fails without running tools. One final Finish carries the final
   reason and usage summed across steps. *)
let run_loop ~(initial : request) ~(tools : loop_tool list)
    ~(steps : step_input list)
    ?until () : (loop_outcome, string) result =
  let rec go index req remaining events_out requests total_usage steps_done =
    match remaining with
    | [] -> Error "The stream ended without a finish event."
    | step :: rest -> (
        match step.stream_error with
        | Some message -> Error message
        | None ->
            let content =
              List.filter_map
                (function
                  | Text_delta text -> Some (Text text)
                  | Tool_call_event call -> Some (Tool_call call)
                  | _ -> None)
                step.events
            in
            let response =
              {
                message = assistant content;
                finish_reason = step.finish_reason;
                usage = step.usage;
              }
            in
            let total_usage = add_usage total_usage step.usage in
            let steps_done = steps_done @ [ response ] in
            let events_out =
              events_out @ [ Step_start ] @ step.events
              @ [ Step_finish { reason = step.finish_reason; usage = step.usage } ]
            in
            let requests = requests @ [ req ] in
            let calls = pending_calls response step.invalid in
            let stop =
              step.finish_reason = "length" || calls = []
              ||
              match until with
              | Some f -> f steps_done
              | None -> false
            in
            if stop then
              Ok
                {
                  events_out =
                    events_out
                    @ [ Finish { reason = step.finish_reason; usage = total_usage } ];
                  requests;
                  finish_reason = step.finish_reason;
                  total_usage;
                  steps_done;
                }
            else
              (* execute pending calls *)
              let results = ref [] in
              let failure = ref None in
              List.iter
                (fun (item : pending_call) ->
                  if !failure = None then
                    match item.error with
                    | Some message ->
                        results :=
                          !results
                          @ [
                              {
                                result =
                                  Json.Object
                                    [
                                      ("type", Json.String "error");
                                      ("value", Json.String message);
                                    ];
                                events = [];
                              };
                            ]
                    | None -> (
                        match
                          List.find_opt
                            (fun t ->
                              let qualified =
                                match t.namespace with
                                | Some namespace -> namespace ^ "." ^ t.tool_name
                                | None -> t.tool_name
                              in
                              let call_qualified =
                                match item.call.namespace with
                                | Some namespace -> namespace ^ "." ^ item.call.name
                                | None -> item.call.name
                              in
                              qualified = call_qualified
                              || t.tool_name = call_qualified)
                            tools
                        with
                        | None ->
                            let qualified =
                              match item.call.namespace with
                              | Some namespace -> namespace ^ "." ^ item.call.name
                              | None -> item.call.name
                            in
                            results :=
                              !results
                              @ [
                                  {
                                    result =
                                      Json.Object
                                        [
                                          ("type", Json.String "error");
                                          ( "value",
                                            Json.String
                                              (Printf.sprintf
                                                 "No tool named \"%s\" is currently available. Please use a tool from the available tool list."
                                                 qualified) );
                                        ];
                                    events = [];
                                  };
                                ]
                        | Some tool -> (
                            match tool.execute item.call.input with
                            | Error message ->
                                results :=
                                  !results
                                  @ [
                                      {
                                        result =
                                          Json.Object
                                            [
                                              ("type", Json.String "error");
                                              ("value", Json.String message);
                                            ];
                                        events = [];
                                      };
                                    ]
                            | Ok value ->
                                if
                                  match tool.output_valid with
                                  | Some valid -> not (valid value)
                                  | None -> false
                                then
                                  failure :=
                                    Some
                                      (Printf.sprintf
                                         "Tool %s returned a value that doesn't match its output schema"
                                         tool.tool_name)
                                else
                                  let projected =
                                    match tool.to_model_output with
                                    | Some f -> f value
                                    | None -> value
                                  in
                                  let result =
                                    if Ai_http_runtime.is_tool_result_value projected
                                    then projected
                                    else
                                      Ai_http_runtime.default_tool_result_value
                                        projected
                                  in
                                  results :=
                                    !results @ [ { result; events = [] } ])))
                calls;
              match !failure with
              | Some message -> Error message
              | None ->
                  let result_events =
                    List.map2
                      (fun (item : pending_call) (r : dispatch_result) ->
                        Tool_result_event
                          {
                            id = item.call.id;
                            name = item.call.name;
                            namespace = item.call.namespace;
                            result = r.result;
                            native = None;
                          })
                      calls !results
                  in
                  let next = next_request req response calls !results in
                  go (index + 1) next rest (events_out @ result_events) requests
                    total_usage steps_done)
  in
  go 0 initial steps [] [] None []

(* ai.text: only a complete (stop) answer, even empty; any other
   finish is Incomplete with partial text. Built requests / tools /
   toolChoice are rejected without sending. *)
let text_answer ?(built = false) ?(has_tools = false) ?(has_tool_choice = false)
    ?(has_tool_messages = false) ~(finish_reason : string) ?raw
    ~(partial : string) () : (string, string * string) result =
  if built || has_tools || has_tool_choice || has_tool_messages then
    Error
      ( "InvalidRequest",
        "ai.text does not accept tools; use ai.generate instead" )
  else if finish_reason = "stop" then Ok partial
  else
    let message =
      if raw = Some "refusal" then "The model refused"
      else "Incomplete response: " ^ finish_reason
    in
    Error ("Incomplete", message)
