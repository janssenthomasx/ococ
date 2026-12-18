(* One streaming turn: provider-neutral stream events folded into
   assistant content. Event names and fields align with opencode
   packages/ai/src/schema/events.ts (StreamEvent), finish reasons with
   packages/schema/src/llm.ts, usage with AI.Usage, and the fold with
   ResponseFold in events.ts plus core session runner semantics
   (publish-stream-event.ts) and SessionUsage.tokens. *)

type finish_reason =
  | Stop
  | Length
  | Tool_calls
  | Content_filter
  | Error
  | Unknown

let finish_reason_to_string = function
  | Stop -> "stop"
  | Length -> "length"
  | Tool_calls -> "tool-calls"
  | Content_filter -> "content-filter"
  | Error -> "error"
  | Unknown -> "unknown"

let finish_reason_of_string = function
  | "stop" -> Stop
  | "length" -> Length
  | "tool-calls" -> Tool_calls
  | "content-filter" -> Content_filter
  | "error" -> Error
  | _ -> Unknown

type finish_details = {
  reason : finish_reason;
  detail : string option;
  raw : string option;
}

(* AI.Usage, provider-reported fields only. *)
type usage = {
  contextTokens : float option;
  inputTokens : float option;
  outputTokens : float option;
  nonCachedInputTokens : float option;
  cacheReadInputTokens : float option;
  cacheWriteInputTokens : float option;
  reasoningTokens : float option;
  totalTokens : float option;
  cost_usd : float option;
  cost_source : string option;
}

(* reportedBilling: a finite non-negative usage.cost is the
   provider-reported charge; otherwise Copilot's
   copilot_usage.total_nano_aiu / 1e11. *)
let reported_billing ~cost ~copilot_nano_aiu =
  match cost with
  | Some cost when Float.is_finite cost && cost >= 0. ->
      (Some cost, Some "provider")
  | _ -> (
      match copilot_nano_aiu with
      | Some nano when Float.is_finite nano && nano >= 0. ->
          (Some (nano /. 1e11), Some "provider")
      | _ -> (None, None))

let empty_usage =
  {
    contextTokens = None;
    inputTokens = None;
    outputTokens = None;
    nonCachedInputTokens = None;
    cacheReadInputTokens = None;
    cacheWriteInputTokens = None;
    reasoningTokens = None;
    totalTokens = None;
    cost_usd = None;
    cost_source = None;
  }

type native = (string * Message.json) list option

(* CompactionPart (ai schema/messages.ts): exactly one typed
   representation — encrypted checkpoint or summary text (null
   summary means the provider failed to produce one). *)
type compaction_representation =
  | Encrypted of string
  | Summary of string option

type event =
  | Step_start of { index : int }
  | Text_start of { id : string; native : native }
  | Text_delta of { id : string; text : string; native : native }
  | Text_end of { id : string; text : string option; native : native }
  | Reasoning_start of { id : string; native : native }
  | Reasoning_delta of { id : string; text : string; native : native }
  | Reasoning_end of { id : string; text : string option; native : native }
  | Tool_input_start of {
      id : string;
      name : string;
      namespace : string option;
      providerExecuted : bool option;
      native : native;
    }
  | Tool_input_delta of {
      id : string;
      name : string;
      namespace : string option;
      text : string;
    }
  | Tool_input_end of {
      id : string;
      name : string;
      namespace : string option;
      native : native;
    }
  | Tool_input_error of {
      id : string;
      name : string;
      namespace : string option;
      raw : string;
    }
  | Tool_call of {
      id : string;
      name : string;
      namespace : string option;
      input : Message.json;
      providerExecuted : bool option;
      native : native;
    }
  | Tool_result of {
      id : string;
      name : string;
      namespace : string option;
      result : Message.json;
      providerExecuted : bool option;
      native : native;
      (* session.tool.success/failed metadata (files/toolCalls/...);
         provider-executed results carry none. *)
      metadata : (string * Message.json) list option;
    }
  (* session.tool.progress: a running call's metadata replaces the
     last (codemode execute publishes toolCalls/files as it runs). *)
  | Tool_progress of {
      id : string;
      metadata : (string * Message.json) list;
    }
  | Step_finish of {
      index : int;
      finish : finish_details;
      usage : usage option;
      native : native;
    }
  | Finish of {
      finish : finish_details;
      usage : usage option;
      native : native;
    }
  | Compaction of {
      provider : string;
      id : string option;
      representation : compaction_representation;
    }
  | Raw of Message.json

(* route/client.ts rawFrame: JSON text frames are parsed; non-JSON
   sentinels such as [DONE] stay strings. includeRaw emits the raw
   frame before the events parsed from it. *)
let raw_of_payload payload =
  match Stream.Json.parse_opt payload with
  | Some json -> Raw json
  | None -> Raw (Message.String payload)

let with_raw include_raw payload = function
  | Ok events when include_raw -> Ok (raw_of_payload payload :: events)
  | result -> result

let event_type = function
  | Step_start _ -> "step-start"
  | Text_start _ -> "text-start"
  | Text_delta _ -> "text-delta"
  | Text_end _ -> "text-end"
  | Reasoning_start _ -> "reasoning-start"
  | Reasoning_delta _ -> "reasoning-delta"
  | Reasoning_end _ -> "reasoning-end"
  | Tool_input_start _ -> "tool-input-start"
  | Tool_input_delta _ -> "tool-input-delta"
  | Tool_input_end _ -> "tool-input-end"
  | Tool_input_error _ -> "tool-input-error"
  | Tool_call _ -> "tool-call"
  | Tool_result _ -> "tool-result"
  | Tool_progress _ -> "tool-progress"
  | Step_finish _ -> "step-finish"
  | Finish _ -> "finish"
  | Compaction _ -> "compaction"
  | Raw _ -> "raw"

(* --- decode one JSON payload into an event --- *)

let field name = function
  | Message.Object fields -> List.assoc_opt name fields
  | _ -> None

let string_field name json =
  match field name json with Some (Message.String s) -> Some s | _ -> None

let float_field name json =
  match field name json with
  | Some (Message.Int i) -> Some (float_of_int i)
  | Some (Message.Float f) -> Some f
  | _ -> None

let int_field name json =
  match field name json with
  | Some (Message.Int i) -> Some i
  | Some (Message.Float f) -> Some (int_of_float f)
  | _ -> None

let bool_field name json =
  match field name json with Some (Message.Bool b) -> Some b | _ -> None

let native_field json =
  match field "native" json with
  | Some (Message.Object fields) -> Some fields
  | _ -> None

let usage_of_json json =
  let cost = field "cost" json in
  {
    contextTokens = float_field "contextTokens" json;
    inputTokens = float_field "inputTokens" json;
    outputTokens = float_field "outputTokens" json;
    nonCachedInputTokens = float_field "nonCachedInputTokens" json;
    cacheReadInputTokens = float_field "cacheReadInputTokens" json;
    cacheWriteInputTokens = float_field "cacheWriteInputTokens" json;
    reasoningTokens = float_field "reasoningTokens" json;
    totalTokens = float_field "totalTokens" json;
    cost_usd =
      (match cost with Some c -> float_field "usd" c | None -> None);
    cost_source =
      (match cost with Some c -> string_field "source" c | None -> None);
  }

let finish_of_json json =
  {
    reason =
      finish_reason_of_string
        (Option.value (string_field "reason" json) ~default:"unknown");
    detail = string_field "detail" json;
    raw = string_field "raw" json;
  }

let decode json =
  let id () = Option.value (string_field "id" json) ~default:"" in
  let name () = Option.value (string_field "name" json) ~default:"" in
  let text () = Option.value (string_field "text" json) ~default:"" in
  match string_field "type" json with
  | Some "step-start" ->
      Some (Step_start { index = Option.value (int_field "index" json) ~default:0 })
  | Some "text-start" -> Some (Text_start { id = id (); native = native_field json })
  | Some "text-delta" ->
      Some (Text_delta { id = id (); text = text (); native = native_field json })
  | Some "text-end" ->
      Some
        (Text_end
           { id = id (); text = string_field "text" json; native = native_field json })
  | Some "reasoning-start" ->
      Some (Reasoning_start { id = id (); native = native_field json })
  | Some "reasoning-delta" ->
      Some
        (Reasoning_delta { id = id (); text = text (); native = native_field json })
  | Some "reasoning-end" ->
      Some
        (Reasoning_end
           { id = id (); text = string_field "text" json; native = native_field json })
  | Some "tool-input-start" ->
      Some
        (Tool_input_start
           {
             id = id ();
             name = name ();
             namespace = string_field "namespace" json;
             providerExecuted = bool_field "providerExecuted" json;
             native = native_field json;
           })
  | Some "tool-input-delta" ->
      Some
        (Tool_input_delta
           {
             id = id ();
             name = name ();
             namespace = string_field "namespace" json;
             text = text ();
           })
  | Some "tool-input-end" ->
      Some
        (Tool_input_end
           {
             id = id ();
             name = name ();
             namespace = string_field "namespace" json;
             native = native_field json;
           })
  | Some "tool-input-error" ->
      Some
        (Tool_input_error
           {
             id = id ();
             name = name ();
             namespace = string_field "namespace" json;
             raw = Option.value (string_field "raw" json) ~default:"";
           })
  | Some "tool-call" ->
      Some
        (Tool_call
           {
             id = id ();
             name = name ();
             namespace = string_field "namespace" json;
             input = Option.value (field "input" json) ~default:Message.Null;
             providerExecuted = bool_field "providerExecuted" json;
             native = native_field json;
           })
  | Some "tool-result" ->
      Some
        (Tool_result
           {
             id = id ();
             name = name ();
             namespace = string_field "namespace" json;
             result = Option.value (field "result" json) ~default:Message.Null;
             providerExecuted = bool_field "providerExecuted" json;
             native = native_field json;
             metadata =
               (match field "metadata" json with
                | Some (Message.Object fields) -> Some fields
                | _ -> None);
           })
  | Some "tool-progress" ->
      Some
        (Tool_progress
           {
             id = id ();
             metadata =
               (match field "metadata" json with
                | Some (Message.Object fields) -> fields
                | _ -> []);
           })
  | Some "step-finish" ->
      Some
        (Step_finish
           {
             index = Option.value (int_field "index" json) ~default:0;
             finish = finish_of_json json;
             usage =
               Option.map usage_of_json (field "usage" json);
             native = native_field json;
           })
  | Some "finish" ->
      Some
        (Finish
           {
             finish = finish_of_json json;
             usage = Option.map usage_of_json (field "usage" json);
             native = native_field json;
           })
  | Some "compaction" -> (
      match string_field "provider" json with
      | None -> None
      | Some provider -> (
          let id = string_field "id" json in
          match (field "encrypted" json, field "text" json) with
          | Some (Message.String encrypted), None ->
              Some
                (Compaction
                   { provider; id; representation = Encrypted encrypted })
          | None, Some (Message.String text) ->
              Some
                (Compaction
                   {
                     provider;
                     id;
                     representation = Summary (Some text);
                   })
          | None, Some Message.Null ->
              Some
                (Compaction
                   { provider; id; representation = Summary None })
          | _ -> None))
  | Some "raw" ->
      Some (Raw (Option.value (field "data" json) ~default:Message.Null))
  | _ -> None

(* --- fold events into assistant content (ResponseFold) --- *)

type slot_kind = Text_slot | Reasoning_slot

type slot = {
  kind : slot_kind;
  mutable chunks : string list;
  mutable final : string option;
  mutable native : native;
  mutable time_created : int64 option;
  mutable time_completed : int64 option;
}

type entry =
  | Slot of slot
  | Content of Message.assistant_content

type state = {
  mutable entries : entry list;
  text_slots : (string, slot) Hashtbl.t;
  reasoning_slots : (string, slot) Hashtbl.t;
  tools : (string, int) Hashtbl.t;
  mutable invalid : (string * string * string) list;
  mutable output : bool;
  mutable usage : usage option;
  mutable terminal : finish_details option;
  mutable time_first_token : int64 option;
  mutable time_streamed : int64 option;
  mutable tool_input_text : (string, Buffer.t) Hashtbl.t;
}

let empty () =
  {
    entries = [];
    text_slots = Hashtbl.create 4;
    reasoning_slots = Hashtbl.create 4;
    tools = Hashtbl.create 4;
    invalid = [];
    output = false;
    usage = None;
    terminal = None;
    time_first_token = None;
    time_streamed = None;
    tool_input_text = Hashtbl.create 4;
  }

let ensure_slot state kind id native =
  let table =
    match kind with
    | Text_slot -> state.text_slots
    | Reasoning_slot -> state.reasoning_slots
  in
  match Hashtbl.find_opt table id with
  | Some slot -> slot
  | None ->
      let slot =
        {
          kind;
          chunks = [];
          final = Some "";
          native;
          time_created = Some (Message.now_ms ());
          time_completed = None;
        }
      in
      state.entries <- state.entries @ [ Slot slot ];
      Hashtbl.replace table id slot;
      slot

let reduce_delta state kind id text native =
  let slot = ensure_slot state kind id native in
  if text <> "" then begin
    (match slot.final with
     | Some existing when existing <> "" ->
         slot.chunks <- slot.chunks @ [ existing ];
         slot.final <- None
     | Some _ -> slot.final <- None
     | None -> ());
    slot.chunks <- slot.chunks @ [ text ]
  end;
  if native <> None then slot.native <- native

let reduce_end state kind id text native =
  let table =
    match kind with
    | Text_slot -> state.text_slots
    | Reasoning_slot -> state.reasoning_slots
  in
  let slot =
    match text with
    | Some _ -> Some (ensure_slot state kind id native)
    | None -> Hashtbl.find_opt table id
  in
  match slot with
  | None -> ()
  | Some slot ->
      (match text with
       | Some final ->
           slot.chunks <- [];
           slot.final <- Some final
       | None -> ());
      if native <> None then slot.native <- native;
      slot.time_completed <- Some (Message.now_ms ())

let slot_text slot =
  match slot.final with
  | Some text -> text
  | None -> String.concat "" slot.chunks

let input_record = function
  | Message.Object fields -> fields
  | _ -> []

let upsert_tool state id content =
  match Hashtbl.find_opt state.tools id with
  | Some index ->
      state.entries <-
        List.mapi
          (fun i entry -> if i = index then Content content else entry)
          state.entries
  | None ->
      Hashtbl.replace state.tools id (List.length state.entries);
      state.entries <- state.entries @ [ Content content ]

let tool_content ~id ~name ~executed ~native ~state =
  Message.Tool
    {
      id;
      name;
      executed;
      native;
      state;
      time_created = Message.now_ms ();
      time_ran = None;
      time_completed = None;
    }

let json_text value =
  let rec convert = function
    | Message.Null -> Json.Null
    | Message.Bool value -> Json.Bool value
    | Message.Int value -> Json.Number (string_of_int value)
    | Message.Float value -> Json.Number (Printf.sprintf "%g" value)
    | Message.String value -> Json.String value
    | Message.Array values -> Json.Array (List.map convert values)
    | Message.Object fields ->
        Json.Object (List.map (fun (k, v) -> (k, convert v)) fields)
  in
  Json.to_string (convert value)

(* A new provider step after a terminal finish starts a fresh
   assistant message (runner/llm.ts: each step settles its own
   message; the caller persists the previous step). Content,
   usage and finish reset so the fold holds only the current
   step; a Step_start inside one response (no finish yet) is
   a no-op. *)
let reset_step state =
  state.entries <- [];
  Hashtbl.clear state.text_slots;
  Hashtbl.clear state.reasoning_slots;
  Hashtbl.clear state.tools;
  Hashtbl.clear state.tool_input_text;
  state.invalid <- [];
  state.output <- false;
  state.usage <- None;
  state.terminal <- None;
  state.time_first_token <- None;
  state.time_streamed <- None

let reduce state event =
  (match event with
   | Text_delta { text; _ } | Reasoning_delta { text; _ }
   | Tool_input_delta { text; _ }
     when text <> "" && state.time_first_token = None ->
       state.time_first_token <- Some (Message.now_ms ())
   | Step_finish _ | Finish _ ->
       state.time_streamed <- Some (Message.now_ms ())
   | _ -> ());
  (match event with
   | Raw _ -> ()
   | Step_start _ ->
       if state.terminal <> None then reset_step state
   | _ -> state.output <- true);
  (match event with
   | Raw _ | Step_start _ -> ()
   | Text_start { id; native } ->
       ignore (ensure_slot state Text_slot id native)
   | Text_delta { id; text; native } ->
       reduce_delta state Text_slot id text native
   | Text_end { id; text; native } ->
       reduce_end state Text_slot id text native
   | Reasoning_start { id; native } ->
       ignore (ensure_slot state Reasoning_slot id native)
   | Reasoning_delta { id; text; native } ->
       reduce_delta state Reasoning_slot id text native
   | Reasoning_end { id; text; native } ->
       reduce_end state Reasoning_slot id text native
   | Tool_input_start { id; name; providerExecuted; native; _ } ->
       Hashtbl.replace state.tool_input_text id (Buffer.create 64);
       upsert_tool state id
         (tool_content ~id ~name ~executed:providerExecuted ~native
            ~state:(Message.Streaming { input = "" }))
   | Tool_input_delta { id; name; text; _ } ->
       let buffer =
         match Hashtbl.find_opt state.tool_input_text id with
         | Some buffer -> buffer
         | None ->
             let buffer = Buffer.create 64 in
             Hashtbl.replace state.tool_input_text id buffer;
             buffer
       in
       Buffer.add_string buffer text;
       upsert_tool state id
         (tool_content ~id ~name ~executed:None ~native:None
            ~state:(Message.Streaming { input = Buffer.contents buffer }))
   | Tool_input_end _ -> ()
   | Tool_input_error { id; name; raw; _ } ->
       state.invalid <- state.invalid @ [ (id, name, raw) ]
   | Tool_call { id; name; input; providerExecuted; native; _ } ->
       upsert_tool state id
         (tool_content ~id ~name ~executed:providerExecuted ~native
            ~state:
              (Message.Running
                 { input = input_record input; metadata = []; data = None }))
   | Tool_result { id; name; result; providerExecuted; native; metadata; _ } ->
       (* publish-stream-event.ts: the result replaces the running
          call's state, keeping its input; a JSON result is stored
          as JSON text under the $opencodeJsonResult native marker
          so hosted items replay verbatim. *)
       let prior_input, prior_native =
         match Hashtbl.find_opt state.tools id with
         | Some index -> (
             match List.nth_opt state.entries index with
             | Some
                 (Content
                    (Message.Tool
                       { state = Message.Running { input; _ }; native; _ })) ->
                 (input, native)
             | _ -> ([], None))
         | None -> ([], None)
       in
       let native =
         match native with Some _ -> native | None -> prior_native
       in
       let error_state message content =
         Message.Error
           {
             input = prior_input;
             error =
               {
                 Message.type_ = "tool.execution";
                 message;
                 status = None;
                 retryAfterMs = None;
               };
             content;
             metadata = None;
           }
       in
       let completed content =
         Message.Completed
           { input = prior_input; content; metadata }
       in
       let native, tool_state =
         match result with
         | Message.Object fields
           when List.assoc_opt "type" fields
                = Some (Message.String "error") ->
             let message =
               match List.assoc_opt "value" fields with
               | Some (Message.String s) -> s
               | Some value -> json_text value
               | None -> ""
             in
             (native, error_state message None)
         | Message.Object fields
           when List.assoc_opt "type" fields
                = Some (Message.String "json") ->
             let value =
               Option.value (List.assoc_opt "value" fields)
                 ~default:Message.Null
             in
             let native =
               Some
                 (("$opencodeJsonResult", Message.Bool true)
                 :: Option.value native ~default:[])
             in
             ( native,
               completed
                 [
                   Message.ToolText
                     { text = json_text value };
                 ] )
         | Message.Object fields
           when List.assoc_opt "type" fields
                = Some (Message.String "content") ->
             let items =
               match List.assoc_opt "value" fields with
               | Some (Message.Array items) -> items
               | _ -> []
             in
             let content =
               List.filter_map
                 (function
                   | Message.Object item -> (
                       match List.assoc_opt "type" item with
                       | Some (Message.String "text") -> (
                           match List.assoc_opt "text" item with
                           | Some (Message.String text) ->
                               Some (Message.ToolText { text })
                           | _ -> None)
                       | Some (Message.String "file") -> (
                           match
                             ( List.assoc_opt "uri" item,
                               List.assoc_opt "mime" item )
                           with
                           | Some (Message.String uri), Some (Message.String mime) ->
                               Some
                                 (Message.ToolFile
                                    { uri; mime; name = None })
                           | _ -> None)
                       | _ -> None)
                   | _ -> None)
                 items
             in
             (native, completed content)
         | Message.String text ->
             (native, completed [ Message.ToolText { text } ])
         | _ -> (native, completed [])
       in
       upsert_tool state id
         (tool_content ~id ~name ~executed:providerExecuted ~native
            ~state:tool_state)
   | Tool_progress { id; metadata } -> (
       (* publish-stream-event progress: only a called, unsettled
          tool takes progress; its running state metadata is
          replaced wholesale. *)
       match Hashtbl.find_opt state.tools id with
       | Some index -> (
           match List.nth_opt state.entries index with
           | Some
               (Content
                  (Message.Tool
                     ({ state = Message.Running running; _ } as tool))) ->
               state.entries <-
                 List.mapi
                   (fun i entry ->
                     if i = index then
                       Content
                         (Message.Tool
                            {
                              tool with
                              state =
                                Message.Running { running with metadata };
                            })
                     else entry)
                   state.entries
           | _ -> ())
       | None -> ())
   | Compaction _ -> ()
   | Step_finish { finish; usage; _ } ->
       if usage <> None then state.usage <- usage;
       state.terminal <- Some finish
   | Finish { finish; usage; _ } ->
       if usage <> None then state.usage <- usage;
       state.terminal <- Some finish);
  state

let content state =
  List.map
    (function
      | Slot slot -> (
          match slot.kind with
          | Text_slot ->
              Message.Text { text = slot_text slot; native = slot.native }
          | Reasoning_slot ->
              Message.Reasoning
                {
                  text = slot_text slot;
                  native = slot.native;
                  time_created = slot.time_created;
                  time_completed = slot.time_completed;
                })
      | Content content -> content)
    state.entries

let text state =
  content state
  |> List.filter_map (function
       | Message.Text t -> Some t.text
       | _ -> None)
  |> String.concat ""

(* SessionUsage.tokens: non-cached input, visible output
   (output minus reasoning, clamped), reasoning, cache read/write;
   missing or non-finite values become 0, negatives clamp to 0. *)
let tokens_of_usage usage =
  let safe = function
    | Some value when Float.is_finite value -> max 0. value
    | _ -> 0.
  in
  let visible_output =
    match usage with
    | None -> 0.
    | Some u ->
        max 0.
          (Option.value u.outputTokens ~default:0.
           -. Option.value u.reasoningTokens ~default:0.)
  in
  {
    Message.input =
      safe (Option.bind usage (fun u -> u.nonCachedInputTokens));
    output = safe (Some visible_output);
    reasoning = safe (Option.bind usage (fun u -> u.reasoningTokens));
    cache_read =
      safe (Option.bind usage (fun u -> u.cacheReadInputTokens));
    cache_write =
      safe (Option.bind usage (fun u -> u.cacheWriteInputTokens));
  }

type result = {
  content : Message.assistant_content list;
  usage : usage option;
  tokens : Message.tokens;
  finish : finish_details;
  invalid : (string * string * string) list;
  time_first_token : int64 option;
  time_streamed : int64 option;
}

(* ResponseFold.complete / loop collect: only after terminal finish.
   The loop error text is from packages/ai/src/loop.ts. *)
let complete state =
  match state.terminal with
  | None -> Stdlib.Error "The stream ended without a finish event."
  | Some finish ->
      Ok
        {
          content = content state;
          usage = state.usage;
          tokens = tokens_of_usage state.usage;
          finish;
          invalid = state.invalid;
          time_first_token = state.time_first_token;
          time_streamed =
            (match state.time_streamed with
             | Some _ as streamed -> streamed
             | None -> Some (Message.now_ms ()));
        }

let partial_text state = if state.output then Some (text state) else None

let fold events = List.fold_left reduce (empty ()) events

(* Decode an SSE body of provider-neutral event JSON payloads and fold
   it into one turn result. Unknown event types are tolerated and
   ignored, matching the original forward-compatibility rule. *)
let of_sse ?include_done body =
  let payloads = Stream.parse_all ?include_done body in
  let events =
    List.filter_map
      (fun payload ->
        match Stream.Json.parse_opt payload with
        | Some json -> decode json
        | None -> None)
      payloads
  in
  complete (fold events)
