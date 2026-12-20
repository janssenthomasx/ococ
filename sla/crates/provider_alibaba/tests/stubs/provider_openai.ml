(* Mirror stub for lib/provider_openai.ml (2004 lines, not
   ported): type shapes provider_alibaba reaches verbatim
   (tool.freeform collapsed to its format string; error.http
   collapsed to a string option), the small JSON helpers
   verbatim (obj/str/opt_field/field/string_field), path and
   framing_error verbatim. The protocol engine (body /
   cache_markers / lower_message* / custom_tools / parser) is
   a deterministic encoding mirror: every input Alibaba
   forwards is encoded into the returned JSON / events so
   Alibaba's own wiring (placeholder conversion, field
   replacement order, marker routing, DONE handling) is
   differentially observable. The SLA side mirrors this file
   function-for-function (po_ helpers in provider_alibaba.sla). *)

let path = "/chat/completions"

type tool = {
  name : string;
  description : string;
  input_schema : Message.json;
  async_ : bool option;
  native : Message.json option;
  freeform : string option;
}

type tool_call = {
  id : string;
  name : string;
  input : Message.json;
  native : (string * Message.json) list option;
}

type part = Ai_core.Content_part.t

type message =
  | System of string
  | System_update of string
  | User of string
  | User_content of part list
  | Assistant of {
      text : string;
      reasoning : string option;
      reasoning_parts : (string * (string * Message.json) list option) list;
      tool_calls : tool_call list;
    }
  | Tool_result of { id : string; content : string }
  | Tool_result_content of { id : string; content : part list }
  | Assistant_content of part list
  | Assistant_compaction of {
      provider : string;
      id : string option;
      encrypted : string option;
      text : string option;
    }
  | Effort_update of string option

type tool_choice = Auto | None_choice | Required | Function of string

type request = {
  provider : string;
  model : string;
  messages : message list;
  tools : tool list;
  tool_choice : tool_choice option;
  max_tokens : int option;
  temperature : float option;
  top_p : float option;
  reasoning_effort : string option;
  cache : Ai_core.Cache_policy.policy option;
  cache_explicit : Ai_core.Cache_policy.explicit option;
  cache_manual : Ai_core.Cache_policy.manual;
  cache_marker_writer : bool option;
  freeform_formats : string list;
}

let default_request ~provider ~model messages =
  {
    provider;
    model;
    messages;
    tools = [];
    tool_choice = None;
    max_tokens = None;
    temperature = None;
    top_p = None;
    reasoning_effort = None;
    cache = None;
    cache_explicit = None;
    cache_manual = Ai_core.Cache_policy.empty_manual;
    cache_marker_writer = None;
    freeform_formats = [];
  }

let obj fields = Message.Object fields
let str s = Message.String s

let opt_field name value fields =
  match value with None -> fields | Some v -> fields @ [ (name, v) ]

let field name = function
  | Message.Object fields -> List.assoc_opt name fields
  | _ -> None

let string_field name json =
  match field name json with Some (Message.String s) -> Some s | _ -> None

type error = {
  message : string;
  problem : string;
  status : int option;
  code : string option;
  retry_after_ms : int option;
  body : string option;
  http : string option;
  cause : string option;
}

let framing_error message =
  {
    message;
    problem = "invalid-output";
    status = None;
    code = None;
    retry_after_ms = None;
    body = None;
    http = None;
    cause = None;
  }

let stub_error message problem =
  {
    message;
    problem;
    status = None;
    code = None;
    retry_after_ms = None;
    body = None;
    http = None;
    cause = None;
  }

(* --- deterministic encodings of forwarded inputs --- *)

let opt_str = function None -> Message.Null | Some s -> str s
let opt_int = function None -> Message.Null | Some i -> Message.Int i
let opt_bool = function None -> Message.Null | Some b -> Message.Bool b
let opt_float = function None -> Message.Null | Some f -> Message.Float f
let opt_json = function None -> Message.Null | Some j -> j
let strs xs = Message.Array (List.map str xs)

let encode_part = function
  | Ai_core.Content_part.Text text ->
      obj [ ("type", str "text"); ("text", str text) ]
  | Ai_core.Content_part.Media { asset; filename; native } ->
      obj
        [
          ("type", str "media");
          ("source", str asset.source);
          ("media_type", str asset.media_type);
          ("filename", opt_str filename);
          ("native", opt_json native);
        ]

let encode_parts parts = Message.Array (List.map encode_part parts)

let encode_native = function
  | None -> Message.Null
  | Some pairs -> obj pairs

let encode_tool_call (call : tool_call) =
  obj
    [
      ("id", str call.id);
      ("name", str call.name);
      ("input", call.input);
      ("native", encode_native call.native);
    ]

let encode_tool (tool : tool) =
  obj
    [
      ("name", str tool.name);
      ("description", str tool.description);
      ("input_schema", tool.input_schema);
      ("async", opt_bool tool.async_);
      ("native", opt_json tool.native);
      ("freeform", opt_str tool.freeform);
    ]

let encode_tool_choice = function
  | None -> Message.Null
  | Some Auto -> obj [ ("type", str "auto") ]
  | Some None_choice -> obj [ ("type", str "none") ]
  | Some Required -> obj [ ("type", str "required") ]
  | Some (Function name) ->
      obj [ ("type", str "function"); ("name", str name) ]

let encode_hint (hint : Ai_core.Cache_policy.hint) = opt_str hint.ttl

let encode_strategy = function
  | Ai_core.Cache_policy.Latest_user_message -> str "latest-user"
  | Ai_core.Cache_policy.Latest_assistant -> str "latest-assistant"
  | Ai_core.Cache_policy.Tail n ->
      obj [ ("type", str "tail"); ("n", Message.Int n) ]

let encode_policy = function
  | None -> Message.Null
  | Some Ai_core.Cache_policy.Auto -> str "auto"
  | Some Ai_core.Cache_policy.None_policy -> str "none"
  | Some (Ai_core.Cache_policy.Object o) ->
      obj
        [
          ("tools", opt_bool o.tools);
          ("system", opt_bool o.system);
          ( "messages",
            match o.messages with
            | None -> str "absent"
            | Some None -> Message.Null
            | Some (Some s) -> encode_strategy s );
          ("ttl", opt_str o.ttl);
        ]

let encode_explicit = function
  | None -> Message.Null
  | Some Ai_core.Cache_policy.No_explicit -> str "no-explicit"
  | Some Ai_core.Cache_policy.Explicit_all -> str "explicit-all"
  | Some (Ai_core.Cache_policy.Explicit_targets t) ->
      obj
        [
          ("targets", strs t.targets);
          ("max_breakpoints", opt_int t.max_breakpoints);
        ]

let encode_manual (manual : Ai_core.Cache_policy.manual) =
  obj
    [
      ( "tool_hints",
        Message.Array
          (List.map
             (fun (i, h) -> Message.Array [ Message.Int i; encode_hint h ])
             manual.tool_hints) );
      ( "system_hints",
        Message.Array
          (List.map
             (fun (i, h) -> Message.Array [ Message.Int i; encode_hint h ])
             manual.system_hints) );
      ( "message_hints",
        Message.Array
          (List.map
             (fun ((i, p), h) ->
               Message.Array [ Message.Int i; Message.Int p; encode_hint h ])
             manual.message_hints) );
    ]

let marker_of_hint (hint : Ai_core.Cache_policy.hint) =
  obj [ ("type", str "cache_control"); ("ttl", opt_str hint.ttl) ]

let explicit_targets_messages = function
  | Some (Ai_core.Cache_policy.Explicit_targets t) ->
      List.mem "messages" t.targets
  | _ -> false

let custom_tools tools formats =
  List.filter_map
    (fun (tool : tool) ->
      match tool.freeform with
      | Some format when List.mem format formats -> Some tool.name
      | _ -> None)
    tools

let lower_message_cached ?(custom = []) marker message =
  let base kind fields =
    obj
      ([ ("stub", str "openai"); ("kind", str kind) ]
      @ fields
      @ [ ("custom", strs custom); ("marker", opt_json marker) ])
  in
  match message with
  | System text -> base "system" [ ("text", str text) ]
  | System_update text -> base "system_update" [ ("text", str text) ]
  | User text -> base "user" [ ("text", str text) ]
  | User_content parts -> base "user_content" [ ("parts", encode_parts parts) ]
  | Assistant { text; reasoning; reasoning_parts; tool_calls } ->
      base "assistant"
        [
          ("text", str text);
          ("reasoning", opt_str reasoning);
          ( "reasoning_parts",
            Message.Array
              (List.map
                 (fun (t, native) ->
                   obj [ ("text", str t); ("native", encode_native native) ])
                 reasoning_parts) );
          ("tool_calls", Message.Array (List.map encode_tool_call tool_calls));
        ]
  | Tool_result { id; content } ->
      base "tool_result" [ ("id", str id); ("content", str content) ]
  | Tool_result_content { id; content } ->
      base "tool_result_content"
        [ ("id", str id); ("parts", encode_parts content) ]
  | Assistant_content parts ->
      base "assistant_content" [ ("parts", encode_parts parts) ]
  | Assistant_compaction { provider; id; encrypted; text } ->
      base "assistant_compaction"
        [
          ("provider", str provider);
          ("id", opt_str id);
          ("encrypted", opt_str encrypted);
          ("text", opt_str text);
        ]
  | Effort_update effort -> base "effort_update" [ ("effort", opt_str effort) ]

let lower_message ?(custom = []) message =
  lower_message_cached ~custom None message

let lower_messages_cached ?(custom = []) marker = function
  | Tool_result_content { id; content } as message ->
      let media =
        List.length
          (List.filter
             (function Ai_core.Content_part.Media _ -> true | _ -> false)
             content)
      in
      if media = 0 then [ lower_message_cached ~custom marker message ]
      else
        [
          lower_message_cached ~custom marker message;
          obj
            [
              ("stub", str "openai-hoist");
              ("id", str id);
              ("media", Message.Int media);
            ];
        ]
  | message -> [ lower_message_cached ~custom marker message ]

let cache_markers request =
  let n = List.length request.messages in
  let message_markers =
    List.mapi
      (fun index _ ->
        let hint =
          List.find_map
            (fun ((i, _), h) -> if i = index then Some h else None)
            request.cache_manual.message_hints
        in
        let marker =
          match hint with
          | Some h -> Some (marker_of_hint h)
          | None ->
              if
                explicit_targets_messages request.cache_explicit
                && index = n - 1
              then Some (marker_of_hint { ttl = None })
              else None
        in
        (index, marker))
      request.messages
  in
  let tool_markers =
    List.mapi
      (fun index _ ->
        match List.assoc_opt index request.cache_manual.tool_hints with
        | Some h -> Some (marker_of_hint h)
        | None -> None)
      request.tools
  in
  (message_markers, tool_markers)

let body request =
  obj
    [
      ("model", str request.model);
      ("provider", str request.provider);
      ( "messages",
        Message.Array
          (List.map (lower_message ~custom:[]) request.messages) );
      ("tools", Message.Array (List.map encode_tool request.tools));
      ("tool_choice", encode_tool_choice request.tool_choice);
      ("max_tokens", opt_int request.max_tokens);
      ("temperature", opt_float request.temperature);
      ("top_p", opt_float request.top_p);
      ("reasoning_effort", opt_str request.reasoning_effort);
      ("cache", encode_policy request.cache);
      ("cache_explicit", encode_explicit request.cache_explicit);
      ("cache_manual", encode_manual request.cache_manual);
      ("cache_marker_writer", opt_bool request.cache_marker_writer);
      ("freeform_formats", strs request.freeform_formats);
      ("enable_thinking", Message.Bool false);
      ("stream", Message.Bool true);
    ]

(* --- parser mirror --- *)

type parser = {
  metadata_key : string;
  include_raw : bool;
  mutable finished : bool;
  mutable count : int;
}

let create_parser ?(metadata_key = "openai") ?(include_raw = false) () =
  { metadata_key; include_raw; finished = false; count = 0 }

let step parser payload =
  parser.count <- parser.count + 1;
  if payload = "ERR" then
    Error (stub_error "stub openai step error" "stub")
  else begin
    if payload = "FINISH" then parser.finished <- true;
    Ok
      [
        Turn.Raw
          (obj
             [
               ("stub", str "openai-step");
               ("payload", str payload);
               ("key", str parser.metadata_key);
               ("include_raw", Message.Bool parser.include_raw);
               ("count", Message.Int parser.count);
             ]);
      ]
  end

let finish_events parser =
  if parser.count = 0 then
    Error (stub_error "stub finish with no frames" "stub-finish")
  else Ok [ Turn.Raw (str "stub-finish-events") ]
