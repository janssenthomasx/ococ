(* Mirror stub for lib/provider_anthropic.ml (1933 lines, not
   ported): type shapes provider_alibaba reaches verbatim,
   path / default_max_tokens / text_block verbatim. The
   protocol engine (body / cache_markers / lower_message* /
   parser) is a deterministic encoding mirror, as in
   provider_openai.ml; the SLA side mirrors it (pan_ helpers). *)

let path = "/messages"
let default_max_tokens = 32_000

type tool = Provider_openai.tool
type part = Ai_core.Content_part.t

type message =
  | System_update of string
  | User of string
  | User_content of part list
  | Assistant of {
      text : string;
      thinking : string option;
      signature : string option;
      tool_calls : Provider_openai.tool_call list;
    }
  | Tool_result of { id : string; content : string; is_error : bool }
  | Tool_result_content of {
      id : string;
      content : part list;
      is_error : bool;
    }
  | Assistant_content of part list
  | Assistant_compaction of { provider : string; text : string option }
  | Effort_update of string option

type tool_choice = Auto | Any | None_choice | Tool of string

type request = {
  provider : string;
  model : string;
  system : string list;
  messages : message list;
  tools : tool list;
  tool_choice : tool_choice option;
  max_tokens : int option;
  temperature : float option;
  top_p : float option;
  top_k : int option;
  cache : Ai_core.Cache_policy.policy option;
  cache_explicit : Ai_core.Cache_policy.explicit option;
  cache_manual : Ai_core.Cache_policy.manual;
}

let default_request ?(provider = "anthropic") ~model messages =
  {
    provider;
    model;
    system = [];
    messages;
    tools = [];
    tool_choice = None;
    max_tokens = None;
    temperature = None;
    top_p = None;
    top_k = None;
    cache = None;
    cache_explicit = None;
    cache_manual = Ai_core.Cache_policy.empty_manual;
  }

let obj = Provider_openai.obj
let str = Provider_openai.str
let text_block text = obj [ ("type", str "text"); ("text", str text) ]

let encode_tool_choice = function
  | None -> Message.Null
  | Some Auto -> obj [ ("type", str "auto") ]
  | Some Any -> obj [ ("type", str "any") ]
  | Some None_choice -> obj [ ("type", str "none") ]
  | Some (Tool name) -> obj [ ("type", str "tool"); ("name", str name) ]

let lower_message ?(provider = "anthropic") message =
  let base kind fields =
    obj
      ([ ("stub", str "anthropic"); ("kind", str kind);
         ("provider", str provider) ]
      @ fields)
  in
  match message with
  | System_update text -> base "system_update" [ ("text", str text) ]
  | User text -> base "user" [ ("text", str text) ]
  | User_content parts ->
      base "user_content"
        [ ("parts", Provider_openai.encode_parts parts) ]
  | Assistant { text; thinking; signature; tool_calls } ->
      base "assistant"
        [
          ("text", str text);
          ("thinking", Provider_openai.opt_str thinking);
          ("signature", Provider_openai.opt_str signature);
          ( "tool_calls",
            Message.Array
              (List.map Provider_openai.encode_tool_call tool_calls) );
        ]
  | Tool_result { id; content; is_error } ->
      base "tool_result"
        [
          ("id", str id);
          ("content", str content);
          ("is_error", Message.Bool is_error);
        ]
  | Tool_result_content { id; content; is_error } ->
      base "tool_result_content"
        [
          ("id", str id);
          ("parts", Provider_openai.encode_parts content);
          ("is_error", Message.Bool is_error);
        ]
  | Assistant_content parts ->
      base "assistant_content"
        [ ("parts", Provider_openai.encode_parts parts) ]
  | Assistant_compaction { provider = p; text } ->
      base "assistant_compaction"
        [ ("compaction_provider", str p);
          ("text", Provider_openai.opt_str text) ]
  | Effort_update effort ->
      base "effort_update" [ ("effort", Provider_openai.opt_str effort) ]

(* marker_of is queried for part indices 0..3 and the answers
   encoded, so Alibaba's marker routing is observable. *)
let lower_message_cached ?provider marker_of message =
  let lowered = lower_message ?provider message in
  let markers =
    Message.Array
      (List.map
         (fun part -> Provider_openai.opt_json (marker_of part))
         [ 0; 1; 2; 3 ])
  in
  match lowered with
  | Message.Object fields -> obj (fields @ [ ("markers", markers) ])
  | other -> other

let cache_markers request =
  let tool_markers =
    List.mapi
      (fun index _ ->
        match List.assoc_opt index request.cache_manual.tool_hints with
        | Some h -> Some (Provider_openai.marker_of_hint h)
        | None -> None)
      request.tools
  in
  let system_markers =
    List.mapi
      (fun index _ ->
        match List.assoc_opt index request.cache_manual.system_hints with
        | Some h -> Some (Provider_openai.marker_of_hint h)
        | None -> None)
      request.system
  in
  let n = List.length request.messages in
  let message_markers =
    List.mapi
      (fun index _ ->
        List.map
          (fun part ->
            match
              List.assoc_opt (index, part)
                request.cache_manual.message_hints
            with
            | Some h -> Some (Provider_openai.marker_of_hint h)
            | None ->
                if
                  Provider_openai.explicit_targets_messages
                    request.cache_explicit
                  && index = n - 1 && part = 0
                then
                  Some (Provider_openai.marker_of_hint { ttl = None })
                else None)
          [ 0; 1; 2; 3; 4; 5 ])
      request.messages
  in
  (tool_markers, system_markers, message_markers)

let body request =
  obj
    [
      ("model", str request.model);
      ("provider", str request.provider);
      ("system", Provider_openai.strs request.system);
      ( "messages",
        Message.Array (List.map lower_message request.messages) );
      ( "tools",
        Message.Array (List.map Provider_openai.encode_tool request.tools) );
      ("tool_choice", encode_tool_choice request.tool_choice);
      ("max_tokens", Provider_openai.opt_int request.max_tokens);
      ("temperature", Provider_openai.opt_float request.temperature);
      ("top_p", Provider_openai.opt_float request.top_p);
      ("top_k", Provider_openai.opt_int request.top_k);
      ("cache", Provider_openai.encode_policy request.cache);
      ("cache_explicit", Provider_openai.encode_explicit request.cache_explicit);
      ("cache_manual", Provider_openai.encode_manual request.cache_manual);
      ("thinking", obj [ ("type", str "stub-anthropic") ]);
      ("output_config", obj [ ("effort", str "stub") ]);
    ]

type parser = {
  metadata_key : string;
  include_raw : bool;
  mutable count : int;
}

let create_parser ?(metadata_key = "anthropic") ?(include_raw = false) () =
  { metadata_key; include_raw; count = 0 }

let step parser payload =
  parser.count <- parser.count + 1;
  if payload = "ERR" then
    Error (Provider_openai.stub_error "stub anthropic step error" "stub")
  else
    Ok
      [
        Turn.Raw
          (obj
             [
               ("stub", str "anthropic-step");
               ("payload", str payload);
               ("key", str parser.metadata_key);
               ("include_raw", Message.Bool parser.include_raw);
               ("count", Message.Int parser.count);
             ]);
      ]
