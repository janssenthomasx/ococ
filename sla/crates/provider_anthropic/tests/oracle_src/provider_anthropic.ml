(* Anthropic Messages protocol adapter, aligned with opencode
   packages/ai/src/protocols/anthropic-messages.ts (adapter id
   "anthropic-messages", DEFAULT_BASE_URL, PATH, DEFAULT_MAX_TOKENS,
   request lowering, SSE event state machine, finish/usage mapping,
   anthropic-version and interleaved-thinking beta headers). *)

let adapter = "anthropic-messages"
let default_base_url = "https://api.anthropic.com/v1"
let path = "/messages"
let default_max_tokens = 32_000
let min_thinking_budget = 1_024

let headers =
  [
    ("anthropic-version", "2023-06-01");
    ("anthropic-beta", "interleaved-thinking-2025-05-14");
  ]

type tool = Provider_openai.tool

type part = Ai_core.Content_part.t

type message =
  | System_update of string
  | Tools_update of {
      add : tool list;
      remove : string list;
      text : string option;
    }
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
  (* Hosted server tools (anthropic-messages.ts lowerServerToolCall/
     lowerServerToolResult): provider-executed call + typed result
     blocks stay inside the assistant message, payload round-trips
     verbatim from native[metadataKey].result. *)
  | Assistant_hosted of {
      calls : Provider_openai.tool_call list;
      results : (string * string * Message.json) list;
      (* id, name, payload *)
    }
  | Assistant_compaction of {
      provider : string;
      text : string option;
    }
  | Effort_update of string option

type tool_choice = Auto | Any | None_choice | Tool of string

type thinking =
  | Adaptive
  | Enabled of int (* budget_tokens *)
  | Disabled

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
  stop_sequences : string list option;
  thinking : thinking option;
  (* native.thinking verbatim (between_tools / block_binding /
     display); wins over [thinking] when present. *)
  native_thinking : Message.json option;
  (* capabilities.reasoning.blockBinding override; None detects
     from the model id (Claude >= 5.1). *)
  block_binding_capability : bool option;
  (* native.contextManagement verbatim -> context_management. *)
  native_context_management : Message.json option;
  metadata : Message.json option;
  service_tier : string option;
  output_effort : string option;
  (* native options passthrough (anthropic-messages.ts Options):
     speed/container/inference_geo/cache_control/output format. *)
  speed : string option;
  container : Message.json option;
  inference_geo : string option;
  cache_control : Message.json option;
  output_format : Message.json option;
  (* capabilities.systemUpdates override; None detects from
     model id (Opus 4.8+ / Claude 5+). *)
  system_updates : bool option;
  tool_updates : string list;
  cache_auto : bool;
  (* LLMRequest.cache / explicit / manual CacheHints; explicit
     defaults to the protocol capability (explicit: true), so
     gateway routes pass gatewayCache(model) here. *)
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
    stop_sequences = None;
    thinking = None;
    native_thinking = None;
    block_binding_capability = None;
    native_context_management = None;
    metadata = None;
    service_tier = None;
    output_effort = None;
    speed = None;
    container = None;
    inference_geo = None;
    cache_control = None;
    output_format = None;
    system_updates = None;
    tool_updates = [];
    cache_auto = true;
    cache = None;
    cache_explicit = None;
    cache_manual = Ai_core.Cache_policy.empty_manual;
  }

let obj = Provider_openai.obj
let opt_field = Provider_openai.opt_field
let str = Provider_openai.str
let field = Provider_openai.field
let string_field = Provider_openai.string_field
let float_field = Provider_openai.float_field
let int_field = Provider_openai.int_field

let text_block text = obj [ ("type", str "text"); ("text", str text) ]


(* lowerMedia (anthropic-messages.ts). *)
let lower_media_part (asset : Ai_core.Media.asset) filename =
  let media_type = Mime.essence asset.media_type in
  let starts prefix =
    String.length media_type >= String.length prefix
    && String.sub media_type 0 (String.length prefix) = prefix
  in
  let source () =
    match asset.source with
    | Ai_core.Media.Url { url; _ } ->
        obj [ ("type", str "url"); ("url", str url) ]
    | Ai_core.Media.Ref { id; _ } ->
        obj [ ("type", str "file"); ("file_id", str id) ]
    | _ -> (
        match Ai_core.Media.inline asset with
        | Some (inline_type, data, _) ->
            obj
              [
                ("type", str "base64");
                ("media_type", str inline_type);
                ("data", str data);
              ]
        | None ->
            failwith
              "Anthropic Messages requires inline media (bytes or base64);                ref sources must be materialized first")
  in
  if starts "video/" then
    obj [ ("type", str "video"); ("source", source ()) ]
  else if starts "image/" then
    obj [ ("type", str "image"); ("source", source ()) ]
  else if media_type = "application/pdf" || media_type = "text/plain" then
    let document_source =
      if media_type = "text/plain" then
        match Ai_core.Media.inline asset with
        | Some (_, data, _) ->
            obj
              [
                ("type", str "text");
                ("media_type", str "text/plain");
                ("data", str (Mime.base64_decode data));
              ]
        | None ->
            failwith
              "Anthropic Messages requires inline media (bytes or base64);                url sources must be materialized first"
      else source ()
    in
    obj
      ([ ("type", str "document"); ("source", document_source) ]
      @
      match filename with
      | Some filename -> [ ("title", str filename) ]
      | None -> [])
  else
    failwith ("Anthropic Messages does not support media type " ^ media_type)

let lower_content_block = function
  | Ai_core.Content_part.Text text -> text_block text
  | Ai_core.Content_part.Media { asset; filename; _ } ->
      lower_media_part asset filename

let with_marker marker block =
  match (marker, block) with
  | Some marker, Message.Object fields ->
      Message.Object (fields @ [ ("cache_control", marker) ])
  | _ -> block

(* scrubToolCallID: Anthropic tool ids allow [a-zA-Z0-9_-] only. *)
let scrub_tool_call_id id =
  String.map
    (fun c ->
      if
        (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
        || c = '_' || c = '-'
      then c
      else '_')
    id

let lower_message ?(provider = "anthropic") = function
  | System_update text ->
      obj
        [
          ("role", str "system");
          ( "content",
            Message.Array
              [
                obj
                  [
                    ("type", str "text");
                    ("text", str text);
                    ("cache_control", Message.Null);
                  ];
              ] );
        ]
  | Tools_update { add; remove; text } ->
      obj
        [
          ("role", str "system");
          ( "content",
            Message.Array
              (List.map
                 (fun (tool : tool) ->
                   obj
                     [
                       ("type", str "tool_addition");
                       ( "tool",
                         obj
                           [
                             ("type", str "tool_definition");
                             ( "definition",
                               obj
                                 [
                                   ("name", str tool.name);
                                   ("description", str tool.description);
                                   ("input_schema", tool.input_schema);
                                 ] );
                           ] );
                     ])
                 add
              @ List.map
                  (fun name ->
                    obj
                      [
                        ("type", str "tool_removal");
                        ( "tool",
                          obj
                            [
                              ("type", str "tool_reference");
                              ("name", str name);
                            ] );
                      ])
                  remove
              @ (match text with
                 | Some text ->
                     [
                       obj
                         [
                           ("type", str "text");
                           ("text", str text);
                           ("cache_control", Message.Null);
                         ];
                     ]
                 | None -> [])) );
        ]
  | User text ->
      obj
        [
          ("role", str "user");
          ("content", Message.Array [ text_block text ]);
        ]
  | Assistant { text; thinking; signature; tool_calls } ->
      let blocks = ref [] in
      (match thinking with
       | Some thinking_text ->
           blocks :=
             obj
               [
                 ("type", str "thinking");
                 ("thinking", str thinking_text);
                 ("signature", str (Option.value signature ~default:""));
               ]
             :: !blocks
       | None -> ());
      if text <> "" then blocks := text_block text :: !blocks;
      List.iter
        (fun (call : Provider_openai.tool_call) ->
          blocks :=
            obj
              [
                ("type", str "tool_use");
                ("id", str (scrub_tool_call_id call.id));
                ("name", str call.name);
                ("input", call.input);
              ]
            :: !blocks)
        tool_calls;
      obj
        [
          ("role", str "assistant");
          ("content", Message.Array (List.rev !blocks));
        ]
  | User_content parts ->
      obj
        [
          ("role", str "user");
          ("content", Message.Array (List.map lower_content_block parts));
        ]
  | Assistant_content parts ->
      if
        List.exists
          (function Ai_core.Content_part.Media _ -> true | _ -> false)
          parts
      then
        failwith
          "Anthropic Messages assistant messages only support text, \
           reasoning, and tool-call content for now"
      else
        obj
          [
            ("role", str "assistant");
            ( "content",
              Message.Array
                (List.filter_map
                   (function
                     | Ai_core.Content_part.Text text
                       when String.trim text <> "" ->
                         Some (text_block text)
                     | _ -> None)
                   parts) );
          ]
  | Assistant_hosted { calls; results } ->
      let result_type name =
        match name with
        | "web_search" -> "web_search_tool_result"
        | "code_execution" -> "code_execution_tool_result"
        | "web_fetch" -> "web_fetch_tool_result"
        | other ->
            failwith
              (Printf.sprintf
                 "Anthropic Messages does not know how to round-trip \
                  server tool result for %s"
                 other)
      in
      obj
        [
          ("role", str "assistant");
          ( "content",
            Message.Array
              (List.map
                 (fun (call : Provider_openai.tool_call) ->
                   obj
                     [
                       ("type", str "server_tool_use");
                       ("id", str (scrub_tool_call_id call.id));
                       ("name", str call.name);
                       ("input", call.input);
                     ])
                 calls
              @ List.map
                  (fun (id, name, payload) ->
                    obj
                      [
                        ("type", str (result_type name));
                        ("tool_use_id", str (scrub_tool_call_id id));
                        ("content", payload);
                      ])
                  results) );
        ]
  | Assistant_compaction { provider = part_provider; text } ->
      (* anthropic-messages.ts: a compaction block replays only
         to its originating provider and API, with its text. *)
      (match text with
       | Some text when part_provider = provider ->
           obj
             [ ("role", str "assistant");
               ( "content",
                 Message.Array
                   [ obj
                       [ ("type", str "compaction");
                         ("content", str text) ] ] ) ]
       | _ ->
           failwith
             "Compaction state must be replayed to its originating \
              provider and API")
  | Effort_update effort ->
      (* anthropic-messages.ts effort marker: native system message
         with empty content and output_config; unset effort is the
         default "high". *)
      obj
        [
          ("role", str "system");
          ("content", Message.Array []);
          ( "output_config",
            obj
              [
                ( "effort",
                  str (Option.value effort ~default:"high") );
              ] );
        ]
  | Tool_result { id; content; is_error } ->
      let block =
        [
          ("type", str "tool_result");
          ("tool_use_id", str (scrub_tool_call_id id));
          ("content", str content);
        ]
      in
      let block =
        if is_error then block @ [ ("is_error", Message.Bool true) ]
        else block
      in
      obj
        [
          ("role", str "user");
          ("content", Message.Array [ obj block ]);
        ]
  | Tool_result_content { id; content; is_error } ->
      let block =
        [
          ("type", str "tool_result");
          ("tool_use_id", str (scrub_tool_call_id id));
          ( "content",
            Message.Array (List.map lower_content_block content) );
        ]
      in
      let block =
        if is_error then block @ [ ("is_error", Message.Bool true) ]
        else block
      in
      obj
        [
          ("role", str "user");
          ("content", Message.Array [ obj block ]);
        ]

(* Marker lookup by abstract part index: reasoning parts never
   carry cache_control in the lowering, text/tool-call/tool-result
   do (anthropic-messages.ts lowerMessages). *)
let lower_message_cached ?provider marker_of = function
  | (System_update _ | Tools_update _) as message ->
      lower_message ?provider message
  | User text ->
      let block = text_block text in
      let block =
        match marker_of 0 with
        | Some marker ->
            (match block with
             | Message.Object fields ->
                 Message.Object (fields @ [ ("cache_control", marker) ])
             | other -> other)
        | None -> block
      in
      obj [ ("role", str "user"); ("content", Message.Array [ block ]) ]
  | User_content parts ->
      obj
        [
          ("role", str "user");
          ( "content",
            Message.Array
              (List.mapi
                 (fun index part ->
                   with_marker (marker_of index) (lower_content_block part))
                 parts) );
        ]
  | Assistant_content _ as message -> lower_message ?provider message
  | Assistant_hosted _ as message -> lower_message ?provider message
  | Assistant_compaction _ as message -> lower_message ?provider message
  | Effort_update _ as message -> lower_message ?provider message
  | Assistant { text; thinking; signature; tool_calls } ->
      let blocks = ref [] in
      let part = ref 0 in
      (match thinking with
       | Some thinking_text ->
           blocks :=
             obj
               [
                 ("type", str "thinking");
                 ("thinking", str thinking_text);
                 ("signature", str (Option.value signature ~default:""));
               ]
             :: !blocks;
           incr part
       | None -> ());
      if text <> "" then begin
        let block = text_block text in
        let block =
          match marker_of !part with
          | Some marker ->
              (match block with
               | Message.Object fields ->
                   Message.Object (fields @ [ ("cache_control", marker) ])
               | other -> other)
          | None -> block
        in
        blocks := block :: !blocks;
        incr part
      end;
      List.iter
        (fun (call : Provider_openai.tool_call) ->
          let fields =
            [
              ("type", str "tool_use");
              ("id", str (scrub_tool_call_id call.id));
              ("name", str call.name);
              ("input", call.input);
            ]
          in
          let fields =
            match marker_of !part with
            | Some marker -> fields @ [ ("cache_control", marker) ]
            | None -> fields
          in
          blocks := obj fields :: !blocks;
          incr part)
        tool_calls;
      obj
        [
          ("role", str "assistant");
          ("content", Message.Array (List.rev !blocks));
        ]
  | Tool_result { id; content; is_error } ->
      let block =
        [
          ("type", str "tool_result");
          ("tool_use_id", str (scrub_tool_call_id id));
          ("content", str content);
        ]
      in
      let block =
        if is_error then block @ [ ("is_error", Message.Bool true) ] else block
      in
      let block =
        match marker_of 0 with
        | Some marker -> block @ [ ("cache_control", marker) ]
        | None -> block
      in
      obj
        [
          ("role", str "user");
          ("content", Message.Array [ obj block ]);
        ]
  | Tool_result_content { id; content; is_error } ->
      let block =
        [
          ("type", str "tool_result");
          ("tool_use_id", str (scrub_tool_call_id id));
          ( "content",
            Message.Array (List.map lower_content_block content) );
        ]
      in
      let block =
        if is_error then block @ [ ("is_error", Message.Bool true) ]
        else block
      in
      let block =
        match marker_of 0 with
        | Some marker -> block @ [ ("cache_control", marker) ]
        | None -> block
      in
      obj
        [
          ("role", str "user");
          ("content", Message.Array [ obj block ]);
        ]

let fit_thinking_budget budget max_tokens =
  (* ProviderShared.fitThinkingBudget with MIN_THINKING_BUDGET:
     budget at or below half the output limit passes through
     unchanged (including 0/-1/small values); above it, cap at
     max(minimum, floor(max_tokens / 2)). *)
  if float_of_int budget <= float_of_int max_tokens /. 2. then budget
  else max min_thinking_budget (max_tokens / 2)

module Cache = Ai_core.Cache_policy

let explicit_of_request request =
  Option.value request.cache_explicit ~default:Cache.Explicit_all

let policy_of_request request =
  match request.cache with
  | Some _ as policy -> policy
  | None -> if request.cache_auto then None else Some Cache.None_policy

let abstract_part kind : Cache.part = { kind; cache = None }

let abstract_message = function
  | User _ ->
      { Cache.role = "user"; content = [ abstract_part "text" ]; marker = false }
  | User_content parts ->
      {
        Cache.role = "user";
        content =
          List.map
            (function
              | Ai_core.Content_part.Text _ -> abstract_part "text"
              | Ai_core.Content_part.Media _ -> abstract_part "media")
            parts;
        marker = false;
      }
  | Assistant { text; thinking; tool_calls; _ } ->
      {
        Cache.role = "assistant";
        content =
          (match thinking with
           | Some _ -> [ abstract_part "reasoning" ]
           | None -> [])
          @ (if text <> "" then [ abstract_part "text" ] else [])
          @ List.map (fun _ -> abstract_part "tool-call") tool_calls;
        marker = false;
      }
  | Assistant_content parts ->
      {
        Cache.role = "assistant";
        content =
          List.map
            (function
              | Ai_core.Content_part.Text _ -> abstract_part "text"
              | Ai_core.Content_part.Media _ -> abstract_part "media")
            parts;
        marker = false;
      }
  | Assistant_hosted { calls; results } ->
      {
        Cache.role = "assistant";
        content =
          List.map (fun _ -> abstract_part "tool-call") calls
          @ List.map (fun _ -> abstract_part "tool-result") results;
        marker = false;
      }
  | Assistant_compaction _ ->
      { Cache.role = "assistant";
        content = [ abstract_part "compaction" ];
        marker = false }
  | Effort_update _ ->
      { Cache.role = "system"; content = []; marker = true }
  | System_update _ | Tools_update _ ->
      { Cache.role = "system"; content = [ abstract_part "text" ]; marker = false }
  | Tool_result _ | Tool_result_content _ ->
      {
        Cache.role = "tool";
        content = [ abstract_part "tool-result" ];
        marker = false;
      }

(* applyCachePolicy; system indices address the non-empty system
   parts, message indices the request messages. *)
let cache_placement request : Cache.manual =
  let system_parts = List.filter (fun s -> s <> "") request.system in
  Cache.manual_of_applied
    (Cache.apply
       (Cache.with_manual
          {
            Cache.tools =
              List.map
                (fun (tool : tool) ->
                  Cache.Tool { name = tool.name; cache = None })
                request.tools;
            system = List.map (fun _ -> abstract_part "text") system_parts;
            messages = List.map abstract_message request.messages;
            cache = policy_of_request request;
            explicit = explicit_of_request request;
          }
          request.cache_manual))

(* Spend the 4-breakpoint budget in invalidation order
   tools -> system -> messages (fromRequest). *)
let cache_markers request =
  let placed = cache_placement request in
  let breakpoints = Cache.new_breakpoints () in
  let tool_markers =
    List.mapi
      (fun index _ ->
        Cache.cache_control breakpoints (List.assoc_opt index placed.tool_hints))
      request.tools
  in
  let system_parts = List.filter (fun s -> s <> "") request.system in
  let system_markers =
    List.mapi
      (fun index _ ->
        Cache.cache_control breakpoints (List.assoc_opt index placed.system_hints))
      system_parts
  in
  let message_markers =
    List.mapi
      (fun message_index message ->
        let kinds =
          (abstract_message message).Cache.content
          |> List.map (fun (part : Cache.part) -> part.kind)
        in
        List.mapi
          (fun part_index kind ->
            if kind = "reasoning" then None
            else
              Cache.cache_control breakpoints
                (List.assoc_opt (message_index, part_index) placed.message_hints))
          kinds)
      request.messages
  in
  (tool_markers, system_markers, message_markers)

(* claude-model.ts supportsThinkingBlockBinding:
   capabilities.reasoning.blockBinding ?? claudeAtLeast(id, 5, 1)
   (snapshot dates are not minor versions). *)
let supports_thinking_block_binding ?capability model =
  match capability with
  | Some value -> value
  | None -> (
      match Effort_updates.claude_version model with
      | Some (_, major, minor) -> major > 5 || (major = 5 && minor >= 1)
      | None -> false)

let thinking_binding_beta = "thinking-binding-controls-2026-08-01"

(* applyThinkingBindingDefault + fitThinking (anthropic-messages.ts):
   explicit native thinking is preserved, gaining the drop_block
   default binding on supported models unless thinking is off
   (disabled / between_tools). *)
let thinking_json request max_tokens =
  let base =
    match request.native_thinking with
    | Some _ as native -> native
    | None -> (
        match request.thinking with
        | None -> None
        | Some Adaptive -> Some (obj [ ("type", str "adaptive") ])
        | Some Disabled -> Some (obj [ ("type", str "disabled") ])
        | Some (Enabled budget) ->
            Some
              (obj
                 [
                   ("type", str "enabled");
                   ( "budget_tokens",
                     Message.Int (fit_thinking_budget budget max_tokens) );
                 ]))
  in
  let base =
    match base with
    | Some (Message.Object fields)
      when string_field "type" (Message.Object fields) = Some "enabled" -> (
        match int_field "budget_tokens" (Message.Object fields) with
        | Some budget ->
            Some
              (obj
                 (List.map
                    (fun (name, value) ->
                      if name = "budget_tokens" then
                        (name, Message.Int (fit_thinking_budget budget max_tokens))
                      else (name, value))
                    fields))
        | None -> base)
    | other -> other
  in
  let is_off =
    match base with
    | Some json ->
        List.mem (string_field "type" json) [ Some "disabled"; Some "between_tools" ]
    | None -> false
  in
  if
    is_off
    || not
         (supports_thinking_block_binding
            ?capability:request.block_binding_capability request.model)
  then base
  else
    let fields =
      match base with
      | Some (Message.Object fields) -> fields
      | _ -> [ ("type", str "adaptive") ]
    in
    let binding =
      match List.assoc_opt "block_binding" fields with
      | Some (Message.Object existing) ->
          obj
            (List.filter
               (fun (name, _) -> name <> "prefix_mismatch_behavior")
               existing
            @ [
                ( "prefix_mismatch_behavior",
                  Option.value
                    (List.assoc_opt "prefix_mismatch_behavior" existing)
                    ~default:(str "drop_block") );
              ])
      | _ ->
          obj [ ("prefix_mismatch_behavior", str "drop_block") ]
    in
    Some
      (obj
         (List.filter (fun (name, _) -> name <> "block_binding") fields
         @ [ ("block_binding", binding) ]))

(* requiredBetaHeaders (anthropic-messages.ts): interleaved always;
   compact when context_management edits or a compaction block is
   replayed; mid-conversation output config; inline tools; speed;
   thinking binding. Existing caller betas stay first, deduped. *)
let required_betas ?existing body =
  let betas = ref [ "interleaved-thinking-2025-05-14" ] in
  let messages =
    match field "messages" body with
    | Some (Message.Array messages) -> messages
    | _ -> []
  in
  let has_block type_ =
    List.exists
      (function
        | Message.Object fields -> (
            match List.assoc_opt "content" fields with
            | Some (Message.Array blocks) ->
                List.exists
                  (function
                    | Message.Object block ->
                        string_field "type" (Message.Object block) = Some type_
                    | _ -> false)
                  blocks
            | _ -> false)
        | _ -> false)
      messages
  in
  let requests_compaction =
    match field "context_management" body with
    | Some management -> (
        match field "edits" management with
        | Some (Message.Array (_ :: _)) -> true
        | _ -> false)
    | None -> false
  in
  if requests_compaction || has_block "compaction" then
    betas := !betas @ [ "compact-2026-01-12" ];
  if
    List.exists
      (function
        | Message.Object fields ->
            List.assoc_opt "role" fields = Some (str "system")
            && List.mem_assoc "output_config" fields
        | _ -> false)
      messages
  then betas := !betas @ [ "mid-conversation-output-config-2026-07-01" ];
  if
    List.exists
      (function
        | Message.Object fields ->
            List.assoc_opt "role" fields = Some (str "system")
            && (match List.assoc_opt "content" fields with
                | Some (Message.Array blocks) ->
                    List.exists
                      (function
                        | Message.Object block ->
                            List.mem
                              (string_field "type" (Message.Object block))
                              [ Some "tool_addition"; Some "tool_removal" ]
                        | _ -> false)
                      blocks
                | _ -> false)
        | _ -> false)
      messages
  then
    betas := !betas @ [ "inline-tools-2026-09-15" ];
  if field "speed" body <> None then
    betas := !betas @ [ "fast-mode-2026-02-01" ];
  (match field "thinking" body with
  | Some thinking
    when not
           (List.mem (string_field "type" thinking)
              [ Some "disabled"; Some "between_tools" ])
         && field "block_binding" thinking <> None ->
      betas := !betas @ [ thinking_binding_beta ]
  | _ -> ());
  let existing =
    match existing with
    | None -> []
    | Some header ->
        String.split_on_char ',' header
        |> List.map String.trim
        |> List.filter (fun s -> s <> "")
  in
  let seen = ref [] in
  List.filter
    (fun beta ->
      if List.mem beta !seen then false
      else (
        seen := beta :: !seen;
        true))
    (existing @ !betas)
  |> String.concat ","

let body request =
  let max_tokens = Option.value request.max_tokens ~default:default_max_tokens in
  let tool_markers, system_markers, message_markers = cache_markers request in
  let fields = [ ("model", str request.model) ] in
  let system_parts = List.filter (fun s -> s <> "") request.system in
  let fields =
    if system_parts = [] then fields
    else
      fields
      @ [
          ( "system",
            Message.Array
              (List.mapi
                 (fun i text ->
                   let block = text_block text in
                   match List.nth_opt system_markers i with
                   | Some (Some marker) -> (
                       match block with
                       | Message.Object fields ->
                           Message.Object
                             (fields @ [ ("cache_control", marker) ])
                       | other -> other)
                   | _ -> block)
                 system_parts) );
        ]
  in
  (* anthropic-messages.ts lowerMessages: system/tool updates
     are held until they can release natively (supported model
     and last non-system turn is user/tool-result or a paused
     server-tool assistant) before the next assistant or at the
     end; otherwise they append wrapped to the user turn. *)
  let supports_native =
    match request.system_updates with
    | Some value -> value
    | None -> (
        let model = String.lowercase_ascii request.model in
        let contains needle =
          let lh = String.length model and ln = String.length needle in
          let rec go i =
            i + ln <= lh && (String.sub model i ln = needle || go (i + 1))
          in
          go 0
        in
        contains "claude-opus-4-8" || contains "claude-opus-4.8"
        || contains "claude-5" || contains "-5-" || contains "opus-5"
        || contains "sonnet-5" || contains "haiku-5" || contains "fable-5")
  in
  let messages =
    let out = ref [] in
    let held = ref [] in
    let accepts_native () =
      match
        List.find_opt
          (function
            | Message.Object fields ->
                List.assoc_opt "role" fields <> Some (str "system")
            | _ -> false)
          (List.rev !out)
      with
      | Some (Message.Object fields) ->
          List.assoc_opt "role" fields = Some (str "user")
          || (List.assoc_opt "role" fields = Some (str "assistant")
              &&
              match List.assoc_opt "content" fields with
              | Some (Message.Array blocks) -> (
                  match List.rev blocks with
                  | Message.Object last :: _ ->
                      string_field "type" (Message.Object last)
                      = Some "server_tool_use"
                  | _ -> false)
              | _ -> false)
      | _ -> false
    in
    let append_wrapped text =
      let block = text_block (Provider_openai.wrap_system_update text) in
      match List.rev !out with
      | Message.Object fields :: rest
        when List.assoc_opt "role" fields = Some (str "user") ->
          let content =
            match List.assoc_opt "content" fields with
            | Some (Message.Array blocks) -> blocks @ [ block ]
            | _ -> [ block ]
          in
          out :=
            List.rev rest
            @ [
                obj
                  [
                    ("role", str "user");
                    ("content", Message.Array content);
                  ];
              ]
      | _ ->
          out :=
            !out
            @ [
                obj
                  [
                    ("role", str "user");
                    ("content", Message.Array [ block ]);
                  ];
              ]
    in
    let release_held () =
      let pending = List.rev !held in
      held := [];
      List.iter
        (fun message ->
          match message with
          | System_update text ->
              if supports_native && accepts_native () then
                out := !out @ [ lower_message ~provider:request.provider message ]
              else append_wrapped text
          | Tools_update { text; _ } ->
              if supports_native && accepts_native () then
                out := !out @ [ lower_message ~provider:request.provider message ]
              else
                Option.iter append_wrapped text
          | _ -> ())
        pending
    in
    List.iteri
      (fun index message ->
        match message with
        | System_update _ | Tools_update _ -> held := message :: !held
        | Assistant _ | Assistant_content _ | Assistant_hosted _
        | Assistant_compaction _ ->
            release_held ();
            out :=
              !out
              @ [
                  lower_message_cached ~provider:request.provider
                    (fun part ->
                      match List.nth_opt message_markers index with
                      | Some markers ->
                          Option.join (List.nth_opt markers part)
                      | None -> None)
                    message;
                ]
        | _ ->
            out :=
              !out
              @ [
                  lower_message_cached ~provider:request.provider
                    (fun part ->
                      match List.nth_opt message_markers index with
                      | Some markers ->
                          Option.join (List.nth_opt markers part)
                      | None -> None)
                    message;
                ])
      request.messages;
    release_held ();
    !out
  in
  let fields = fields @ [ ("messages", Message.Array messages) ] in
  let fields =
    if request.tools = [] then fields
    else
      fields
      @ [
          ( "tools",
            Message.Array
              (List.mapi
                 (fun i (tool : tool) ->
                   let fields =
                     [
                       ("name", str tool.name);
                       ("description", str tool.description);
                       ("input_schema", tool.input_schema);
                     ]
                   in
                   let fields =
                     match List.nth_opt tool_markers i with
                     | Some (Some marker) ->
                         fields @ [ ("cache_control", marker) ]
                     | _ -> fields
                   in
                   obj fields)
                 request.tools) );
        ]
  in
  let adds_tools =
    List.exists
      (function Tools_update { add = _ :: _; _ } -> true | _ -> false)
      request.messages
  in
  let fields =
    match (request.tools, request.tool_choice) with
    | [], _ when not adds_tools -> fields
    | _, None -> fields
    | _, Some choice ->
        let value =
          match choice with
          | Auto -> obj [ ("type", str "auto") ]
          | Any -> obj [ ("type", str "any") ]
          | None_choice -> obj [ ("type", str "none") ]
          | Tool name -> obj [ ("type", str "tool"); ("name", str name) ]
        in
        fields @ [ ("tool_choice", value) ]
  in
  let fields =
    fields
    @ [
        ("stream", Message.Bool true);
        ("max_tokens", Message.Int max_tokens);
      ]
  in
  let opt name value fields =
    Provider_openai.opt_field name value fields
  in
  let fields =
    opt "temperature"
      (Option.map (fun f -> Message.Float f) request.temperature)
      fields
  in
  let fields =
    opt "top_p" (Option.map (fun f -> Message.Float f) request.top_p) fields
  in
  let fields =
    opt "top_k" (Option.map (fun i -> Message.Int i) request.top_k) fields
  in
  let fields =
    opt "stop_sequences"
      (Option.map
         (fun stops -> Message.Array (List.map str stops))
         request.stop_sequences)
      fields
  in
  let fields =
    match thinking_json request max_tokens with
    | None -> fields
    | Some thinking -> fields @ [ ("thinking", thinking) ]
  in
  let fields =
    opt "context_management"
      (Option.map
         (fun management ->
           (* ContextManagement schema: compact_20260112 edits,
              trigger >= 50000, pauseAfterCompaction renames,
              unknown fields drop. *)
           let edits =
             match field "edits" management with
             | Some (Message.Array edits) ->
                 List.map
                   (fun edit ->
                     if string_field "type" edit <> Some "compact_20260112"
                     then
                       failwith
                         "Anthropic contextManagement edit type must be \
                          compact_20260112";
                     (match field "trigger" edit with
                      | Some trigger ->
                          if string_field "type" trigger
                             <> Some "input_tokens"
                          then
                            failwith
                              "Anthropic contextManagement trigger type \
                               must be input_tokens";
                          (match int_field "value" trigger with
                           | Some value when value >= 50_000 -> ()
                           | _ ->
                               failwith
                                 "Anthropic contextManagement trigger \
                                  value must be at least 50000")
                      | None -> ());
                     obj
                       ([ ("type", str "compact_20260112") ]
                       @ opt_field "trigger" (field "trigger" edit) []
                       @ opt_field "pause_after_compaction"
                           (match field "pauseAfterCompaction" edit with
                            | Some _ as value -> value
                            | None -> field "pause_after_compaction" edit)
                           []
                       @ opt_field "instructions"
                           (field "instructions" edit) []))
                   edits
             | _ ->
                 failwith "Anthropic contextManagement requires edits"
           in
           obj [ ("edits", Message.Array edits) ])
         request.native_context_management)
      fields
  in
  let fields =
    opt "output_config"
      (if request.output_effort = None && request.output_format = None
       then None
       else
         Some
           (obj
              (opt_field "effort"
                 (Option.map str request.output_effort) []
              @ opt_field "format" request.output_format [])))
      fields
  in
  let fields = opt "cache_control" request.cache_control fields in
  let fields = opt "container" request.container fields in
  let fields =
    opt "inference_geo" (Option.map str request.inference_geo) fields
  in
  let fields = opt "metadata" request.metadata fields in
  let fields =
    opt "service_tier" (Option.map str request.service_tier) fields
  in
  let fields = opt "speed" (Option.map str request.speed) fields in
  obj fields

(* --- finish / usage mapping --- *)

let map_finish_reason = function
  | Some ("end_turn" | "stop_sequence" | "pause_turn") -> Turn.Stop
  | Some ("max_tokens" | "model_context_window_exceeded") -> Turn.Length
  | Some "tool_use" -> Turn.Tool_calls
  | Some "refusal" -> Turn.Content_filter
  | _ -> Turn.Unknown

let sum_tokens = Provider_openai.sum_tokens

let map_usage usage_json =
  match usage_json with
  | None -> None
  | Some usage ->
      let iterations =
        match field "iterations" usage with
        | Some (Message.Array (_ :: _ as items)) -> items
        | _ -> [ usage ]
      in
      let sum name =
        sum_tokens (List.map (float_field name) iterations)
      in
      let non_cached = sum "input_tokens" in
      let cache_read = sum "cache_read_input_tokens" in
      let cache_write = sum "cache_creation_input_tokens" in
      let input = sum_tokens [ non_cached; cache_read; cache_write ] in
      let output = sum "output_tokens" in
      let reasoning =
        sum_tokens
          (List.map
             (fun item ->
               match field "output_tokens_details" item with
               | Some details -> float_field "thinking_tokens" details
               | None -> None)
             iterations)
      in
      let cost_usd, cost_source =
        Turn.reported_billing ~cost:(float_field "cost" usage)
          ~copilot_nano_aiu:
            (Option.bind (field "copilot_usage" usage)
               (float_field "total_nano_aiu"))
      in
      let context_tokens =
        match
          List.find_opt
            (fun item ->
              List.mem (string_field "type" item)
                [ Some "message"; Some "fallback_message" ])
            (List.rev iterations)
        with
        | Some item ->
            sum_tokens
              [
                float_field "input_tokens" item;
                float_field "cache_read_input_tokens" item;
                float_field "cache_creation_input_tokens" item;
              ]
        | None -> None
      in
      Some
        ({
           contextTokens = context_tokens;
          inputTokens = input;
          outputTokens = output;
          nonCachedInputTokens = non_cached;
          cacheReadInputTokens = cache_read;
          cacheWriteInputTokens = cache_write;
          reasoningTokens = reasoning;
          totalTokens = sum_tokens [ input; output ];
           cost_usd;
           cost_source;
         }
          : Turn.usage)

let merge_usage (left : Turn.usage option) (right : Turn.usage option) =
  match (left, right) with
  | None, r -> r
  | l, None -> l
  | Some l, Some r ->
      let pick a b = match b with Some _ -> b | None -> a in
      let non_cached = pick l.nonCachedInputTokens r.nonCachedInputTokens in
      let cache_read = pick l.cacheReadInputTokens r.cacheReadInputTokens in
      let cache_write =
        pick l.cacheWriteInputTokens r.cacheWriteInputTokens
      in
      let input = sum_tokens [ non_cached; cache_read; cache_write ] in
      let output = pick l.outputTokens r.outputTokens in
      Some
        ({
           inputTokens = input;
           outputTokens = output;
           contextTokens = pick l.contextTokens r.contextTokens;
          nonCachedInputTokens = non_cached;
          cacheReadInputTokens = cache_read;
          cacheWriteInputTokens = cache_write;
          reasoningTokens = pick l.reasoningTokens r.reasoningTokens;
          totalTokens = sum_tokens [ input; output ];
          cost_usd = pick l.cost_usd r.cost_usd;
           cost_source = pick l.cost_source r.cost_source;
         }
          : Turn.usage)

(* --- stream parser --- *)

type block_kind =
  | Text_block
  | Thinking_block
  | Tool_block
  | Compaction_block
  | Other_block

type tool_state = {
  id : string;
  name : string;
  provider_executed : bool;
  input : Buffer.t;
}

type parser = {
  metadata_key : string;
  include_raw : bool;
  compactions : (int, string option) Hashtbl.t;
  blocks : (int, block_kind) Hashtbl.t;
  tools : (int, tool_state) Hashtbl.t;
  signatures : (int, string * bool) Hashtbl.t;
  mutable usage : Turn.usage option;
  mutable pending_finish : Turn.finish_details option;
  mutable finished : bool;
}

let create_parser ?(metadata_key = "anthropic") ?(include_raw = false) () =
  {
    metadata_key;
    include_raw;
    compactions = Hashtbl.create 4;
    blocks = Hashtbl.create 4;
    tools = Hashtbl.create 4;
    signatures = Hashtbl.create 4;
    usage = None;
    pending_finish = None;
    finished = false;
  }

let native_signature parser signature =
  Some
    [
      ( parser.metadata_key,
        obj [ ("signature", str signature) ] );
    ]

let native_redacted parser data =
  Some [ (parser.metadata_key, obj [ ("redactedData", str data) ]) ]

let error_of_event ?raw json =
  let error_json =
    Option.value (field "error" json) ~default:(Message.Object [])
  in
  (* error-retention.test.ts: a malformed error frame (message not
     a string) is InvalidOutput, raw body retained. *)
  if
    match field "message" error_json with
    | Some (Message.String _) | None -> false
    | Some _ -> true
  then
    {
      Provider_openai.message = "Invalid anthropic/messages stream event";
      problem = "invalid-output";
      status = None;
      code = None;
      retry_after_ms = None;
      body = raw;
      http = None;
      cause = Some "error.message: expected string";
    }
  else
  let non_empty = function Some "" -> None | other -> other in
  let type_ = non_empty (string_field "type" error_json) in
  let message = non_empty (string_field "message" error_json) in
  let text =
    match (type_, message) with
    | Some t, Some m -> t ^ ": " ^ m
    | None, Some m -> m
    | Some t, None -> t
    | None, None -> "Anthropic Messages stream error"
  in
  Provider_openai.classify ~message:text ?code:type_
    ~raw_body:(Option.value raw ~default:(Provider_openai.json_to_string json)) ()

let finish_tool_events tool =
  let raw = Buffer.contents tool.input in
  let parsed =
    if String.trim raw = "" then Some (Message.Object [])
    else Stream.Json.parse_opt raw
  in
  let call =
    match parsed with
    | Some input ->
        Turn.Tool_call
          {
            id = tool.id;
            name = tool.name;
            namespace = None;
            input;
            providerExecuted =
              (if tool.provider_executed then Some true else None);
            native = None;
          }
    | None ->
        Turn.Tool_input_error
          { id = tool.id; name = tool.name; namespace = None; raw }
  in
  [
    Turn.Tool_input_end
      {
        id = tool.id;
        name = tool.name;
        namespace = None;
        native = None;
      };
    call;
  ]

let sse_events =
  [
    "message";
    "message_start";
    "message_delta";
    "message_stop";
    "content_block_start";
    "content_block_delta";
    "content_block_stop";
    "ping";
    "error";
  ]

let step_inner parser payload =
  match Stream.Json.parse_opt payload with
  | None ->
      Error
        {
          Provider_openai.message =
            "Invalid anthropic/messages stream event";
          problem = "unknown";
          status = None;
          code = None; retry_after_ms = None; body = None; http = None; cause = None;
        }
  | Some json -> (
      let type_ = Option.value (string_field "type" json) ~default:"" in
      (* withUntypedFrames: an untyped frame carrying a non-null
         error decodes as type="error". *)
      let type_ =
        if
          type_ = ""
          && (match field "error" json with
              | Some Message.Null | None -> false
              | Some _ -> true)
        then "error"
        else type_
      in
      if not (List.mem type_ sse_events) then Ok []
      else
        match type_ with
        | "ping" | "message" -> Ok []
        | "error" -> Error (error_of_event ~raw:payload json)
        | "message_start" ->
            let usage =
              match field "message" json with
              | Some message -> map_usage (field "usage" message)
              | None -> None
            in
            parser.usage <- merge_usage parser.usage usage;
            Ok []
        | "content_block_start" -> (
            let index = Option.value (int_field "index" json) ~default:0 in
            let block =
              Option.value (field "content_block" json)
                ~default:(Message.Object [])
            in
            match string_field "type" block with
            | Some ("tool_use" | "server_tool_use" as block_type) -> (
                match string_field "id" block with
                | None ->
                    Error
                      {
                        Provider_openai.message =
                          Printf.sprintf
                            "Anthropic tool_use missing id at index %d"
                            index;
                        problem = "unknown";
                        status = None;
                        code = None; retry_after_ms = None; body = None; http = None; cause = None;
                      }
                | Some id ->
                    let name =
                      Option.value (string_field "name" block) ~default:""
                    in
                    let provider_executed = block_type = "server_tool_use" in
                    let tool =
                      {
                        id;
                        name;
                        provider_executed;
                        input = Buffer.create 64;
                      }
                    in
                    (match field "input" block with
                     | Some (Message.Object (_ :: _) as input) ->
                         Buffer.add_string tool.input
                           (Provider_openai.json_to_string input)
                     | Some (Message.Object []) | None -> ()
                     | Some input ->
                         Buffer.add_string tool.input
                           (Provider_openai.json_to_string input));
                    Hashtbl.replace parser.tools index tool;
                    Hashtbl.replace parser.blocks index Tool_block;
                    Ok
                      [
                        Turn.Tool_input_start
                          {
                            id;
                            name;
                            namespace = None;
                            providerExecuted =
                              (if provider_executed then Some true
                               else None);
                            native = None;
                          };
                      ])
            | Some "text" ->
                Hashtbl.replace parser.blocks index Text_block;
                let id = Printf.sprintf "text-%d" index in
                let text =
                  Option.value (string_field "text" block) ~default:""
                in
                let events =
                  [ Turn.Text_start { id; native = None } ]
                in
                let events =
                  if text <> "" then
                    events
                    @ [ Turn.Text_delta { id; text; native = None } ]
                  else events
                in
                Ok events
            | Some "thinking" ->
                Hashtbl.replace parser.blocks index Thinking_block;
                let id = Printf.sprintf "reasoning-%d" index in
                let signature = string_field "signature" block in
                (match signature with
                 | Some s -> Hashtbl.replace parser.signatures index (s, false)
                 | None -> ());
                let native =
                  Option.bind signature (native_signature parser)
                in
                let thinking =
                  Option.value (string_field "thinking" block) ~default:""
                in
                let events =
                  [ Turn.Reasoning_start { id; native } ]
                in
                let events =
                  if thinking <> "" then
                    events
                    @ [
                        Turn.Reasoning_delta
                          { id; text = thinking; native };
                      ]
                  else events
                in
                Ok events
            | Some "compaction" ->
                Hashtbl.replace parser.blocks index Compaction_block;
                let content =
                  match field "content" block with
                  | Some (Message.String text) -> Some text
                  | _ -> None
                in
                Hashtbl.replace parser.compactions index content;
                Ok []
            | Some "redacted_thinking" ->
                Hashtbl.replace parser.blocks index Thinking_block;
                let data =
                  Option.value (string_field "data" block) ~default:""
                in
                Ok
                  [
                    Turn.Reasoning_start
                      {
                        id = Printf.sprintf "reasoning-%d" index;
                        native = native_redacted parser data;
                      };
                  ]
            | Some
                ( "web_search_tool_result" | "code_execution_tool_result"
                | "web_fetch_tool_result" as result_type ) ->
                let name =
                  match result_type with
                  | "web_search_tool_result" -> "web_search"
                  | "code_execution_tool_result" -> "code_execution"
                  | _ -> "web_fetch"
                in
                let content =
                  Option.value (field "content" block) ~default:Message.Null
                in
                let is_error =
                  match field "type" content with
                  | Some (Message.String t) ->
                      Provider_openai.contains_ci t "_tool_result_error"
                  | _ -> false
                in
                Ok
                  [
                    Turn.Tool_result
                      {
                        id =
                          Option.value
                            (string_field "tool_use_id" block)
                            ~default:"";
                        name;
                        namespace = None;
                        result =
                          obj
                            [
                              ( "type",
                                str (if is_error then "error" else "json") );
                              ("value", content);
                            ];
                        providerExecuted = Some true;
                        native =
                          Some
                            [
                              ( parser.metadata_key,
                                obj
                                  [
                                    ("blockType", str result_type);
                                    ("result", content);
                                  ] );
                            ];
                        metadata = None;
                      };
                  ]
            | _ -> Ok [])
        | "content_block_delta" -> (
            let index = Option.value (int_field "index" json) ~default:0 in
            let delta =
              Option.value (field "delta" json)
                ~default:(Message.Object [])
            in
            match string_field "type" delta with
            | Some "compaction_delta" -> (
                match field "content" delta with
                | Some (Message.String content)
                  when Hashtbl.mem parser.compactions index ->
                    Hashtbl.replace parser.compactions index (Some content);
                    Ok []
                | Some Message.Null
                  when Hashtbl.mem parser.compactions index ->
                    Hashtbl.replace parser.compactions index None;
                    Ok []
                | _ -> Ok [])
            | Some "text_delta" -> (
                match string_field "text" delta with
                | Some text when text <> "" ->
                    if Hashtbl.mem parser.blocks index then
                      Ok
                        [
                          Turn.Text_delta
                            {
                              id = Printf.sprintf "text-%d" index;
                              text;
                              native = None;
                            };
                        ]
                    else Ok []
                | _ -> Ok [])
            | Some "thinking_delta" -> (
                match string_field "thinking" delta with
                | Some text when text <> "" ->
                    if Hashtbl.mem parser.blocks index then
                      Ok
                        [
                          Turn.Reasoning_delta
                            {
                              id = Printf.sprintf "reasoning-%d" index;
                              text;
                              native = None;
                            };
                        ]
                    else Ok []
                | _ -> Ok [])
            | Some "signature_delta" -> (
                match string_field "signature" delta with
                | Some signature ->
                    let next =
                      match Hashtbl.find_opt parser.signatures index with
                      | Some (existing, true) -> existing ^ signature
                      | _ -> signature
                    in
                    Hashtbl.replace parser.signatures index (next, true);
                    Ok []
                | None -> Ok [])
            | Some "input_json_delta" -> (
                match
                  ( string_field "partial_json" delta,
                    Hashtbl.find_opt parser.tools index )
                with
                | Some fragment, Some tool when fragment <> "" ->
                    Buffer.add_string tool.input fragment;
                    Ok
                      [
                        Turn.Tool_input_delta
                          {
                            id = tool.id;
                            name = tool.name;
                            namespace = None;
                            text = fragment;
                          };
                      ]
                | _ -> Ok [])
            | _ -> Ok [])
        | "content_block_stop" -> (
            let index = Option.value (int_field "index" json) ~default:0 in
            match Hashtbl.find_opt parser.tools index with
            | Some tool ->
                Hashtbl.remove parser.tools index;
                Hashtbl.remove parser.blocks index;
                Ok (finish_tool_events tool)
            | None -> (
                match Hashtbl.find_opt parser.blocks index with
                | Some Compaction_block ->
                    Hashtbl.remove parser.blocks index;
                    let content =
                      Option.value
                        (Hashtbl.find_opt parser.compactions index)
                        ~default:None
                    in
                    Hashtbl.remove parser.compactions index;
                    Ok
                      [
                        Turn.Compaction
                          {
                            provider = parser.metadata_key;
                            id = None;
                            representation = Turn.Summary content;
                          };
                      ]
                | Some Text_block ->
                    Hashtbl.remove parser.blocks index;
                    Ok
                      [
                        Turn.Text_end
                          {
                            id = Printf.sprintf "text-%d" index;
                            text = None;
                            native = None;
                          };
                      ]
                | Some Thinking_block ->
                    Hashtbl.remove parser.blocks index;
                    let native =
                      match Hashtbl.find_opt parser.signatures index with
                      | Some (signature, _) ->
                          Hashtbl.remove parser.signatures index;
                          native_signature parser signature
                      | None -> None
                    in
                    Ok
                      [
                        Turn.Reasoning_end
                          {
                            id = Printf.sprintf "reasoning-%d" index;
                            text = None;
                            native;
                          };
                      ]
                | _ -> Ok []))
        | "message_delta" ->
            parser.usage <-
              merge_usage parser.usage (map_usage (field "usage" json));
            let delta =
              Option.value (field "delta" json)
                ~default:(Message.Object [])
            in
            (match string_field "stop_reason" delta with
             | Some stop_reason ->
                 let detail =
                   match field "stop_details" delta with
                   | Some details -> (
                       let category = string_field "category" details in
                       let explanation =
                         string_field "explanation" details
                       in
                       match (explanation, category) with
                       | Some e, Some c -> Some (e ^ " (" ^ c ^ ")")
                       | Some e, None -> Some e
                       | None, c -> c)
                   | None -> None
                 in
                 parser.pending_finish <-
                   Some
                     {
                       Turn.reason = map_finish_reason (Some stop_reason);
                       detail;
                       raw = Some stop_reason;
                     }
             | None -> ());
            Ok []
        | "message_stop" ->
            let events = ref [] in
            let tools =
              Hashtbl.fold
                (fun index tool acc -> (index, tool) :: acc)
                parser.tools []
              |> List.sort (fun (a, _) (b, _) -> compare a b)
            in
            List.iter
              (fun (_, tool) ->
                events := !events @ finish_tool_events tool)
              tools;
            Hashtbl.clear parser.tools;
            (* Lifecycle.finish closeOpenBlocks: every still-open
               text/reasoning block gets its end event. *)
            let open_blocks =
              Hashtbl.fold (fun index kind acc -> (index, kind) :: acc)
                parser.blocks []
              |> List.sort (fun (a, _) (b, _) -> compare a b)
            in
            List.iter
              (fun (index, kind) ->
                match kind with
                | Text_block ->
                    events :=
                      !events
                      @ [
                          Turn.Text_end
                            {
                              id = Printf.sprintf "text-%d" index;
                              text = None;
                              native = None;
                            };
                        ]
                | Thinking_block ->
                    let native =
                      match Hashtbl.find_opt parser.signatures index with
                      | Some (signature, _) ->
                          native_signature parser signature
                      | None -> None
                    in
                    events :=
                      !events
                      @ [
                          Turn.Reasoning_end
                            {
                              id = Printf.sprintf "reasoning-%d" index;
                              text = None;
                              native;
                            };
                        ]
                | Tool_block | Compaction_block | Other_block -> ())
              open_blocks;
            Hashtbl.clear parser.blocks;
            Hashtbl.clear parser.signatures;
            let finish =
              Option.value parser.pending_finish
                ~default:
                  { Turn.reason = Turn.Unknown; detail = None; raw = None }
            in
            events :=
              !events
              @ [
                  Turn.Finish
                    { finish; usage = parser.usage; native = None };
                ];
            parser.finished <- true;
            Ok !events
        | _ -> Ok [])

(* includeRaw: every frame is emitted as a raw event before the
   events it produces, including frames the protocol ignores. *)
let step parser payload =
  match step_inner parser payload with
  | Ok events ->
      if parser.include_raw then Ok (Turn.raw_of_payload payload :: events)
      else Ok events
  | Error e -> Error e

(* Parse a whole SSE body. Anthropic framing is sseEvents with the
   named event set above; payloads carry their own type field. *)
let parse_sse ?metadata_key ?include_raw body =
  try (
  let parser = create_parser ?metadata_key ?include_raw () in
  let payloads =
    if Option.value include_raw ~default:false then Stream.parse_all body
    else Stream.parse_all ~events:sse_events body
  in
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | payload :: rest -> (
        match step parser payload with
        | Ok events -> go (List.rev_append events acc) rest
        | Error e -> Error e)
  in
  go [] payloads
  ) with Stream.Framing_error message -> Error (Provider_openai.framing_error message)
