(* OpenAI Responses protocol adapter, aligned with opencode
   packages/ai/src/protocols/openai-responses.ts (adapter id
   "openai-responses", DEFAULT_BASE_URL, PATH) on top of the
   provider-neutral baseline in protocols/open-responses.ts (request
   lowering, stream parser state machine, finish/usage mapping,
   errorDetail/providerFailure) and protocols/utils/
   open-responses-options.ts. Error classification reuses the core
   cases of packages/ai/src/provider-error.ts via Provider_openai. *)

let adapter = "openai-responses"
let name = "OpenAI Responses"
let default_base_url = "https://api.openai.com/v1"
let path = "/responses"

type tool = Provider_openai.tool
type tool_call = Provider_openai.tool_call
type message = Provider_openai.message
type tool_choice = Provider_openai.tool_choice
type error = Provider_openai.error

(* OpenResponsesOptions: every field optional, malformed options are
   dropped one at a time by the caller-side decoder; here they arrive
   already typed. *)
type options = {
  store : bool option;
  metadata : (string * string) list option;
  safety_identifier : string option;
  include_obfuscation : bool option;
  top_logprobs : int option;
  reasoning_effort : string option;
  reasoning_summary : string option;
  include_ : string list option;
  text_verbosity : string option;
  service_tier : string option;
  truncation : string option;
  allowed_tools : (string * string list) option; (* mode, tool names *)
  max_tool_calls : int option;
  parallel_tool_calls : bool option;
}

let default_options =
  {
    store = None;
    metadata = None;
    safety_identifier = None;
    include_obfuscation = None;
    top_logprobs = None;
    reasoning_effort = None;
    reasoning_summary = None;
    include_ = None;
    text_verbosity = None;
    service_tier = None;
    truncation = None;
    allowed_tools = None;
    max_tool_calls = None;
    parallel_tool_calls = None;
  }

type request = {
  provider : string;
  model : string;
  system : string list;
  messages : message list;
  tools : tool list;
  tool_choice : tool_choice option;
  max_output_tokens : int option;
  temperature : float option;
  top_p : float option;
  presence_penalty : float option;
  frequency_penalty : float option;
  prompt_cache_key : string option;
  (* OpenAI extension: reasoning.mode/context and
     context_management compaction entries. *)
  reasoning_mode : string option;
  reasoning_context : string option;
  (* experimental.persistentReasoning deadline: replaces effort,
     adds hosted clock tool (openai-responses.ts fromRequest). *)
  persistent_deadline : string option;
  context_management : int option list;
  (* Hosted tool declarations ({type: web_search|image_generation|...})
     ride top-level tools beside function tools. *)
  hosted_tools : Message.json list;
  (* Provider-executed hosted items replayed verbatim in input. *)
  hosted_items : Message.json list;
  (* Adapter nativeTool key (open-responses ProviderAdapter):
     Some "openai"/"alibaba"/"meta" reads native.<key> as the
     hosted declaration; None is the generic Open Responses
     adapter, which rejects provider-native tools. *)
  native_tool_key : string option;
  (* capabilities.tools.freeform formats the model accepts
     (openai-freeform.ts tools(request)); empty: freeform tools
     go out as JSON tools. *)
  freeform_formats : string list;
  (* capabilities.tools.updates kinds + whether this route is
     the OpenAI-extension Responses encoding (openai/azure/
     opencode/cloudflare) that declares tools in place via a
     leading additional_tools item. Generic open-responses
     routes fold. *)
  tool_updates : string list;
  tool_update_extension : bool;
  options : options;
}

let default_request ~provider ~model messages =
  {
    provider;
    model;
    system = [];
    messages;
    tools = [];
    tool_choice = None;
    max_output_tokens = None;
    temperature = None;
    top_p = None;
    presence_penalty = None;
    frequency_penalty = None;
    prompt_cache_key = None;
    reasoning_mode = None;
    reasoning_context = None;
    persistent_deadline = None;
    context_management = [];
    hosted_tools = [];
    hosted_items = [];
    native_tool_key =
      (match provider with
       | "alibaba" -> Some "alibaba"
       | "meta" -> Some "meta"
       | _ -> Some "openai");
    freeform_formats = [];
    tool_updates = [];
    tool_update_extension = false;
    options = default_options;
  }

(* --- JSON helpers over Message.json --- *)

let obj = Provider_openai.obj
let str = Provider_openai.str
let opt_field = Provider_openai.opt_field
let field = Provider_openai.field
let string_field = Provider_openai.string_field
let float_field = Provider_openai.float_field
let int_field = Provider_openai.int_field
let json_to_string = Provider_openai.json_to_string
let classify = Provider_openai.classify

(* Message.json <-> Json.t for Ai_freeform (same shape). *)
let rec json_of_message = function
  | Message.Null -> Json.Null
  | Message.Bool b -> Json.Bool b
  | Message.Int i -> Json.Number (string_of_int i)
  | Message.Float f -> Json.Number (Printf.sprintf "%g" f)
  | Message.String s -> Json.String s
  | Message.Array items -> Json.Array (List.map json_of_message items)
  | Message.Object fields ->
      Json.Object (List.map (fun (k, v) -> (k, json_of_message v)) fields)

let rec message_of_json = function
  | Json.Null -> Message.Null
  | Json.Bool b -> Message.Bool b
  | Json.Number n -> (
      match int_of_string_opt n with
      | Some i -> Message.Int i
      | None -> Message.Float (Option.value (float_of_string_opt n) ~default:0.))
  | Json.String s -> Message.String s
  | Json.Array items -> Message.Array (List.map message_of_json items)
  | Json.Object fields ->
      Message.Object (List.map (fun (k, v) -> (k, message_of_json v)) fields)

(* OpenAIFreeform.tools(request): custom tools in this request by
   flattened name. *)
let custom_tools tools formats =
  List.filter_map
    (fun (tool : tool) ->
      Option.map
        (fun custom -> (tool.name, custom))
        (Ai_freeform.resolve
           {
             Ai_freeform.name = tool.name;
             description = tool.description;
             input_schema = json_of_message tool.input_schema;
             freeform = tool.freeform;
             native = tool.native <> None;
           }
           formats))
    tools

let opt_string_field name value fields =
  opt_field name (Option.map str value) fields

let opt_int_field name value fields =
  opt_field name (Option.map (fun i -> Message.Int i) value) fields

let opt_float_field name value fields =
  opt_field name (Option.map (fun f -> Message.Float f) value) fields

let opt_bool_field name value fields =
  opt_field name (Option.map (fun b -> Message.Bool b) value) fields

(* --- request lowering (lowerConversation / lowerMessages) --- *)

(* The system prompt leads input as a developer message; GPT-6.2
   models never cache top-level instructions. *)
let lower_system system =
  let text = String.concat "\n" system in
  if text = "" then []
  else
    [
      obj
        [
          ("type", str "message");
          ("role", str "developer");
          ("content", str text);
        ];
    ]


(* lowerMedia (open-responses.ts): detail reads
   part.native[metadataKey].detail (metadataKey defaults to the
   provider id); a malformed detail is an InvalidRequest, never
   silently discarded. Images default detail "auto"; files carry
   detail only when set. *)
let lower_media_part ?(provider = "openai") ?native
    (asset : Ai_core.Media.asset) filename =
  let detail =
    match native with
    | Some (Message.Object records) -> (
        match List.assoc_opt provider records with
        | Some (Message.Object fields) -> (
            match List.assoc_opt "detail" fields with
            | None -> None
            | Some (Message.String detail) -> Some detail
            | Some _ ->
                failwith
                  "InvalidRequest: image detail must be a string")
        | _ -> None)
    | _ -> None
  in
  let media_type = Mime.essence asset.media_type in
  let starts prefix =
    String.length media_type >= String.length prefix
    && String.sub media_type 0 (String.length prefix) = prefix
  in
  let url_or_data () =
    match asset.source with
    | Ai_core.Media.Url { url; _ } -> url
    | _ -> (
        match Ai_core.Media.inline asset with
        | Some (_, _, data_url) -> data_url
        | None ->
            failwith
              "OpenAI Responses requires inline media (bytes or base64);                ref sources must be materialized first")
  in
  if starts "image/" then
    obj
      [
        ("type", str "input_image");
        ("image_url", str (url_or_data ()));
        ("detail", str (Option.value detail ~default:"auto"));
      ]
  else if starts "video/" then
    (* openai-responses.ts lowerMedia: same-provider Files API
       ref goes as input_video_reference for video_read. *)
    match asset.source with
    | Ai_core.Media.Ref { provider = ref_provider; id; _ }
      when ref_provider = provider ->
        obj
          [
            ("type", str "input_video_reference");
            ("execution", str "server");
            ("file_id", str id);
          ]
    | _ ->
        obj
          [ ("type", str "input_video"); ("video_url", str (url_or_data ())) ]
  else if starts "audio/" then
    obj [ ("type", str "input_audio"); ("audio_url", str (url_or_data ())) ]
  else
    match asset.source with
    | Ai_core.Media.Url { url; _ } ->
        obj
          ([ ("type", str "input_file"); ("file_url", str url) ]
           @ opt_field "detail" (Option.map str detail) [])
    | _ -> (
        match Ai_core.Media.inline asset with
        | Some (_, _, data_url) ->
            obj
              ([ ("type", str "input_file");
                 ( "filename",
                   str
                     (Option.value filename
                        ~default:
                          (if media_type = "application/pdf" then
                             "document.pdf"
                           else "file")) ) ]
               @ opt_field "detail" (Option.map str detail) []
               @ [ ("file_data", str data_url) ])
        | None ->
            failwith
              "OpenAI Responses requires inline media (bytes or base64);                ref sources must be materialized first")

let lower_content_part ?(provider = "openai") = function
  | Ai_core.Content_part.Text text ->
      obj [ ("type", str "input_text"); ("text", str text) ]
  | Ai_core.Content_part.Media { asset; filename; native } ->
      lower_media_part ~provider ?native asset filename

let lower_message ~provider ?(custom = []) ?(call_names = []) = function
  | Provider_openai.System text | Provider_openai.System_update text ->
      [
        obj
          [
            ("type", str "message");
            ("role", str "developer");
            ("content", str text);
          ];
      ]
  | Provider_openai.User text ->
      if text = "" then []
      else
        [
          obj
            [
              ("type", str "message");
              ("role", str "user");
              ( "content",
                Message.Array
                  [ obj [ ("type", str "input_text"); ("text", str text) ] ] );
            ];
        ]
  | Provider_openai.Assistant
      { text; reasoning; reasoning_parts; tool_calls } ->
      (* open-responses.ts lowerReasoning: replay only parts whose
         native metadata belongs to this route; valid itemId and
         encrypted_content (string or null) survive, empty text
         with encrypted still replays, same id merges summary and
         a later string encrypted wins. Direct callers with no
         parts keep the legacy single-item shape. *)
      let reasoning_items =
        if reasoning_parts = [] then
          match reasoning with
          | Some text when text <> "" ->
              [
                obj
                  [
                    ("type", str "reasoning");
                    ( "summary",
                      Message.Array
                        [
                          obj
                            [
                              ("type", str "summary_text");
                              ("text", str text);
                            ];
                        ] );
                    ("encrypted_content", Message.Null);
                  ];
              ]
          | _ -> []
        else
          let lowered =
            List.filter_map
              (fun (text, native) ->
                let metadata =
                  match native with
                  | Some entries -> List.assoc_opt provider entries
                  | None -> None
                in
                match metadata with
                | Some (Message.Object _ as metadata) ->
                    let id =
                      match string_field "itemId" metadata with
                      | Some id -> (
                          match String.index_opt id '_' with
                          | Some sep
                            when sep > 0
                                 && sep < String.length id - 1 ->
                              Some id
                          | _ -> None)
                      | None -> None
                    in
                    let encrypted =
                      match field "reasoningEncryptedContent" metadata with
                      | Some (Message.String _ as value) -> Some value
                      | Some Message.Null -> Some Message.Null
                      | _ -> None
                    in
                    if text = "" && encrypted = None then None
                    else if
                      text = ""
                      && encrypted = Some Message.Null
                    then None
                    else Some (id, text, encrypted)
                | _ -> None)
              reasoning_parts
          in
          let merged =
            List.fold_left
              (fun acc (id, text, encrypted) ->
                match id with
                | Some id
                  when List.exists
                         (fun (existing, _, _) -> existing = Some id)
                         acc ->
                    List.map
                      (fun (existing, texts, old_encrypted) ->
                        if existing = Some id then
                          ( existing,
                            texts @ [ text ],
                            match encrypted with
                            | Some (Message.String _) -> encrypted
                            | _ -> old_encrypted )
                        else (existing, texts, old_encrypted))
                      acc
                | _ -> acc @ [ (id, [ text ], encrypted) ])
              [] lowered
          in
          List.map
            (fun (id, texts, encrypted) ->
              obj
                ([ ("type", str "reasoning") ]
                @ opt_field "id" (Option.map str id) []
                @ [
                    ( "summary",
                      Message.Array
                        (List.filter_map
                           (fun text ->
                             if text = "" then None
                             else
                               Some
                                 (obj
                                    [
                                      ("type", str "summary_text");
                                      ("text", str text);
                                    ]))
                           texts) );
                  ]
                @ opt_field "encrypted_content" encrypted []))
            merged
      in
      let text_items =
        if text = "" then []
        else
          [
            obj
              [
                ("type", str "message");
                ("role", str "assistant");
                ("status", str "completed");
                ( "content",
                  Message.Array
                    [
                      obj
                        [ ("type", str "output_text"); ("text", str text) ];
                    ] );
              ];
          ]
      in
      let call_items =
        List.map
          (fun (call : tool_call) ->
            (* lowerToolCall: a call replays as the type its tool
               is declared with now; custom calls carry raw text
               with the saved @options header from native metadata;
               the item id survives only when the type is unchanged
               (keepsItemID). *)
            let custom = List.assoc_opt call.name custom in
            let native_meta =
              match call.native with
              | None -> None
              | Some entries ->
                  List.find_map
                    (fun (_, value) ->
                      match value with
                      | Message.Object _ -> Some value
                      | _ -> None)
                    entries
            in
            let arrived_custom =
              match native_meta with
              | Some meta -> field "custom" meta = Some (Message.Bool true)
              | None -> false
            in
            let item_id =
              if arrived_custom <> (custom <> None) then None
              else
                match native_meta with
                | Some meta -> (
                    match string_field "itemId" meta with
                    | Some id -> (
                        match String.index_opt id '_' with
                        | Some sep
                          when sep > 0 && sep < String.length id - 1 ->
                            Some id
                        | _ -> None)
                    | None -> None)
                | None -> None
            in
            let id_field =
              match item_id with
              | Some id -> [ ("id", str id) ]
              | None -> []
            in
            match custom with
            | Some custom ->
                obj
                  ([ ("type", str "custom_tool_call") ]
                  @ id_field
                  @ [
                      ("call_id", str call.id);
                      ("name", str call.name);
                      ( "input",
                        str
                          (Ai_freeform.to_raw custom
                             (json_of_message call.input)
                             (Provider_openai.native_header call.native)) );
                      ("status", str "completed");
                    ])
            | None ->
                obj
                  ([ ("type", str "function_call") ]
                  @ id_field
                  @ [
                      ("call_id", str call.id);
                      ("name", str call.name);
                      ("arguments", str (json_to_string call.input));
                      ("status", str "completed");
                    ]))
          tool_calls
      in
      reasoning_items @ text_items @ call_items
  | Provider_openai.Assistant_compaction
      { provider = part_provider; id; encrypted; _ } ->
      (* open-responses.ts: the encrypted checkpoint replays as a
         compaction input item, only to its originating provider
         and API. *)
      (match encrypted with
       | Some encrypted when part_provider = provider ->
           [ obj
               ((("type", str "compaction")
                 :: opt_field "id" (Option.map str id) [])
                @ [ ("encrypted_content", str encrypted) ]) ]
       | _ ->
           failwith
             "Compaction state must be replayed to its originating \
              provider and API")
  | Provider_openai.Assistant_content parts ->
      (* open-responses.ts: Responses has no assistant-authored image
         item; generated media replays as user input, text flushes
         as assistant output_text around it. *)
      let rec go text_acc acc = function
        | [] ->
            let acc =
              if text_acc = [] then acc
              else
                acc
                @ [
                    obj
                      [
                        ("type", str "message");
                        ("role", str "assistant");
                        ("status", str "completed");
                        ( "content",
                          Message.Array
                            [
                              obj
                                [
                                  ("type", str "output_text");
                                  ( "text",
                                    str
                                      (String.concat ""
                                         (List.rev text_acc)) );
                                ];
                            ] );
                      ];
                  ]
            in
            acc
        | Ai_core.Content_part.Text text :: rest ->
            go (text :: text_acc) acc rest
        | (Ai_core.Content_part.Media _ as part) :: rest ->
            let acc = go text_acc acc [] in
            go []
              (acc
              @ [
                  obj
                    [
                      ("type", str "message");
                      ("role", str "user");
                      ( "content",
                        Message.Array [ lower_content_part ~provider part ] );
                    ];
                ])
              rest
      in
      go [] [] parts
  | Provider_openai.User_content parts ->
      if parts = [] then []
      else
        [
          obj
            [
              ("type", str "message");
              ("role", str "user");
              ( "content",
                Message.Array (List.map (lower_content_part ~provider) parts) );
            ];
        ]
  | Provider_openai.Effort_update effort ->
      (* open-responses.ts: configuration_update, default effort
         medium; consecutive updates coalesce in body. *)
      [
        obj
          [
            ("type", str "configuration_update");
            ( "reasoning",
              obj
                [
                  ( "effort",
                    str (Option.value effort ~default:"medium") );
                ] );
          ];
      ]
  | Provider_openai.Tool_result { id; content } ->
      [
        obj
          [
            ( "type",
              str
                (match List.assoc_opt id call_names with
                 | Some name when List.mem_assoc name custom ->
                     "custom_tool_call_output"
                 | _ -> "function_call_output") );
            ("call_id", str id);
            ("output", str content);
          ];
      ]
  | Provider_openai.Tool_result_content { id; content } ->
      [
        obj
          [
            ( "type",
              str
                (match List.assoc_opt id call_names with
                 | Some name when List.mem_assoc name custom ->
                     "custom_tool_call_output"
                 | _ -> "function_call_output") );
            ("call_id", str id);
            ( "output",
              Message.Array (List.map (lower_content_part ~provider) content) );
          ];
      ]

(* lowerTool: function tools carry strict:false; the common tool
   definition does not express Responses strict-schema policy. *)
(* lowerCustomTool: type custom, grammar format or text. *)
let lower_custom_tool (tool : tool) custom =
  obj
    ([
       ("type", str "custom");
       ("name", str tool.name);
       ("description", str (Ai_freeform.description
                              {
                                Ai_freeform.name = tool.name;
                                description = tool.description;
                                input_schema = json_of_message tool.input_schema;
                                freeform = tool.freeform;
                                native = tool.native <> None;
                              }
                              custom));
       ( "format",
         match Ai_freeform.grammar custom with
         | Some (syntax, definition) ->
             obj
               [
                 ("type", str "grammar");
                 ("syntax", str syntax);
                 ("definition", str definition);
               ]
         | None -> obj [ ("type", str "text") ] );
     ]
    @ if tool.async_ = Some true then [ ("async", Message.Bool true) ] else [])

let lower_tool ?(provider = "openai") ?native_tool_key ?custom (tool : tool) =
  let key =
    match native_tool_key with
    | Some key -> key
    | None -> (
        match provider with
        | "alibaba" -> Some "alibaba"
        | "meta" -> Some "meta"
        | _ -> Some "openai")
  in
  let protocol_name =
    match key with
    | Some "alibaba" -> "Alibaba Responses"
    | Some "meta" -> "Meta Responses"
    | Some _ -> "OpenAI Responses"
    | None -> "Open Responses"
  in
  match custom with
  | Some custom -> lower_custom_tool tool custom
  | None -> (
      match tool.native with
  | Some (Message.Object fields) -> (
      (* Hosted declaration: native.<adapter key> is the wire tool
         (alibaba-responses/meta-responses nativeTool, openai
         native.openai); no key or a generic Open Responses
         adapter rejects it (open-responses lowerTool). *)
      match key with
      | None ->
          failwith
            (Printf.sprintf "%s does not support provider-native tool %s"
               protocol_name tool.name)
      | Some key -> (
          match List.assoc_opt key fields with
          | Some (Message.Object _ as native) -> (
              match key with
              | "alibaba" -> (
                  match string_field "type" native with
                  | Some ("web_search" | "web_extractor" | "code_interpreter") ->
                      native
                  | _ ->
                      failwith
                        "Alibaba Responses native tool type must be \
                         web_search, web_extractor, or code_interpreter")
              | "meta" -> (
                  match string_field "type" native with
                  | Some ("web_search" | "image_generation") -> native
                  | _ ->
                      failwith
                        "Meta Responses native tool type must be web_search \
                         or image_generation")
              | _ -> native)
          | _ ->
              failwith
                (Printf.sprintf "%s does not support provider-native tool %s"
                   protocol_name tool.name)))
  | Some _ ->
      failwith
        (Printf.sprintf "%s does not support provider-native tool %s"
           protocol_name tool.name)
  | None ->
      obj
        ([
           ("type", str "function");
           ("name", str tool.name);
           ("description", str tool.description);
           ("parameters", tool.input_schema);
           ("strict", Message.Bool false);
         ]
        @
        (* asyncFlag: only async:true is emitted. *)
        if tool.async_ = Some true then [ ("async", Message.Bool true) ]
        else []))

let lower_tool_choice ?(custom = []) = function
  | Provider_openai.Auto -> str "auto"
  | Provider_openai.None_choice -> str "none"
  | Provider_openai.Required -> str "required"
  | Provider_openai.Function name ->
      (* namedTool: custom when the tool goes out custom. *)
      obj
        [
          ("type", str (if List.mem_assoc name custom then "custom" else "function"));
          ("name", str name);
        ]

(* Hosted tool declaration validation (openai-responses.ts):
   image_generation options and video_read execution. *)
let validate_hosted_tool tool =
  match string_field "type" tool with
  | Some "image_generation" ->
      let invalid =
        let check name values =
          match field name tool with
          | None -> false
          | Some (Message.String value) -> not (List.mem value values)
          | Some _ -> true
        in
        check "action" [ "auto"; "generate"; "edit" ]
        || check "background" [ "auto"; "opaque"; "transparent" ]
        || check "input_fidelity" [ "low"; "high" ]
        || check "output_format" [ "png"; "jpeg"; "webp" ]
        || check "quality" [ "auto"; "low"; "medium"; "high" ]
        || (match field "output_compression" tool with
            | None -> false
            | Some (Message.Int value) -> value < 0 || value > 100
            | Some _ -> true)
        || (match field "partial_images" tool with
            | None -> false
            | Some (Message.Int value) -> value < 0
            | Some _ -> true)
        || (match field "size" tool with
            | None -> false
            | Some (Message.String "auto") -> false
            | Some (Message.String size) -> (
                match String.split_on_char 'x' size with
                | [ width; height ] -> (
                    match (int_of_string_opt width, int_of_string_opt height) with
                    | Some width, Some height -> width <= 0 || height <= 0
                    | _ -> true)
                | _ -> true)
            | Some _ -> true)
      in
      if invalid then
        failwith "OpenAI Responses image generation tool options are invalid"
  | Some "video_read" -> (
      match field "execution" tool with
      | None | Some (Message.String "server") -> ()
      | Some _ ->
          failwith
            "OpenAI Responses video_read tool supports only server execution")
  | _ -> ()

(* lowerGeneration + OpenAI extension fields. Undefined options are
   omitted, matching the original object construction. *)
let body request =
  let options = request.options in
  List.iter validate_hosted_tool request.hosted_tools;
  let custom = custom_tools request.tools request.freeform_formats in
  let call_names =
    List.concat_map
      (function
        | Provider_openai.Assistant { tool_calls; _ } ->
            List.map (fun (call : tool_call) -> (call.id, call.name)) tool_calls
        | _ -> [])
      request.messages
  in
  (* openai-responses.ts lowerToolLayout: on extension routes
     whose model tools.updates includes add (and no automatic
     context_management), non-hosted tools declare in a leading
     additional_tools item; hosted stay top-level. Declared
     empty falls back to top-level for everything. *)
  let declares_in_place =
    request.tool_update_extension
    && request.context_management = []
    && List.mem "add" request.tool_updates
  in
  let declared_tools =
    if declares_in_place then
      List.filter (fun (tool : tool) -> tool.native = None) request.tools
    else []
  in
  let top_tools =
    if declared_tools = [] then request.tools
    else List.filter (fun (tool : tool) -> tool.native <> None) request.tools
  in
  let lower_declared (tool : tool) =
    lower_tool ~provider:request.provider
      ~native_tool_key:request.native_tool_key
      ?custom:(List.assoc_opt tool.name custom) tool
  in
  let head =
    if declared_tools = [] then []
    else
      [
        obj
          [
            ("type", str "additional_tools");
            ("role", str "developer");
            ( "tools",
              Message.Array (List.map lower_declared declared_tools) );
          ];
      ]
  in
  let input =
    head @ lower_system request.system
    @ List.concat_map
        (lower_message ~provider:request.provider ~custom ~call_names)
        request.messages
    @ request.hosted_items
  in
  (* Persistent timing items (reasoning_deadline/current_time_reminder/
     clock_call/clock_call_output) only go while persistent reasoning
     stays on; OpenAI treats a history holding them as persistent. *)
  let input =
    if request.persistent_deadline <> None then input
    else
      List.filter
        (fun item ->
          match item with
          | Message.Object fields -> (
              match List.assoc_opt "type" fields with
              | Some (Message.String type_) ->
                  not
                    (List.mem type_
                       [
                         "reasoning_deadline";
                         "current_time_reminder";
                         "clock_call";
                         "clock_call_output";
                       ])
              | _ -> true)
          | _ -> true)
        input
  in
  (* Consecutive configuration_updates coalesce, newest wins. *)
  let input =
    List.fold_left
      (fun acc item ->
        let is_update = function
          | Message.Object fields ->
              List.assoc_opt "type" fields
              = Some (Message.String "configuration_update")
          | _ -> false
        in
        match (List.rev acc, is_update item) with
        | last :: rest, true when is_update last ->
            List.rev rest @ [ item ]
        | _ -> acc @ [ item ])
      [] input
  in
  let fields =
    [ ("model", str request.model); ("input", Message.Array input) ]
  in
  let fields = fields @ [ ("stream", Message.Bool true) ] in
  let fields = opt_int_field "max_output_tokens" request.max_output_tokens fields in
  let fields = opt_float_field "temperature" request.temperature fields in
  let fields = opt_float_field "top_p" request.top_p fields in
  let fields =
    opt_float_field "presence_penalty" request.presence_penalty fields
  in
  let fields =
    opt_float_field "frequency_penalty" request.frequency_penalty fields
  in
  let fields = opt_bool_field "store" options.store fields in
  let fields =
    opt_field "metadata"
      (Option.map
         (fun pairs -> obj (List.map (fun (k, v) -> (k, str v)) pairs))
         options.metadata)
      fields
  in
  let fields =
    opt_string_field "safety_identifier" options.safety_identifier fields
  in
  let fields =
    opt_field "stream_options"
      (Option.map
         (fun include_obfuscation ->
           obj
             [
               ( "include_obfuscation",
                 Message.Bool include_obfuscation );
             ])
         options.include_obfuscation)
      fields
  in
  let fields = opt_int_field "top_logprobs" options.top_logprobs fields in
  let fields =
    opt_string_field "prompt_cache_key" request.prompt_cache_key fields
  in
  let fields =
    match options.include_ with
    | Some (_ :: _ as include_) ->
        fields
        @ [ ("include", Message.Array (List.map str include_)) ]
    | _ -> fields
  in
  let fields =
    if
      options.reasoning_effort <> None
      || options.reasoning_summary <> None
      || request.reasoning_mode <> None
      || request.reasoning_context <> None
      || request.persistent_deadline <> None
    then
      let reasoning =
        []
        |> opt_string_field "effort"
             (if request.persistent_deadline <> None then None
              else options.reasoning_effort)
        |> opt_string_field "summary" options.reasoning_summary
        |> opt_string_field "mode" request.reasoning_mode
        |> opt_string_field "context" request.reasoning_context
        |> opt_field "experimental"
             (Option.map
                (fun deadline ->
                  obj
                    [
                      ( "persistent",
                        obj [ ("deadline", str deadline) ] );
                    ])
                request.persistent_deadline)
      in
      fields @ [ ("reasoning", obj reasoning) ]
    else fields
  in
  let fields =
    opt_field "text"
      (Option.map
         (fun verbosity -> obj [ ("verbosity", str verbosity) ])
         options.text_verbosity)
      fields
  in
  let fields = opt_string_field "service_tier" options.service_tier fields in
  let fields = opt_int_field "max_tool_calls" options.max_tool_calls fields in
  let fields =
    opt_bool_field "parallel_tool_calls" options.parallel_tool_calls fields
  in
  let fields = opt_string_field "truncation" options.truncation fields in
  let fields =
    if request.context_management = [] then fields
    else
      fields
      @ [
          ( "context_management",
            Message.Array
              (List.map
                 (fun threshold ->
                   obj
                     (opt_int_field "compact_threshold" threshold
                        [ ("type", str "compaction") ]))
                 request.context_management) );
        ]
  in
  let fields =
    if
      top_tools = [] && request.hosted_tools = []
      && request.persistent_deadline = None
    then fields
    else
      fields
      @ [
          ( "tools",
            Message.Array
              (List.map lower_declared top_tools
              @ request.hosted_tools
              @
              if request.persistent_deadline <> None then
                [ obj [ ("type", str "clock") ] ]
              else []) );
        ]
  in
  (* A forced name must be one of the request's tools (hosted
     declarations count); auto/none/required without active tools
     are omitted below (empty-tool-choice.test.ts). *)
  (match request.tool_choice with
   | Some (Provider_openai.Function name)
     when not
            (List.exists (fun (tool : tool) -> tool.name = name) request.tools
             || List.exists
                  (fun tool -> string_field "type" tool = Some name)
                  request.hosted_tools) ->
       failwith
         (Printf.sprintf
            "Tool choice names %S, which is not one of the request's tools"
            name)
   | _ -> ());
  (* lowerChoice: no tools means no tool_choice; allowed_tools wins
     over the request choice. *)
  let fields =
    if request.tools = [] && request.hosted_tools = [] then fields
    else
      match options.allowed_tools with
      | Some (mode, (_ :: _ as names)) ->
          fields
          @ [
              ( "tool_choice",
                obj
                  [
                    ("type", str "allowed_tools");
                    ("mode", str mode);
                    ( "tools",
                      Message.Array
                        (List.map
                           (fun name ->
                             obj
                               [
                                 ( "type",
                                   str
                                     (if List.mem_assoc name custom then "custom"
                                      else "function") );
                                 ("name", str name);
                               ])
                           names) );
                  ] );
            ]
      | _ -> (
          match request.tool_choice with
          | None -> fields
          | Some (Provider_openai.Function name)
            when List.exists
                   (fun tool -> string_field "type" tool = Some name)
                   request.hosted_tools ->
              fields
              @ [ ("tool_choice", obj [ ("type", str name) ]) ]
          | Some choice ->
              fields
              @ [ ("tool_choice", lower_tool_choice ~custom choice) ])
  in
  obj fields


(* OpenResponses.lowerConversation: conversation only -- generation
   settings, native options and tool definitions are excluded. *)
let lower_conversation request =
  let stripped =
    {
      (default_request ~provider:request.provider ~model:request.model
         request.messages)
      with
      system = request.system;
    }
  in
  match body stripped with
  | Message.Object fields ->
      obj
        (List.filter
           (fun (name, _) -> name = "model" || name = "input")
           fields)
  | other -> other

(* --- usage mapping (mapUsage) --- *)

let map_usage usage_json =
  match usage_json with
  | None | Some Message.Null -> None
  | Some usage ->
      let input = float_field "input_tokens" usage in
      let output = float_field "output_tokens" usage in
      let input_details = field "input_tokens_details" usage in
      let cached =
        Option.bind input_details (float_field "cached_tokens")
      in
      let cache_write =
        Option.bind input_details (float_field "cache_write_tokens")
      in
      let reasoning =
        Option.bind (field "output_tokens_details" usage)
          (float_field "reasoning_tokens")
      in
      let non_cached =
        match input with
        | None -> None
        | Some i ->
            Some
              (max 0.
                 (i
                  -. Option.value
                       (Provider_openai.sum_tokens [ cached; cache_write ])
                       ~default:0.))
      in
      let cost_usd, cost_source =
        Turn.reported_billing ~cost:(float_field "cost" usage)
          ~copilot_nano_aiu:
            (Option.bind (field "copilot_usage" usage)
               (float_field "total_nano_aiu"))
      in
      Some
        {
          Turn.empty_usage with
          inputTokens = input;
          outputTokens = output;
          nonCachedInputTokens = non_cached;
          cacheReadInputTokens = cached;
          cacheWriteInputTokens = cache_write;
          reasoningTokens = reasoning;
          totalTokens =
            (match float_field "total_tokens" usage with
             | Some _ as total -> total
             | None -> Provider_openai.sum_tokens [ input; output ]);
          cost_usd;
          cost_source;
        }

(* --- stream parser --- *)

type tool_state = {
  call_id : string;
  name : string;
  namespace : string option;
  custom : bool;
  input : Buffer.t;
  native : Turn.native;
}

type parser = {
  metadata_key : string;
  (* OpenAIFreeform.tools(request) for this stream. *)
  custom_tools : (string * Ai_freeform.custom) list;
  include_raw : bool;
  hosted : string list;
  mutable message_id : string option;
  mutable message_phase : Message.json option;
  text_open : (string, unit) Hashtbl.t;
  reasoning_open : (string, unit) Hashtbl.t;
  reasoning_items : (string, unit) Hashtbl.t;
  tools : (string, tool_state) Hashtbl.t;
  mutable tool_order : string list;
  output_items : (int, string) Hashtbl.t;
  completed_compactions : (string, unit) Hashtbl.t;
  mutable has_function_call : bool;
  mutable refused : bool;
  mutable finished : bool;
}

(* Hosted item vocabulary per adapter: the common set everywhere,
   OpenAI's extra items on the openai metadata key. *)
let common_hosted =
  [ "web_search_call"; "file_search_call"; "code_interpreter_call"; "mcp_call" ]

let openai_hosted =
  common_hosted
  @ [
      "web_search_preview_call";
      "computer_call";
      "image_generation_call";
      "video_metadata_call";
      "video_metadata_call_output";
      "video_read_call";
      "video_read_call_output";
      "reasoning_deadline";
      "current_time_reminder";
      "clock_call";
      "clock_call_output";
    ]

let create_parser ?(metadata_key = "openresponses") ?(include_raw = false)
    ?hosted ?(custom_tools = []) () =
  {
    metadata_key;
    custom_tools;
    include_raw;
    hosted =
      (match hosted with
       | Some hosted -> hosted
       | None ->
           if metadata_key = "openai" then openai_hosted else common_hosted);
    message_id = None;
    message_phase = None;
    text_open = Hashtbl.create 4;
    reasoning_open = Hashtbl.create 4;
    reasoning_items = Hashtbl.create 4;
    tools = Hashtbl.create 4;
    tool_order = [];
    output_items = Hashtbl.create 4;
    completed_compactions = Hashtbl.create 4;
    has_function_call = false;
    refused = false;
    finished = false;
  }

let native parser fields : Turn.native =
  Some [ (parser.metadata_key, obj fields) ]

let message_native parser id phase =
  native parser
    (("itemId", str id)
    :: (match phase with
        | Some phase -> [ ("phase", phase) ]
        | None -> []))

let reasoning_native parser item =
  let encrypted =
    match field "encrypted_content" item with
    | Some (Message.String _ as value) -> value
    | _ -> Message.Null
  in
  native parser
    [
      ("itemId", str (Option.value (string_field "id" item) ~default:""));
      ("reasoningEncryptedContent", encrypted);
    ]

let event_error message : error =
  { message; problem = "invalid-output"; status = None; code = None; retry_after_ms = None; body = None; http = None; cause = None }

(* MessagePhase is intentionally strict in the original: only
   commentary/final_answer/null survive, anything else is dropped. *)
let message_phase item =
  match field "phase" item with
  | Some Message.Null -> Some Message.Null
  | Some (Message.String ("commentary" | "final_answer") as phase) ->
      Some phase
  | _ -> None

let item_id_prefix = function
  | "message" -> "msg"
  | "reasoning" -> "rs"
  | "function_call" -> "fc"
  | "custom_tool_call" -> "ctc"
  | "compaction" -> "cmp"
  | _ -> "item"

let mint_counter = ref 0

(* resolveItem: an item adopts the id already open in its output
   slot; otherwise it keeps its id or gets a locally minted one. *)
let resolve_item_id parser item output_index =
  match
    Option.bind output_index (Hashtbl.find_opt parser.output_items)
  with
  | Some id -> id
  | None -> (
      match string_field "id" item with
      | Some id -> id
      | None ->
          incr mint_counter;
          Printf.sprintf "%s_local%d"
            (item_id_prefix
               (Option.value (string_field "type" item) ~default:""))
            !mint_counter)

let text_start parser events id native =
  if not (Hashtbl.mem parser.text_open id) then begin
    Hashtbl.replace parser.text_open id ();
    events :=
      Turn.Text_start { id; native } :: !events
  end

let text_end parser events id native text =
  if Hashtbl.mem parser.text_open id then begin
    Hashtbl.remove parser.text_open id;
    events := Turn.Text_end { id; text; native } :: !events
  end

let reasoning_start parser events id native =
  if not (Hashtbl.mem parser.reasoning_open id) then begin
    Hashtbl.replace parser.reasoning_open id ();
    events := Turn.Reasoning_start { id; native } :: !events
  end

let reasoning_end parser events id native text =
  if Hashtbl.mem parser.reasoning_open id then begin
    Hashtbl.remove parser.reasoning_open id;
    events := Turn.Reasoning_end { id; text; native } :: !events
  end

let finish_tool parser events item_id tool override =
  Hashtbl.remove parser.tools item_id;
  parser.tool_order <-
    List.filter (fun id -> id <> item_id) parser.tool_order;
  let raw = Option.value override ~default:(Buffer.contents tool.input) in
  let call =
    if tool.custom then
      (* OpenAIFreeform.close + settle: streamed fragments decode
         to the raw text; a differing final raw sets the input and
         the streamed fragment stays unclosed. The @options header
         lands in native metadata. *)
      let custom = List.assoc_opt tool.name parser.custom_tools in
      let field =
        match custom with Some custom -> custom.Ai_freeform.field | None -> "input"
      in
      let streamed =
        match Json.parse (Buffer.contents tool.input ^ Ai_freeform.stream_end) with
        | Ok value -> (
            match Json.find field value with
            | Some (Json.String text) -> Some text
            | _ -> None)
        | Error _ -> None
      in
      let final_raw, close_fragment =
        match override with
        | Some final when streamed <> Some final -> (final, false)
        | _ -> (Option.value streamed ~default:"", Buffer.length tool.input > 0)
      in
      if close_fragment then
        events :=
          Turn.Tool_input_delta
            {
              id = tool.call_id;
              name = tool.name;
              namespace = tool.namespace;
              text = Ai_freeform.stream_end;
            }
          :: !events;
      let parsed = Ai_freeform.parse custom final_raw in
      let native =
        match (parsed.Ai_freeform.header, tool.native) with
        | Some header, Some entries ->
            Some
              (List.map
                 (fun (key, value) ->
                   if key = parser.metadata_key then
                     match value with
                     | Message.Object fields ->
                         ( key,
                           obj
                             (List.filter (fun (k, _) -> k <> "header") fields
                             @ [ ("header", str header) ]) )
                     | other -> (key, other)
                   else (key, value))
                 entries)
        | _ -> tool.native
      in
      (match Json.parse parsed.Ai_freeform.input with
       | Ok input ->
           Turn.Tool_call
             {
               id = tool.call_id;
               name = tool.name;
               namespace = tool.namespace;
               input = message_of_json input;
               providerExecuted = None;
               native;
             }
       | Error _ ->
           Turn.Tool_input_error
             {
               id = tool.call_id;
               name = tool.name;
               namespace = tool.namespace;
               raw = parsed.Ai_freeform.input;
             })
    else
      let parsed =
        if String.trim raw = "" then Some (obj [])
        else Stream.Json.parse_opt raw
      in
      match parsed with
      | Some input ->
          Turn.Tool_call
            {
              id = tool.call_id;
              name = tool.name;
              namespace = tool.namespace;
              input;
              providerExecuted = None;
              native = tool.native;
            }
      | None ->
          Turn.Tool_input_error
            {
              id = tool.call_id;
              name = tool.name;
              namespace = tool.namespace;
              raw;
            }
  in
  parser.has_function_call <- true;
  events :=
    call
    :: Turn.Tool_input_end
         {
           id = tool.call_id;
           name = tool.name;
           namespace = tool.namespace;
           native = tool.native;
         }
    :: !events

let on_output_item_added parser events item output_index =
  let id = resolve_item_id parser item output_index in
  (match output_index with
   | Some index -> Hashtbl.replace parser.output_items index id
   | None -> ());
  match string_field "type" item with
  | Some "message" ->
      (* A new message closes earlier messages. *)
      let open_ids =
        Hashtbl.fold (fun id () acc -> id :: acc) parser.text_open []
      in
      List.iter
        (fun open_id ->
          if open_id <> id then
            text_end parser events open_id
              (message_native parser open_id
                 (if parser.message_id = Some open_id then
                    parser.message_phase
                  else None))
              None)
        open_ids;
      let phase = message_phase item in
      parser.message_phase <-
        (match phase with
         | Some _ -> phase
         | None ->
             if parser.message_id = Some id then parser.message_phase
             else None);
      parser.message_id <- Some id;
      Ok ()
  | Some "reasoning" ->
      if Hashtbl.mem parser.reasoning_items id then Ok ()
      else if Hashtbl.length parser.reasoning_open > 0 then
        Error
          (event_error
             "response.output_item.added started reasoning before the \
              previous item ended")
      else begin
        Hashtbl.replace parser.reasoning_items id ();
        reasoning_start parser events (id ^ ":0")
          (reasoning_native parser item);
        Ok ()
      end
  | Some ("function_call" | "custom_tool_call" as kind) -> (
      match string_field "call_id" item with
      | None -> Ok ()
      | Some call_id ->
          if Hashtbl.mem parser.tools id then Ok ()
          else begin
            let custom = kind = "custom_tool_call" in
            let tool =
              {
                call_id;
                name = Option.value (string_field "name" item) ~default:"";
                namespace = string_field "namespace" item;
                custom;
                input = Buffer.create 64;
                native =
                  native parser
                    (("itemId", str id)
                    :: (if custom then [ ("custom", Message.Bool true) ]
                        else []));
              }
            in
            let opened =
              if custom then
                (* streamStart: raw text re-encoded as a JSON
                   fragment opening. *)
                let fragment =
                  Ai_freeform.stream_start
                    (List.assoc_opt tool.name parser.custom_tools)
                    (Option.value (string_field "input" item) ~default:"")
                in
                Buffer.add_string tool.input fragment;
                Some fragment
              else begin
                Buffer.add_string tool.input
                  (Option.value (string_field "arguments" item) ~default:"");
                None
              end
            in
            Hashtbl.replace parser.tools id tool;
            parser.tool_order <- parser.tool_order @ [ id ];
            events :=
              Turn.Tool_input_start
                {
                  id = call_id;
                  name = tool.name;
                  namespace = tool.namespace;
                  providerExecuted = None;
                  native = tool.native;
                }
              :: !events;
            (match opened with
             | Some fragment ->
                 events :=
                   Turn.Tool_input_delta
                     {
                       id = call_id;
                       name = tool.name;
                       namespace = tool.namespace;
                       text = fragment;
                     }
                   :: !events
             | None -> ());
            Ok ()
          end)
  | _ -> Ok ()

let join_parts parts =
  let present = List.filter_map (fun part -> part) parts in
  if List.exists (fun text -> text <> "") present then
    Some (String.concat "\n\n" present)
  else None

let on_output_item_done parser events item output_index =
  let id = resolve_item_id parser item output_index in
  match string_field "type" item with
  | Some "message" ->
      let active = parser.message_id = Some id in
      let phase =
        match message_phase item with
        | Some _ as phase -> phase
        | None -> if active then parser.message_phase else None
      in
      let parts =
        match field "content" item with
        | Some (Message.Array parts) -> parts
        | _ -> []
      in
      let texts =
        List.filter_map
          (fun part ->
            match string_field "type" part with
            | Some "output_text" -> string_field "text" part
            | Some "refusal" -> string_field "refusal" part
            | _ -> None)
          parts
      in
      let refused =
        List.exists
          (fun part ->
            string_field "type" part = Some "refusal"
            && string_field "refusal" part <> Some ""
            && string_field "refusal" part <> None)
          parts
      in
      if refused then parser.refused <- true;
      let text =
        match texts with [] -> None | _ -> Some (String.concat "" texts)
      in
      let native = message_native parser id phase in
      (match text with
       | Some text when text <> "" -> text_start parser events id native
       | _ -> ());
      text_end parser events id native text;
      if active then begin
        parser.message_id <- None;
        parser.message_phase <- None
      end;
      Ok ()
  | Some ("function_call" | "custom_tool_call" as kind) -> (
      match (string_field "call_id" item, string_field "name" item) with
      | Some call_id, Some tool_name ->
          let custom = kind = "custom_tool_call" in
          let registered = Hashtbl.mem parser.tools id in
          let tool =
            match Hashtbl.find_opt parser.tools id with
            | Some tool -> tool
            | None ->
                let tool =
                  {
                    call_id;
                    name = tool_name;
                    namespace = string_field "namespace" item;
                    custom;
                    input = Buffer.create 64;
                    native =
                      native parser
                        (("itemId", str id)
                        :: (if custom then
                              [ ("custom", Message.Bool true) ]
                            else []));
                  }
                in
                Hashtbl.replace parser.tools id tool;
                parser.tool_order <- parser.tool_order @ [ id ];
                tool
          in
          (* A done-only call never streamed a start event, so open
             its lifecycle here. *)
          if not registered then
            events :=
              Turn.Tool_input_start
                {
                  id = call_id;
                  name = tool_name;
                  namespace = tool.namespace;
                  providerExecuted = None;
                  native = tool.native;
                }
              :: !events;
          finish_tool parser events id tool
            (if custom then string_field "input" item
             else string_field "arguments" item);
          Ok ()
      | _ -> Ok ())
  | Some "reasoning" ->
      let native = reasoning_native parser item in
      let summary =
        match field "summary" item with
        | Some (Message.Array parts) ->
            List.map
              (fun part ->
                if string_field "type" part = Some "summary_text" then
                  string_field "text" part
                else None)
              parts
        | _ -> []
      in
      let content =
        match field "content" item with
        | Some (Message.Array parts) ->
            List.filter_map
              (fun part ->
                if string_field "type" part = Some "reasoning_text" then
                  string_field "text" part
                else None)
              parts
        | _ -> []
      in
      let text =
        match join_parts summary with
        | Some _ as text -> text
        | None -> join_parts (List.map Option.some content)
      in
      if Hashtbl.mem parser.reasoning_items id then begin
        Hashtbl.remove parser.reasoning_items id;
        reasoning_end parser events (id ^ ":0") native text
      end
      else begin
        events :=
          Turn.Reasoning_end { id; text; native }
          :: Turn.Reasoning_start { id; native }
          :: !events
      end;
      Ok ()
  | Some kind when List.mem kind parser.hosted -> (
      (* ResponsesHostedTools.onDone: provider-executed call + result,
         native itemId; default result is the raw item as JSON, or
         the item error. *)
      let name, input =
        match kind with
        | "web_search_call" | "web_search_preview_call" ->
            ( (if kind = "web_search_call" then "web_search"
               else "web_search_preview"),
              Option.value (field "action" item) ~default:(obj []) )
        | "file_search_call" ->
            ( "file_search",
              obj
                [
                  ( "queries",
                    Option.value (field "queries" item)
                      ~default:(Message.Array []) );
                ] )
        | "code_interpreter_call" ->
            ( "code_interpreter",
              obj
                (opt_field "container_id" (field "container_id" item)
                   (opt_field "code" (field "code" item) [])) )
        | "mcp_call" ->
            ( "mcp",
              obj
                (opt_field "arguments" (field "arguments" item)
                   (opt_field "name" (field "name" item)
                      (opt_field "server_label"
                         (field "server_label" item) []))) )
        | "computer_call" ->
            ("computer_use", Option.value (field "action" item) ~default:(obj []))
        | "image_generation_call" -> ("image_generation", obj [])
        | "video_metadata_call" | "video_read_call" ->
            let fields =
              match item with
              | Message.Object fields ->
                  List.filter
                    (fun (name, _) -> name <> "id" && name <> "type")
                    fields
              | _ -> []
            in
            ("video_read", obj fields)
        | "video_metadata_call_output" | "video_read_call_output" ->
            ( "video_read",
              obj (opt_field "call_id" (field "call_id" item) []) )
        | "reasoning_deadline" ->
            ( "reasoning_deadline",
              obj
                (match field "reason" item with
                 | Some Message.Null | None ->
                     opt_field "deadline" (field "deadline" item) []
                 | Some reason ->
                     ("reason", reason)
                     :: opt_field "deadline" (field "deadline" item) []) )
        | "current_time_reminder" ->
            ( "current_time_reminder",
              obj (opt_field "current_time" (field "current_time" item) []) )
        | "clock_call" | "clock_call_output" ->
            ("clock", obj (opt_field "call_id" (field "call_id" item) []))
        | "x_search_call" ->
            ("x_search", Option.value (field "action" item) ~default:(obj []))
        | "web_extractor_call" ->
            ( "web_extractor",
              obj
                (opt_field "goal" (field "goal" item)
                   (opt_field "urls" (field "urls" item) [])) )
        | _ -> (kind, obj [])
      in
      let native = native parser [ ("itemId", str id) ] in
      let result =
        if kind = "image_generation_call" then
          match field "result" item with
          | Some (Message.String result) ->
              let format =
                Option.value (string_field "output_format" item)
                  ~default:"png"
              in
              if not (Ai_core.Media.is_base64 result) then
                Error
                  (event_error
                     "OpenAI Responses returned invalid image base64")
              else
                Ok
                  (obj
                     [
                       ("type", str "content");
                       ( "value",
                         Message.Array
                           [
                             obj
                               [
                                 ("type", str "file");
                                 ( "uri",
                                   str
                                     ("data:image/" ^ format ^ ";base64,"
                                    ^ result) );
                                 ("mime", str ("image/" ^ format));
                               ];
                           ] );
                     ])
          | Some _ ->
              Error
                (event_error
                   "OpenAI Responses returned a malformed \
                    image_generation_call item")
          | None -> (
              match field "error" item with
              | Some Message.Null | None ->
                  Ok (obj [ ("type", str "json"); ("value", item) ])
              | Some error ->
                  Ok (obj [ ("type", str "error"); ("value", error) ]))
        else
          Ok
            (match field "error" item with
             | Some Message.Null | None ->
                 obj [ ("type", str "json"); ("value", item) ]
             | Some error ->
                 obj [ ("type", str "error"); ("value", error) ])
      in
      match result with
      | Error _ as error -> error
      | Ok result ->
          events :=
            Turn.Tool_result
              {
                id;
                name;
                namespace = None;
                result;
                providerExecuted = Some true;
                native;
                metadata = None;
              }
            :: Turn.Tool_call
                 {
                   id;
                   name;
                   namespace = None;
                   input;
                   providerExecuted = Some true;
                   native;
                 }
            :: !events;
          Ok ())
  | Some "compaction" -> (
      match string_field "encrypted_content" item with
      | Some encrypted ->
          if Hashtbl.mem parser.completed_compactions id then Ok ()
          else begin
            Hashtbl.replace parser.completed_compactions id ();
            events :=
              Turn.Compaction
                {
                  provider = parser.metadata_key;
                  id = Some id;
                  representation = Turn.Encrypted encrypted;
                }
              :: !events;
            Ok ()
          end
      | None ->
          Error
            (event_error
               "Compaction output is missing its encrypted content"))
  | _ -> Ok ()

let on_text_delta parser events id delta =
  if delta <> "" && parser.message_id = Some id then begin
    let native = message_native parser id parser.message_phase in
    text_start parser events id native;
    events :=
      Turn.Text_delta { id; text = delta; native = None } :: !events
  end

let on_text_done parser events id text =
  if parser.message_id = Some id then begin
    if (not (Hashtbl.mem parser.text_open id)) && text <> None then
      on_text_delta parser events id (Option.value text ~default:"")
  end
  else text_end parser events id None None

let on_reasoning_delta parser events id delta =
  if delta <> "" && Hashtbl.mem parser.reasoning_items id then begin
    reasoning_start parser events (id ^ ":0")
      (native parser [ ("itemId", str id) ]);
    events :=
      Turn.Reasoning_delta
        { id = id ^ ":0"; text = delta; native = None }
      :: !events
  end

let on_arguments parser events item_id delta final =
  match Hashtbl.find_opt parser.tools item_id with
  | None -> Ok ()
  | Some tool ->
      let delta =
        match final with
        | None -> delta
        | Some final ->
            let current = Buffer.contents tool.input in
            if
              String.length final >= String.length current
              && String.sub final 0 (String.length current) = current
            then
              String.sub final (String.length current)
                (String.length final - String.length current)
            else begin
              Buffer.clear tool.input;
              Buffer.add_string tool.input final;
              ""
            end
      in
      if delta <> "" then begin
        (* custom_tool_call_input.delta: streamDelta re-encodes raw
           text as a JSON fragment. *)
        let text =
          if tool.custom then Ai_freeform.stream_delta delta else delta
        in
        Buffer.add_string tool.input text;
        events :=
          Turn.Tool_input_delta
            {
              id = tool.call_id;
              name = tool.name;
              namespace = tool.namespace;
              text;
            }
          :: !events
      end;
      Ok ()

(* mapFinishReason *)
let map_finish_reason parser event_type response =
  let reason =
    Option.bind response (fun response ->
        Option.bind (field "incomplete_details" response)
          (string_field "reason"))
  in
  match reason with
  | None ->
      if parser.has_function_call then (Turn.Tool_calls, None)
      else if event_type = "response.incomplete" then (Turn.Unknown, None)
      else (Turn.Stop, None)
  | Some "max_output_tokens" -> (Turn.Length, reason)
  | Some "content_filter" -> (Turn.Content_filter, reason)
  | Some "reasoning_deadline_exceeded" ->
      ( (if parser.has_function_call then Turn.Tool_calls else Turn.Stop),
        reason )
  | Some _ ->
      ( (if parser.has_function_call then Turn.Tool_calls else Turn.Unknown),
        reason )

let on_response_finish parser events event_type json =
  let response = field "response" json in
  if event_type = "response.completed" then begin
    (* Recover tool calls whose output_item.done was omitted, then
       finish any still-pending tools. *)
    let output =
      match Option.bind response (field "output") with
      | Some (Message.Array items) -> items
      | _ -> []
    in
    List.iteri
      (fun index item ->
        let kind = string_field "type" item in
        if kind = Some "function_call" || kind = Some "custom_tool_call"
        then
          let id = resolve_item_id parser item (Some index) in
          if Hashtbl.mem parser.tools id then
            ignore (on_output_item_done parser events item (Some index)))
      output;
    List.iter
      (fun item_id ->
        match Hashtbl.find_opt parser.tools item_id with
        | Some tool -> finish_tool parser events item_id tool None
        | None -> ())
      parser.tool_order
  end;
  let reason, raw = map_finish_reason parser event_type response in
  (* Lifecycle.finish closes open blocks before the finish event and
     turns a refused stop into content-filter/refusal. *)
  let reasoning_ids =
    Hashtbl.fold (fun id () acc -> id :: acc) parser.reasoning_open []
  in
  List.iter
    (fun id -> reasoning_end parser events id None None)
    (List.sort compare reasoning_ids);
  let text_ids =
    Hashtbl.fold (fun id () acc -> id :: acc) parser.text_open []
  in
  List.iter
    (fun id -> text_end parser events id None None)
    (List.sort compare text_ids);
  let finish =
    if parser.refused && reason = Turn.Stop then
      { Turn.reason = Turn.Content_filter; detail = None; raw = Some "refusal" }
    else { Turn.reason; detail = None; raw }
  in
  let usage =
    map_usage (Option.bind response (field "usage"))
  in
  let native =
    match response with
    | Some response
      when string_field "id" response <> None
           || string_field "service_tier" response <> None ->
        native parser
          (opt_string_field "serviceTier"
             (string_field "service_tier" response)
             (opt_string_field "responseId"
                (string_field "id" response) []))
    | _ -> None
  in
  events := Turn.Finish { finish; usage; native } :: !events;
  parser.finished <- true;
  Ok ()

(* errorDetail / providerFailure: top-level fields win over nested
   ones; prefix the code when both are present. *)
let as_text = function
  | Some (Message.String text) when text <> "" -> Some text
  | Some (Message.Int i) -> Some (string_of_int i)
  | Some (Message.Float f) -> Some (Printf.sprintf "%g" f)
  | _ -> None

let provider_failure ?raw_payload json fallback =
  let raw =
    match field "error" json with
    | Some _ as raw -> raw
    | None ->
        Option.bind (field "response" json) (field "error")
  in
  let nested_message, nested_code =
    match raw with
    | Some (Message.String message) -> (Some message, None)
    | Some nested -> (as_text (field "message" nested), as_text (field "code" nested))
    | None -> (None, None)
  in
  let message =
    match as_text (field "message" json) with
    | Some _ as message -> message
    | None -> nested_message
  in
  let code =
    match as_text (field "code" json) with
    | Some _ as code -> code
    | None -> nested_code
  in
  let summary =
    match (message, code) with
    | Some message, Some code -> Some (code ^ ": " ^ message)
    | Some message, None -> Some message
    | None, Some code -> Some code
    | None, None -> None
  in
  let body = Option.value raw_payload ~default:(json_to_string json) in
  let message =
    match summary with
    | Some summary -> summary
    | None -> if body = "{}" then fallback else body
  in
  let status =
    match int_field "status" json with
    | Some _ as status -> status
    | None -> int_field "status_code" json
  in
  (* open-responses.ts providerFailure: a bare error frame with no
     error/response/summary/status is Provider/internal, not an
     unrecognized (unknown) failure. *)
  if
    string_field "type" json = Some "error"
    && field "error" json = None
    && field "response" json = None && summary = None && status = None
  then
    Error
      {
        Provider_openai.message;
        problem = "internal";
        status = None;
        code = Provider_error.reported_code (Some body) None;
        retry_after_ms = None;
        body = Some body;
        http = None;
        cause = None;
      }
  else Error (classify ~message ?status ?code ~raw_body:body ())

let missing_item_id event_type =
  Error (event_error (event_type ^ " is missing item_id"))

let step_inner parser payload =
  match Stream.Json.parse_opt payload with
  | None -> Error (event_error "Invalid openai-responses stream event")
  | Some json -> (
      let events = ref [] in
      let result =
        match string_field "type" json with
        | Some "response.output_text.delta" -> (
            match string_field "item_id" json with
            | None -> missing_item_id "response.output_text.delta"
            | Some id ->
                on_text_delta parser events id
                  (Option.value (string_field "delta" json) ~default:"");
                Ok ())
        | Some "response.output_text.done" -> (
            match string_field "item_id" json with
            | None -> missing_item_id "response.output_text.done"
            | Some id ->
                on_text_done parser events id (string_field "text" json);
                Ok ())
        | Some ("response.refusal.delta" | "response.refusal.done" as kind) ->
            let value =
              if kind = "response.refusal.delta" then
                string_field "delta" json
              else string_field "refusal" json
            in
            (match (string_field "item_id" json, value) with
             | Some id, Some value ->
                 if parser.message_id = Some id && value <> "" then
                   parser.refused <- true;
                 if kind = "response.refusal.delta" then
                   on_text_delta parser events id value
                 else on_text_done parser events id (Some value);
                 Ok ()
             | _ -> Error (event_error (kind ^ " is malformed")))
        | Some
            ( "response.reasoning.delta"
            | "response.reasoning_summary_text.delta"
            | "response.reasoning_text.delta" as kind ) -> (
            match string_field "item_id" json with
            | None -> missing_item_id kind
            | Some id ->
                on_reasoning_delta parser events id
                  (Option.value (string_field "delta" json) ~default:"");
                Ok ())
        | Some
            ( "response.reasoning.done"
            | "response.reasoning_summary_text.done"
            | "response.reasoning_text.done" as kind ) -> (
            match string_field "item_id" json with
            | None -> missing_item_id kind
            | Some _ -> Ok ())
        | Some "response.reasoning_summary_part.added" -> (
            match string_field "item_id" json with
            | None -> missing_item_id "response.reasoning_summary_part.added"
            | Some _ -> Ok ())
        | Some "response.reasoning_summary_part.done" -> (
            match string_field "item_id" json with
            | None -> missing_item_id "response.reasoning_summary_part.done"
            | Some _ -> Ok ())
        | Some "response.output_item.added" -> (
            match field "item" json with
            | Some item ->
                on_output_item_added parser events item
                  (int_field "output_index" json)
            | None -> Ok ())
        | Some "response.output_item.done" -> (
            match field "item" json with
            | Some item ->
                on_output_item_done parser events item
                  (int_field "output_index" json)
            | None -> Ok ())
        | Some "response.function_call_arguments.delta" -> (
            match string_field "item_id" json with
            | None ->
                missing_item_id "response.function_call_arguments.delta"
            | Some id ->
                on_arguments parser events id
                  (Option.value (string_field "delta" json) ~default:"")
                  None)
        | Some "response.function_call_arguments.done" -> (
            match string_field "item_id" json with
            | None ->
                missing_item_id "response.function_call_arguments.done"
            | Some id -> (
                match string_field "arguments" json with
                | None -> Ok ()
                | Some arguments ->
                    on_arguments parser events id "" (Some arguments)))
        | Some "response.custom_tool_call_input.delta" -> (
            match string_field "item_id" json with
            | None ->
                missing_item_id "response.custom_tool_call_input.delta"
            | Some id ->
                on_arguments parser events id
                  (Option.value (string_field "delta" json) ~default:"")
                  None)
        | Some ("response.completed" | "response.incomplete" as kind) ->
            on_response_finish parser events kind json
        | Some "response.failed" ->
            provider_failure ~raw_payload:payload json (name ^ " response failed")
        | Some "error" ->
            provider_failure ~raw_payload:payload json (name ^ " stream error")
        | None -> (
            (* Untyped error envelopes decode as error events; other
               untyped frames are ignored (open-responses-errors). *)
            match field "error" json with
            | Some Message.Null | None -> Ok ()
            | Some _ ->
                provider_failure ~raw_payload:payload json
                  (name ^ " stream error"))
        | _ -> Ok ()
      in
      match result with
      | Ok () -> Ok (List.rev !events)
      | Error e -> Error e)

let terminal_types =
  [ "error"; "response.completed"; "response.incomplete"; "response.failed" ]

(* Parse a whole SSE body into neutral events. Unknown event types
   are tolerated and ignored (forward compatibility). *)
let step parser payload =
  Turn.with_raw parser.include_raw payload (step_inner parser payload)

let parse_sse ?metadata_key ?include_raw body =
  try (
  let parser = create_parser ?metadata_key ?include_raw () in
  let payloads = Stream.parse_all body in
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | payload :: rest -> (
        match step parser payload with
        | Ok events -> go (List.rev_append events acc) rest
        | Error e -> Error e)
  in
  go [] payloads
  ) with Stream.Framing_error message -> Error (Provider_openai.framing_error message)
