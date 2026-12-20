(* Google Interactions + xAI Responses protocol adapters, aligned with
   opencode packages/ai/src/protocols/google-interactions.ts (adapter
   "google-interactions", api "interactions", DEFAULT_BASE_URL, path
   "/interactions", Options, request lowering incl. system_input tool
   updates and placement, media rules, stream parser, finish/usage
   mapping, failure classification, continuation transport rules) and
   protocols/xai-responses.ts (adapter "xai-responses", name
   "xAI Responses", minP/top_k, penalties dropped, hosted x_search /
   image_generation items, video media lowering, stored-only
   continuation, contextManagement rejection) on top of the existing
   Provider_responses Open Responses baseline. Unit-test cases are
   ported from test/provider/google-interactions.test.ts and
   test/provider/xai-responses.test.ts in
   test/test_provider_google_inter.ml. *)

let google_adapter = "google-interactions"
let google_api_name = "interactions"
let google_default_base_url = "https://generativelanguage.googleapis.com/v1beta"
let google_path = "/interactions"
let google_native_keys =
  [ "previousInteractionId"; "store"; "thinkingLevel"; "thinkingSummaries";
    "serviceTier"; "safetySettings" ]

let xai_adapter = "xai-responses"
let xai_name = "xAI Responses"
let xai_api_name = "responses"
let xai_default_base_url = "https://api.x.ai/v1"
let xai_path = "/responses"
let xai_metadata_key = "xai"
let xai_native_keys = [ "minP"; "contextManagement" ]
(* OpenResponsesChannel transport rotateAfterMs for xAI. *)
let xai_rotate_after_ms = 24 * 60 * 1000

let continuation_status = "requires_continuation"
let max_stream_reconnects_without_progress = 3
let skip_thought_signature_validator = "skip_thought_signature_validator"

(* --- errors: AIError reason tags kept beside the neutral problem --- *)

type error = {
  tag : string;
  message : string;
  problem : string;
  status : int option;
  code : string option;
  retry_after_ms : int option;
  route : string option;
  body : string option;
  http : Provider_error.http_context option;
  cause : string option;
}

let make_error ~tag ~message ?(problem = "unknown") ?status ?code
    ?retry_after_ms ?route ?body ?http ?cause () =
  { tag; message; problem; status; code; retry_after_ms; route; body; http; cause }

let invalid_request message =
  make_error ~tag:"InvalidRequest" ~message ~problem:"invalid-request" ()

let event_error route message body =
  (* ProviderShared.eventError: InvalidOutput on the adapter route. *)
  make_error ~tag:"InvalidOutput" ~message ~problem:"invalid-output"
    ~route ~body ()

let is_retryable error =
  match error.tag with
  | "RateLimit" | "ContextOverflow" -> true
  | "Provider" ->
      List.mem error.problem
        [ "incomplete-stream"; "internal"; "rate-limit"; "unknown" ]
  | _ -> false

let obj = Provider_openai.obj
let str = Provider_openai.str
let field = Provider_openai.field
let string_field = Provider_openai.string_field
let float_field = Provider_openai.float_field
let int_field = Provider_openai.int_field
let json_to_string = Provider_openai.json_to_string

let opt_field name value fields =
  match value with None -> fields | Some v -> fields @ [ (name, v) ]

let contains_ci = Provider_openai.contains_ci

(* classifyProviderFailure core cases, reusing Provider_openai.classify
   and mapping its problem onto the AIError reason tag. *)
let classify_failure ~message ?status ?code ?retry_after_ms ?body () =
  let base =
    Provider_openai.classify ~message ?status ?code ?raw_body:body
      ?retry_after_ms ()
  in
  let tag =
    match base.problem with
    | "rate-limit" -> "RateLimit"
    | "context-overflow" -> "ContextOverflow"
    | "content-policy" -> "ContentFilter"
    | "auth" -> "Authentication"
    | "quota" -> "QuotaExceeded"
    | "payload-too-large" -> "PayloadTooLarge"
    | "invalid-request" -> "InvalidRequest"
    | _ -> "Provider"
  in
  {
    tag;
    message;
    problem = base.problem;
    status;
    code;
    retry_after_ms = base.retry_after_ms;
    route = None;
    body;
    http = base.http;
    cause = base.cause;
  }

(* --- shared neutral input shapes --- *)

type tool = {
  name : string;
  description : string;
  input_schema : Message.json;
  native : Message.json option; (* hosted tool marker *)
}

let tool ?native ~name ~description input_schema =
  { name; description; input_schema; native }

type media = {
  kind : string; (* image | audio | video | document *)
  media_type : string;
  data : string option; (* base64 *)
  uri : string option;
  filename : string option;
}

type content = Text_content of string | Media_content of media

type tool_result =
  | Json_result of Message.json
  | Text_result of string
  | Error_result of string
  | Content_result of content list

type part =
  | Text_part of string
  | Media_part of media
  | Reasoning_part of { text : string; signature : string option }
  | Tool_call_part of {
      id : string;
      name : string;
      input : Message.json;
      signature : string option;
    }
  | Tool_result_part of {
      id : string;
      name : string;
      result : tool_result;
      provider_executed : bool;
      native_item : Message.json option;
    }

type message =
  | System of {
      text : string option;
      add_tools : tool list;
      remove_tools : string list;
    }
  | User of content list
  | Assistant of part list
  | Tool of part list

(* Canonical Content_part -> Interactions content/parts. Assistant
   media replays in place (google-interactions.ts allows media in
   assistant content). *)
let media_of_asset ?filename (asset : Ai_core.Media.asset) =
  let kind = Ai_core.Media.kind_of asset.media_type in
  match asset.source with
  | Ai_core.Media.Url { url; _ } ->
      { kind; media_type = asset.media_type; data = None; uri = Some url; filename }
  | Ai_core.Media.Ref _ ->
      { kind; media_type = asset.media_type; data = None; uri = None; filename }
  | Ai_core.Media.Bytes _ | Ai_core.Media.Base64 _ -> (
      match Ai_core.Media.inline asset with
      | Some (_, base64, _) ->
          {
            kind;
            media_type = asset.media_type;
            data = Some base64;
            uri = None;
            filename;
          }
      | None ->
          { kind; media_type = asset.media_type; data = None; uri = None; filename })

let user_of_canonical parts =
  User
    (List.map
       (function
         | Ai_core.Content_part.Text text -> Text_content text
         | Ai_core.Content_part.Media { asset; filename; _ } ->
             Media_content (media_of_asset ?filename asset))
       parts)

let assistant_of_canonical parts =
  Assistant
    (List.map
       (function
         | Ai_core.Content_part.Text text -> Text_part text
         | Ai_core.Content_part.Media { asset; filename; _ } ->
             Media_part (media_of_asset ?filename asset))
       parts)

let user_text text = User [ Text_content text ]
let assistant_text text = Assistant [ Text_part text ]
let system_text text = System { text = Some text; add_tools = []; remove_tools = [] }
let tools_update ~add ~remove =
  System { text = None; add_tools = add; remove_tools = remove }

type tool_choice = Auto | None_choice | Required | Function of string

(* --- Google Interactions request --- *)

type google_options = {
  previous_interaction_id : string option;
  store : bool option;
  thinking_level : string option; (* minimal|low|medium|high *)
  thinking_summaries : string option; (* auto|none *)
  service_tier : string option; (* standard|flex|priority|deferred *)
  safety_settings : (string * string) list option; (* category, threshold *)
}

let default_google_options =
  {
    previous_interaction_id = None;
    store = None;
    thinking_level = None;
    thinking_summaries = None;
    service_tier = None;
    safety_settings = None;
  }

type google_request = {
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
  frequency_penalty : float option;
  presence_penalty : float option;
  seed : int option;
  stop : string list option;
  system_updates : bool; (* model capability *)
  options : google_options;
}

let default_google_request ~provider ~model messages =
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
    frequency_penalty = None;
    presence_penalty = None;
    seed = None;
    stop = None;
    system_updates = false;
    options = default_google_options;
  }

let office_document_mime_types =
  [
    "application/msword";
    "application/vnd.openxmlformats-officedocument.wordprocessingml.document";
    "application/vnd.openxmlformats-officedocument.wordprocessingml.template";
    "application/vnd.oasis.opendocument.text";
    "application/vnd.ms-powerpoint";
    "application/vnd.openxmlformats-officedocument.presentationml.presentation";
    "application/vnd.oasis.opendocument.presentation";
    "application/vnd.ms-excel";
    "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet";
    "application/vnd.oasis.opendocument.spreadsheet";
  ]

let starts_with prefix s =
  let lp = String.length prefix in
  String.length s >= lp && String.sub s 0 lp = prefix

(* mediaContent: image/audio/video plus pdf/csv/office documents;
   video http(s) URLs and provider refs travel as uri, the rest inline. *)
let google_media_content (asset : media) =
  if
    asset.kind <> "image" && asset.kind <> "audio" && asset.kind <> "video"
    && asset.media_type <> "application/pdf"
    && asset.media_type <> "text/csv"
    && not (List.mem asset.media_type office_document_mime_types)
  then
    Error
      (invalid_request
         (Printf.sprintf "Google Interactions does not support %s document input"
            asset.media_type))
  else
    let type_ =
      if List.mem asset.kind [ "image"; "audio"; "video" ] then asset.kind
      else "document"
    in
    let uri =
      match asset.uri with
      | Some uri
        when asset.kind = "video"
             && (starts_with "http://" (String.lowercase_ascii uri)
                || starts_with "https://" (String.lowercase_ascii uri)) ->
          Some uri
      | Some _ as uri -> uri (* google provider ref id *)
      | None -> None
    in
    match uri with
    | Some uri ->
        Ok
          (obj
             [ ("type", str type_); ("uri", str uri);
               ("mime_type", str asset.media_type) ])
    | None -> (
        match asset.data with
        | Some data ->
            Ok
              (obj
                 [ ("type", str type_); ("data", str data);
                   ("mime_type", str asset.media_type) ])
        | None ->
            Error
              (invalid_request
                 "Google Interactions requires inline media (bytes or \
                  base64); url sources must be materialized first"))

let escape_system_update_text = Provider_gemini.escape_system_update_text

let wrap_system_update text =
  "<system-update>\n" ^ escape_system_update_text text ^ "\n</system-update>"

let text_json text = obj [ ("type", str "text"); ("text", str text) ]

let lower_google_tool (tool : tool) =
  obj
    [
      ("type", str "function");
      ("name", str tool.name);
      ("description", str tool.description);
      ("parameters", tool.input_schema);
    ]

let lower_tool_result = function
  | Json_result (Message.Object _ as value) -> Ok value
  | Json_result value -> Ok (str (json_to_string value))
  | Text_result text -> Ok (str text)
  | Error_result text -> Ok (str text)
  | Content_result contents ->
      let rec go acc = function
        | [] -> Ok (Message.Array (List.rev acc))
        | Text_content text :: rest -> go (text_json text :: acc) rest
        | Media_content asset :: rest -> (
            match google_media_content asset with
            | Ok json -> go (json :: acc) rest
            | Error e -> Error e)
      in
      go [] contents

(* foldTools: add replaces same-name, remove drops by name. *)
let fold_tools current add remove =
  let kept =
    List.filter
      (fun (tool : tool) ->
        (not (List.mem tool.name remove))
        && not (List.exists (fun (next : tool) -> next.name = tool.name) add))
      current
  in
  kept @ add

(* lowerSystemInput: merged updates send their net tool change;
   Google processes removed_tools before added_tools, so a
   redefinition is a removal plus an addition. *)
let lower_system_input updates before =
  let content =
    List.filter_map (fun (text, _, _) -> text) updates
  in
  let tools =
    List.fold_left
      (fun current (_, add, remove) -> fold_tools current add remove)
      before updates
  in
  let added_names =
    List.concat_map (fun (_, add, _) -> List.map (fun (t : tool) -> t.name) add) updates
  in
  let removed =
    List.filter
      (fun (tool : tool) ->
        List.mem tool.name added_names
        || not (List.exists (fun (next : tool) -> next.name = tool.name) tools))
      before
  in
  let additions =
    List.filter (fun (tool : tool) -> List.mem tool.name added_names) tools
  in
  if content = [] && removed = [] && additions = [] then (tools, None)
  else
    let fields = [ ("type", str "system_input") ] in
    let fields =
      if content = [] then fields
      else fields @ [ ("content", Message.Array (List.map text_json content)) ]
    in
    let fields =
      if removed = [] then fields
      else
        fields
        @ [
            ( "removed_tools",
              Message.Array
                (List.map
                   (fun (tool : tool) ->
                     obj [ ("type", str "function"); ("name", str tool.name) ])
                   removed) );
          ]
    in
    let fields =
      if additions = [] then fields
      else
        fields
        @ [ ("added_tools", Message.Array (List.map lower_google_tool additions)) ]
    in
    (tools, Some (obj fields))

(* placeSystemInput: directly before the trailing user inputs, after a
   placeholder model_output when the previous step is a function_result,
   plus a "Continue." user_input at the end of input. *)
let place_system_input steps update =
  let arr = Array.of_list steps in
  let n = Array.length arr in
  let type_of step = Option.value (string_field "type" step) ~default:"" in
  let at = ref n in
  let i = ref (n - 1) in
  while !i >= 0 && type_of arr.(!i) = "user_input" do
    at := !i;
    decr i
  done;
  let before = List.init !at (fun j -> arr.(j)) in
  let after = List.init (n - !at) (fun j -> arr.(!at + j)) in
  let placeholder =
    if !at > 0 && type_of arr.(!at - 1) = "function_result" then
      [ obj [ ("type", str "model_output");
              ("content", Message.Array [ text_json "…" ]) ] ]
    else []
  in
  let continue_ =
    if !at = n then
      [ obj [ ("type", str "user_input");
              ("content", Message.Array [ text_json "Continue." ]) ] ]
    else []
  in
  before @ placeholder @ [ update ] @ continue_ @ after

let lower_google_messages request =
  let steps = ref [] in
  let held = ref [] in
  let tools = ref request.tools in
  let release () =
    if !held = [] then Ok ()
    else
      let updates = List.rev !held in
      held := [];
      let next_tools, step = lower_system_input updates !tools in
      tools := next_tools;
      (match step with
       | Some step -> steps := place_system_input !steps step
       | None -> ());
      Ok ()
  in
  let push step = steps := !steps @ [ step ] in
  let rec process = function
    | [] -> release ()
    | System { text; add_tools; remove_tools } :: rest ->
        if request.system_updates then begin
          held := (text, add_tools, remove_tools) :: !held;
          process rest
        end
        else begin
          (* Without the capability tool updates fold into the frozen
             top-level tools and text wraps as user text. *)
          tools := fold_tools !tools add_tools remove_tools;
          (match text with
           | Some text ->
               push
                 (obj
                    [
                      ("type", str "user_input");
                      ("content", Message.Array [ text_json (wrap_system_update text) ]);
                    ])
           | None -> ());
          process rest
        end
    | (User contents) :: rest -> (
        (* Consecutive ordinary content remains one native message. *)
        let rec lower acc = function
          | [] -> Ok (List.rev acc)
          | Text_content text :: tail -> lower (text_json text :: acc) tail
          | Media_content asset :: tail -> (
              match google_media_content asset with
              | Ok json -> lower (json :: acc) tail
              | Error e -> Error e)
        in
        match lower [] contents with
        | Error e -> Error e
        | Ok lowered ->
            push
              (obj
                 [ ("type", str "user_input"); ("content", Message.Array lowered) ]);
            process rest)
    | (Assistant parts) :: rest -> (
        match (if parts = [] then Ok () else release ()) with
        | Error e -> Error e
        | Ok () ->
            let start = List.length !steps in
            let append content =
              let arr = Array.of_list !steps in
              let n = Array.length arr in
              if n > start && string_field "type" arr.(n - 1) = Some "model_output"
              then
                let previous =
                  match field "content" arr.(n - 1) with
                  | Some (Message.Array items) -> items
                  | _ -> []
                in
                steps :=
                  List.init (n - 1) (fun j -> arr.(j))
                  @ [
                      obj
                        [
                          ("type", str "model_output");
                          ("content", Message.Array (previous @ [ content ]));
                        ];
                    ]
              else
                push
                  (obj
                     [
                       ("type", str "model_output");
                       ("content", Message.Array [ content ]);
                     ])
            in
            let has_signed = ref false in
            let rec go = function
              | [] -> process rest
              | Text_part text :: tail ->
                  append (text_json text);
                  go tail
              | Media_part asset :: tail -> (
                  match google_media_content asset with
                  | Ok json ->
                      append json;
                      go tail
                  | Error e -> Error e)
              | Reasoning_part { text; signature } :: tail ->
                  let fields = [ ("type", str "thought") ] in
                  let fields =
                    opt_field "signature" (Option.map str signature) fields
                  in
                  let fields =
                    if text = "" then fields
                    else
                      fields
                      @ [ ("summary", Message.Array [ text_json text ]) ]
                  in
                  push (obj fields);
                  if signature <> None then has_signed := true;
                  go tail
              | Tool_call_part { id; name; input; signature } :: tail ->
                  let signature =
                    match signature with
                    | Some _ as signature -> signature
                    | None ->
                        if !has_signed then None
                        else Some skip_thought_signature_validator
                  in
                  let fields =
                    [
                      ("type", str "function_call");
                      ("id", str id);
                      ("name", str name);
                      ("arguments", input);
                    ]
                  in
                  let fields =
                    opt_field "signature" (Option.map str signature) fields
                  in
                  push (obj fields);
                  if signature <> None && signature <> Some skip_thought_signature_validator
                  then has_signed := true;
                  go tail
              | Tool_result_part _ :: _ ->
                  Error
                    (invalid_request
                       "google-interactions assistant content does not \
                        support tool-result")
            in
            go parts)
    | (Tool parts) :: rest ->
        let rec go = function
          | [] -> process rest
          | Tool_result_part { id; name; result; _ } :: tail -> (
              match lower_tool_result result with
              | Error e -> Error e
              | Ok lowered ->
                  let fields =
                    [
                      ("type", str "function_result");
                      ("call_id", str id);
                      ("name", str name);
                      ("result", lowered);
                    ]
                  in
                  let fields =
                    match result with
                    | Error_result _ -> fields @ [ ("is_error", Message.Bool true) ]
                    | _ -> fields
                  in
                  push (obj fields);
                  go tail)
          | _ :: _ ->
              Error
                (invalid_request
                   "google-interactions tool content only supports tool-result")
        in
        go parts
  in
  match process request.messages with
  | Error e -> Error e
  | Ok () -> Ok (!steps, !tools)

let strip_harm_category category =
  let prefix = "HARM_CATEGORY_" in
  if starts_with prefix category then
    String.lowercase_ascii
      (String.sub category (String.length prefix)
         (String.length category - String.length prefix))
  else String.lowercase_ascii category

let google_body request =
  let added_hosted =
    List.exists
      (function
        | System { add_tools; _ } ->
            List.exists (fun (tool : tool) -> tool.native <> None) add_tools
        | _ -> false)
      request.messages
  in
  if
    added_hosted
    || List.exists (fun (tool : tool) -> tool.native <> None) request.tools
  then
    Error (invalid_request "Google Interactions hosted tools are not supported")
  else if
    request.top_k <> None || request.frequency_penalty <> None
    || request.presence_penalty <> None
  then
    Error
      (invalid_request
         "Google Interactions does not support topK, frequencyPenalty, or \
          presencePenalty")
  else
    match lower_google_messages request with
    | Error e -> Error e
    | Ok (input, _folded_tools) ->
        (* Top-level tools stay frozen as declared; updates ride in
           system_input steps (or fold before this when unsupported,
           handled by the caller-visible [google_effective_tools]). *)
        let definitions =
          if request.system_updates then request.tools
          else
            List.fold_left
              (fun current -> function
                | System { add_tools; remove_tools; _ } ->
                    fold_tools current add_tools remove_tools
                | _ -> current)
              request.tools request.messages
        in
        if List.exists (fun (tool : tool) -> tool.native <> None) definitions
        then
          Error
            (invalid_request "Google Interactions hosted tools are not supported")
        else
          let choice =
            match request.tool_choice with
            | None -> None
            | Some Auto -> Some (str "auto")
            | Some None_choice -> Some (str "none")
            | Some Required -> Some (str "any")
            | Some (Function name) ->
                Some
                  (obj
                     [
                       ( "allowed_tools",
                         obj
                           [
                             ("mode", str "any");
                             ("tools", Message.Array [ str name ]);
                           ] );
                     ])
          in
          let generation =
            []
            |> opt_field "max_output_tokens"
                 (Option.map (fun v -> Message.Int v) request.max_tokens)
            |> opt_field "temperature"
                 (Option.map (fun v -> Message.Float v) request.temperature)
            |> opt_field "top_p"
                 (Option.map (fun v -> Message.Float v) request.top_p)
            |> opt_field "seed"
                 (Option.map (fun v -> Message.Int v) request.seed)
            |> opt_field "stop_sequences"
                 (Option.map
                    (fun stops -> Message.Array (List.map str stops))
                    request.stop)
            |> opt_field "thinking_level"
                 (Option.map str request.options.thinking_level)
            |> opt_field "thinking_summaries"
                 (Option.map str request.options.thinking_summaries)
            |> opt_field "tool_choice" choice
          in
          let fields =
            [ ("model", str request.model);
              ("input", Message.Array input);
              ("stream", Message.Bool true);
              ( "store",
                Message.Bool (Option.value request.options.store ~default:false) ) ]
          in
          let fields =
            opt_field "previous_interaction_id"
              (Option.map str request.options.previous_interaction_id)
              fields
          in
          let fields =
            if request.system = [] then fields
            else
              fields
              @ [
                  ( "system_instruction",
                    str (String.concat "\n" request.system) );
                ]
          in
          let fields =
            opt_field "service_tier"
              (Option.map str request.options.service_tier)
              fields
          in
          let fields =
            opt_field "safety_settings"
              (Option.map
                 (fun settings ->
                   Message.Array
                     (List.map
                        (fun (category, threshold) ->
                          obj
                            [
                              ("type", str (strip_harm_category category));
                              ( "threshold",
                                str (String.lowercase_ascii threshold) );
                            ])
                        settings))
                 request.options.safety_settings)
              fields
          in
          let fields =
            if definitions = [] then fields
            else
              fields
              @ [
                  ( "tools",
                    Message.Array (List.map lower_google_tool definitions) );
                ]
          in
          Ok (obj (fields @ [ ("generation_config", obj generation) ]))

(* --- Google stream parser --- *)

type google_parser = {
  route : string;
  metadata_key : string;
  include_raw : bool;
  mutable hop : int;
  mutable has_tool_calls : bool;
  mutable usage : Message.json option;
  mutable continued_usage : Message.json option list;
  steps : (int, Message.json) Hashtbl.t;
  tools : (int, string * string * Buffer.t * Turn.native) Hashtbl.t;
  mutable finished : bool;
}

let create_google_parser ?(metadata_key = "google")
    ?(route = "google/interactions") ?(include_raw = false) () =
  {
    route;
    metadata_key;
    include_raw;
    hop = 0;
    has_tool_calls = false;
    usage = None;
    continued_usage = [];
    steps = Hashtbl.create 4;
    tools = Hashtbl.create 4;
    finished = false;
  }

let block_id parser index =
  if parser.hop = 0 then string_of_int index
  else Printf.sprintf "%d:%d" parser.hop index

let signature_native parser step =
  Some
    [
      ( parser.metadata_key,
        obj
          [
            ( "interactionSignature",
              match string_field "signature" step with
              | Some signature -> str signature
              | None -> Message.Null );
          ] );
    ]

let sum_tokens = Provider_openai.sum_tokens

(* mapUsage: first hop input retained, output/reasoning summed,
   re-billed totals kept in native metadata. *)
let map_google_usage parser usage =
  let continued = parser.continued_usage in
  if usage = None && List.for_all (fun hop -> hop = None) continued then None
  else
    let hops = continued @ [ usage ] in
    let first = match continued with [] -> usage | first :: _ -> first in
    let get name = function
      | None -> None
      | Some json -> float_field name json
    in
    let sum name = sum_tokens (List.map (get name) hops) in
    let input = get "total_input_tokens" first in
    let cached = get "total_cached_tokens" first in
    let reasoning = sum "total_thought_tokens" in
    let text = sum "total_output_tokens" in
    let output =
      if continued <> [] then sum_tokens [ text; reasoning ]
      else
        match text with
        | None -> None
        | Some text -> Some (text +. Option.value reasoning ~default:0.)
    in
    let non_cached =
      match (input, cached) with
      | Some input, Some cached -> Some (max 0. (input -. cached))
      | Some input, None -> Some input
      | None, _ -> None
    in
    let total =
      if continued <> [] then sum_tokens [ input; output ]
      else get "total_tokens" usage
    in
    let native_usage =
      if continued = [] then Option.value usage ~default:(obj [])
      else
        obj
          (List.filter_map
             (fun (name, value) ->
               Option.map (fun v -> (name, Message.Float v)) value)
             [
               ("total_input_tokens", sum "total_input_tokens");
               ("total_cached_tokens", sum "total_cached_tokens");
               ("total_output_tokens", text);
               ("total_thought_tokens", reasoning);
               ("total_tokens", sum "total_tokens");
             ]
          @ [ ("requests", Message.Int (List.length hops)) ])
    in
    Some
      ( {
          Turn.empty_usage with
          contextTokens =
            (match get "raw_prompt_token" first with
             | Some _ as raw -> raw
             | None -> input);
          inputTokens = input;
          outputTokens = output;
          nonCachedInputTokens = non_cached;
          cacheReadInputTokens = cached;
          reasoningTokens = reasoning;
          totalTokens = total;
        },
        Some [ (parser.metadata_key, native_usage) ] )

let recoverable_codes =
  [ "MALFORMED_FUNCTION_CALL"; "MALFORMED_TOOL_CALL"; "UNEXPECTED_TOOL_CALL";
    "MALFORMED_RESPONSE" ]

let invalid_output_codes =
  [ "MISSING_THOUGHT_SIGNATURE"; "TOO_MANY_TOOL_CALLS"; "NO_IMAGE" ]

let normalize_code code =
  Option.map
    (fun code ->
      String.uppercase_ascii (String.trim code)
      |> String.map (fun c -> if c = '-' then '_' else c))
    code

let failure_reason ~route ~code ~message ~body =
  let normalized = normalize_code code in
  match normalized with
  | Some code when List.mem code recoverable_codes ->
      make_error ~tag:"Provider" ~message ~problem:"incomplete-stream" ~code
        ~body ()
  | Some code when List.mem code invalid_output_codes ->
      make_error ~tag:"InvalidOutput" ~message ~problem:"invalid-output"
        ~code ~route ~body ()
  | Some code
    when code = "CONTENT_BLOCKED"
         || Provider_gemini.content_filtered (Some code) ->
      make_error ~tag:"ContentFilter" ~message ~problem:"content-policy"
        ~code ~body ()
  | _ -> classify_failure ~message ?code ~body ()

let finish_tool parser index =
  match Hashtbl.find_opt parser.tools index with
  | None -> Ok []
  | Some (id, name, buffer, native) ->
      Hashtbl.remove parser.tools index;
      let raw = Buffer.contents buffer in
      let parsed =
        if String.trim raw = "" then Some (obj [])
        else Stream.Json.parse_opt raw
      in
      (match parsed with
       | Some input ->
           Ok
             [
               Turn.Tool_call
                 {
                   id;
                   name;
                   namespace = None;
                   input;
                   providerExecuted = None;
                   native;
                 };
               Turn.Tool_input_end { id; name; namespace = None; native };
             ]
       | None ->
           Ok
             [
               Turn.Tool_input_error { id; name; namespace = None; raw };
               Turn.Tool_input_end { id; name; namespace = None; native };
             ])

let finish_all_tools parser =
  let indexes =
    Hashtbl.fold (fun index _ acc -> index :: acc) parser.tools []
    |> List.sort compare
  in
  List.concat_map
    (fun index ->
      match finish_tool parser index with Ok events -> events | Error _ -> [])
    indexes

(* NextRequest hop boundary: close open blocks/tools, retain usage. *)
let google_next_request parser =
  let events = ref (finish_all_tools parser) in
  let indexes =
    Hashtbl.fold (fun index _ acc -> index :: acc) parser.steps []
    |> List.sort compare
  in
  List.iter
    (fun index ->
      let step = Hashtbl.find parser.steps index in
      match string_field "type" step with
      | Some "thought" ->
          events :=
            !events
            @ [
                Turn.Reasoning_end
                  {
                    id = block_id parser index;
                    text = None;
                    native = signature_native parser step;
                  };
              ]
      | Some "model_output" ->
          events :=
            !events
            @ [
                Turn.Text_end
                  { id = block_id parser index; text = None; native = None };
              ]
      | _ -> ())
    indexes;
  parser.hop <- parser.hop + 1;
  Hashtbl.clear parser.steps;
  parser.continued_usage <- parser.continued_usage @ [ parser.usage ];
  parser.usage <- None;
  !events

let google_step_inner parser payload =
  match Stream.Json.parse_opt payload with
  | None ->
      Error
        (event_error google_adapter
           (Printf.sprintf "Invalid %s stream event" parser.route)
           payload)
  | Some json -> (
      match string_field "event_type" json with
      | Some "step.start" -> (
          let index = Option.value (int_field "index" json) ~default:0 in
          let step = Option.value (field "step" json) ~default:(obj []) in
          let id = block_id parser index in
          match string_field "type" step with
          | Some "thought" ->
              Hashtbl.replace parser.steps index step;
              let events =
                [
                  Turn.Reasoning_start
                    { id; native = signature_native parser step };
                ]
              in
              let summary =
                match field "summary" step with
                | Some (Message.Array parts) -> parts
                | _ -> []
              in
              Ok
                (events
                @ List.filter_map
                    (fun part ->
                      Option.map
                        (fun text ->
                          Turn.Reasoning_delta { id; text; native = None })
                        (string_field "text" part))
                    summary)
          | Some "model_output" -> (
              let content =
                match field "content" step with
                | Some (Message.Array parts) -> parts
                | _ -> []
              in
              let unsupported =
                List.find_opt
                  (fun part -> string_field "type" part <> Some "text")
                  content
              in
              match unsupported with
              | Some part ->
                  Error
                    (event_error google_adapter
                       (Printf.sprintf "Unsupported Interactions output: %s"
                          (Option.value (string_field "type" part) ~default:""))
                       (json_to_string step))
              | None ->
                  Hashtbl.replace parser.steps index step;
                  Ok
                    (Turn.Text_start { id; native = None }
                    :: List.filter_map
                         (fun part ->
                           match string_field "text" part with
                           | Some text when text <> "" ->
                               Some (Turn.Text_delta { id; text; native = None })
                           | _ -> None)
                         content))
          | Some "function_call" -> (
              match (string_field "id" step, string_field "name" step) with
              | Some call_id, Some name ->
                  Hashtbl.replace parser.steps index step;
                  parser.has_tool_calls <- true;
                  let buffer = Buffer.create 64 in
                  (match field "arguments" step with
                   | Some (Message.Object (_ :: _) as arguments) ->
                       Buffer.add_string buffer (json_to_string arguments)
                   | _ -> ());
                  let native = signature_native parser step in
                  Hashtbl.replace parser.tools index (call_id, name, buffer, native);
                  Ok
                    [
                      Turn.Tool_input_start
                        {
                          id = call_id;
                          name;
                          namespace = None;
                          providerExecuted = None;
                          native;
                        };
                    ]
              | _ ->
                  Error
                    (event_error google_adapter
                       "Interactions function call lacks id or name"
                       (json_to_string step)))
          | Some other ->
              Error
                (event_error google_adapter
                   (Printf.sprintf "Unsupported Interactions step: %s" other)
                   (json_to_string step))
          | None ->
              Error
                (event_error google_adapter "Unsupported Interactions step: "
                   (json_to_string step)))
      | Some "step.delta" -> (
          let index = Option.value (int_field "index" json) ~default:0 in
          let delta = Option.value (field "delta" json) ~default:(obj []) in
          match Hashtbl.find_opt parser.steps index with
          | None ->
              Error
                (event_error google_adapter "Interactions delta without step.start"
                   (json_to_string delta))
          | Some step -> (
              let step_type = string_field "type" step in
              match (string_field "type" delta, step_type) with
              | Some "text", Some "model_output" ->
                  Ok
                    [
                      Turn.Text_delta
                        {
                          id = block_id parser index;
                          text =
                            Option.value (string_field "text" delta) ~default:"";
                          native = None;
                        };
                    ]
              | Some "text_annotation_delta", Some "model_output" -> Ok []
              | Some "thought_summary", Some "thought" ->
                  let text =
                    match field "content" delta with
                    | Some content ->
                        Option.value (string_field "text" content) ~default:""
                    | None -> ""
                  in
                  Ok
                    [
                      Turn.Reasoning_delta
                        { id = block_id parser index; text; native = None };
                    ]
              | Some "thought_signature", _ ->
                  let signature = string_field "signature" delta in
                  let next =
                    match step with
                    | Message.Object fields ->
                        obj
                          (List.filter (fun (k, _) -> k <> "signature") fields
                          @ opt_field "signature" (Option.map str signature) [])
                    | other -> other
                  in
                  Hashtbl.replace parser.steps index next;
                  (match Hashtbl.find_opt parser.tools index with
                   | Some (id, name, buffer, _) ->
                       Hashtbl.replace parser.tools index
                         (id, name, buffer, signature_native parser next)
                   | None -> ());
                  Ok []
              | Some "arguments_delta", Some "function_call" -> (
                  match Hashtbl.find_opt parser.tools index with
                  | None ->
                      Error
                        (event_error google_adapter
                           "Interactions arguments without function call"
                           (json_to_string delta))
                  | Some (id, name, buffer, _) ->
                      let text =
                        Option.value (string_field "arguments" delta) ~default:""
                      in
                      Buffer.add_string buffer text;
                      Ok
                        [
                          Turn.Tool_input_delta
                            { id; name; namespace = None; text };
                        ])
              | Some other, _ ->
                  Error
                    (event_error google_adapter
                       (Printf.sprintf "Unsupported Interactions delta: %s" other)
                       (json_to_string delta))
              | None, _ ->
                  Error
                    (event_error google_adapter "Unsupported Interactions delta: "
                       (json_to_string delta))))
      | Some "step.stop" -> (
          let index = Option.value (int_field "index" json) ~default:0 in
          match Hashtbl.find_opt parser.steps index with
          | None ->
              Error
                (event_error google_adapter "Interactions step.stop without step.start"
                   payload)
          | Some step -> (
              match string_field "type" step with
              | Some "thought" ->
                  Ok
                    [
                      Turn.Reasoning_end
                        {
                          id = block_id parser index;
                          text = None;
                          native = signature_native parser step;
                        };
                    ]
              | Some "model_output" ->
                  Ok
                    [
                      Turn.Text_end
                        { id = block_id parser index; text = None; native = None };
                    ]
              | _ -> finish_tool parser index))
      | Some "interaction.status_update" ->
          (match field "usage" json with
           | Some usage -> parser.usage <- Some usage
           | None -> ());
          Ok []
      | Some "interaction.created" -> Ok []
      | Some "error" -> (
          let detail = field "error" json in
          let code, message =
            match detail with
            | Some (Message.String text) -> (None, text)
            | Some detail ->
                let code =
                  match string_field "code" detail with
                  | Some _ as code -> code
                  | None -> string_field "error_type" detail
                in
                let message =
                  match string_field "message" detail with
                  | Some message when String.trim message <> "" -> message
                  | _ -> "Google Interactions stream error"
                in
                (code, message)
            | None -> (None, "Google Interactions stream error")
          in
          Error
            (failure_reason ~route:parser.route ~code ~message ~body:payload))
      | Some "interaction.completed" -> (
          let interaction =
            Option.value (field "interaction" json) ~default:(obj [])
          in
          let status =
            Option.value (string_field "status" interaction) ~default:""
          in
          if status = continuation_status then begin
            (match field "usage" interaction with
             | Some usage -> parser.usage <- Some usage
             | None -> ());
            Ok []
          end
          else if status = "failed" || status = "cancelled" then
            let errors =
              match field "errors" interaction with
              | Some (Message.Array errors) -> errors
              | _ -> []
            in
            let messages =
              List.filter_map
                (fun e ->
                  match string_field "message" e with
                  | Some message when String.trim message <> "" -> Some message
                  | _ -> None)
                errors
            in
            let coded =
              List.find_opt (fun e -> string_field "code" e <> None) errors
            in
            let code =
              Option.bind coded (fun e -> string_field "code" e)
            in
            let message =
              if messages = [] then "Google Interactions " ^ status
              else String.concat "\n" messages
            in
            Error
              (failure_reason ~route:parser.route ~code ~message ~body:payload)
          else if
            not (List.mem status [ "completed"; "requires_action"; "incomplete" ])
          then
            Error
              (event_error google_adapter
                 (Printf.sprintf "Unexpected terminal Interactions status: %s" status)
                 payload)
          else
            let events = finish_all_tools parser in
            let reason =
              if
                status = "requires_action"
                || (status = "completed" && parser.has_tool_calls)
              then Turn.Tool_calls
              else if status = "incomplete" then Turn.Length
              else Turn.Stop
            in
            let usage_json =
              match field "usage" interaction with
              | Some _ as usage -> usage
              | None -> parser.usage
            in
            let usage, _native_usage = match map_google_usage parser usage_json with
              | Some (usage, native) -> (Some usage, native)
              | None -> (None, None)
            in
            parser.finished <- true;
            Ok
              (events
              @ [
                  Turn.Finish
                    {
                      finish = { Turn.reason; detail = None; raw = Some status };
                      usage;
                      native =
                        Some
                          [
                            ( parser.metadata_key,
                              obj
                                [
                                  ( "interactionId",
                                    match string_field "id" interaction with
                                    | Some id -> str id
                                    | None -> Message.Null );
                                ] );
                          ];
                    };
                ]))
      | Some _unknown -> Ok [] (* unknown event types are ignored *)
      | None ->
          Error
            (event_error google_adapter
               (Printf.sprintf "Invalid %s stream event" parser.route)
               payload))

(* Whole SSE body; premature EOF before a terminal completed event is
   an incomplete stream (route check in the original). *)
let google_step parser payload =
  Turn.with_raw parser.include_raw payload
    (google_step_inner parser payload)

let google_parse_sse ?metadata_key ?route ?include_raw body =
  try (
  let parser = create_google_parser ?metadata_key ?route ?include_raw () in
  let payloads = Stream.parse_all body in
  let rec go acc = function
    | [] ->
        if parser.finished then Ok (List.rev acc)
        else
          Error
            (make_error ~tag:"Provider"
               ~message:"The provider response ended unexpectedly."
               ~problem:"incomplete-stream" ())
    | payload :: rest -> (
        match google_step parser payload with
        | Ok events -> go (List.rev_append events acc) rest
        | Error e -> Error e)
  in
  go [] payloads
  ) with Stream.Framing_error message -> Error (make_error ~tag:"InvalidOutput" ~message ~problem:"invalid-output" ())

(* --- Google continuation transport (decision state machine) --- *)

type hop_result =
  | Frames of string list
  | Disconnect of string list * string (* frames, network error message *)
  | Http_error of int * string (* status, body *)

type continuation_outcome = {
  events : Turn.event list;
  bodies : Message.json list;
}

(* Mirrors transport.execute: checkpoint token tracking, content since
   token, pending tools, reconnect budget without progress, stored
   owner continuation, HTTP errors never resume. [send] is injected so
   tests script hops without network. *)
let google_run_continuation ?metadata_key ?route ~send request =
  match google_body request with
  | Error e -> Error e
  | Ok initial_body ->
      let parser = create_google_parser ?metadata_key ?route () in
      let bodies = ref [] in
      let events = ref [] in
      let emit new_events = events := !events @ new_events in
      let rec run body resume_token reconnects last_error =
        bodies := !bodies @ [ body ];
        let frames, dropped =
          match send body with
          | Frames frames -> (frames, None)
          | Disconnect (frames, message) -> (frames, Some message)
          | Http_error (status, response_body) ->
              let message =
                match Stream.Json.parse_opt response_body with
                | Some json -> (
                    match field "error" json with
                    | Some detail ->
                        Option.value (string_field "message" detail)
                          ~default:"Google Interactions request failed"
                    | None -> "Google Interactions request failed")
                | None -> "Google Interactions request failed"
              in
              raise
                (Failure
                   (string_of_int status ^ "\n" ^ message ^ "\n" ^ response_body))
        in
        let token = ref resume_token in
        let owner = ref None in
        let status = ref None in
        let content_since_token = ref false in
        let terminal = ref false in
        let pending_tools = ref [] in
        let step_error = ref None in
        List.iter
          (fun frame ->
            if !step_error = None && not !terminal then
              match Stream.Json.parse_opt frame with
              | None ->
                  step_error :=
                    Some
                      (event_error google_adapter
                         (Printf.sprintf "Invalid %s stream event" parser.route)
                         frame)
              | Some json -> (
                  (match string_field "event_type" json with
                   | Some "interaction.created" ->
                       owner :=
                         (match field "interaction" json with
                          | Some interaction -> string_field "id" interaction
                          | None -> None)
                   | Some "interaction.status_update" ->
                       status := string_field "status" json;
                       (match string_field "interaction_id" json with
                        | Some _ as id -> owner := id
                        | None -> ());
                       (match string_field "continuation_token" json with
                        | Some next when Some next <> !token ->
                            token := Some next;
                            content_since_token := false
                        | _ -> ())
                   | Some "interaction.completed" ->
                       terminal := true;
                       let interaction =
                         Option.value (field "interaction" json) ~default:(obj [])
                       in
                       status := string_field "status" interaction;
                       (match string_field "id" interaction with
                        | Some _ as id -> owner := id
                        | None -> ());
                       (match string_field "continuation_token" interaction with
                        | Some next ->
                            token := Some next;
                            content_since_token := false
                        | None -> ())
                   | Some "step.start" ->
                       let index =
                         Option.value (int_field "index" json) ~default:0
                       in
                       let step =
                         Option.value (field "step" json) ~default:(obj [])
                       in
                       if string_field "type" step = Some "function_call" then
                         pending_tools := index :: !pending_tools;
                       if
                         List.mem index !pending_tools
                         || (match field "content" step with
                             | Some (Message.Array (_ :: _)) -> true
                             | _ -> false)
                         || (match field "summary" step with
                             | Some (Message.Array (_ :: _)) -> true
                             | _ -> false)
                         || string_field "signature" step <> None
                       then content_since_token := true
                   | Some "step.delta" -> content_since_token := true
                   | Some "step.stop" ->
                       let index =
                         Option.value (int_field "index" json) ~default:0
                       in
                       if List.mem index !pending_tools then begin
                         pending_tools :=
                           List.filter (fun i -> i <> index) !pending_tools;
                         content_since_token := true
                       end
                   | _ -> ());
                  match google_step parser frame with
                  | Ok new_events -> emit new_events
                  | Error e -> step_error := Some e))
          frames;
        match !step_error with
        | Some e -> Error e
        | None ->
            let needs_continuation = !status = Some continuation_status in
            let resumable =
              needs_continuation
              || (not !terminal
                 && (!status = None || !status = Some "in_progress"))
            in
            let new_token = !token <> resume_token in
            if
              !token <> None && resumable && not !content_since_token
              && (!terminal || !pending_tools = [])
              && ((not needs_continuation) || new_token)
            then
              let reconnects =
                if new_token then 0 else reconnects + 1
              in
              let last_error =
                match dropped with
                | Some _ as dropped -> dropped
                | None -> if new_token then None else last_error
              in
              if reconnects > max_stream_reconnects_without_progress then
                match last_error with
                | None ->
                    Error
                      (make_error ~tag:"Provider"
                         ~message:"The provider response ended unexpectedly."
                         ~problem:"incomplete-stream" ())
                | Some message ->
                    Error
                      (make_error ~tag:"Provider" ~message
                         ~problem:"incomplete-stream" ())
              else begin
                emit (google_next_request parser);
                let token_value = Option.get !token in
                let stored =
                  field "store" initial_body = Some (Message.Bool true)
                in
                let next_body =
                  match initial_body with
                  | Message.Object fields ->
                      let fields =
                        List.filter
                          (fun (k, _) ->
                            k <> "continuation_token"
                            && not (stored && !owner <> None
                                    && (k = "input"
                                       || k = "previous_interaction_id")))
                          fields
                      in
                      let fields =
                        fields @ [ ("continuation_token", str token_value) ]
                      in
                      let fields =
                        if stored then
                          match !owner with
                          | Some owner ->
                              fields @ [ ("previous_interaction_id", str owner) ]
                          | None -> fields
                        else fields
                      in
                      obj fields
                  | other -> other
                in
                run next_body !token reconnects last_error
              end
            else if dropped <> None then
              Error
                (make_error ~tag:"Provider"
                   ~message:(Option.get dropped) ~problem:"network" ())
            else if !terminal && needs_continuation && !token = None then
              Error
                (event_error parser.route
                   "Google Interactions continued without a token" "")
            else if parser.finished then
              Ok { events = !events; bodies = !bodies }
            else
              Error
                (make_error ~tag:"Provider"
                   ~message:"The provider response ended unexpectedly."
                   ~problem:"incomplete-stream" ())
      in
      (try run initial_body None 0 None
       with Failure encoded -> (
         match String.split_on_char '\n' encoded with
         | status :: message :: rest ->
             Error
               (classify_failure ~message
                  ~status:(int_of_string status)
                  ~body:(String.concat "\n" rest) ())
         | _ ->
             Error
               (make_error ~tag:"Provider" ~message:encoded
                  ~problem:"unknown" ())))

(* --- xAI Responses --- *)

type xai_request = {
  base : Provider_responses.request;
  top_k : int option;
  min_p : float option;
  context_management : bool; (* native.contextManagement present *)
  hosted_replay : Message.json list; (* pre-lowered input items *)
}

let default_xai_request ~model messages =
  {
    base =
      {
        (Provider_responses.default_request ~provider:"xai" ~model messages)
        with
        options =
          {
            Provider_responses.default_options with
            store = Some false;
            include_ = Some [ "reasoning.encrypted_content" ];
          };
      };
    top_k = None;
    min_p = None;
    context_management = false;
    hosted_replay = [];
  }

(* restoreHostedToolItem + shared hosted vocabulary: x_search_call and
   image_generation_call restore verbatim; web_search_call is shared;
   anything else (e.g. OpenAI computer_call) falls back to a user
   message carrying the JSON text. *)
let xai_restore_hosted_item item =
  match string_field "type" item with
  | Some ("x_search_call" | "image_generation_call" | "web_search_call")
    when string_field "id" item <> None ->
      Some item
  | _ -> None

let xai_lower_hosted_replay items =
  List.map
    (fun item ->
      match xai_restore_hosted_item item with
      | Some item -> item
      | None ->
          obj
            [
              ("type", str "message");
              ("role", str "user");
              ( "content",
                Message.Array
                  [
                    obj
                      [
                        ("type", str "input_text");
                        ("text", str (json_to_string item));
                      ];
                  ] );
            ])
    items

(* lowerMedia: video becomes input_file by URL or data URL. *)
let xai_lower_media (asset : media) =
  if asset.kind <> "video" then None
  else
    let filename = Option.value asset.filename ~default:"file" in
    match asset.uri with
    | Some url ->
        Some
          (obj
             [
               ("type", str "input_file");
               ("filename", str filename);
               ("file_url", str url);
             ])
    | None ->
        Option.map
          (fun data ->
            obj
              [
                ("type", str "input_file");
                ("filename", str filename);
                ( "file_data",
                  str ("data:" ^ asset.media_type ^ ";base64," ^ data) );
              ])
          asset.data

let xai_body request =
  if request.context_management then
    Error
      (make_error ~tag:"UnsupportedOperation"
         ~message:
           "xAI requires explicit compaction through ai.compact; automatic \
            context management is not supported"
         ~problem:"unsupported-operation" ())
  else
    (* Penalties are unsupported and dropped; top_k/min_p are xAI's. *)
    let base =
      {
        request.base with
        Provider_responses.presence_penalty = None;
        frequency_penalty = None;
        context_management = [];
      }
    in
    match Provider_responses.body base with
    | Message.Object fields ->
        let fields =
          List.filter
            (fun (k, _) -> k <> "presence_penalty" && k <> "frequency_penalty")
            fields
        in
        let fields =
          match request.hosted_replay with
          | [] -> fields
          | replay ->
              List.map
                (fun (k, v) ->
                  if k = "input" then
                    match v with
                    | Message.Array items ->
                        (k, Message.Array (xai_lower_hosted_replay replay @ items))
                    | _ -> (k, v)
                  else (k, v))
                fields
        in
        let fields =
          opt_field "top_k"
            (Option.map (fun v -> Message.Int v) request.top_k)
            fields
        in
        let fields =
          opt_field "min_p"
            (Option.map (fun v -> Message.Float v) request.min_p)
            fields
        in
        Ok (obj fields)
    | other -> Ok other

(* Hosted tool stream items: x_search_call / image_generation_call
   surface as provider-executed tool call + result. *)
let xai_hosted_tool item =
  match string_field "type" item with
  | Some "x_search_call" ->
      Some
        ( "x_search",
          Option.value (field "action" item) ~default:(obj []) )
  | Some "image_generation_call" -> Some ("image_generation", obj [])
  | _ -> None

type xai_parser = {
  inner : Provider_responses.parser;
  include_raw : bool;
  output_items : (int, string) Hashtbl.t;
}

let create_xai_parser ?(include_raw = false) () =
  {
    inner = Provider_responses.create_parser ~metadata_key:xai_metadata_key ();
    include_raw;
    output_items = Hashtbl.create 4;
  }

let xai_step_inner parser payload =
  match Stream.Json.parse_opt payload with
  | Some json
    when string_field "type" json = None && field "error" json <> None ->
      (* Untyped WebSocket error envelope. *)
      let detail = Option.value (field "error" json) ~default:(obj []) in
      let message =
        Option.value (string_field "message" detail)
          ~default:"xAI Responses stream error"
      in
      Error
        (make_error ~tag:"Provider" ~message ~problem:"unknown"
           ?code:(string_field "type" detail) ~body:payload ())
  | Some json
    when string_field "type" json = Some "response.output_item.done" -> (
      let item = Option.value (field "item" json) ~default:(obj []) in
      match (xai_hosted_tool item, string_field "id" item) with
      | Some (name, input), Some id ->
          let native =
            Some [ (xai_metadata_key, obj [ ("itemId", str id) ]) ]
          in
          Ok
            [
              Turn.Tool_call
                {
                  id;
                  name;
                  namespace = None;
                  input;
                  providerExecuted = Some true;
                  native;
                };
              Turn.Tool_result
                {
                  id;
                  name;
                  namespace = None;
                  result = item;
                  providerExecuted = Some true;
                  native;
                  metadata = None;
                };
            ]
      | _ -> (
          match Provider_responses.step parser.inner payload with
          | Ok events -> Ok events
          | Error e ->
              Error
                (make_error ~tag:"Provider" ~message:e.message
                   ~problem:e.problem ?status:e.status ?code:e.code
                   ?retry_after_ms:e.retry_after_ms ())))
  | _ -> (
      (* Grok routes deltas by output_index; the item_id may be wrong,
         so rewrite it from the output_item.added slot mapping. *)
      let payload =
        match Stream.Json.parse_opt payload with
        | Some json -> (
            (match
               ( string_field "type" json,
                 int_field "output_index" json,
                 field "item" json )
             with
             | Some "response.output_item.added", Some index, Some item -> (
                 match string_field "id" item with
                 | Some id -> Hashtbl.replace parser.output_items index id
                 | None -> ())
             | _ -> ());
            match
              ( int_field "output_index" json,
                string_field "item_id" json,
                json )
            with
            | Some index, Some _, Message.Object fields -> (
                match Hashtbl.find_opt parser.output_items index with
                | Some id ->
                    json_to_string
                      (obj
                         (List.map
                            (fun (k, v) ->
                              if k = "item_id" then (k, str id) else (k, v))
                            fields))
                | None -> payload)
            | _ -> payload)
        | None -> payload
      in
      match Provider_responses.step parser.inner payload with
      | Ok events -> Ok events
      | Error e ->
          Error
            (make_error ~tag:"Provider" ~message:e.message ~problem:e.problem
               ?status:e.status ?code:e.code
               ?retry_after_ms:e.retry_after_ms ()))

let xai_step parser payload =
  Turn.with_raw parser.include_raw payload (xai_step_inner parser payload)

let xai_parse_sse ?include_raw body =
  try (
  let parser = create_xai_parser ?include_raw () in
  let payloads = Stream.parse_all body in
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | payload :: rest -> (
        match xai_step parser payload with
        | Ok events -> go (List.rev_append events acc) rest
        | Error e -> Error e)
  in
  go [] payloads
  ) with Stream.Framing_error message -> Error (make_error ~tag:"InvalidOutput" ~message ~problem:"invalid-output" ())

(* Continuation: only stored responses chain, and instructions are
   dropped next to previous_response_id. None = send in full. *)
let xai_continuation_body body ~previous_response_id ~new_input =
  match body with
  | Message.Object fields ->
      if List.assoc_opt "store" fields = Some (Message.Bool false) then None
      else
        let fields =
          List.filter
            (fun (k, _) ->
              k <> "instructions" && k <> "input"
              && k <> "previous_response_id" && k <> "stream")
            fields
        in
        Some
          (obj
             (fields
             @ [
                 ("previous_response_id", str previous_response_id);
                 ("input", Message.Array new_input);
               ]))
  | _ -> None
