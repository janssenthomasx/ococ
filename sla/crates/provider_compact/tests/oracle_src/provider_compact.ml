(* Verbatim copy of lib/provider_compact.ml. *)
(* ai.compact execution, aligned with opencode
   packages/ai/src/route/client.ts (compact dispatch,
   canCompact, unsupportedCompaction),
   protocols/openai-responses.ts (endpoint + trigger),
   protocols/xai-responses.ts (endpoint only),
   providers/azure.ts (endpoint), and
   protocols/utils/{responses-compaction,responses-checkpoint}.ts.

   Endpoint: POST <responses>/compact with the smaller wire
   contract; the response is a replacement window
   (CompactionResponse), developer echoes dropped.
   Trigger: a streamed Responses request with a
   compaction_trigger input item appended; exactly one
   checkpoint is collected and no generation output escapes
   (CompactionCheckpointResponse). *)

type api =
  | Openai_responses
  | Xai_responses
  | Azure_responses
  | Unsupported_api of { provider : string; route : string }

let capabilities = function
  | Openai_responses -> Ai_core.Compaction.responses_api
  | Xai_responses -> Ai_core.Compaction.xai_responses_api
  | Azure_responses -> { Ai_core.Compaction.endpoint = true; trigger = false }
  | Unsupported_api _ -> Ai_core.Compaction.no_compact_api

let provider_of = function
  | Openai_responses -> "openai"
  | Xai_responses -> "xai"
  | Azure_responses -> "azure"
  | Unsupported_api { provider; _ } -> provider

let route_of = function
  | Openai_responses | Xai_responses | Azure_responses -> "responses"
  | Unsupported_api { route; _ } -> route

let can_compact ?mechanism api =
  Ai_core.Compaction.can_compact ?mechanism (capabilities api)

type error = Provider_openai.error

let invalid_request message : error =
  { message; problem = "invalid-request"; status = None; code = None; retry_after_ms = None; body = None; http = None; cause = None }

let invalid_output ?status message : error =
  { message; problem = "invalid-output"; status; code = None; retry_after_ms = None; body = None; http = None; cause = None }

let unsupported_error api mechanism =
  match
    Ai_core.Compaction.unsupported_compaction ~provider:(provider_of api)
      ~route:(route_of api) ?mechanism ()
  with
  | Error message -> invalid_request message
  | Ok unsupported ->
      {
        Provider_openai.message = unsupported.message;
        problem = "unsupported";
        status = None;
        code = None; retry_after_ms = None; body = None; http = None; cause = None;
      }

(* ---------- replacement window ---------- *)

type replacement_message =
  | Assistant_compaction of Ai_core.Compaction.part
  | Assistant_reasoning of {
      text : string;
      item_id : string option;
      encrypted_content : string option;
    }
  | User_parts of Ai_core.Content_part.t list
  | Assistant_text of string

type endpoint_response = {
  replacement : replacement_message list;
  usage : Turn.usage option;
}

type trigger_response = {
  checkpoint : Ai_core.Compaction.part;
  response_id : string;
  usage : Turn.usage option;
}

(* ---------- transport injection (tests script hops) ---------- *)

type config = {
  base_url : string;
  headers : (string * string) list;
  auth : Provider_transport.auth;
  timeouts : Provider_transport.timeouts;
  curl_path : string;
  encoding : Ai_core.Request_encoding.t option;
  send_collect :
    (Provider_transport.request ->
    (Provider_transport.response_info * string, Provider_transport.error) result)
    option;
  send_payloads :
    (Provider_transport.request ->
    (string list, Provider_transport.error) result)
    option;
}

let default_config ~base_url =
  {
    base_url;
    headers = [];
    auth = Provider_transport.No_auth;
    timeouts = Provider_transport.default_timeouts;
    curl_path = "curl";
    encoding = None;
    send_collect = None;
    send_payloads = None;
  }

let transport_error (e : Provider_transport.error) : error =
  { message = e.message; problem = e.problem; status = e.status; code = e.code; retry_after_ms = e.retry_after_ms; body = e.body; http = e.http; cause = e.cause }

let make_transport config ~url ~body =
  Provider_transport.make_request ~url
    ~body:(Provider_openai.json_to_string body)
    ~headers:config.headers ~auth:config.auth ~timeouts:config.timeouts
    ~curl_path:config.curl_path ?encoding:config.encoding ()

let trim_trailing_slashes value =
  let rec go length =
    if length > 0 && value.[length - 1] = '/' then go (length - 1) else length
  in
  String.sub value 0 (go (String.length value))

let ends_with suffix value =
  String.length value >= String.length suffix
  && String.sub value (String.length value - String.length suffix)
       (String.length suffix)
     = suffix

(* Endpoint.render(api.path) then pathname + "/compact". *)
let compact_url base_url =
  let base = trim_trailing_slashes (String.trim base_url) in
  if ends_with "/responses" base then base ^ "/compact"
  else base ^ "/responses/compact"

let responses_url base_url =
  let base = trim_trailing_slashes (String.trim base_url) in
  if ends_with "/responses" base then base else base ^ "/responses"

(* ---------- endpoint ---------- *)

(* /compact has a smaller wire contract than /responses; keep only
   the request controls it accepts (responses-compaction.ts Body). *)
let endpoint_fields =
  [
    "model";
    "input";
    "instructions";
    "previous_response_id";
    "service_tier";
    "reasoning";
    "text";
    "include";
    "parallel_tool_calls";
    "tools";
    "prompt_cache_key";
    "prompt_cache_retention";
    "prompt_cache_options";
  ]

(* Shared generation/compaction requests often carry stream or
   store in http.body, which /compact rejects. *)
let compact_overlay = function
  | None -> []
  | Some (Message.Object fields) ->
      List.filter (fun (key, _) -> key <> "stream" && key <> "store") fields
  | Some _ -> []

let endpoint_body ?overlay (request : Provider_responses.request) =
  let fields =
    match Provider_responses.body request with
    | Message.Object fields -> fields
    | _ -> []
  in
  let kept =
    List.filter (fun (key, _) -> List.mem key endpoint_fields) fields
  in
  let merged =
    List.fold_left
      (fun acc (key, value) ->
        if List.mem key endpoint_fields then
          (key, value) :: List.remove_assoc key acc
        else acc)
      kept (compact_overlay overlay)
  in
  Message.Object (List.rev merged)

let field name = function
  | Message.Object fields -> List.assoc_opt name fields
  | _ -> None

let string_field name json =
  match field name json with Some (Message.String s) -> Some s | _ -> None

(* replayMedia: a data URL's own type wins; http(s) stays a URL;
   anything else is base64 under the fallback type. *)
let replay_media value fallback_type =
  match Ai_core.Media.parse_data_url value with
  | Some asset -> asset
  | None ->
      let lower = String.lowercase_ascii value in
      if
        (String.length lower >= 7 && String.sub lower 0 7 = "http://")
        || (String.length lower >= 8 && String.sub lower 0 8 = "https://")
      then Ai_core.Media.url ~media_type:fallback_type value
      else Ai_core.Media.base64 value fallback_type

let replacement_part ~role part =
  match string_field "type" part with
  | Some ("input_text" | "output_text") -> (
      match string_field "text" part with
      | Some text -> Ok (Ai_core.Content_part.Text text)
      | None -> Error "Invalid compaction response")
  | Some "input_image" when role = "user" -> (
      match string_field "image_url" part with
      | Some url ->
          Ok
            (Ai_core.Content_part.Media
               { asset = replay_media url "image/*"; filename = None; native = None })
      | None -> Error "Invalid compaction response")
  | Some "input_file" when role = "user" -> (
      let value =
        match string_field "file_url" part with
        | Some _ as url -> url
        | None -> string_field "file_data" part
      in
      match value with
      | Some value ->
          Ok
            (Ai_core.Content_part.Media
               {
                 asset = replay_media value "application/octet-stream";
                 filename = string_field "filename" part;
                 native = None;
               })
      | None -> Error "Invalid compaction response")
  | _ -> Error "Invalid compaction response"

let replacement_of_item ~provider item =
  match string_field "type" item with
  | Some "compaction" -> (
      match string_field "encrypted_content" item with
      | Some encrypted ->
          Ok
            (Some
               (Assistant_compaction
                  (Ai_core.Compaction.make ~provider
                     ?id:(string_field "id" item)
                     (Turn.Encrypted encrypted))))
      | None -> Error "Invalid compaction response")
  | Some "reasoning" ->
      let summary =
        match field "summary" item with
        | Some (Message.Array parts) ->
            List.filter_map (string_field "text") parts
        | _ -> []
      in
      let summary = if summary = [] then [ "" ] else summary in
      Ok
        (Some
           (Assistant_reasoning
              {
                text = String.concat "" summary;
                item_id = string_field "id" item;
                encrypted_content = string_field "encrypted_content" item;
              }))
  | Some "message" -> (
      match string_field "role" item with
      | Some "developer" -> Ok None
      | Some ("user" | "assistant" as role) -> (
          match field "content" item with
          | Some (Message.Array (_ :: _ as content)) -> (
              let rec go acc = function
                | [] -> Ok (List.rev acc)
                | part :: rest -> (
                    match replacement_part ~role part with
                    | Ok part -> go (part :: acc) rest
                    | Error _ as error -> error)
              in
              match go [] content with
              | Error _ as error -> error
              | Ok parts ->
                  if role = "user" then Ok (Some (User_parts parts))
                  else
                    Ok
                      (Some
                         (Assistant_text
                            (String.concat ""
                               (List.filter_map
                                  (function
                                    | Ai_core.Content_part.Text text ->
                                        Some text
                                    | _ -> None)
                                  parts)))))
          | _ -> Error "Invalid compaction response")
      | _ -> Error "Invalid compaction response")
  | _ -> Error "Invalid compaction response"

let parse_endpoint_response ~provider ?status text =
  match Stream.Json.parse_opt text with
  | None -> Error (invalid_output ?status "Invalid compaction response")
  | Some json -> (
      match
        ( string_field "object" json,
          field "output" json )
      with
      | Some "response.compaction", Some (Message.Array output) ->
          let rec go acc has_checkpoint = function
            | [] ->
                if not has_checkpoint then
                  Error
                    (invalid_output ?status
                       "Compaction response did not contain a checkpoint")
                else
                  Ok
                    {
                      replacement = List.rev acc;
                      usage =
                        Provider_responses.map_usage (field "usage" json);
                    }
            | item :: rest -> (
                match replacement_of_item ~provider item with
                | Error message -> Error (invalid_output ?status message)
                | Ok None -> go acc has_checkpoint rest
                | Ok (Some (Assistant_compaction _ as message)) ->
                    go (message :: acc) true rest
                | Ok (Some message) -> go (message :: acc) has_checkpoint rest)
          in
          go [] false output
      | _ -> Error (invalid_output ?status "Invalid compaction response"))

let compact_endpoint config api ?overlay request =
  if not (capabilities api).endpoint then
    Error (unsupported_error api (Some "endpoint"))
  else
    let transport =
      make_transport config ~url:(compact_url config.base_url)
        ~body:(endpoint_body ?overlay request)
    in
    let send =
      Option.value config.send_collect
        ~default:Provider_transport.send_collect
    in
    match send transport with
    | Error e -> Error (transport_error e)
    | Ok (info, text) ->
        parse_endpoint_response ~provider:(provider_of api)
          ~status:info.status text

(* ---------- trigger ---------- *)

(* checkpointBody: complete canonical history, streamed. *)
let trigger_body ?overlay (request : Provider_responses.request) =
  let overlay_fields =
    match overlay with Some (Message.Object fields) -> fields | _ -> []
  in
  if
    List.mem_assoc "input" overlay_fields
    || List.mem_assoc "previous_response_id" overlay_fields
    || List.mem_assoc "conversation" overlay_fields
  then
    Error
      (invalid_request
         "Trigger compaction requires complete canonical history, not an \
          input or continuation override")
  else if
    match List.assoc_opt "stream" overlay_fields with
    | Some (Message.Bool true) | None -> false
    | Some _ -> true
  then
    Error (invalid_request "Trigger compaction requires a streamed response")
  else
    match Provider_responses.body request with
    | Message.Object fields ->
        let input =
          match List.assoc_opt "input" fields with
          | Some (Message.Array items) -> items
          | _ -> []
        in
        let fields =
          List.map
            (fun (key, value) ->
              if key = "input" then
                ( key,
                  Message.Array
                    (input
                    @ [
                        Message.Object
                          [ ("type", Message.String "compaction_trigger") ];
                      ]) )
              else (key, value))
            fields
        in
        Ok (Message.Object fields)
    | body -> Ok body

type trigger_state = {
  response_id : string option;
  checkpoints : (string * string) list; (* id -> encrypted *)
  output_items : (int * string) list;
  result : trigger_response option;
}

let event_error message : error =
  { message; problem = "invalid-output"; status = None; code = None; retry_after_ms = None; body = None; http = None; cause = None }

let on_output_item ~provider state ~output_index item =
  let item_id = Option.value (string_field "id" item) ~default:"" in
  let output_items =
    match output_index with
    | Some index
      when List.assoc_opt index state.output_items <> Some item_id ->
        (index, item_id) :: List.remove_assoc index state.output_items
    | _ -> state.output_items
  in
  let state = { state with output_items } in
  if string_field "type" item <> Some "compaction" then Ok state
  else if
    match output_index with
    | Some index ->
        List.exists
          (fun (other_index, id) -> id = item_id && other_index <> index)
          state.output_items
    | None -> false
  then
    Error (event_error "Compaction checkpoint appeared in multiple output slots")
  else
    match string_field "encrypted_content" item with
    | None | Some "" ->
        Error (event_error "Compaction output is missing its encrypted content")
    | Some encrypted -> (
        match List.assoc_opt item_id state.checkpoints with
        | Some previous when previous <> encrypted ->
            Error (event_error "Compaction output changed after completion")
        | Some _ -> Ok state
        | None ->
            let _ = provider in
            Ok
              {
                state with
                checkpoints = (item_id, encrypted) :: state.checkpoints;
              })

let trigger_step ~provider state payload =
  match Stream.Json.parse_opt payload with
  | None -> Ok state
  | Some json -> (
      let response = field "response" json in
      let response_id =
        Option.bind response (string_field "id")
      in
      match (state.response_id, response_id) with
      | Some previous, Some current when previous <> current ->
          Error
            (event_error "Compaction response ID changed during execution")
      | _ -> (
          match string_field "type" json with
          | Some "response.created" ->
              Ok { state with response_id }
          | Some ("error" | "response.failed") ->
              let message =
                match field "error" json with
                | Some error ->
                    Option.value (string_field "message" error)
                      ~default:"Compaction request failed"
                | None -> (
                    match Option.bind response (field "error") with
                    | Some error ->
                        Option.value (string_field "message" error)
                          ~default:"Compaction request failed"
                    | None -> "Compaction request failed")
              in
              Error (event_error message)
          | Some "response.incomplete" ->
              Error (event_error "Compaction response was incomplete")
          | Some "response.output_item.added" -> Ok state
          | Some "response.output_item.done" -> (
              match field "item" json with
              | Some item ->
                  on_output_item ~provider state
                    ~output_index:
                      (match field "output_index" json with
                       | Some (Message.Int index) -> Some index
                       | _ -> None)
                    item
              | None -> Ok state)
          | Some "response.completed" -> (
              match response_id with
              | None ->
                  Error
                    (event_error
                       "Compaction response is missing its response ID")
              | Some id when String.trim id = "" ->
                  Error
                    (event_error
                       "Compaction response is missing its response ID")
              | Some id -> (
                  let status =
                    Option.bind response (string_field "status")
                  in
                  if status <> None && status <> Some "completed" then
                    Error
                      (event_error
                         "Compaction response did not complete successfully")
                  else
                    let output =
                      match Option.bind response (field "output") with
                      | Some (Message.Array items) -> items
                      | _ -> []
                    in
                    let rec fold state index = function
                      | [] -> Ok state
                      | item :: rest -> (
                          match
                            on_output_item ~provider state
                              ~output_index:(Some index) item
                          with
                          | Ok state -> fold state (index + 1) rest
                          | Error _ as error -> error)
                    in
                    match fold state 0 output with
                    | Error _ as error -> error
                    | Ok state -> (
                        match state.checkpoints with
                        | [ (checkpoint_id, encrypted) ] ->
                            Ok
                              {
                                state with
                                result =
                                  Some
                                    {
                                      checkpoint =
                                        Ai_core.Compaction.make ~provider
                                          ~id:checkpoint_id
                                          (Turn.Encrypted encrypted);
                                      response_id = id;
                                      usage =
                                        Provider_responses.map_usage
                                          (Option.bind response
                                             (field "usage"));
                                    };
                              }
                        | _ ->
                            Error
                              (event_error
                                 "Compaction response must contain exactly \
                                  one checkpoint"))))
          | _ -> Ok state))

let parse_trigger_payloads ~provider payloads =
  let initial =
    { response_id = None; checkpoints = []; output_items = []; result = None }
  in
  let rec go state = function
    | [] -> (
        match state.result with
        | Some result -> Ok result
        | None ->
            Error
              (event_error "Compaction response ended without a checkpoint"))
    | payload :: rest -> (
        match trigger_step ~provider state payload with
        | Ok state -> go state rest
        | Error _ as error -> error)
  in
  go initial payloads

let compact_trigger config api ?overlay request =
  if not (capabilities api).trigger then
    Error (unsupported_error api (Some "trigger"))
  else
    match trigger_body ?overlay request with
    | Error _ as error -> error
    | Ok body ->
        let transport =
          make_transport config ~url:(responses_url config.base_url) ~body
        in
        let payloads =
          match config.send_payloads with
          | Some send -> send transport
          | None -> (
              match Provider_transport.collect_sse transport with
              | Ok (_info, payloads) -> Ok payloads
              | Error e -> Error e)
        in
        (match payloads with
         | Error e -> Error (transport_error e)
         | Ok payloads ->
             parse_trigger_payloads ~provider:(provider_of api) payloads)

(* route/client.ts compact dispatch: trigger only when asked and
   supported, endpoint by default, otherwise unsupported. *)
let compact config api ?mechanism ?overlay request =
  match mechanism with
  | Some "trigger" when (capabilities api).trigger ->
      Result.map
        (fun response -> `Trigger response)
        (compact_trigger config api ?overlay request)
  | Some "trigger" -> Error (unsupported_error api mechanism)
  | None | Some "endpoint" when (capabilities api).endpoint ->
      Result.map
        (fun response -> `Endpoint response)
        (compact_endpoint config api ?overlay request)
  | _ -> Error (unsupported_error api mechanism)

(* ---------- native window JSON (compaction.ts toResult) ---------- *)

(* The replacement window persists as canonical ai Messages JSON
   (native.messages), replayed by to-llm-message decode. *)
let media_part_json (asset : Ai_core.Media.asset) filename =
  let source =
    match asset.source with
    | Ai_core.Media.Bytes { data; media_type } ->
        Message.Object
          [ ("type", Message.String "bytes");
            ("data", Message.String (Ai_core.Media.base64_encode data));
            ("mediaType", Message.String media_type) ]
    | Ai_core.Media.Base64 { data; media_type } ->
        Message.Object
          [ ("type", Message.String "base64");
            ("data", Message.String data);
            ("mediaType", Message.String media_type) ]
    | Ai_core.Media.Url { url; media_type; expires_at } ->
        Message.Object
          (([ ("type", Message.String "url");
              ("url", Message.String url) ]
            @ (match media_type with
               | Some media_type ->
                   [ ("mediaType", Message.String media_type) ]
               | None -> []))
           @ (match expires_at with
              | Some expires_at ->
                  [ ("expiresAt", Message.Float expires_at) ]
              | None -> []))
    | Ai_core.Media.Ref { provider; id; media_type } ->
        Message.Object
          (([ ("type", Message.String "ref");
              ("provider", Message.String provider);
              ("id", Message.String id) ]
            @ (match media_type with
               | Some media_type ->
                   [ ("mediaType", Message.String media_type) ]
               | None -> [])))
  in
  Message.Object
    (([ ("type", Message.String "media");
        ("media", Message.Object [ ("source", source) ]) ]
      @ (match filename with
         | Some filename -> [ ("filename", Message.String filename) ]
         | None -> [])))

let content_part_json = function
  | Ai_core.Content_part.Text text ->
      Message.Object
        [ ("type", Message.String "text"); ("text", Message.String text) ]
  | Ai_core.Content_part.Media { asset; filename; _ } ->
      media_part_json asset filename

let checkpoint_json (part : Ai_core.Compaction.part) =
  Message.Object
    [ ("role", Message.String "assistant");
      ("content", Message.Array [ Ai_core.Compaction.part_to_json part ]) ]

let replacement_window_json replacement =
  List.map
    (function
      | Assistant_compaction part -> checkpoint_json part
      | Assistant_reasoning { text; item_id; encrypted_content } ->
          Message.Object
            [ ("role", Message.String "assistant");
              ( "content",
                Message.Array
                  [ Message.Object
                      (([ ("type", Message.String "reasoning");
                          ("text", Message.String text) ]
                        @ (match item_id with
                           | Some id -> [ ("id", Message.String id) ]
                           | None -> []))
                       @ (match encrypted_content with
                          | Some encrypted ->
                              [ ("encrypted", Message.String encrypted) ]
                          | None -> [])) ] ) ]
      | User_parts parts ->
          Message.Object
            [ ("role", Message.String "user");
              ("content", Message.Array (List.map content_part_json parts)) ]
      | Assistant_text text ->
          Message.Object
            [ ("role", Message.String "assistant");
              ( "content",
                Message.Array
                  [ Message.Object
                      [ ("type", Message.String "text");
                        ("text", Message.String text) ] ] ) ])
    replacement
