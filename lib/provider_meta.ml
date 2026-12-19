(* Meta protocol family, aligned with opencode
   packages/ai/src/protocols/meta-responses.ts (adapter
   "meta-responses" over OpenResponses), meta-messages.ts (adapter
   "meta-messages" over AnthropicMessages, compatible headers
   undefined) and providers/meta.ts (provider "meta", baseURL
   https://api.meta.ai/v1, META_API_KEY, stateless Responses
   defaults, Chat max_completion_tokens + cache affinity, Messages
   adaptive thinking display omitted, hosted web_search /
   image_generation tool definitions). Meta Responses is HTTP/SSE
   only; it does not support WebSocket upgrades. *)

let provider_id = "meta"
let default_base_url = "https://api.meta.ai/v1"
let env_var = "META_API_KEY"
let metadata_key = "meta"

let responses_adapter = "meta-responses"
let responses_name = "Meta Responses"
let responses_path = "/responses"
let responses_transport = "http" (* never websocket *)

let messages_adapter = "meta-messages"
let messages_path = "/messages"
let messages_headers : (string * string) list = []

let chat_adapter = Provider_openai.adapter
let chat_path = Provider_openai.path
let chat_max_tokens_field = "max_completion_tokens"
let chat_cache_affinity = true

type error = Provider_openai.error

let invalid_request message : error =
  { message; problem = "invalid-request"; status = None; code = None; retry_after_ms = None; body = None; http = None; cause = None }

let obj = Provider_openai.obj
let str = Provider_openai.str
let field = Provider_openai.field
let string_field = Provider_openai.string_field

(* --- hosted tool definitions (providers/meta.ts) --- *)

type tool = {
  name : string;
  description : string;
  input_schema : Message.json;
  native : Message.json option; (* the native.meta object *)
  async_ : bool option;
  freeform : Ai_freeform.format option;
}

let function_tool (tool : Provider_openai.tool) =
  {
    name = tool.name;
    description = tool.description;
    input_schema = tool.input_schema;
    native =
      (match tool.native with
      | Some (Message.Object fields) -> List.assoc_opt "meta" fields
      | _ -> None);
    async_ = tool.async_;
    freeform = tool.freeform;
  }

let empty_input_schema =
  obj
    [
      ("type", str "object");
      ("properties", obj []);
      ("additionalProperties", Message.Bool false);
    ]

let opt_string name value fields =
  Provider_openai.opt_field name (Option.map str value) fields

let opt_bool name value fields =
  Provider_openai.opt_field name (Option.map (fun b -> Message.Bool b) value)
    fields

type user_location = {
  city : string option;
  region : string option;
  country : string option;
  timezone : string option;
}

let web_search ?search_context_size ?user_location () =
  let native =
    [ ("type", str "web_search") ]
    |> opt_string "search_context_size" search_context_size
    |> Provider_openai.opt_field "user_location"
         (Option.map
            (fun (loc : user_location) ->
              obj
                ([ ("type", str "approximate") ]
                |> opt_string "city" loc.city
                |> opt_string "region" loc.region
                |> opt_string "country" loc.country
                |> opt_string "timezone" loc.timezone))
            user_location)
  in
  {
    name = "web_search";
    description = "Search the web with Meta's hosted search tool.";
    input_schema = empty_input_schema;
    native = Some (obj native);
    async_ = None;
    freeform = None;
  }

let image_generation ?size ?output_format ?reasoning_strength
    ?enable_image_search ?enable_web_search ?enable_shell () =
  let native =
    [ ("type", str "image_generation") ]
    |> opt_string "size" size
    |> opt_string "output_format" output_format
    |> opt_string "reasoning_strength" reasoning_strength
    |> opt_bool "enable_image_search" enable_image_search
    |> opt_bool "enable_web_search" enable_web_search
    |> opt_bool "enable_shell" enable_shell
  in
  {
    name = "image_generation";
    description = "Generate or edit an image with Muse Image.";
    input_schema = empty_input_schema;
    native = Some (obj native);
    async_ = None;
    freeform = None;
  }

(* NativeTool schema validation: web_search / image_generation with
   typed optional fields; anything else is an invalid request rather
   than a local function. *)
let validate_native native =
  let check_string_fields names =
    List.for_all
      (fun name ->
        match field name native with
        | None -> true
        | Some (Message.String _) -> true
        | Some _ -> false)
      names
  in
  let check_bool_fields names =
    List.for_all
      (fun name ->
        match field name native with
        | None -> true
        | Some (Message.Bool _) -> true
        | Some _ -> false)
      names
  in
  match string_field "type" native with
  | Some "web_search" ->
      let location_ok =
        match field "user_location" native with
        | None -> true
        | Some loc ->
            string_field "type" loc = Some "approximate"
            && List.for_all
                 (fun name ->
                   match field name loc with
                   | None -> true
                   | Some (Message.String _) -> true
                   | Some _ -> false)
                 [ "city"; "region"; "country"; "timezone" ]
      in
      if check_string_fields [ "search_context_size" ] && location_ok then
        Ok native
      else Error (invalid_request "Invalid Meta web_search tool")
  | Some "image_generation" ->
      if
        check_string_fields [ "size"; "output_format"; "reasoning_strength" ]
        && check_bool_fields
             [ "enable_image_search"; "enable_web_search"; "enable_shell" ]
      then Ok native
      else Error (invalid_request "Invalid Meta image_generation tool")
  | _ -> Error (invalid_request "Unsupported Meta native tool")

(* --- Responses body --- *)

let set_field name value = function
  | Message.Object fields ->
      obj
        (List.filter (fun (key, _) -> key <> name) fields
        @ (match value with None -> [] | Some v -> [ (name, v) ]))
  | other -> other

let openai_tool tool =
  {
    Provider_openai.name = tool.name;
    description = tool.description;
    input_schema = tool.input_schema;
    async_ = tool.async_;
    native = None;
    freeform = tool.freeform;
  }

let lower_responses_tool ?custom tool =
  match tool.native with
  | None ->
      Ok
        (Provider_responses.lower_tool ~provider:provider_id ?custom
           (openai_tool tool))
  | Some native -> validate_native native

(* statelessResponses defaults (store false, include
   reasoning.encrypted_content); explicit options win, including
   store true and include [] (omitted). *)
let responses_body (request : Provider_responses.request) tools =
  let options = request.options in
  let options =
    {
      options with
      store =
        (match options.store with Some _ as value -> value | None -> Some false);
      include_ =
        (match options.include_ with
        | Some _ as value -> value
        | None -> Some [ "reasoning.encrypted_content" ]);
    }
  in
  let base =
    Provider_responses.body
      {
        request with
        provider = provider_id;
        options;
        tools = [];
        (* lowered below against the Meta tool list *)
        tool_choice = None;
      }
  in
  if tools = [] then Ok base
  else
    let custom =
      Provider_responses.custom_tools
        (List.map openai_tool tools)
        request.freeform_formats
    in
    let rec lower acc = function
      | [] -> Ok (List.rev acc)
      | tool :: rest -> (
          match
            lower_responses_tool
              ?custom:(List.assoc_opt tool.name custom)
              tool
          with
          | Ok lowered -> lower (lowered :: acc) rest
          | Error e -> Error e)
    in
    match lower [] tools with
    | Error e -> Error e
    | Ok lowered ->
        (* Hosted declarations ride in request.hosted_tools and were
           lowered into base by Provider_responses.body; keep them
           alongside the function/native tools. *)
        let body =
          set_field "tools"
            (Some (Message.Array (lowered @ request.hosted_tools)))
            base
        in
        let body =
          match request.tool_choice with
          | None -> body
          | Some choice ->
              set_field "tool_choice"
                (Some
                   (Provider_responses.lower_tool_choice
                      ~custom:
                        (Provider_responses.custom_tools
                           (List.map openai_tool tools)
                           request.freeform_formats)
                      choice))
                body
        in
        Ok body

(* Signed image replay handle: replay the handle, not image bytes. *)
let image_replay_item id =
  obj
    [
      ("type", str "image_generation_call");
      ("id", str id);
      ("status", str "completed");
      ("result", Message.Null);
    ]

let is_image_item json =
  string_field "type" json = Some "image_generation_call"
  && string_field "id" json <> None

(* --- Messages body --- *)

let lower_messages_tool tool =
  match tool.native with
  | None ->
      Ok
        (obj
           [
             ("name", str tool.name);
             ("description", str tool.description);
             ("input_schema", tool.input_schema);
           ])
  | Some native -> (
      match validate_native native with
      | Error e -> Error e
      | Ok native ->
          if string_field "type" native <> Some "web_search" then
            Error (invalid_request "Unsupported Meta native tool")
          else if field "search_context_size" native <> None then
            Error
              (invalid_request
                 "Meta Messages does not support searchContextSize")
          else
            Ok
              (obj
                 ([ ("type", str "web_search"); ("name", str "web_search") ]
                 |> Provider_openai.opt_field "user_location"
                      (field "user_location" native))))

(* Video blocks inside user tool_results hoist to the end of the
   user message content. *)
let hoist_videos message =
  if string_field "role" message <> Some "user" then message
  else
    match field "content" message with
    | Some (Message.Array blocks) ->
        let videos = ref [] in
        let content =
          List.map
            (fun block ->
              if string_field "type" block <> Some "tool_result" then block
              else
                match field "content" block with
                | Some (Message.Array items) ->
                    let kept, moved =
                      List.partition
                        (fun item -> string_field "type" item <> Some "video")
                        items
                    in
                    videos := !videos @ moved;
                    set_field "content" (Some (Message.Array kept)) block
                | _ -> block)
            blocks
        in
        if !videos = [] then message
        else
          set_field "content"
            (Some (Message.Array (content @ !videos)))
            message
    | _ -> message

(* Messages defaults: thinking adaptive display omitted unless the
   caller set thinking; effort rides output_config. *)
let messages_body ?effort (request : Provider_anthropic.request) tools =
  let base =
    Provider_anthropic.body { request with tools = []; tool_choice = None }
  in
  let base =
    match field "messages" base with
    | Some (Message.Array messages) ->
        set_field "messages"
          (Some (Message.Array (List.map hoist_videos messages)))
          base
    | _ -> base
  in
  let base =
    if field "thinking" base <> None then base
    else
      set_field "thinking"
        (Some
           (obj
              [ ("type", str "adaptive"); ("display", str "omitted") ]))
        base
  in
  let base =
    match effort with
    | None -> base
    | Some effort ->
        set_field "output_config"
          (Some (obj [ ("effort", str effort) ]))
          base
  in
  if tools = [] then Ok base
  else
    let rec lower acc = function
      | [] -> Ok (List.rev acc)
      | tool :: rest -> (
          match lower_messages_tool tool with
          | Ok lowered -> lower (lowered :: acc) rest
          | Error e -> Error e)
    in
    match lower [] tools with
    | Error e -> Error e
    | Ok lowered ->
        let body = set_field "tools" (Some (Message.Array lowered)) base in
        let body =
          match request.tool_choice with
          | None -> body
          | Some choice ->
              let value =
                match choice with
                | Provider_anthropic.Auto -> obj [ ("type", str "auto") ]
                | Provider_anthropic.Any -> obj [ ("type", str "any") ]
                | Provider_anthropic.None_choice ->
                    obj [ ("type", str "none") ]
                | Provider_anthropic.Tool name ->
                    obj [ ("type", str "tool"); ("name", str name) ]
              in
              set_field "tool_choice" (Some value) body
        in
        Ok body

(* --- Chat body: OpenAIChat with max_completion_tokens (already the
   OCaml baseline field) and cache affinity; store is omitted for
   provider "meta". --- *)
let chat_body (request : Provider_openai.request) =
  Provider_openai.body { request with provider = provider_id }

(* --- Responses stream parser --- *)

type parser = {
  inner : Provider_responses.parser;
  include_raw : bool;
  completed : (string, unit) Hashtbl.t;
  output_items : (int, string) Hashtbl.t;
}

let create_parser ?(include_raw = false) ?(custom_tools = []) () =
  {
    inner =
      Provider_responses.create_parser ~metadata_key ~custom_tools ();
    include_raw;
    completed = Hashtbl.create 16;
    output_items = Hashtbl.create 16;
  }

let native_item id : Turn.native =
  Some [ (metadata_key, obj [ ("itemId", str id) ]) ]

let event_error message : error =
  { message; problem = "invalid-output"; status = None; code = None; retry_after_ms = None; body = None; http = None; cause = None }

let decode_base64 text =
  let value_of = function
    | 'A' .. 'Z' as c -> Char.code c - Char.code 'A'
    | 'a' .. 'z' as c -> Char.code c - Char.code 'a' + 26
    | '0' .. '9' as c -> Char.code c - Char.code '0' + 52
    | '+' -> 62
    | '/' -> 63
    | _ -> -1
  in
  let length = String.length text in
  if length = 0 || length mod 4 <> 0 then None
  else
    let padding =
      if text.[length - 1] = '=' then
        if length > 1 && text.[length - 2] = '=' then 2 else 1
      else 0
    in
    let out = Buffer.create (length / 4 * 3) in
    let valid = ref true in
    for group = 0 to length / 4 - 1 do
      let chars =
        Array.init 4 (fun i ->
            let c = text.[group * 4 + i] in
            if c = '=' then 0 else value_of c)
      in
      if Array.exists (fun v -> v < 0) chars then valid := false;
      let triple =
        (chars.(0) lsl 18) lor (chars.(1) lsl 12) lor (chars.(2) lsl 6)
        lor chars.(3)
      in
      Buffer.add_char out (Char.chr ((triple lsr 16) land 0xff));
      Buffer.add_char out (Char.chr ((triple lsr 8) land 0xff));
      Buffer.add_char out (Char.chr (triple land 0xff))
    done;
    if not !valid then None
    else
      let bytes = Buffer.contents out in
      Some (String.sub bytes 0 (String.length bytes - padding))

(* meta-responses.ts: detectMediaType(data) *)
let detect_media_type bytes = Mime.detect_media_type bytes
let hosted_result item =
  match string_field "type" item with
  | Some "web_search_call" -> (
      match field "error" item with
      | Some (Message.Null) | None ->
          Ok (obj [ ("type", str "json"); ("value", item) ])
      | Some error -> Ok (obj [ ("type", str "error"); ("value", error) ]))
  | Some "image_generation_call" -> (
      match field "error" item with
      | Some (Message.Null) | None -> (
          match string_field "result" item with
          | None | Some "" ->
              Error (event_error "Meta returned an image without data")
          | Some result -> (
              match decode_base64 result with
              | None ->
                  Error (event_error "Meta returned invalid image base64")
              | Some bytes ->
                  let mime =
                    match string_field "output_format" item with
                    | Some format -> "image/" ^ format
                    | None ->
                        Option.value (detect_media_type bytes)
                          ~default:"application/octet-stream"
                  in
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
                                       ("data:" ^ mime ^ ";base64," ^ result)
                                   );
                                   ("mime", str mime);
                                 ];
                             ] );
                       ])))
      | Some error -> Ok (obj [ ("type", str "error"); ("value", error) ]))
  | _ -> Error (event_error "Meta returned an invalid hosted tool item")

let hosted_events item =
  let id = Option.value (string_field "id" item) ~default:"" in
  let name, input =
    match string_field "type" item with
    | Some "web_search_call" ->
        ( "web_search",
          Option.value (field "action" item) ~default:(obj []) )
    | _ -> ("image_generation", obj [])
  in
  match hosted_result item with
  | Error e -> Error e
  | Ok result ->
      Ok
        [
          Turn.Tool_call
            {
              id;
              name;
              namespace = None;
              input;
              providerExecuted = Some true;
              native = native_item id;
            };
          Turn.Tool_result
            {
              id;
              name;
              namespace = None;
              result;
              providerExecuted = Some true;
              native = native_item id;
              metadata = None;
            };
        ]

let annotations_of item =
  match field "content" item with
  | Some (Message.Array parts) ->
      List.concat_map
        (fun part ->
          match field "annotations" part with
          | Some (Message.Array annotations) -> annotations
          | _ -> [])
        parts
  | _ -> []

let attach_annotations annotations events =
  if annotations = [] then events
  else
    List.map
      (function
        | Turn.Text_end ({ native; _ } as text_end) ->
            let existing =
              match native with
              | Some fields -> (
                  match List.assoc_opt metadata_key fields with
                  | Some (Message.Object meta) -> meta
                  | _ -> [])
              | None -> []
            in
            Turn.Text_end
              {
                text_end with
                native =
                  Some
                    [
                      ( metadata_key,
                        obj
                          (existing
                          @ [ ("annotations", Message.Array annotations) ]) );
                    ];
              }
        | event -> event)
      events

let is_hosted item =
  match string_field "type" item with
  | Some ("web_search_call" | "image_generation_call") -> true
  | _ -> false

let rec step_json parser json =
  let kind = string_field "type" json in
  let item = field "item" json in
  let output_index = Provider_openai.int_field "output_index" json in
  (match (output_index, item) with
  | Some index, Some item -> (
      match string_field "id" item with
      | Some id -> Hashtbl.replace parser.output_items index id
      | None -> ())
  | _ -> ());
  match (kind, item) with
  | Some "response.output_item.done", Some item
    when Option.fold ~none:false ~some:(Hashtbl.mem parser.completed)
           (string_field "id" item) ->
      Ok []
  | Some "response.completed", _ ->
      (* Recover terminal-only items in order, without duplicating
         streamed items (Spark changes reasoning IDs in the terminal
         snapshot; output indices still identify streamed items). *)
      let output =
        match field "response" json with
        | Some response -> (
            match field "output" response with
            | Some (Message.Array items) -> items
            | _ -> [])
        | None -> []
      in
      let rec recover index acc = function
        | [] -> Ok (List.rev acc)
        | item :: rest ->
            let id = string_field "id" item in
            let streamed_id = Hashtbl.find_opt parser.output_items index in
            if
              Option.fold ~none:false ~some:(Hashtbl.mem parser.completed) id
              || Option.fold ~none:false
                   ~some:(Hashtbl.mem parser.completed)
                   streamed_id
            then recover (index + 1) acc rest
            else
              let done_event =
                obj
                  [
                    ("type", str "response.output_item.done");
                    ("output_index", Message.Int index);
                    ("item", item);
                  ]
              in
              (match step_json parser done_event with
              | Error e -> Error e
              | Ok events ->
                  recover (index + 1) (List.rev_append events acc) rest)
      in
      (match recover 0 [] output with
      | Error e -> Error e
      | Ok recovered -> (
          match Provider_responses.step parser.inner (Provider_openai.json_to_string json) with
          | Error e -> Error e
          | Ok events -> Ok (recovered @ events)))
  | Some "response.output_item.done", Some item when is_hosted item -> (
      match hosted_events item with
      | Error e -> Error e
      | Ok events ->
          (match string_field "id" item with
          | Some id -> Hashtbl.replace parser.completed id ()
          | None -> ());
          Ok events)
  | _ -> (
      match Provider_responses.step parser.inner (Provider_openai.json_to_string json) with
      | Error e -> Error e
      | Ok events ->
          let events =
            match (kind, item) with
            | Some "response.output_item.done", Some item
              when string_field "type" item = Some "message" ->
                attach_annotations (annotations_of item) events
            | _ -> events
          in
          (match (kind, item) with
          | Some "response.output_item.done", Some item -> (
              match string_field "id" item with
              | Some id -> Hashtbl.replace parser.completed id ()
              | None -> ())
          | _ -> ());
          Ok events)

let step parser payload =
  Turn.with_raw parser.include_raw payload
    (match Stream.Json.parse_opt payload with
     | None -> Error (event_error "Invalid meta-responses stream event")
     | Some json -> step_json parser json)

let parse_sse ?include_raw ?custom_tools body =
  try (
  let parser = create_parser ?include_raw ?custom_tools () in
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

(* --- Messages stream parser (meta-messages.ts extends
   AnthropicMessages; hosted web_search arrives as
   server_tool_use + web_search_tool_result blocks) --- *)

type messages_parser = { inner : Provider_anthropic.parser }

let create_messages_parser ?include_raw () =
  {
    inner =
      Provider_anthropic.create_parser ~metadata_key ?include_raw ();
  }

let messages_step parser payload =
  Provider_anthropic.step parser.inner payload

let messages_parse_sse ?include_raw body =
  Provider_anthropic.parse_sse ~metadata_key ?include_raw body

let messages_finished parser = parser.inner.Provider_anthropic.finished
