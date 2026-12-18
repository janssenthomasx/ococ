(* Mistral Chat protocol adapter, aligned with opencode
   packages/ai/src/protocols/mistral-chat.ts (adapter id
   "mistral-chat", DEFAULT_BASE_URL, PATH, request lowering, native
   thinking replay, stream parser state machine, finish/usage
   mapping, error events), providers/mistral.ts (provider id
   "mistral", MISTRAL_API_KEY bearer auth), and
   protocols/utils/mistral-tool-id.ts (9-char alphanumeric tool id
   projection). Error classification reuses the provider-error.ts
   core cases in Provider_openai.classify. *)

let adapter = "mistral-chat"
let api_name = "mistral-chat"
let provider_id = "mistral"
let metadata_key = "mistral"
let env_var = "MISTRAL_API_KEY"
let default_base_url = "https://api.mistral.ai/v1"
let path = "/chat/completions"

let native_keys =
  [
    "safePrompt";
    "documentImageLimit";
    "documentPageLimit";
    "parallelToolCalls";
    "reasoningEffort";
    "promptMode";
    "promptCacheKey";
  ]

type tool = Provider_openai.tool
type tool_call = Provider_openai.tool_call

type media_source = Base64 of string | Url of string

type media = { media_type : string; source : media_source }

type user_part = Text of string | Media of media

type assistant_part =
  | AText of string
  | AReasoning of { text : string; native_thinking : Message.json option }
  | ATool_call of tool_call
  | AMedia of media

type tool_content_item =
  | CText of string
  | CFile of { mime : string; uri : string; name : string option }

type tool_result = {
  id : string;
  name : string;
  result : [ `Json of Message.json | `Content of tool_content_item list ];
}

type message =
  | System of string (* chronological system update, wrapped as user text *)
  | User of user_part list
  | Assistant of assistant_part list
  | Tool_results of tool_result list

type tool_choice = Provider_openai.tool_choice

type options = {
  safe_prompt : bool option;
  document_image_limit : float option;
  document_page_limit : float option;
  parallel_tool_calls : bool option;
  reasoning_effort : string option;
  prompt_mode_reasoning : bool;
  prompt_cache_key : string option;
}

let default_options =
  {
    safe_prompt = None;
    document_image_limit = None;
    document_page_limit = None;
    parallel_tool_calls = None;
    reasoning_effort = None;
    prompt_mode_reasoning = false;
    prompt_cache_key = None;
  }

type request = {
  provider : string;
  model : string;
  system : string list;
  messages : message list;
  tools : tool list;
  tool_choice : tool_choice option;
  disable_parallel_tool_use : bool;
  affinity : string option;
  cache_none : bool;
  (* Model capability cache.affinity; None leaves it to the protocol
     default (send), Some false suppresses prompt_cache_key. *)
  cache_affinity : bool option;
  max_tokens : int option;
  temperature : float option;
  top_p : float option;
  frequency_penalty : float option;
  presence_penalty : float option;
  seed : int option;
  stop : string list option;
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
    disable_parallel_tool_use = false;
    affinity = None;
    cache_none = false;
    cache_affinity = None;
    max_tokens = None;
    temperature = None;
    top_p = None;
    frequency_penalty = None;
    presence_penalty = None;
    seed = None;
    stop = None;
    options = default_options;
  }

let obj = Provider_openai.obj
let str = Provider_openai.str
let field = Provider_openai.field
let string_field = Provider_openai.string_field
let float_field = Provider_openai.float_field
let opt_field = Provider_openai.opt_field

type error = Provider_openai.error

let invalid_request message : error =
  { Provider_openai.message; problem = "invalid-request"; status = None; code = None; retry_after_ms = None; body = None; http = None; cause = None }

(* --- tool id projection (mistral-tool-id.ts) --- *)

let valid_tool_id id =
  String.length id = 9
  &&
  let rec go i =
    i = 9
    ||
    let c = id.[i] in
    ((c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9'))
    && go (i + 1)
  in
  go 0

let hash_tool_id value =
  let hash seed =
    let result = ref seed in
    String.iter
      (fun c ->
        result :=
          Int32.mul (Int32.logxor !result (Int32.of_int (Char.code c)))
            16777619l)
      value;
    (* (result >>> 0).toString(36).padStart(7, "0") *)
    let n = Int64.logand (Int64.of_int32 !result) 0xffffffffL in
    let digits = "0123456789abcdefghijklmnopqrstuvwxyz" in
    let rec go n acc =
      if n = 0L then acc
      else
        go (Int64.div n 36L)
          (String.make 1 digits.[Int64.to_int (Int64.rem n 36L)] ^ acc)
    in
    let s = if n = 0L then "0" else go n "" in
    if String.length s >= 7 then s
    else String.make (7 - String.length s) '0' ^ s
  in
  let joined =
    hash (Int64.to_int32 2166136261L) ^ hash (Int64.to_int32 2246822519L)
  in
  String.sub joined (String.length joined - 9) 9

(* Reserve valid IDs before projecting any history, including IDs
   encountered later, so a hashed projection never collides with a
   real one. *)
let tool_id_normalizer ids =
  let used = Hashtbl.create 8 in
  List.iter (fun id -> if valid_tool_id id then Hashtbl.replace used id ()) ids;
  let normalized = Hashtbl.create 8 in
  fun id ->
    if valid_tool_id id then id
    else
      match Hashtbl.find_opt normalized id with
      | Some previous -> previous
      | None ->
          let attempt = ref 0 in
          let candidate = ref (hash_tool_id id) in
          while Hashtbl.mem used !candidate do
            incr attempt;
            candidate := hash_tool_id (Printf.sprintf "%s:%d" id !attempt)
          done;
          Hashtbl.replace used !candidate ();
          Hashtbl.replace normalized id !candidate;
          !candidate

let history_tool_ids messages =
  List.concat_map
    (function
      | Assistant parts ->
          List.filter_map
            (function ATool_call call -> Some call.id | _ -> None)
            parts
      | Tool_results results -> List.map (fun r -> r.id) results
      | System _ | User _ -> [])
    messages

(* --- request lowering --- *)

let starts_with prefix s =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let lower_media (media : media) =
  let mime = String.lowercase_ascii media.media_type in
  if starts_with "audio/" mime then
    match media.source with
    | Base64 data -> Ok (obj [ ("type", str "input_audio"); ("input_audio", str data) ])
    | Url _ ->
        Error
          (invalid_request
             "Mistral Chat requires inline media (bytes or base64); url \
              sources must be materialized first")
  else
    let url =
      match media.source with
      | Url url -> url
      | Base64 data ->
          Printf.sprintf "data:%s;base64,%s" media.media_type data
    in
    if starts_with "image/" mime then
      Ok (obj [ ("type", str "image_url"); ("image_url", str url) ])
    else if mime = "application/pdf" then
      Ok (obj [ ("type", str "document_url"); ("document_url", str url) ])
    else
      Error
        (invalid_request
           (Printf.sprintf "Mistral Chat does not support media type %s"
              media.media_type))

(* Tool files carry either a data URL, a URI, or raw base64 in uri;
   the declared mime wins over any data-URL prefix. *)
let media_of_tool_file ~mime ~uri =
  if starts_with "data:" uri then
    match String.index_opt uri ',' with
    | Some i ->
        {
          media_type = mime;
          source = Base64 (String.sub uri (i + 1) (String.length uri - i - 1));
        }
    | None -> { media_type = mime; source = Base64 uri }
  else if starts_with "http://" uri || starts_with "https://" uri then
    { media_type = mime; source = Url uri }
  else { media_type = mime; source = Base64 uri }

(* Canonical Content_part -> Mistral parts. *)
let media_of_asset (asset : Ai_core.Media.asset) =
  match asset.source with
  | Ai_core.Media.Url { url; _ } ->
      { media_type = asset.media_type; source = Url url }
  | Ai_core.Media.Ref _ ->
      (* Unmaterialized: lowering reports the inline requirement. *)
      { media_type = asset.media_type; source = Url "" }
  | Ai_core.Media.Bytes _ | Ai_core.Media.Base64 _ -> (
      match Ai_core.Media.inline asset with
      | Some (_, base64, _) ->
          { media_type = asset.media_type; source = Base64 base64 }
      | None -> { media_type = asset.media_type; source = Url "" })

let user_part_of_canonical = function
  | Ai_core.Content_part.Text text -> Text text
  | Ai_core.Content_part.Media { asset; _ } -> Media (media_of_asset asset)

let user_of_canonical parts = User (List.map user_part_of_canonical parts)

let assistant_of_canonical parts =
  Assistant
    (List.map
       (function
         | Ai_core.Content_part.Text text -> AText text
         | Ai_core.Content_part.Media { asset; _ } ->
             AMedia (media_of_asset asset))
       parts)

let rec map_result f = function
  | [] -> Ok []
  | x :: rest -> (
      match f x with
      | Error e -> Error e
      | Ok y -> (
          match map_result f rest with
          | Error e -> Error e
          | Ok ys -> Ok (y :: ys)))

let lower_user parts =
  match
    map_result
      (function
        | Text text -> Ok (obj [ ("type", str "text"); ("text", str text) ])
        | Media media -> lower_media media)
      parts
  with
  | Error e -> Error e
  | Ok content ->
      let all_text =
        List.for_all (function Text _ -> true | Media _ -> false) parts
      in
      if all_text then
        Ok
          (obj
             [
               ("role", str "user");
               ( "content",
                 str
                   (String.concat ""
                      (List.filter_map
                         (function Text text -> Some text | Media _ -> None)
                         parts)) );
             ])
      else Ok (obj [ ("role", str "user"); ("content", Message.Array content) ])

let is_thinking_content = function
  | Some (Message.Object fields as json) ->
      string_field "type" json = Some "thinking"
      &&
      (match field "thinking" json with
       | Some (Message.Array units) ->
           List.for_all
             (function
               | Message.Object _ as unit ->
                   (match field "type" unit with
                    | None | Some (Message.String _) -> true
                    | Some _ -> false)
                   &&
                   (match field "text" unit with
                    | None | Some (Message.String _) -> true
                    | Some _ -> false)
               | _ -> false)
             units
       | _ -> false)
      && fields <> []
  | _ -> false

let lower_tool_call normalize (call : tool_call) =
  obj
    [
      ("id", str (normalize call.id));
      ("type", str "function");
      ( "function",
        obj
          [
            ("name", str call.name);
            ("arguments", str (Provider_openai.json_to_string call.input));
          ] );
    ]

let lower_assistant normalize parts =
  if List.exists (function AMedia _ -> true | _ -> false) parts then
    Error
      (invalid_request
         "Mistral Chat assistant messages only support text, reasoning, \
          and tool-call content for now")
  else
  let structured =
    List.exists
      (function
        | AReasoning { native_thinking; _ } -> is_thinking_content native_thinking
        | _ -> false)
      parts
  in
  let content = ref [] in
  let text = ref [] in
  let tool_calls = ref [] in
  List.iter
    (function
      | AText t ->
          if structured then
            content := obj [ ("type", str "text"); ("text", str t) ] :: !content
          else text := t :: !text
      | AReasoning { native_thinking; _ } ->
          if structured && is_thinking_content native_thinking then
            content := Option.get native_thinking :: !content
      | ATool_call call -> tool_calls := lower_tool_call normalize call :: !tool_calls
      | AMedia _ -> ())
    parts;
  let fields =
    [
      ("role", str "assistant");
      ( "content",
        if structured then Message.Array (List.rev !content)
        else str (String.concat "" (List.rev !text)) );
    ]
  in
  let fields =
    if !tool_calls = [] then fields
    else fields @ [ ("tool_calls", Message.Array (List.rev !tool_calls)) ]
  in
  Ok (obj fields)

let lower_tool_results normalize results =
  map_result
    (fun result ->
      let base content =
        obj
          [
            ("role", str "tool");
            ("tool_call_id", str (normalize result.id));
            ("name", str result.name);
            ("content", content);
          ]
      in
      match result.result with
      | `Json value -> Ok (base (str (Provider_openai.json_to_string value)))
      | `Content items -> (
          match
            map_result
              (function
                | CText text ->
                    Ok (obj [ ("type", str "text"); ("text", str text) ])
                | CFile { mime; uri; _ } ->
                    lower_media (media_of_tool_file ~mime ~uri))
              items
          with
          | Error e -> Error e
          | Ok content ->
              let has_media =
                List.exists (function CFile _ -> true | CText _ -> false) items
              in
              if has_media then Ok (base (Message.Array content))
              else
                Ok
                  (base
                     (str
                        (String.concat ""
                           (List.filter_map
                              (function CText text -> Some text | CFile _ -> None)
                              items))))))
    results

let wrap_system_update text =
  let buf = Buffer.create (String.length text) in
  String.iter
    (function
      | '&' -> Buffer.add_string buf "&amp;"
      | '<' -> Buffer.add_string buf "&lt;"
      | '>' -> Buffer.add_string buf "&gt;"
      | c -> Buffer.add_char buf c)
    text;
  "<system-update>\n" ^ Buffer.contents buf ^ "\n</system-update>"

let lower_messages request =
  let normalize = tool_id_normalizer (history_tool_ids request.messages) in
  let initial =
    match request.system with
    | [] -> []
    | [ single ] -> [ obj [ ("role", str "system"); ("content", str single) ] ]
    | many ->
        [
          obj
            [
              ("role", str "system");
              ( "content",
                Message.Array
                  (List.map
                     (fun text -> obj [ ("type", str "text"); ("text", str text) ])
                     many) );
            ];
        ]
  in
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | System text :: rest ->
        go
          (obj [ ("role", str "user"); ("content", str (wrap_system_update text)) ]
          :: acc)
          rest
    | User parts :: rest -> (
        match lower_user parts with
        | Error e -> Error e
        | Ok message -> go (message :: acc) rest)
    | Assistant parts :: rest ->
        let has_tool_calls =
          List.exists (function ATool_call _ -> true | _ -> false) parts
        in
        let has_native_thinking =
          List.exists
            (function
              | AReasoning { native_thinking; _ } ->
                  is_thinking_content native_thinking
              | _ -> false)
            parts
        in
        let text =
          String.concat ""
            (List.filter_map (function AText t -> Some t | _ -> None) parts)
        in
        if
          (not has_tool_calls) && (not has_native_thinking)
          && String.trim text = ""
          && not (List.exists (function AMedia _ -> true | _ -> false) parts)
        then go acc rest
        else
          (match lower_assistant normalize parts with
           | Ok message -> go (message :: acc) rest
           | Error e -> Error e)
    | Tool_results results :: rest -> (
        match lower_tool_results normalize results with
        | Error e -> Error e
        | Ok messages -> go (List.rev_append messages acc) rest)
  in
  match go (List.rev initial) request.messages with
  | Error e -> Error e
  | Ok messages -> (
      (* A trailing assistant message without tool calls is a prefix
         the model continues. *)
      match List.rev messages with
      | Message.Object fields :: rest
        when string_field "role" (Message.Object fields) = Some "assistant"
             && field "tool_calls" (Message.Object fields) = None ->
          Ok
            (List.rev
               (Message.Object (fields @ [ ("prefix", Message.Bool true) ])
               :: rest))
      | _ -> Ok messages)

let lower_tool (tool : tool) =
  (* mistral-chat.ts lowerTool: parameters is the input schema
     verbatim, empty object included. *)
  let parameters = tool.input_schema in
  obj
    [
      ("type", str "function");
      ( "function",
        obj
          [
            ("name", str tool.name);
            ("description", str tool.description);
            ("parameters", parameters);
            ("strict", Message.Bool false);
          ] );
    ]

let body request =
  if
    request.options.reasoning_effort <> None
    && request.options.prompt_mode_reasoning
  then
    Error
      (invalid_request
         "Mistral Chat reasoningEffort and promptMode provider options are \
          mutually exclusive")
  else
    match lower_messages request with
    | Error e -> Error e
    | Ok messages ->
        let tool_choice =
          Option.map
            (function
              | Provider_openai.Auto -> str "auto"
              | Provider_openai.None_choice -> str "none"
              | Provider_openai.Required -> str "any"
              | Provider_openai.Function name ->
                  obj
                    [
                      ("type", str "function");
                      ("function", obj [ ("name", str name) ]);
                    ])
            request.tool_choice
        in
        let sends_cache_key =
          (not request.cache_none) && request.cache_affinity <> Some false
        in
        let prompt_cache_key =
          if sends_cache_key then
            match request.options.prompt_cache_key with
            | Some _ as key -> key
            | None -> request.affinity
          else None
        in
        let parallel_tool_calls =
          match request.options.parallel_tool_calls with
          | Some _ as value -> value
          | None -> if request.disable_parallel_tool_use then Some false else None
        in
        let fields = [ ("model", str request.model); ("messages", Message.Array messages) ] in
        let fields =
          if request.tools = [] then fields
          else
            fields
            @ [ ("tools", Message.Array (List.map lower_tool request.tools)) ]
        in
        let fields =
          fields
          |> opt_field "tool_choice" tool_choice
          |> fun fields -> fields @ [ ("stream", Message.Bool true) ]
        in
        let fields =
          fields
          |> opt_field "max_tokens"
               (Option.map (fun v -> Message.Int v) request.max_tokens)
          |> opt_field "random_seed"
               (Option.map (fun v -> Message.Int v) request.seed)
          |> opt_field "temperature"
               (Option.map (fun v -> Message.Float v) request.temperature)
          |> opt_field "top_p" (Option.map (fun v -> Message.Float v) request.top_p)
          |> opt_field "frequency_penalty"
               (Option.map (fun v -> Message.Float v) request.frequency_penalty)
          |> opt_field "presence_penalty"
               (Option.map (fun v -> Message.Float v) request.presence_penalty)
          |> opt_field "stop"
               (Option.map
                  (fun stops -> Message.Array (List.map str stops))
                  request.stop)
          |> opt_field "prompt_cache_key" (Option.map str prompt_cache_key)
          |> opt_field "safe_prompt"
               (Option.map (fun v -> Message.Bool v) request.options.safe_prompt)
          |> opt_field "document_image_limit"
               (Option.map
                  (fun v -> Message.Float v)
                  request.options.document_image_limit)
          |> opt_field "document_page_limit"
               (Option.map
                  (fun v -> Message.Float v)
                  request.options.document_page_limit)
          |> opt_field "parallel_tool_calls"
               (Option.map (fun v -> Message.Bool v) parallel_tool_calls)
          |> opt_field "reasoning_effort"
               (Option.map str request.options.reasoning_effort)
        in
        let fields =
          if request.options.prompt_mode_reasoning then
            fields @ [ ("prompt_mode", str "reasoning") ]
          else fields
        in
        Ok (obj fields)

(* --- stream parser --- *)

let map_finish_reason = function
  | "stop" -> Turn.Stop
  | "length" | "model_length" -> Turn.Length
  | "tool_calls" -> Turn.Tool_calls
  | "content_filter" -> Turn.Content_filter
  | "error" | "network_error" -> Turn.Error
  | _ -> Turn.Unknown

let map_usage usage_json =
  match usage_json with
  | None | Some Message.Null -> None
  | Some usage ->
      let input = float_field "prompt_tokens" usage in
      let reported =
        match float_field "num_cached_tokens" usage with
        | Some _ as value -> value
        | None -> (
            match field "prompt_tokens_details" usage with
            | Some details -> (
                match float_field "cached_tokens" details with
                | Some _ as value -> value
                | None -> (
                    match field "prompt_token_details" usage with
                    | Some details -> float_field "cached_tokens" details
                    | None -> None))
            | None -> (
                match field "prompt_token_details" usage with
                | Some details -> float_field "cached_tokens" details
                | None -> None))
      in
      let cached =
        match (input, reported) with
        | Some input, Some reported ->
            Some (max 0. (min input reported))
        | _ -> None
      in
      let output = float_field "completion_tokens" usage in
      let total =
        match float_field "total_tokens" usage with
        | Some _ as total -> total
        | None -> (
            match (input, output) with
            | None, None -> None
            | _ ->
                Some
                  (Option.value input ~default:0.
                  +. Option.value output ~default:0.))
      in
      Some
        {
          Turn.empty_usage with
          inputTokens = input;
          outputTokens = output;
          nonCachedInputTokens =
            (match input with
             | None -> None
             | Some input ->
                 Some (max 0. (input -. Option.value cached ~default:0.)));
          cacheReadInputTokens = cached;
          totalTokens = total;
        }

type tool_key = Index of int | Key of string

type pending_tool = {
  id : string;
  name : string option;
  input : string;
  started : bool;
}

type active_content = {
  kind : [ `Text | `Reasoning ];
  id : string;
  thinking_fields : (string * Message.json) list;
  thinking_units : Message.json list;
}

type parser = {
  include_raw : bool;
  mutable tools : (tool_key * pending_tool) list;
  mutable pending_tools : (tool_key * pending_tool) list;
  tool_ids : (string, string) Hashtbl.t;
  used_tool_ids : (string, unit) Hashtbl.t;
  mutable completed_tools : Turn.event list;
  mutable latest_tool_key : tool_key option;
  mutable generated_tools : int;
  mutable active : active_content option;
  mutable next_content : int;
  mutable usage : Turn.usage option;
  mutable finish : Turn.finish_details option;
  mutable finished : bool;
}

let create_parser ?(include_raw = false) () =
  {
    include_raw;
    tools = [];
    pending_tools = [];
    tool_ids = Hashtbl.create 4;
    used_tool_ids = Hashtbl.create 4;
    completed_tools = [];
    latest_tool_key = None;
    generated_tools = 0;
    active = None;
    next_content = 0;
    usage = None;
    finish = None;
    finished = false;
  }

let thinking_units value =
  match value with
  | Some (Message.String text) ->
      [ obj [ ("type", str "text"); ("text", str text) ] ]
  | Some (Message.Array units) ->
      List.filter
        (function
          | Message.Object _ as unit ->
              (match field "type" unit with
               | None | Some (Message.String _) -> true
               | Some _ -> false)
              &&
              (match field "text" unit with
               | None | Some (Message.String _) -> true
               | Some _ -> false)
          | _ -> false)
        units
  | _ -> []

let thinking_text units =
  String.concat ""
    (List.filter_map (fun unit -> string_field "text" unit) units)

let close_active parser events =
  match parser.active with
  | None -> ()
  | Some active ->
      parser.active <- None;
      (match active.kind with
       | `Text ->
           events :=
             Turn.Text_end { id = active.id; text = None; native = None }
             :: !events
       | `Reasoning ->
           let thinking =
             Message.Object
               (List.filter
                  (fun (name, _) -> name <> "type" && name <> "thinking")
                  active.thinking_fields
               @ [
                   ("type", str "thinking");
                   ("thinking", Message.Array active.thinking_units);
                 ])
           in
           events :=
             Turn.Reasoning_end
               {
                 id = active.id;
                 text = Some (thinking_text active.thinking_units);
                 native = Some [ ("mistral", obj [ ("thinking", thinking) ]) ];
               }
             :: !events)

let append_text parser events text =
  if text <> "" then begin
    (match parser.active with
     | Some { kind = `Text; _ } -> ()
     | _ -> close_active parser events);
    let active =
      match parser.active with
      | Some active -> active
      | None ->
          let active =
            {
              kind = `Text;
              id = Printf.sprintf "text-%d" parser.next_content;
              thinking_fields = [];
              thinking_units = [];
            }
          in
          parser.next_content <- parser.next_content + 1;
          parser.active <- Some active;
          events :=
            Turn.Text_start { id = active.id; native = None } :: !events;
          active
    in
    events :=
      Turn.Text_delta { id = active.id; text; native = None } :: !events
  end

let append_thinking parser events part =
  (match parser.active with
   | Some { kind = `Reasoning; _ } -> ()
   | _ -> close_active parser events);
  let units = thinking_units (field "thinking" part) in
  let active =
    match parser.active with
    | Some active -> active
    | None ->
        let active =
          {
            kind = `Reasoning;
            id = Printf.sprintf "reasoning-%d" parser.next_content;
            thinking_fields = [];
            thinking_units = [];
          }
        in
        parser.next_content <- parser.next_content + 1;
        active
  in
  let part_fields =
    match part with Message.Object fields -> fields | _ -> []
  in
  (* Later part fields overwrite earlier ones; native units stay out
     of streamed events until the block completes. *)
  let thinking_fields =
    List.fold_left
      (fun acc (name, value) ->
        if name = "thinking" then acc
        else (name, value) :: List.remove_assoc name acc)
      active.thinking_fields part_fields
  in
  let active =
    {
      active with
      thinking_fields;
      thinking_units = active.thinking_units @ units;
    }
  in
  let is_new = parser.active = None in
  parser.active <- Some active;
  if is_new then
    events :=
      Turn.Reasoning_start { id = active.id; native = None } :: !events;
  let text = thinking_text units in
  if text <> "" then
    events :=
      Turn.Reasoning_delta { id = active.id; text; native = None } :: !events

let append_content parser events content =
  match content with
  | Message.String text -> append_text parser events text
  | Message.Array parts ->
      List.iter
        (fun part ->
          match string_field "type" part with
          | Some "text" ->
              append_text parser events
                (Option.value (string_field "text" part) ~default:"")
          | Some "thinking" -> append_thinking parser events part
          | _ -> close_active parser events)
        parts
  | _ -> ()

let normalize_stream_tool_id parser source =
  if valid_tool_id source then begin
    Hashtbl.replace parser.used_tool_ids source ();
    source
  end
  else
    match Hashtbl.find_opt parser.tool_ids source with
    | Some previous -> previous
    | None ->
        let attempt = ref 0 in
        let id = ref (hash_tool_id source) in
        while Hashtbl.mem parser.used_tool_ids !id do
          incr attempt;
          id := hash_tool_id (Printf.sprintf "%s:%d" source !attempt)
        done;
        Hashtbl.replace parser.tool_ids source !id;
        Hashtbl.replace parser.used_tool_ids !id ();
        !id

let trim value =
  let n = String.length value in
  let rec first i =
    if i < n && (value.[i] = ' ' || value.[i] = '\t' || value.[i] = '\n' || value.[i] = '\r')
    then first (i + 1)
    else i
  in
  let rec last i =
    if i > 0
       && (value.[i - 1] = ' ' || value.[i - 1] = '\t' || value.[i - 1] = '\n'
          || value.[i - 1] = '\r')
    then last (i - 1)
    else i
  in
  let a = first 0 and b = last n in
  if b <= a then "" else String.sub value a (b - a)

let tool_delta_text delta =
  match field "function" delta with
  | Some fn -> (
      match field "arguments" fn with
      | Some (Message.String text) -> text
      | Some (Message.Object _ as value) -> Provider_openai.json_to_string value
      | _ -> "")
  | None -> ""

let append_tools parser events deltas =
  if deltas <> [] then begin
    close_active parser events;
    List.iteri
      (fun position delta ->
        let wire_id =
          match string_field "id" delta with
          | Some id ->
              let id = trim id in
              if id = "" || id = "null" then None else Some id
          | None -> None
        in
        let key =
          match Provider_openai.int_field "index" delta with
          | Some index -> Index index
          | None -> (
              match wire_id with
              | Some id -> Key ("id:" ^ id)
              | None ->
                  if List.length deltas > 1 then
                    Key (Printf.sprintf "position:%d" position)
                  else
                    Option.value parser.latest_tool_key
                      ~default:(Key (Printf.sprintf "missing:%d" parser.generated_tools)))
        in
        let existing = List.assoc_opt key parser.tools in
        let pending = List.assoc_opt key parser.pending_tools in
        let id =
          match (existing, pending) with
          | Some tool, _ -> tool.id
          | None, Some tool -> tool.id
          | None, None ->
              let source =
                match wire_id with
                | Some id -> id
                | None ->
                    "generated:"
                    ^ (match key with
                       | Index index -> string_of_int index
                       | Key key -> key)
              in
              normalize_stream_tool_id parser source
        in
        let delta_name =
          match field "function" delta with
          | Some fn -> (
              match string_field "name" fn with
              | Some name ->
                  let name = trim name in
                  if name = "" then None else Some name
              | None -> None)
          | None -> None
        in
        let name =
          match (existing, pending) with
          | Some { name = Some _ as name; _ }, _ -> name
          | _, Some { name = Some _ as name; _ } -> name
          | _ -> delta_name
        in
        let text =
          (match pending with Some tool -> tool.input | None -> "")
          ^ tool_delta_text delta
        in
        match name with
        | None ->
            parser.pending_tools <-
              (key, { id; name = None; input = text; started = false })
              :: List.remove_assoc key parser.pending_tools;
            parser.latest_tool_key <- Some key;
            if wire_id = None && pending = None then
              parser.generated_tools <- parser.generated_tools + 1
        | Some name ->
            let previous_input =
              match existing with Some tool -> tool.input | None -> ""
            in
            let full_input = previous_input ^ text in
            let delta_text = text in
            (match existing with
             | None ->
                 events :=
                   Turn.Tool_input_start
                     {
                       id;
                       name;
                       namespace = None;
                       providerExecuted = None;
                       native = None;
                     }
                   :: !events
             | Some _ -> ());
            if delta_text <> "" then
              events :=
                Turn.Tool_input_delta
                  { id; name; namespace = None; text = delta_text }
                :: !events;
            parser.tools <-
              (key, { id; name = Some name; input = full_input; started = true })
              :: List.remove_assoc key parser.tools;
            parser.pending_tools <- List.remove_assoc key parser.pending_tools;
            parser.latest_tool_key <- Some key;
            if wire_id = None && existing = None && pending = None then
              parser.generated_tools <- parser.generated_tools + 1)
      deltas
  end

let finish_tool_events tool =
  let name = Option.value tool.name ~default:"" in
  let parsed =
    if String.trim tool.input = "" then Some (Message.Object [])
    else Stream.Json.parse_opt tool.input
  in
  let call =
    match parsed with
    | Some input ->
        Turn.Tool_call
          {
            id = tool.id;
            name;
            namespace = None;
            input;
            providerExecuted = None;
            native = None;
          }
    | None ->
        Turn.Tool_input_error
          { id = tool.id; name; namespace = None; raw = tool.input }
  in
  [
    Turn.Tool_input_end { id = tool.id; name; namespace = None; native = None };
    call;
  ]

let has_late_content json =
  let delta =
    match field "choices" json with
    | Some (Message.Array (first :: _)) -> field "delta" first
    | _ -> None
  in
  match delta with
  | None -> false
  | Some delta -> (
      (match field "content" delta with
       | Some (Message.String text) -> text <> ""
       | Some (Message.Array parts) -> parts <> []
       | _ -> false)
      ||
      match field "tool_calls" delta with
      | Some (Message.Array calls) ->
          List.exists
            (fun call ->
              (* hasLateContent: Boolean(id)/Boolean(name);
                 arguments counts only when present and non-null
                 (optionalNull). *)
              (match string_field "id" call with
               | Some id -> id <> ""
               | None -> false)
              ||
              match field "function" call with
              | Some fn ->
                  (match string_field "name" fn with
                   | Some name -> name <> ""
                   | None -> false)
                  || (match field "arguments" fn with
                      | Some Message.Null | None -> false
                      | Some _ -> true)
              | None -> false)
            calls
      | _ -> false)

let event_error message json : error =
  {
    Provider_openai.message;
    problem = "invalid-output";
    status = None;
    code = None; retry_after_ms = None; body = None; http = None; cause = None;
  }
  |> fun e -> ignore json; e

let step_inner parser payload =
  if payload = "[DONE]" then Ok []
  else
    match Stream.Json.parse_opt payload with
    | None ->
        Error
          {
            Provider_openai.message = "Invalid mistral-chat stream event";
            problem = "unknown";
            status = None;
            code = None; retry_after_ms = None; body = None; http = None; cause = None;
          }
    | Some json -> (
        match field "error" json with
        | Some (Message.Object _ as error_json) ->
            let message =
              Option.value (string_field "message" error_json) ~default:""
            in
            let status =
              match field "code" error_json with
              | Some (Message.Int code) -> Some code
              | Some (Message.Float code) -> Some (int_of_float code)
              | _ -> None
            in
            Error (Provider_openai.classify ~message ?status ~raw_body:payload ())
        | Some Message.Null | None -> (
            let usage =
              match map_usage (field "usage" json) with
              | Some _ as usage -> usage
              | None -> parser.usage
            in
            parser.usage <- usage;
            if parser.finish <> None then
              if has_late_content json then
                Error
                  (event_error
                     "Mistral Chat received content after the finish reason"
                     json)
              else Ok []
            else
              let choice =
                match field "choices" json with
                | Some (Message.Array (first :: _)) -> Some first
                | _ -> None
              in
              let events = ref [] in
              (match choice with
               | Some choice -> (
                   match field "delta" choice with
                   | Some delta ->
                       (match field "content" delta with
                        | Some (Message.Null) | None -> ()
                        | Some content -> append_content parser events content);
                       (match field "tool_calls" delta with
                        | Some (Message.Array deltas) ->
                            append_tools parser events deltas
                        | _ -> ())
                   | None -> ())
               | None -> ());
              let raw_finish =
                Option.bind choice (fun choice ->
                    string_field "finish_reason" choice)
              in
              match raw_finish with
              | None -> Ok (List.rev !events)
              | Some raw ->
                  let reason = map_finish_reason raw in
                  if reason = Turn.Error then
                    Error
                      {
                        Provider_openai.message =
                          Printf.sprintf "Mistral Chat stopped with %s" raw;
                        problem =
                          (if raw = "network_error" then "internal"
                           else "unknown");
                        status = None;
                        code = None; retry_after_ms = None; body = None; http = None; cause = None;
                      }
                  else
                    let incomplete =
                      reason = Turn.Length || reason = Turn.Content_filter
                    in
                    if (not incomplete) && parser.pending_tools <> [] then
                      Error
                        (event_error
                           "Mistral Chat tool call delta is missing a name"
                           json)
                    else begin
                      if (not incomplete) && parser.tools <> [] then begin
                        let ordered =
                          List.sort
                            (fun (a, _) (b, _) ->
                              match (a, b) with
                              | Index x, Index y -> compare x y
                              | _ -> 0)
                            (List.rev parser.tools)
                        in
                        parser.completed_tools <-
                          List.concat_map
                            (fun (_, tool) -> finish_tool_events tool)
                            ordered;
                        parser.tools <- []
                      end;
                      parser.finish <-
                        Some { Turn.reason; detail = None; raw = Some raw };
                      Ok (List.rev !events)
                    end)
        | Some _ ->
            Error
              {
                Provider_openai.message = "Invalid mistral-chat stream event";
                problem = "invalid-output";
                status = None;
                code = None; retry_after_ms = None; body = Some payload; http = None; cause = None;
              })

let finish_events parser =
  match parser.finish with
  | None ->
      Error
        {
          Provider_openai.message = "Mistral Chat stream ended without finish_reason";
          problem = "incomplete-stream";
          status = None;
          code = None; retry_after_ms = None; body = None; http = None; cause = None;
        }
  | Some finish ->
      let events = ref [] in
      close_active parser events;
      let events = List.rev !events @ parser.completed_tools in
      let reason =
        if
          finish.reason = Turn.Stop
          && List.exists
               (function Turn.Tool_call _ -> true | _ -> false)
               parser.completed_tools
        then Turn.Tool_calls
        else finish.reason
      in
      parser.finished <- true;
      Ok
        (events
        @ [
            Turn.Finish
              {
                finish = { finish with reason };
                usage = parser.usage;
                native = None;
              };
          ])

let step parser payload =
  Turn.with_raw parser.include_raw payload (step_inner parser payload)

let parse_sse ?include_raw body =
  let parser = create_parser ?include_raw () in
  let payloads =
    String.split_on_char '\n' body
    |> List.filter_map (fun line ->
           let line = trim line in
           if starts_with "data:" line then
             Some (trim (String.sub line 5 (String.length line - 5)))
           else None)
  in
  let rec go acc = function
    | [] -> (
        match finish_events parser with
        | Ok events -> Ok (acc @ events)
        | Error e -> Error e)
    | payload :: rest -> (
        match step parser payload with
        | Ok events -> go (acc @ events) rest
        | Error e -> Error e)
  in
  go [] payloads
