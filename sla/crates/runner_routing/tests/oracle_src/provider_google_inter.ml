(* Scripted-face Provider_google_inter. *)
let google_adapter = "google-interactions"
let google_default_base_url = "https://generativelanguage.googleapis.com/v1beta"
let google_path = "/interactions"

let google_native_keys =
  [ "previousInteractionId"; "store"; "thinkingLevel"; "thinkingSummaries";
    "serviceTier"; "safetySettings" ]

let continuation_status = "requires_continuation"
let max_stream_reconnects_without_progress = 3

type error = {
  message : string;
  problem : string;
  status : int option;
  code : string option;
  retry_after_ms : int option;
  body : string option;
  http : Provider_error.http_context option;
  cause : string option;
}

let make_error ~message ~problem ?status ?code ?retry_after_ms ?body ?http
    ?cause () =
  { message; problem; status; code; retry_after_ms; body; http; cause }

let event_error route message body =
  Rrlog.logf "call.google.event_error route=%s message=%s body=%s"
    (Rrlog.esc route) (Rrlog.esc message) (Rrlog.esc body);
  make_error ~message ~problem:"invalid-output" ~body ()

type tool = {
  name : string;
  description : string;
  input_schema : Message.json;
  native : Message.json option;
}

let tool ?native ~name ~description input_schema =
  Rrlog.logf "call.google.tool name=%s description=%s schema=%s native=%s"
    (Rrlog.esc name) (Rrlog.esc description) (Rrlog.json_s input_schema)
    (Rrlog.json_opt_s native);
  { name; description; input_schema; native }

let show_tool t =
  "tool:" ^ Rrlog.esc t.name ^ ":" ^ Rrlog.esc t.description ^ ":"
  ^ Rrlog.json_s t.input_schema ^ ":" ^ Rrlog.json_opt_s t.native

type media = {
  kind : string;
  media_type : string;
  data : string option;
  filename : string option;
}

let media_of_asset ?filename (asset : Ai_core.Media.asset) =
  Rrlog.logf "call.google.media_of_asset filename=%s media_type=%s data=%s"
    (Rrlog.opt_s filename) (Rrlog.esc asset.media_type)
    (Rrlog.esc asset.data);
  let kind =
    match String.index_opt asset.media_type '/' with
    | Some i -> String.sub asset.media_type 0 i
    | None -> asset.media_type
  in
  { kind; media_type = asset.media_type; data = Some asset.data; filename }

let show_media m =
  "media:" ^ Rrlog.esc m.kind ^ ":" ^ Rrlog.esc m.media_type ^ ":"
  ^ Rrlog.opt_s m.data ^ ":" ^ Rrlog.opt_s m.filename

type content = Text_content of string | Media_content of media

let show_content = function
  | Text_content text -> "text:" ^ Rrlog.esc text
  | Media_content m -> show_media m

type tool_result =
  | Text_result of string
  | Error_result of string
  | Content_result of content list

let show_tool_result = function
  | Text_result text -> "text_result:" ^ Rrlog.esc text
  | Error_result text -> "error_result:" ^ Rrlog.esc text
  | Content_result parts ->
      "content_result:[" ^ String.concat "," (List.map show_content parts) ^ "]"

type part =
  | Text_part of string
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

let show_part = function
  | Text_part text -> "text_part:" ^ Rrlog.esc text
  | Reasoning_part { text; signature } ->
      "reasoning_part:" ^ Rrlog.esc text ^ ":" ^ Rrlog.opt_s signature
  | Tool_call_part { id; name; input; signature } ->
      "tool_call_part:" ^ Rrlog.esc id ^ ":" ^ Rrlog.esc name ^ ":"
      ^ Rrlog.json_s input ^ ":" ^ Rrlog.opt_s signature
  | Tool_result_part { id; name; result; provider_executed; native_item } ->
      "tool_result_part:" ^ Rrlog.esc id ^ ":" ^ Rrlog.esc name ^ ":"
      ^ show_tool_result result ^ ":" ^ Rrlog.bool_s provider_executed ^ ":"
      ^ Rrlog.json_opt_s native_item

type message =
  | System of string
  | User of content list
  | Assistant of part list
  | Tool of part list

let show_message = function
  | System text -> "system:" ^ Rrlog.esc text
  | User parts ->
      "user:[" ^ String.concat "," (List.map show_content parts) ^ "]"
  | Assistant parts ->
      "assistant:[" ^ String.concat "," (List.map show_part parts) ^ "]"
  | Tool parts ->
      "tool:[" ^ String.concat "," (List.map show_part parts) ^ "]"

let messages_s messages =
  String.concat "," (List.map show_message messages)

let user_of_canonical parts =
  Rrlog.logf "call.google.user_of_canonical parts=[%s]"
    (Ai_core.Content_part.list_s parts);
  User
    (List.map
       (function
         | Ai_core.Content_part.Text text -> Text_content text
         | Ai_core.Content_part.Media { asset; filename; _ } ->
             Media_content (media_of_asset ?filename asset))
       parts)

let user_text text =
  Rrlog.logf "call.google.user_text text=%s" (Rrlog.esc text);
  User [ Text_content text ]

let system_text text =
  Rrlog.logf "call.google.system_text text=%s" (Rrlog.esc text);
  System text

type google_options = {
  previous_interaction_id : string option;
  store : bool option;
  thinking_level : string option;
  thinking_summaries : string option;
  service_tier : string option;
  safety_settings : (string * string) list option;
}

type google_request = {
  provider : string;
  model : string;
  system : string list;
  messages : message list;
  tools : tool list;
  max_tokens : int option;
  temperature : float option;
  top_p : float option;
  top_k : int option;
  frequency_penalty : float option;
  presence_penalty : float option;
  seed : int option;
  stop : string list option;
  system_updates : bool;
  options : google_options;
}

let default_google_request ~provider ~model messages =
  {
    provider;
    model;
    system = [];
    messages;
    tools = [];
    max_tokens = None;
    temperature = None;
    top_p = None;
    top_k = None;
    frequency_penalty = None;
    presence_penalty = None;
    seed = None;
    stop = None;
    system_updates = false;
    options =
      {
        previous_interaction_id = None;
        store = None;
        thinking_level = None;
        thinking_summaries = None;
        service_tier = None;
        safety_settings = None;
      };
  }

let show_request r =
  "provider=" ^ Rrlog.esc r.provider ^ " model=" ^ Rrlog.esc r.model
  ^ " system=[" ^ Rrlog.list_s r.system ^ "] messages=["
  ^ messages_s r.messages ^ "] tools=["
  ^ String.concat "," (List.map show_tool r.tools)
  ^ "] max_tokens=" ^ Rrlog.int_opt_s r.max_tokens ^ " temperature="
  ^ Rrlog.float_opt_s r.temperature ^ " top_p=" ^ Rrlog.float_opt_s r.top_p
  ^ " top_k=" ^ Rrlog.int_opt_s r.top_k ^ " frequency_penalty="
  ^ Rrlog.float_opt_s r.frequency_penalty ^ " presence_penalty="
  ^ Rrlog.float_opt_s r.presence_penalty ^ " seed="
  ^ Rrlog.int_opt_s r.seed ^ " stop="
  ^ (match r.stop with None -> "-" | Some s -> Rrlog.list_s s)
  ^ " system_updates=" ^ Rrlog.bool_s r.system_updates
  ^ " options={previous_interaction_id="
  ^ Rrlog.opt_s r.options.previous_interaction_id ^ " store="
  ^ Rrlog.bool_opt_s r.options.store ^ " thinking_level="
  ^ Rrlog.opt_s r.options.thinking_level ^ " thinking_summaries="
  ^ Rrlog.opt_s r.options.thinking_summaries ^ " service_tier="
  ^ Rrlog.opt_s r.options.service_tier ^ " safety_settings="
  ^ (match r.options.safety_settings with
     | None -> "-"
     | Some pairs -> Rrlog.pairs_s pairs)
  ^ "}"

let google_body request =
  Rrlog.logf "call.body.google %s" (show_request request);
  match Rrlog.pop "body.google" with
  | Some item when Rrlog.starts_with "error:" item ->
      let rest = Rrlog.drop_prefix "error:" item in
      Error
        (make_error ~message:(Rrlog.field rest 1)
           ~problem:(Rrlog.field rest 0) ())
  | Some item -> (
      match Rrlog.parse_message_json item with
      | Some body -> Ok body
      | None -> Ok (Rrlog.default_body "google" request.model))
  | None -> Ok (Rrlog.default_body "google" request.model)

type parser = {
  metadata_key : string;
  route : string;
  include_raw : bool;
  mutable finished : bool;
}

let create_google_parser ?(metadata_key = "google") ?route
    ?(include_raw = false) () =
  let route = Option.value route ~default:google_adapter in
  Rrlog.logf
    "call.parser.google.create metadata_key=%s route=%s include_raw=%s"
    (Rrlog.esc metadata_key) (Rrlog.esc route) (Rrlog.bool_s include_raw);
  { metadata_key; route; include_raw; finished = false }

let google_step parser payload =
  Rrlog.logf "call.parser.google.step payload=%s" (Rrlog.esc payload);
  let events, error, fin =
    Turn.scripted_step "step.google" [ Turn.Named ("chunk:" ^ payload) ]
  in
  if fin then parser.finished <- true;
  match error with
  | Some (problem, message, status) ->
      Error (make_error ~message ~problem ?status ())
  | None -> Ok events

let google_next_request parser =
  Rrlog.logf "call.parser.google.next_request finished=%s"
    (Rrlog.bool_s parser.finished);
  let events, _error, _fin = Turn.scripted_step "next.google" [] in
  events
