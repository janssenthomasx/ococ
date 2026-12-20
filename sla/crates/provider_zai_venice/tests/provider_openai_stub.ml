(* Closure face of lib/provider_openai.ml reached by
   lib/provider_zai_venice.ml. Verbatim: obj/str/opt_field/
   field/string_field/int_field/json_to_string (lines 164-206;
   Json.to_string for strings is lib/json.ml escape_into
   verbatim). Host-injected modeling (AD1/AD3/AD4): body returns
   the injected request.base, lower_message is the identity over
   pre-lowered Message.json messages, classify sets only
   message/problem/body, and the stream parser is scripted by
   the oracle (step echoes the rewritten payload as a text-delta
   carrying the metadata key, then the scripted events;
   finish_events returns the scripted result and sets finished
   on success like the original; parse_sse echoes metadata key,
   include_raw and the Stream.parse_all payloads as one raw
   event). *)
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

type tool_call = {
  id : string;
  name : string;
  input : Message.json;
  native : (string * Message.json) list option;
}

type message = Message.json

type request = {
  model : string;
  tools : unit list;
  max_tokens : int option;
  base : Message.json;
}

let body request = request.base
let lower_message ?(custom = []) ?(groq = false) message =
  ignore (custom, groq);
  message

let obj fields = Message.Object fields
let str s = Message.String s

let opt_field name value fields =
  match value with None -> fields | Some v -> fields @ [ (name, v) ]

let escape_into buf s =
  Buffer.add_char buf '"';
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | '\b' -> Buffer.add_string buf "\\b"
      | '\012' -> Buffer.add_string buf "\\f"
      | c when Char.code c < 0x20 ->
          Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.add_char buf '"'

let string_to_string s =
  let buf = Buffer.create 32 in
  escape_into buf s;
  Buffer.contents buf

let rec json_to_string = function
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int i -> string_of_int i
  | Message.Float f ->
      if Float.is_integer f then Printf.sprintf "%.1f" f
      else Printf.sprintf "%g" f
  | Message.String s -> string_to_string s
  | Message.Array items ->
      "[" ^ String.concat "," (List.map json_to_string items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ","
          (List.map
             (fun (k, v) -> string_to_string k ^ ":" ^ json_to_string v)
             fields)
      ^ "}"

let field name = function
  | Message.Object fields -> List.assoc_opt name fields
  | _ -> None

let string_field name json =
  match field name json with Some (Message.String s) -> Some s | _ -> None

let int_field name json =
  match field name json with
  | Some (Message.Int i) -> Some i
  | Some (Message.Float f) -> Some (int_of_float f)
  | _ -> None

let classify ~message ?status ?code ?raw_body ?url ?headers ?retry_after_ms
    ?cause () =
  ignore (status, code, url, headers, retry_after_ms, cause);
  {
    message;
    problem = "unknown";
    status = None;
    code = None;
    retry_after_ms = None;
    body = raw_body;
    http = None;
    cause = None;
  }

type tool_state = { mutable id : string option }

type step_script = {
  is_error : bool;
  error : error;
  events : Turn.event list;
  set_reasoning_open : int;
  set_finished : int;
  add_tools : (int * string option) list;
}

let empty_error =
  {
    message = "";
    problem = "";
    status = None;
    code = None;
    retry_after_ms = None;
    body = None;
    http = None;
    cause = None;
  }

let default_script =
  {
    is_error = false;
    error = empty_error;
    events = [];
    set_reasoning_open = -1;
    set_finished = -1;
    add_tools = [];
  }

let step_scripts : step_script list ref = ref []
let finish_script : (Turn.event list, error) result ref = ref (Ok [])

type parser = {
  metadata_key : string;
  mutable reasoning_open : bool;
  tools : (int, tool_state) Hashtbl.t;
  mutable finished : bool;
  mutable step_pos : int;
}

let create_parser ?(metadata_key = "openai") ?(require_finish_reason = true)
    ?(include_raw = false) ?(custom_tools = []) () =
  ignore (require_finish_reason, include_raw, custom_tools);
  {
    metadata_key;
    reasoning_open = false;
    tools = Hashtbl.create 4;
    finished = false;
    step_pos = 0;
  }

let step parser payload =
  let script =
    match List.nth_opt !step_scripts parser.step_pos with
    | Some s -> s
    | None -> default_script
  in
  parser.step_pos <- parser.step_pos + 1;
  if script.set_reasoning_open >= 0 then
    parser.reasoning_open <- script.set_reasoning_open = 1;
  if script.set_finished >= 0 then
    parser.finished <- script.set_finished = 1;
  List.iter
    (fun (index, id) -> Hashtbl.replace parser.tools index { id })
    script.add_tools;
  if script.is_error then Error script.error
  else
    Ok
      (Turn.Text_delta
         {
           id = "shared";
           text = payload;
           native =
             Some [ ("metadataKey", Message.String parser.metadata_key) ];
         }
      :: script.events)

let finish_events parser =
  match !finish_script with
  | Ok events ->
      parser.finished <- true;
      Ok events
  | Error e -> Error e

let parse_sse ?metadata_key ?require_finish_reason ?include_raw ?custom_tools
    body =
  ignore (require_finish_reason, custom_tools);
  let payloads = Stream.parse_all ~include_done:true body in
  Ok
    [
      Turn.Raw
        (Message.Object
           [
             ( "metadataKey",
               Message.String (Option.value metadata_key ~default:"openai") );
             ( "includeRaw",
               Message.Bool (Option.value include_raw ~default:false) );
             ( "payloads",
               Message.Array (List.map (fun p -> Message.String p) payloads) );
           ]);
    ]
