(* Permission stub: request/source/reply types,
   reply_to_string and metadata_json_of_request copied from
   lib/permission.ml; the event hook is the real ref seam. *)
type reply = Once | Always | Reject

let reply_to_string = function
  | Once -> "once"
  | Always -> "always"
  | Reject -> "reject"

type source = { message_id : string; id : string }

type request = {
  id : string;
  session_id : string;
  action : string;
  resources : string list;
  save : string list option;
  source : source option;
  message : string option;
  required : bool;
  metadata : (string * string) list;
  metadata_json : (string * Message.json) list option;
  tool_name : string option;
  tool_input : Message.json option;
  scope : string option;
  files : Message.json option;
}

let make_request id session_id action =
  {
    id;
    session_id;
    action;
    resources = [];
    save = None;
    source = None;
    message = None;
    required = false;
    metadata = [];
    metadata_json = None;
    tool_name = None;
    tool_input = None;
    scope = None;
    files = None;
  }

let rec json_of_message : Message.json -> Json.t = function
  | Message.Null -> Json.Null
  | Message.Bool value -> Json.Bool value
  | Message.Int value -> Json.Number (string_of_int value)
  | Message.Float value -> Json.Number (Printf.sprintf "%g" value)
  | Message.String text -> Json.String text
  | Message.Array items -> Json.Array (List.map json_of_message items)
  | Message.Object fields ->
      Json.Object
        (List.map (fun (key, value) -> (key, json_of_message value)) fields)

let metadata_json_fields metadata =
  List.map (fun (key, value) -> (key, json_of_message value)) metadata

let metadata_json_of_request request =
  (match request.metadata_json with
   | Some entries -> metadata_json_fields entries
   | None ->
       List.map
         (fun (key, value) ->
           ( key,
             if
               request.action = "webfetch" && key = "timeout"
               && float_of_string_opt value <> None
             then Json.Number value
             else Json.String value ))
         request.metadata)
  @ (match request.files with
     | Some files -> [ ("files", json_of_message files) ]
     | None -> [])

type event =
  | Asked of request
  | Replied of { session_id : string; request_id : string; reply : reply }

let event_hook : (event -> unit) ref = ref (fun _ -> ())

let set_event_hook hook =
  Host_log.add "hook permission";
  event_hook := hook

let emit_event event = try !event_hook event with _ -> ()
