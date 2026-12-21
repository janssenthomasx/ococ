type info_input = { session : Session.t; project_id : string; directory : string }
let info_json input = Json.Object [("id", Json.String input.session.id); ("projectID", Json.String input.project_id); ("location", Json.Object [("directory", Json.String input.directory)])]
let rec message_json_of_json = function
  | Json.Null -> Message.Null | Json.Bool b -> Message.Bool b
  | Json.Number n -> (match int_of_string_opt n with Some i -> Message.Int i | None -> Message.Float (float_of_string n))
  | Json.String s -> Message.String s
  | Json.Array items -> Message.Array (List.map message_json_of_json items)
  | Json.Object fields -> Message.Object (List.map (fun (k,v) -> (k, message_json_of_json v)) fields)
let rec json_of_message_json = function
  | Message.Null -> Json.Null | Message.Bool b -> Json.Bool b
  | Message.Int i -> Json.Number (string_of_int i) | Message.Float f -> Json.Number (string_of_float f)
  | Message.String s -> Json.String s
  | Message.Array items -> Json.Array (List.map json_of_message_json items)
  | Message.Object fields -> Json.Object (List.map (fun (k,v) -> (k, json_of_message_json v)) fields)
type import_result = Imported of string | Already_exists
let import_into ~directory:_ ~project_id:_ _store _payload = Ok Already_exists
let is_settled _message = true
let sanitize_message message = message
type format = Table | Json
let list_output _format _entries = ""
let list _store ~project_id:_ ~directory:_ ?max_count:_ ~format:_ () = ""
let delete _store _id = Error ""
let format_updated _updated = ""
let export_by_id _store ~project_id:_ ~directory:_ ~sanitize:_ _id = Error ""
let export_no_id_error = ""
let import_output _result = ""
