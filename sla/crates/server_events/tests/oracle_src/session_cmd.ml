(* Session_cmd stub: json_of_message_json copied from
   lib/session_cmd.ml. *)
let rec json_of_message_json = function
  | Message.Null -> Json.Null
  | Message.Bool b -> Json.Bool b
  | Message.Int i -> Json.Number (string_of_int i)
  | Message.Float f ->
      Json.Number
        (if Float.is_integer f then Printf.sprintf "%.0f" f
         else Printf.sprintf "%g" f)
  | Message.String s -> Json.String s
  | Message.Array items -> Json.Array (List.map json_of_message_json items)
  | Message.Object fields ->
      Json.Object
        (List.map (fun (k, v) -> (k, json_of_message_json v)) fields)
