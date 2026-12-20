let rec message_json_of_json = function
  | Json.Null -> Message.Null
  | Json.Bool flag -> Message.Bool flag
  | Json.Number text -> (
      match int_of_string_opt text with
      | Some n -> Message.Int n
      | None -> (
          match float_of_string_opt text with
          | Some f -> Message.Float f
          | None -> Message.String text))
  | Json.String text -> Message.String text
  | Json.Array items -> Message.Array (List.map message_json_of_json items)
  | Json.Object fields ->
      Message.Object
        (List.map
           (fun (name, value) -> (name, message_json_of_json value))
           fields)

let rec json_of_message_json = function
  | Message.Null -> Json.Null
  | Message.Bool flag -> Json.Bool flag
  | Message.Int n -> Json.Number (string_of_int n)
  | Message.Float f -> Json.Number (Printf.sprintf "%g" f)
  | Message.String text -> Json.String text
  | Message.Array items -> Json.Array (List.map json_of_message_json items)
  | Message.Object fields ->
      Json.Object
        (List.map
           (fun (name, value) -> (name, json_of_message_json value))
           fields)
