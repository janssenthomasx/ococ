(* Stub face for lib/message_json.ml: the codec surface
   lib/sqlite_store.ml uses over the collapsed Message shape.
   json_to_string / escape mirror write_json verbatim;
   json_of_string parses via real Json.parse and converts
   (Number -> Int when integer-valued in range, else Float;
   error text is Json.error_to_string). to_json/of_json and the
   assistant_content/model_ref codecs keep the field names and
   order sqlite_store observes (id/type/text/agent/model/
   content, part type/text/name). *)

let escape_string buf s =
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

let rec write_json buffer = function
  | Message.Null -> Buffer.add_string buffer "null"
  | Message.Bool b -> Buffer.add_string buffer (if b then "true" else "false")
  | Message.Int i -> Buffer.add_string buffer (string_of_int i)
  | Message.Float f ->
      if Float.is_integer f && Float.abs f < 1e15 then
        Buffer.add_string buffer (Printf.sprintf "%.1f" f)
      else Buffer.add_string buffer (Printf.sprintf "%.17g" f)
  | Message.String s -> escape_string buffer s
  | Message.Array items ->
      Buffer.add_char buffer '[';
      List.iteri
        (fun i item ->
          if i > 0 then Buffer.add_char buffer ',';
          write_json buffer item)
        items;
      Buffer.add_char buffer ']'
  | Message.Object fields ->
      Buffer.add_char buffer '{';
      List.iteri
        (fun i (name, value) ->
          if i > 0 then Buffer.add_char buffer ',';
          escape_string buffer name;
          Buffer.add_char buffer ':';
          write_json buffer value)
        fields;
      Buffer.add_char buffer '}'

let json_to_string value =
  let buffer = Buffer.create 256 in
  write_json buffer value;
  Buffer.contents buffer

let rec of_json_t = function
  | Json.Null -> Message.Null
  | Json.Bool b -> Message.Bool b
  | Json.Number raw -> (
      match int_of_string_opt raw with
      | Some i -> Message.Int i
      | None -> (
          match float_of_string_opt raw with
          | Some f -> Message.Float f
          | None -> Message.Int 0))
  | Json.String s -> Message.String s
  | Json.Array items -> Message.Array (List.map of_json_t items)
  | Json.Object fields ->
      Message.Object (List.map (fun (k, v) -> (k, of_json_t v)) fields)

let json_of_string input =
  match Json.parse input with
  | Ok json -> Ok (of_json_t json)
  | Error e -> Error (Json.error_to_string e)

let opt_field name value fields =
  match value with None -> fields | Some v -> (name, v) :: fields

let model_ref_to_json (ref_ : Message.model_ref) =
  Message.Object
    (("id", Message.String ref_.id)
     :: ("providerID", Message.String ref_.providerID)
     :: opt_field "variant"
          (Option.map (fun v -> Message.String v) ref_.variant)
          [])

let record_of_json = function
  | Message.Object fields -> Ok fields
  | _ -> Error "expected object"

let required name fields =
  match List.assoc_opt name fields with
  | Some value -> Ok value
  | None -> Error ("missing " ^ name)

let as_string = function
  | Message.String s -> Ok s
  | _ -> Error "expected string"

let opt_string fields name =
  match List.assoc_opt name fields with
  | None | Some Message.Null -> Ok None
  | Some (Message.String s) -> Ok (Some s)
  | Some _ -> Error (name ^ " must be a string")

let ( let* ) = Result.bind

let model_ref_of_json value =
  let* fields = record_of_json value in
  let* id = Result.bind (required "id" fields) as_string in
  let* providerID = Result.bind (required "providerID" fields) as_string in
  let* variant = opt_string fields "variant" in
  Ok { Message.id; providerID; variant }

let record_to_json fields = Message.Object fields

let assistant_content_to_json = function
  | Message.Text { text; native } ->
      Message.Object
        (("type", Message.String "text")
         :: ("text", Message.String text)
         :: opt_field "native" (Option.map record_to_json native) [])
  | Message.Reasoning { text; native; time_created; time_completed } ->
      let time =
        match (time_created, time_completed) with
        | None, None -> []
        | _ ->
            [
              ( "time",
                Message.Object
                  (opt_field "created"
                     (Option.map
                        (fun v -> Message.Int (Int64.to_int v))
                        time_created)
                     (opt_field "completed"
                        (Option.map
                           (fun v -> Message.Int (Int64.to_int v))
                           time_completed)
                        [])) );
            ]
      in
      Message.Object
        (("type", Message.String "reasoning")
         :: ("text", Message.String text)
         :: (opt_field "native" (Option.map record_to_json native) [] @ time))
  | Message.Compaction_part { provider; id; encrypted; text } ->
      Message.Object
        (("type", Message.String "compaction")
         :: ("provider", Message.String provider)
         :: opt_field "id" (Option.map (fun v -> Message.String v) id)
              (opt_field "encrypted"
                 (Option.map (fun v -> Message.String v) encrypted)
                 (opt_field "text"
                    (Option.map (fun v -> Message.String v) text)
                    [])))
  | Message.Tool { id; name } ->
      Message.Object
        [
          ("type", Message.String "tool");
          ("id", Message.String id);
          ("name", Message.String name);
        ]

let opt_record fields name =
  match List.assoc_opt name fields with
  | None | Some Message.Null -> Ok None
  | Some (Message.Object record) -> Ok (Some record)
  | Some _ -> Error (name ^ " must be an object")

let assistant_content_of_json value =
  let* fields = record_of_json value in
  let* type_ = Result.bind (required "type" fields) as_string in
  match type_ with
  | "text" ->
      let* text = Result.bind (required "text" fields) as_string in
      let* native = opt_record fields "native" in
      Ok (Message.Text { text; native })
  | "reasoning" ->
      let* text = Result.bind (required "text" fields) as_string in
      let* native = opt_record fields "native" in
      Ok
        (Message.Reasoning
           { text; native; time_created = None; time_completed = None })
  | "compaction" ->
      let* provider = Result.bind (required "provider" fields) as_string in
      let* id = opt_string fields "id" in
      let* encrypted = opt_string fields "encrypted" in
      let* text = opt_string fields "text" in
      Ok (Message.Compaction_part { provider; id; encrypted; text })
  | "tool" ->
      let* id = Result.bind (required "id" fields) as_string in
      let* name = Result.bind (required "name" fields) as_string in
      Ok (Message.Tool { id; name })
  | other -> Error ("unknown assistant content type: " ^ other)

let base_fields (base : Message.base) =
  ("id", Message.String base.id)
  :: opt_field "metadata"
       (Option.map record_to_json base.metadata)
       [ ("time", Message.Object [ ("created", Message.Int (Int64.to_int base.time_created)) ]) ]

let to_json message =
  match message with
  | Message.User m ->
      Message.Object
        (base_fields m.base
        @ [ ("type", Message.String "user"); ("text", Message.String m.text) ]
        @ opt_field "files"
            (Option.map (fun items -> Message.Array items) m.files)
            [])
  | Message.Assistant m ->
      Message.Object
        (base_fields m.base
        @ [
            ("type", Message.String "assistant");
            ("agent", Message.String m.agent);
            ("model", model_ref_to_json m.model);
            ( "content",
              Message.Array (List.map assistant_content_to_json m.content) );
          ])
  | Message.Other m ->
      Message.Object
        (base_fields m.base @ [ ("type", Message.String m.type_) ] @ m.fields)

let of_json value =
  let* fields = record_of_json value in
  let* type_ = Result.bind (required "type" fields) as_string in
  let* id = Result.bind (required "id" fields) as_string in
  let time_created =
    match List.assoc_opt "time" fields with
    | Some (Message.Object time) -> (
        match List.assoc_opt "created" time with
        | Some (Message.Int i) -> Int64.of_int i
        | Some (Message.Float f) -> Int64.of_float f
        | _ -> 0L)
    | _ -> 0L
  in
  let* metadata = opt_record fields "metadata" in
  let base : Message.base =
    { id; metadata; time_created; uid = 0; refs = [] }
  in
  match type_ with
  | "user" ->
      let* text = Result.bind (required "text" fields) as_string in
      let files =
        match List.assoc_opt "files" fields with
        | Some (Message.Array items) -> Some items
        | _ -> None
      in
      Ok (Message.User { base; text; files })
  | "assistant" ->
      let* agent = Result.bind (required "agent" fields) as_string in
      let* model_json = required "model" fields in
      let* model = model_ref_of_json model_json in
      let* content =
        match List.assoc_opt "content" fields with
        | Some (Message.Array items) ->
            List.fold_right
              (fun item acc ->
                let* rest = acc in
                let* part = assistant_content_of_json item in
                Ok (part :: rest))
              items (Ok [])
        | _ -> Ok []
      in
      Ok (Message.Assistant { base; agent; model; content })
  | other ->
      let rest =
        List.filter
          (fun (name, _) ->
            name <> "id" && name <> "type" && name <> "time"
            && name <> "metadata")
          fields
      in
      Ok (Message.Other { base; type_ = other; fields = rest })
