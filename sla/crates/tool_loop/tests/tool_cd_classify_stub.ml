(* Mirror stub for lib/tool_cd_classify.ml: Cd and
   Classify decode_issues transcribed from the real
   leaf (pure over Message.json). *)

module Cd = struct
  let name = "cd"
  let id = "opencode.tool.cd"
  let description = "Change working directory (stub)."

  type authorize =
    action:string ->
    resources:string list ->
    save:string list option ->
    metadata:(string * Message.json) list ->
    (unit, string) result

  let decode_issues (input : Message.json) :
      (string option, (string * string) list) result =
    match input with
    | Message.Object fields -> (
        match List.assoc_opt "path" fields with
        | Some Message.Null -> Ok None
        | Some (Message.String path) -> Ok (Some path)
        | Some _ -> Error [ ("path", "Expected string | null") ]
        | None -> Error [ ("path", "Missing key") ])
    | _ -> Error [ ("root", "Expected an object") ]

  let unable path =
    Printf.sprintf "Unable to change working directory to %s"
      (Option.value path ~default:"default")
end

module Classify = struct
  let name = "classify"
  let id = "opencode.tool.classify"
  let description = "Classify content (stub)."

  let part_message =
    "Expected { type: \"text\", text } or { type: \"json\", value }. To \
     classify one object, pass it as input itself."

  let question_message =
    "Expected a question object, e.g. { type: \"predicate\", name: \"bug\", \
     instructions: \"The text is a bug report.\" }"

  let no_model = "No decision model is available."

  let is_part = function
    | Message.Object fields -> (
        match List.assoc_opt "type" fields with
        | Some (Message.String "text") ->
            (match List.assoc_opt "text" fields with
            | Some (Message.String _) -> true
            | _ -> false)
        | Some (Message.String "json") -> List.mem_assoc "value" fields
        | _ -> false)
    | _ -> false

  let normalize_choice = function
    | Message.Object fields as choice -> (
        match List.assoc_opt "value" fields with
        | Some (Message.Int n) ->
            Message.Object
              (List.map
                 (fun (k, v) ->
                   if k = "value" then (k, Message.String (string_of_int n))
                   else (k, v))
                 fields)
        | Some (Message.Float f) ->
            Message.Object
              (List.map
                 (fun (k, v) ->
                   if k = "value" then
                     (k,
                      Message.String
                        (if Float.is_integer f && Float.abs f < 1e21 then
                           Printf.sprintf "%.0f" f
                         else if Float.abs f >= 0.000001 && Float.abs f < 1e21
                         then
                           let text = Printf.sprintf "%.15g" f in
                           text
                         else Printf.sprintf "%g" f))
                   else (k, v))
                 fields)
        | _ -> choice)
    | other -> other

  let valid_question = function
    | Message.Object fields -> (
        let str key =
          match List.assoc_opt key fields with
          | Some (Message.String _) -> true
          | _ -> false
        in
        match List.assoc_opt "type" fields with
        | Some (Message.String "predicate") ->
            str "name" && str "instructions"
            &&
            (match List.assoc_opt "criteria" fields with
             | None -> true
             | Some (Message.Object criteria) ->
                 List.for_all
                   (fun key ->
                     match List.assoc_opt key criteria with
                     | None | Some (Message.String _) -> true
                     | Some _ -> false)
                   [ "true"; "false" ]
             | Some _ -> false)
        | Some (Message.String "choice") ->
            str "name" && str "instructions"
            &&
            (match List.assoc_opt "choices" fields with
            | Some (Message.Array (_ :: _ as choices)) ->
                List.for_all
                  (function
                    | Message.Object choice -> (
                        (match List.assoc_opt "description" choice with
                         | None | Some (Message.String _) -> true
                         | Some _ -> false)
                        &&
                        match List.assoc_opt "value" choice with
                        | Some
                            (Message.String _ | Message.Bool _ | Message.Int _)
                          ->
                            true
                        | Some (Message.Float f) -> Float.is_finite f
                        | _ -> false)
                    | _ -> false)
                  choices
            | _ -> false)
        | Some (Message.String "score") ->
            str "name" && str "instructions"
            &&
            (match List.assoc_opt "levels" fields with
            | Some (Message.Array (_ :: _ as levels)) ->
                List.for_all
                  (function
                    | Message.Object level -> (
                        (match List.assoc_opt "description" level with
                         | None | Some (Message.String _) -> true
                         | Some _ -> false)
                        &&
                        match List.assoc_opt "label" level with
                        | Some (Message.String _) -> true
                        | _ -> false)
                    | _ -> false)
                  levels
            | _ -> false)
        | _ -> false)
    | _ -> false

  let normalize_question = function
    | Message.Object fields as q -> (
        let keep names =
          List.filter_map
            (fun name ->
              Option.map (fun value -> (name, value))
                (List.assoc_opt name fields))
            names
        in
        match List.assoc_opt "type" fields with
        | Some (Message.String "predicate") ->
            Message.Object (keep [ "type"; "name"; "instructions"; "criteria" ])
        | Some (Message.String "choice") ->
            Message.Object
              (List.map
                 (fun (k, v) ->
                   match (k, v) with
                   | "choices", Message.Array choices ->
                       ( k,
                         Message.Array
                           (List.map
                              (fun choice ->
                                match normalize_choice choice with
                                | Message.Object choice_fields ->
                                    Message.Object
                                      (List.filter
                                         (fun (name, _) ->
                                           name = "value"
                                           || name = "description")
                                         choice_fields)
                                | other -> other)
                              choices) )
                   | _ -> (k, v))
                 (keep [ "type"; "name"; "instructions"; "choices" ]))
        | Some (Message.String "score") ->
            Message.Object
              (List.map
                 (fun (k, v) ->
                   match (k, v) with
                   | "levels", Message.Array levels ->
                       ( k,
                         Message.Array
                           (List.map
                              (function
                                | Message.Object level_fields ->
                                    Message.Object
                                      (List.filter
                                         (fun (name, _) ->
                                           name = "label"
                                           || name = "description")
                                         level_fields)
                                | other -> other)
                              levels) )
                   | _ -> (k, v))
                 (keep [ "type"; "name"; "instructions"; "levels" ]))
        | _ -> q)
    | other -> other

  let normalize_part = function
    | Message.Object fields -> (
        match List.assoc_opt "type" fields with
        | Some (Message.String "text") ->
            Message.Object
              [
                ("type", Message.String "text");
                ( "text",
                  Option.value (List.assoc_opt "text" fields)
                    ~default:(Message.String "") );
              ]
        | Some (Message.String "json") ->
            Message.Object
              [
                ("type", Message.String "json");
                ( "value",
                  Option.value (List.assoc_opt "value" fields)
                    ~default:Message.Null );
              ]
        | _ -> Message.Object fields)
    | other -> other

  let decode_issues (input : Message.json) :
      (Message.json, (string * string) list) result =
    match input with
    | Message.Object fields -> (
        let parts =
          match List.assoc_opt "input" fields with
          | Some (Message.String text) ->
              Ok
                [
                  Message.Object
                    [
                      ("type", Message.String "text");
                      ("text", Message.String text);
                    ];
                ]
          | Some (Message.Array []) -> Error [ ("input", part_message) ]
          | Some (Message.Array items) ->
              if List.for_all is_part items then
                Ok (List.map normalize_part items)
              else Error [ ("input", part_message) ]
          | Some (Message.Object _ as obj) ->
              Ok
                [
                  (if is_part obj then normalize_part obj
                   else
                     Message.Object
                       [ ("type", Message.String "json"); ("value", obj) ]);
                ]
          | Some _ -> Error [ ("input", part_message) ]
          | None -> Error [ ("input", "Missing key") ]
        in
        match parts with
        | Error _ as e -> e
        | Ok parts -> (
            let model_issue =
              match List.assoc_opt "model" fields with
              | Some (Message.String _) | None -> []
              | Some _ -> [ ("model", "Expected string") ]
            in
            match List.assoc_opt "questions" fields with
            | Some (Message.Array (_ :: _ as questions)) ->
                let question_issues =
                  if List.for_all valid_question questions then []
                  else [ ("questions", question_message) ]
                in
                (match question_issues @ model_issue with
                 | _ :: _ as issues -> Error issues
                 | [] ->
                     Ok
                       (Message.Object
                          ([
                             ("input", Message.Array parts);
                             ( "questions",
                               Message.Array
                                 (List.map normalize_question questions) );
                           ]
                          @
                          match List.assoc_opt "model" fields with
                          | Some (Message.String _ as model) ->
                              [ ("model", model) ]
                          | _ -> [])))
            | Some _ -> Error ([ ("questions", question_message) ] @ model_issue)
            | None -> Error ([ ("questions", "Missing key") ] @ model_issue)))
    | _ -> Error [ ("root", "Expected an object") ]
end
