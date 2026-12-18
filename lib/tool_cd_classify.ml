(* cd / classify built-in tools (tool/plugin/{cd,classify}.ts).
   cd registers only under the machines flag; classify only while
   a decision model is available. Both are codemode:true, so they
   join the execute catalog and surface directly only when execute
   is denied. Execution needs host services (session cwd store /
   decision generation), wired through Tool_loop context handlers;
   this module owns names, descriptions, input validation and the
   model-facing wording. *)

module Cd = struct
  let name = "cd"
  let id = "opencode.tool.cd"

  let description =
    "Change this session's working directory. Plain paths resolve in the \
     current working directory's environment; use `local:/path` (or `null` \
     to reset to the session default) to return to the server host, \
     `gpu:/work/app` for a paired computer, or `wrk_\xe2\x80\xa6:/workspace` \
     for a sandbox. Takes effect from the next step (other tool calls in \
     the same step keep the current working directory). Loads the new \
     directory's AGENTS.md automatically; project .opencode/ plugins stay \
     with the session's Location."

  let path_description =
    "Target directory: a path in the current working directory's \
     environment (absolute, relative, or ~/…), an explicit computer path \
     (`local:/path`, `gpu:/work/app`, `gpu:~/project`, or \
     `wrk_…:/workspace`), or `null` to reset to the session's default \
     directory."

  let reset_content =
    "Reset working directory to the session default from the next step."

  let set_content formatted =
    Printf.sprintf
      "Working directory set to %s from the next step. Other tool calls in \
       this step still use the previous working directory."
      formatted

  (* The host authorizer cd asks through: external_directory
     with metadata {cd: true} (cd.ts authorizeExternal). *)
  type authorize =
    action:string ->
    resources:string list ->
    save:string list option ->
    metadata:(string * Message.json) list ->
    (unit, string) result

  (* environment/path.ts typed: split prefix:rest only when the
     prefix has 2+ chars and rest is not //...; a plain relative
     directory whose name contains a colon (foo:bar, a:b, ./x:y)
     stays local, a machine-like rooted prefix (gpu:/x, GPU:/x)
     is a machine path, local:/x and local:~/x are this host. *)
  type target =
    | Local of string
    | Machine of string * string
    | Refused of string

  let is_machine_name name =
    let len = String.length name in
    len >= 2 && len <= 63 && name <> "local"
    && name.[0] >= 'a' && name.[0] <= 'z'
    &&
    let rec go i =
      i >= len
      || ((name.[i] >= 'a' && name.[i] <= 'z')
          || (name.[i] >= '0' && name.[i] <= '9')
          || name.[i] = '-')
         && go (i + 1)
    in
    go 1

  let is_workspace_id name =
    String.length name > 4 && String.sub name 0 4 = "wrk_"

  let classify text =
    match String.index_opt text ':' with
    | None -> Local text
    | Some colon when colon <= 1 -> Local text
    | Some colon ->
        let prefix = String.sub text 0 colon in
        let rest =
          String.sub text (colon + 1) (String.length text - colon - 1)
        in
        if String.length rest >= 2 && String.sub rest 0 2 = "//" then
          Local text
        else if prefix = "local" || is_workspace_id prefix
                || is_machine_name prefix
        then
          if rest <> "" && (rest.[0] = '/' || rest.[0] = '~') then
            if prefix = "local" then Local rest
            else Machine (prefix, rest)
          else if prefix = "local" || is_workspace_id prefix then
            (* Reserved prefixes are known environments: a
               non-rooted rest is NotAbsolute, never local. *)
            Refused
              (Printf.sprintf
                 "Machine paths are absolute or start with ~/: write %s:/\xe2\x80\xa6 or %s:~/\xe2\x80\xa6 (for a local folder with that name, start with ./)"
                 prefix prefix)
          else
            (* An unknown machine name with a relative rest is a
               plain local directory (typed: has() is false). *)
            Local text
        else
          (* Machine-like typo prefix with a rooted rest is
             refused so it never resolves locally. *)
          let machine_like =
            let len = String.length prefix in
            len >= 2 && len <= 63
            && ((prefix.[0] >= 'A' && prefix.[0] <= 'Z')
                || (prefix.[0] >= 'a' && prefix.[0] <= 'z'))
            &&
            let rec go i =
              i >= len
              || ((prefix.[i] >= 'A' && prefix.[i] <= 'Z')
                  || (prefix.[i] >= 'a' && prefix.[i] <= 'z')
                  || (prefix.[i] >= '0' && prefix.[i] <= '9')
                  || prefix.[i] = '.' || prefix.[i] = '_'
                  || prefix.[i] = '-')
                 && go (i + 1)
            in
            go 1
          in
          let rooted_rest =
            rest <> ""
            && (rest.[0] = '~'
                || (rest.[0] = '/'
                    && not
                         (String.length rest >= 2
                          && rest.[1] = '/')))
          in
          if machine_like && rooted_rest then
            Refused (Printf.sprintf "No machine named \"%s\"." prefix)
          else Local text

  (* Input decode: { path: string | null } required. Issues are
     (path, message) pairs for the shared invalid-arguments
     wording; an empty path is the leaf's own failure. *)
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

  let decode (input : Message.json) : (string option, string) result =
    match decode_issues input with
    | Error ((_, message) :: _) -> Error message
    | Error [] -> Error "Expected an object"
    | Ok (Some path) ->
        let trimmed = String.trim path in
        if trimmed = "" then
          Error "Working directory path must not be empty."
        else Ok (Some trimmed)
    | Ok None -> Ok None

  let not_exist trimmed =
    Printf.sprintf "Working directory does not exist: %s" trimmed

  let not_directory trimmed =
    Printf.sprintf "Working directory is not a directory: %s" trimmed

  let unable path =
    Printf.sprintf "Unable to change working directory to %s"
      (Option.value path ~default:"default")

end

module Classify = struct
  let name = "classify"
  let id = "opencode.tool.classify"

  let description =
    String.concat "\n"
      [
        "A fast classifier: labels content, answers yes/no and rates on a \
         scale, with probabilities instead of text. It can't reason or \
         write.";
        "Use it instead of judging items yourself to label, filter or rate \
         many of them, or for a calibrated yes/no.";
        "\"predicate\": how likely a statement is true. \"choice\": one \
         value from a fixed set. \"score\": ordered levels, lowest first.";
        "Split vague judgments into small checkable ones and combine them \
         in code: instead of \"Is this review negative?\", ask \"The \
         reviewer asks for a refund.\", \"The reviewer mentions a defect.\" \
         and score their tone.";
        "Ask every question about one input in one call; run inputs in \
         parallel.";
      ]

  let input_description = "The content to classify: text, parts, or one JSON object."
  let questions_description = "Unique names; answers are keyed by name."

  let model_description =
    "Omit unless the user names a decision model (\"providerID/modelID\")."

  let part_message =
    "Expected { type: \"text\", text } or { type: \"json\", value }. To \
     classify one object, pass it as input itself."

  let question_message =
    "Expected a question object, e.g. { type: \"predicate\", name: \"bug\", \
     instructions: \"The text is a bug report.\" }"

  (* Input decode (classify.ts Input): input string -> one text
     part; array -> parts as-is (min 1); object -> itself if a part,
     else one json part. questions min 1, each a predicate/choice/
     score question; numeric choice values become strings. Returns
     the normalized {input: parts, questions, model?} payload for
     the decisions host. *)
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

  (* Decoded questions keep only their schema fields (Effect
     Struct strips the rest); numeric choice values stringify. *)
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

  let decode input =
    match decode_issues input with
    | Ok _ as ok -> ok
    | Error ((path, "Missing key") :: _) ->
        Error ("Missing required field: " ^ path)
    | Error ((_, message) :: _) -> Error message
    | Error [] -> Error question_message

  (* Model resolution wording (classify.ts resolveModel). *)
  let no_model = "No decision model is available."

  let invalid_model input =
    Printf.sprintf "Invalid model \"%s\". Use \"providerID/modelID\"." input

  let unavailable_model provider id =
    Printf.sprintf
      "Model \"%s/%s\" is not an available decision model. Use the models \
       tool with type: \"decision\" to see what is available."
      provider id

  let unable = "Unable to classify"

  (* One line per answer (classify.ts line): close options only. *)
  let p value =
    let rounded = Float.round (value *. 100.) /. 100. in
    if rounded = Float.round rounded then
      string_of_int (int_of_float rounded)
    else
      let s = Printf.sprintf "%.2f" rounded in
      if String.ends_with ~suffix:"0" s then
        String.sub s 0 (String.length s - 1)
      else s

  let num = function
    | Message.Int n -> float_of_int n
    | Message.Float f -> f
    | _ -> 0.

  let label_of = function
    | Message.String s -> s
    | Message.Bool b -> string_of_bool b
    | Message.Int n -> string_of_int n
    | Message.Float f -> Printf.sprintf "%g" f
    | _ -> ""

  let line (answer : Message.json) : string =
    match answer with
    | Message.Object fields ->
        let str key =
          match List.assoc_opt key fields with
          | Some (Message.String s) -> s
          | _ -> ""
        in
        let name = str "name" in
        (match str "type" with
        | "error" ->
            Printf.sprintf "%s: error %s%s" name (str "reason")
              (match List.assoc_opt "message" fields with
              | Some (Message.String message) -> ": " ^ message
              | _ -> "")
        | "predicate" ->
            let probability = num (Option.value (List.assoc_opt "probability" fields) ~default:(Message.Float 0.)) in
            Printf.sprintf "%s: %s %s" name
              (string_of_bool (probability >= 0.5))
              (p (Float.max probability (1. -. probability)))
        | kind ->
            let options =
              match List.assoc_opt "probabilities" fields with
              | Some (Message.Array items) ->
                  List.map
                    (fun item ->
                      match item with
                      | Message.Object f ->
                          let label =
                            match List.assoc_opt "label" f with
                            | Some label -> label_of label
                            | None ->
                                label_of
                                  (Option.value (List.assoc_opt "value" f)
                                     ~default:Message.Null)
                          in
                          ( label,
                            num
                              (Option.value
                                 (List.assoc_opt "probability" f)
                                 ~default:(Message.Float 0.)) )
                      | _ -> ("", 0.))
                    items
              | _ -> []
            in
            let top_label, top_probability =
              match options with
              | [] ->
                  ( label_of
                      (Option.value
                         (List.assoc_opt
                            (if kind = "choice" then "choice" else "score")
                            fields)
                         ~default:Message.Null),
                    num
                      (Option.value (List.assoc_opt "confidence" fields)
                         ~default:(Message.Float 0.)) )
              | first :: rest ->
                  List.fold_left
                    (fun best option ->
                      if snd option > snd best then option else best)
                    first rest
            in
            let close =
              options
              |> List.filter (fun option ->
                     option <> (top_label, top_probability)
                     && snd option >= 0.1)
              |> List.sort (fun a b -> Float.compare (snd b) (snd a))
              |> List.map (fun (label, probability) ->
                     Printf.sprintf "%s %s" label (p probability))
            in
            Printf.sprintf "%s: %s %s%s" name top_label (p top_probability)
              (if close = [] then ""
               else " (" ^ String.concat ", " close ^ ")"))
    | _ -> ""

  (* Structured output: answers keyed by name, name dropped. *)
  let output_of_answers answers =
    Message.Object
      (List.filter_map
         (function
           | Message.Object fields -> (
               match List.assoc_opt "name" fields with
               | Some (Message.String name) ->
                   Some
                     ( name,
                       Message.Object
                         (List.filter (fun (k, _) -> k <> "name") fields) )
               | _ -> None)
           | _ -> None)
         answers)
end
