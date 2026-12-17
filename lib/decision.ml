(* Decision APIs from opencode packages/ai (read as text only):
   src/decision.ts, src/decision-client.ts and
   src/protocols/{system-one,openai-decisions,google-decisions,
   cloudflare-run-decisions}.ts. Pure body shaping and answer
   mapping over Json.t; transport is injected by the caller, as in
   Embedding. Questions and answers keep their wire Json shape. *)

type error = { tag : string; message : string }

let invalid_request message = { tag = "InvalidRequest"; message }
let invalid_output message = { tag = "InvalidOutput"; message }

let unsupported ~provider ~route message =
  { tag = "Unsupported"; message = provider ^ "/" ^ route ^ ": " ^ message }

type media = {
  kind : string; (* image | audio | video | file *)
  media_type : string;
  base64 : string option;
  url : string option;
  ref_provider : string option;
  ref_id : string option;
}

type part =
  | Text of string
  | Json_part of Json.t
  | Media_part of { media : media; filename : string option }

type model = {
  provider : string;
  api : string; (* system-one | openai-decisions | google-decisions | cloudflare-run-decisions *)
  model_id : string;
  base_url : string;
  metadata_key : string;
  media_input : string option; (* assets | state | root | state.messages *)
}

type response = {
  answers : Json.t list;
  usage : Json.t option;
  native : Json.t option;
}

let field name = function
  | Json.Object fields -> List.assoc_opt name fields
  | _ -> None

let str_field name json =
  match field name json with Some (Json.String s) -> Some s | _ -> None

let num_field name json =
  match field name json with
  | Some (Json.Number raw) -> float_of_string_opt raw
  | _ -> None

let obj fields = Json.Object fields
let str s = Json.String s
let num f = Json.Number (if Float.is_integer f then Printf.sprintf "%.0f" f else string_of_float f)

let opt_field name = function None -> [] | Some v -> [ (name, v) ]

(* mergeJsonRecords: deep merge, patch wins, undefined dropped. *)
let merge_records base patch =
  let rec merge a b =
    match (a, b) with
    | Json.Object left, Json.Object right ->
        let keys =
          List.map fst left
          @ List.filter_map
              (fun (k, _) -> if List.mem_assoc k left then None else Some k)
              right
        in
        Json.Object
          (List.filter_map
             (fun k ->
               match (List.assoc_opt k left, List.assoc_opt k right) with
               | _, Some v -> Some (k, merge (Option.value (List.assoc_opt k left) ~default:Json.Null) v)
               | Some v, None -> Some (k, v)
               | None, None -> None)
             keys)
    | _, b -> b
  in
  match (base, patch) with
  | None, None -> []
  | Some (Json.Object _ as a), None -> (match a with Json.Object f -> f | _ -> [])
  | None, Some (Json.Object f) -> f
  | Some a, Some b -> (match merge a b with Json.Object f -> f | _ -> [])
  | _ -> []

(* --- request validation (decision.ts DecisionQuestionList) --- *)

let validate_questions questions =
  if questions = [] then
    Error (invalid_request "Decision questions must not be empty")
  else
    let names = List.filter_map (str_field "name") questions in
    if List.length names <> List.length (List.sort_uniq compare names) then
      Error (invalid_request "Decision question names must be unique")
    else Ok ()

(* decision-client answersMatch: host bugs fail the whole call. *)
let answers_match questions answers =
  let same_members expected received =
    List.length expected = List.length received
    && List.length (List.sort_uniq compare received) = List.length received
    && List.for_all (fun item -> List.mem item expected) received
  in
  List.length questions = List.length answers
  && List.for_all2
       (fun question answer ->
         if str_field "name" answer <> str_field "name" question then false
         else if str_field "type" answer = Some "error" then true
         else
           match str_field "type" question with
           | Some "predicate" -> str_field "type" answer = Some "predicate"
           | Some "choice" ->
               if str_field "type" answer <> Some "choice" then false
               else
                 let values =
                   match field "choices" question with
                   | Some (Json.Array choices) ->
                       List.filter_map (field "value") choices
                   | _ -> []
                 in
                 let received =
                   match field "probabilities" answer with
                   | Some (Json.Array items) ->
                       List.filter_map (field "value") items
                   | _ -> []
                 in
                 (match field "choice" answer with
                  | Some choice -> List.exists (Json.equal choice) values
                  | None -> false)
                 && same_members
                      (List.map Json.to_string values)
                      (List.map Json.to_string received)
           | Some "score" ->
               if str_field "type" answer <> Some "score" then false
               else
                 let levels =
                   match field "levels" question with
                   | Some (Json.Array levels) -> List.length levels
                   | _ -> 0
                 in
                 let score = Option.value (num_field "score" answer) ~default:(-1.) in
                 score >= 0. && score <= float_of_int (levels - 1)
                 && same_members
                      (List.init levels string_of_int)
                      (match field "probabilities" answer with
                       | Some (Json.Array items) ->
                           List.filter_map
                             (fun item ->
                               Option.map
                                 (fun f -> string_of_int (int_of_float f))
                                 (num_field "value" item))
                             items
                       | _ -> [])
           | _ -> false)
       questions answers

(* --- System One (protocols/system-one.ts) --- *)

let encode_questions questions =
  let encode question =
    let name = Option.value (str_field "name" question) ~default:"" in
    let instructions =
      Option.value (str_field "instructions" question) ~default:""
    in
    match str_field "type" question with
    | Some "predicate" ->
        Ok
          ( name,
            obj
              ([ ("type", str "noul"); ("instructions", str instructions) ]
              @ opt_field "criteria" (field "criteria" question)) )
    | Some "score" ->
        let levels =
          match field "levels" question with
          | Some (Json.Array levels) -> levels
          | _ -> []
        in
        Ok
          ( name,
            obj
              [
                ("type", str "score");
                ("instructions", str instructions);
                ( "criteria",
                  Json.Array
                    (List.map
                       (fun level ->
                         let label =
                           Option.value (str_field "label" level) ~default:""
                         in
                         str
                           (match str_field "description" level with
                            | None -> label
                            | Some d -> label ^ ": " ^ d))
                       levels) );
              ] )
    | Some "choice" ->
        let choices =
          match field "choices" question with
          | Some (Json.Array choices) -> choices
          | _ -> []
        in
        let key_of choice =
          match field "value" choice with
          | Some (Json.String s) -> s
          | Some (Json.Bool b) -> string_of_bool b
          | _ -> ""
        in
        let keys = List.map key_of choices in
        if List.length keys <> List.length (List.sort_uniq compare keys) then
          Error
            (invalid_request
               (Printf.sprintf
                  "Decision choice options are sent as string keys; %S has a boolean and a string with the same text"
                  name))
        else
          Ok
            ( name,
              obj
                [
                  ("type", str "choice");
                  ("instructions", str instructions);
                  ( "criteria",
                    obj
                      (List.map
                         (fun choice ->
                           ( key_of choice,
                             str
                               (Option.value
                                  (str_field "description" choice)
                                  ~default:"") ))
                         choices) );
                ] )
    | _ -> Error (invalid_request ("unknown decision question type for " ^ name))
  in
  let rec go acc = function
    | [] -> Ok (obj (List.rev acc))
    | q :: rest -> (
        match encode q with Ok pair -> go (pair :: acc) rest | Error e -> Error e)
  in
  go [] questions

let plain = function Text t -> str t | Json_part v -> v | Media_part _ -> Json.Null

let state_of items = match items with [ single ] -> single | _ -> Json.Array items

let audio_formats =
  [
    ("x-wav", "wav"); ("wave", "wav"); ("vnd.wave", "wav");
    ("x-m4a", "m4a"); ("x-aiff", "aiff"); ("x-flac", "flac");
  ]

let require_inline ~provider ~route asset =
  match asset.base64 with
  | Some base64 -> Ok base64
  | None ->
      Error
        (invalid_request
           (Printf.sprintf
              "System One media must be inline; materialize %s media first (%s/%s)"
              (Option.value asset.url ~default:"ref") provider route))

let state_item ~provider ~route ~files part =
  match part with
  | Text _ | Json_part _ -> Ok (plain part)
  | Media_part { media = asset; filename } ->
      if
        (not files)
        && not (List.mem asset.kind [ "image"; "audio"; "video" ])
      then
        Error
          (unsupported ~provider ~route
             ("System One takes images, audio and video here; got "
             ^ asset.media_type))
      else
        Result.map
          (fun base64 ->
            let data_url =
              "data:" ^ asset.media_type ^ ";base64," ^ base64
            in
            match asset.kind with
            | "image" ->
                obj [ ("type", str "image_url"); ("image_url", obj [ ("url", str data_url) ]) ]
            | "video" ->
                obj [ ("type", str "video_url"); ("video_url", obj [ ("url", str data_url) ]) ]
            | "audio" ->
                let subtype =
                  let prefix = "audio/" in
                  if String.starts_with ~prefix asset.media_type then
                    String.lowercase_ascii
                      (String.sub asset.media_type (String.length prefix)
                         (String.length asset.media_type - String.length prefix))
                  else asset.media_type
                in
                let format =
                  Option.value (List.assoc_opt subtype audio_formats)
                    ~default:subtype
                in
                obj
                  [
                    ("type", str "input_audio");
                    ("input_audio", obj [ ("data", str base64); ("format", str format) ]);
                  ]
            | _ ->
                obj
                  [
                    ("type", str "file");
                    ( "file",
                      obj
                        ([ ("file_data", str data_url) ]
                        @ opt_field "filename" (Option.map str filename)) );
                  ])
          (require_inline ~provider ~route asset)

let place_media ~provider ~route ~media_input parts =
  let media =
    List.filter_map
      (function Media_part { media; _ } -> Some media | _ -> None)
      parts
  in
  let unsupported accepted asset =
    unsupported ~provider ~route
      ("System One takes " ^ accepted ^ " here; got " ^ asset.media_type)
  in
  if media = [] then Ok [ ("state", state_of (List.map plain parts)) ]
  else if media_input = "state" then
    let rec go acc = function
      | [] -> Ok [ ("state", Json.Array (List.rev acc)) ]
      | part :: rest -> (
          match state_item ~provider ~route ~files:true part with
          | Ok item -> go (item :: acc) rest
          | Error e -> Error e)
    in
    go [] parts
  else if media_input = "state.messages" then
    let rec go acc = function
      | [] ->
          Ok
            [
              ( "state",
                obj
                  [
                    ( "messages",
                      Json.Array
                        [
                          obj
                            [
                              ("role", str "user");
                              ("content", Json.Array (List.rev acc));
                            ];
                        ] );
                  ] );
            ]
      | part :: rest -> (
          let item =
            match part with
            | Media_part _ -> state_item ~provider ~route ~files:false part
            | Text t -> Ok (obj [ ("type", str "text"); ("text", str t) ])
            | Json_part v ->
                Ok (obj [ ("type", str "text"); ("text", str (Json.to_string v)) ])
          in
          match item with Ok i -> go (i :: acc) rest | Error e -> Error e)
    in
    go [] parts
  else if media_input = "root" then
    match
      List.find_opt
        (fun asset -> not (List.mem asset.kind [ "image"; "audio"; "video" ]))
        media
    with
    | Some asset -> Error (unsupported "images, audio and video" asset)
    | None ->
        let rec inline acc = function
          | [] -> Ok (List.rev acc)
          | asset :: rest -> (
              match require_inline ~provider ~route asset with
              | Ok b -> inline ((asset, b) :: acc) rest
              | Error e -> Error e)
        in
        Result.map
          (fun inline ->
            let lists =
              List.filter_map
                (fun (kind, field_name) ->
                  let items =
                    List.filter_map
                      (fun (asset, base64) ->
                        if asset.kind = kind then
                          Some
                            (str
                               ("data:" ^ asset.media_type ^ ";base64,"
                              ^ base64))
                        else None)
                      inline
                  in
                  if items = [] then None
                  else Some (field_name, Json.Array items))
                [ ("image", "images"); ("audio", "audio"); ("video", "videos") ]
            in
            ( "state",
              state_of
                (List.filter_map
                   (function Media_part _ -> None | part -> Some (plain part))
                   parts) )
            :: lists)
          (inline [] media)
  else
    (* assets *)
    match List.find_opt (fun asset -> asset.kind <> "image") media with
    | Some asset -> Error (unsupported "images" asset)
    | None ->
        let rec inline acc = function
          | [] -> Ok (List.rev acc)
          | asset :: rest -> (
              match require_inline ~provider ~route asset with
              | Ok b -> inline ((asset, b) :: acc) rest
              | Error e -> Error e)
        in
        Result.map
          (fun inline ->
            let next = ref 0 in
            let items =
              List.map
                (function
                  | Media_part _ ->
                      incr next;
                      str (Printf.sprintf "<image-%d>" !next)
                  | part -> plain part)
                parts
            in
            [
              ("state", Json.Array items);
              ( "assets",
                obj
                  (List.mapi
                     (fun i (asset, base64) ->
                       let format =
                         let prefix = "image/" in
                         if String.starts_with ~prefix asset.media_type then
                           String.sub asset.media_type (String.length prefix)
                             (String.length asset.media_type - String.length prefix)
                         else asset.media_type
                       in
                       ( Printf.sprintf "<image-%d>" (i + 1),
                         obj
                           [
                             ("type", str "image");
                             ("format", str format);
                             ("data_base64", str base64);
                           ] ))
                     inline) );
            ])
          (inline [] media)

let encode_system_one ~provider ~route ~media_input ~native ~http_body parts
    questions =
  Result.bind (encode_questions questions) (fun questions_json ->
      Result.map
        (fun placed ->
          obj (merge_records native http_body @ placed @ [ ("questions", questions_json) ]))
        (place_media ~provider ~route ~media_input parts))

let to_answer question answer =
  let name = Option.value (str_field "name" question) ~default:"" in
  match str_field "type" answer with
  | Some "refusal" ->
      obj
        ([ ("name", str name); ("type", str "error"); ("reason", str "refusal") ]
        @ opt_field "message" (field "message" answer))
  | Some "noul" ->
      obj
        [
          ("name", str name);
          ("type", str "predicate");
          ("probability", Option.value (field "noul" answer) ~default:Json.Null);
        ]
  | Some "choice" ->
      let choices =
        match field "choices" question with
        | Some (Json.Array choices) -> choices
        | _ -> []
      in
      let value_of key =
        match
          List.find_opt
            (fun choice ->
              match field "value" choice with
              | Some (Json.String s) -> s = key
              | Some (Json.Bool b) -> string_of_bool b = key
              | _ -> false)
            choices
        with
        | Some choice -> Option.value (field "value" choice) ~default:(str key)
        | None -> str key
      in
      let rank key =
        let rec go i = function
          | [] -> List.length choices
          | choice :: rest ->
              let matches =
                match field "value" choice with
                | Some (Json.String s) -> s = key
                | Some (Json.Bool b) -> string_of_bool b = key
                | _ -> false
              in
              if matches then i else go (i + 1) rest
        in
        go 0 choices
      in
      let probabilities =
        match field "probabilities" answer with
        | Some (Json.Object entries) ->
            List.sort (fun (a, _) (b, _) -> compare (rank a) (rank b)) entries
            |> List.map (fun (key, probability) ->
                   obj [ ("value", value_of key); ("probability", probability) ])
        | _ -> []
      in
      obj
        [
          ("name", str name);
          ("type", str "choice");
          ( "choice",
            value_of (Option.value (str_field "choice" answer) ~default:"") );
          ("probabilities", Json.Array probabilities);
          ("confidence", Option.value (field "confidence" answer) ~default:Json.Null);
        ]
  | _ ->
      (* score *)
      let levels =
        match field "levels" question with
        | Some (Json.Array levels) -> levels
        | _ -> []
      in
      let probabilities =
        match field "probabilities" answer with
        | Some (Json.Object entries) ->
            List.map
              (fun (key, probability) ->
                let index = int_of_float (Option.value (float_of_string_opt key) ~default:0.) in
                let label =
                  match
                    (if index < 0 then None
                     else List.nth_opt levels index)
                  with
                  | Some level ->
                      Option.value (str_field "label" level) ~default:key
                  | None -> key
                in
                ( index,
                  obj
                    [
                      ("value", num (float_of_int index));
                      ("label", str label);
                      ("probability", probability);
                    ] ))
              entries
            |> List.sort (fun (a, _) (b, _) -> compare a b)
            |> List.map snd
        | _ -> []
      in
      obj
        [
          ("name", str name);
          ("type", str "score");
          ("score", Option.value (field "score" answer) ~default:Json.Null);
          ("probabilities", Json.Array probabilities);
          ("confidence", Option.value (field "confidence" answer) ~default:Json.Null);
        ]

let total_tokens input output total =
  match total with
  | Some _ -> total
  | None -> (
      match (input, output) with
      | None, None -> None
      | _ -> Some (Option.value input ~default:0. +. Option.value output ~default:0.))

let decode_system_one ~metadata_key questions data =
  let answers = field "answers" data in
  let names = List.filter_map (str_field "name") questions in
  let keys =
    match answers with Some (Json.Object entries) -> List.map fst entries | _ -> []
  in
  if
    List.length keys <> List.length names
    || not (List.for_all (fun name -> List.mem name keys) names)
  then Error (invalid_output "System One answers do not match the requested questions")
  else
    let usage_json = field "usage" data in
    let usage =
      Option.map
        (fun usage ->
          let input = num_field "input_tokens" usage in
          let output = num_field "output_tokens" usage in
          obj
            (opt_field "inputTokens" (Option.map num input)
            @ opt_field "outputTokens" (Option.map num output)
            @ opt_field "totalTokens"
                (Option.map num (total_tokens input output None))
            @ opt_field "cost"
                (Option.map
                   (fun cost ->
                     obj [ ("usd", num cost); ("source", str "provider") ])
                   (num_field "cost" usage))))
        usage_json
    in
    let native_inner =
      [ ("model", Option.value (field "model" data) ~default:Json.Null) ]
      @ opt_field "usage" usage_json
      @ opt_field "responseId" (field "id" data)
      @ opt_field "provider" (field "provider" data)
      @ (match field "provider_metadata" data with
         | Some metadata -> (
             match field metadata_key metadata with
             | Some (Json.Object fields) -> fields
             | _ -> [])
         | None -> [])
    in
    Ok
      {
        answers =
          List.map
            (fun question ->
              let name = Option.value (str_field "name" question) ~default:"" in
              to_answer question
                (Option.value
                   (Option.bind answers (field name))
                   ~default:Json.Null))
            questions;
        usage;
        native = Some (obj [ (metadata_key, obj native_inner) ]);
      }

(* --- OpenAI Decisions (protocols/openai-decisions.ts) --- *)

let encode_openai ~provider ~route ~model_id ~native ~http_body parts questions =
  let input_part = function
    | Text t -> Ok (obj [ ("type", str "input_text"); ("text", str t) ])
    | Json_part value ->
        let is_record = function Json.Object _ -> true | _ -> false in
        if
          is_record value
          || (match value with
              | Json.Array items -> List.for_all is_record items
              | _ -> false)
        then Ok (obj [ ("type", str "input_json"); ("data", value) ])
        else
          Ok
            (obj
               [ ("type", str "input_text"); ("text", str (Json.to_string value)) ])
    | Media_part { media = asset; _ } ->
        if asset.kind <> "image" then
          Error
            (unsupported ~provider ~route
               ("OpenAI Decisions takes images only; got " ^ asset.kind
              ^ " media"))
        else
          let reference =
            match (asset.base64, asset.url) with
            | Some base64, _ ->
                Ok ("data:" ^ asset.media_type ^ ";base64," ^ base64)
            | None, Some url -> Ok url
            | None, None ->
                Error
                  (invalid_request
                     "OpenAI Decisions image input must be inline or a URL")
          in
          Result.map
            (fun url -> obj [ ("type", str "input_image"); ("image_url", str url) ])
            reference
  in
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | part :: rest -> (
        match input_part part with
        | Ok item -> go (item :: acc) rest
        | Error e -> Error e)
  in
  Result.map
    (fun content ->
      let native_fields =
        match native with Some (Json.Object f) -> f | _ -> []
      in
      let mapped =
        List.filter_map
          (fun (key, wire) ->
            Option.map (fun v -> (wire, v)) (List.assoc_opt key native_fields))
          [
            ("promptCacheKey", "prompt_cache_key");
            ("promptCacheOptions", "prompt_cache_options");
            ("safetyIdentifier", "safety_identifier");
          ]
      in
      let rest =
        List.filter
          (fun (key, _) ->
            not
              (List.mem key
                 [ "promptCacheKey"; "promptCacheOptions"; "safetyIdentifier" ]))
          native_fields
      in
      let questions_json =
        List.map
          (fun question ->
            match str_field "type" question with
            | Some "choice" ->
                let choices =
                  match field "choices" question with
                  | Some (Json.Array choices) -> choices
                  | _ -> []
                in
                let choices =
                  List.map
                    (fun choice ->
                      match choice with
                      | Json.Object fields ->
                          obj
                            (fields
                            @
                            if List.mem_assoc "description" fields then []
                            else [ ("description", str "") ])
                      | other -> other)
                    choices
                in
                (match question with
                 | Json.Object fields ->
                     obj
                       (List.map
                          (fun (k, v) ->
                            if k = "choices" then (k, Json.Array choices)
                            else (k, v))
                          fields)
                 | other -> other)
            | Some "predicate" ->
                let criteria = field "criteria" question in
                let meanings =
                  (match Option.bind criteria (str_field "true") with
                   | Some t -> [ "True means: " ^ t ]
                   | None -> [])
                  @ (match Option.bind criteria (str_field "false") with
                     | Some f -> [ "False means: " ^ f ]
                     | None -> [])
                in
                let instructions =
                  Option.value (str_field "instructions" question) ~default:""
                in
                obj
                  [
                    ("name", str (Option.value (str_field "name" question) ~default:""));
                    ("type", str "predicate");
                    ( "instructions",
                      str
                        (if meanings = [] then instructions
                         else instructions ^ "\n\n" ^ String.concat "\n" meanings) );
                  ]
            | _ -> question)
          questions
      in
      obj
        (merge_records (Some (obj (mapped @ rest))) http_body
        @ [
            ("model", str model_id);
            ( "input",
              Json.Array
                [ obj [ ("role", str "user"); ("content", Json.Array content) ] ] );
            ("questions", Json.Array questions_json);
          ]))
    (go [] parts)

let decode_openai ~metadata_key questions data =
  let raw_answers =
    match field "answers" data with Some (Json.Array items) -> items | _ -> []
  in
  let answers =
    List.map
      (fun answer ->
        if str_field "type" answer = Some "refusal" then
          obj
            ([
               ("name", Option.value (field "name" answer) ~default:Json.Null);
               ("type", str "error");
               ("reason", str "refusal");
             ]
            @ opt_field "message" (field "message" answer))
        else answer)
      raw_answers
  in
  let ordered =
    List.filter_map
      (fun question ->
        List.find_opt
          (fun answer -> str_field "name" answer = str_field "name" question)
          answers)
      questions
  in
  let usage_json = field "usage" data in
  let usage =
    Option.map
      (fun usage ->
        let input = num_field "input_tokens" usage in
        let output = num_field "output_tokens" usage in
        obj
          (opt_field "inputTokens" (Option.map num input)
          @ opt_field "outputTokens" (Option.map num output)
          @ opt_field "totalTokens"
              (Option.map num
                 (total_tokens input output (num_field "total_tokens" usage)))))
      usage_json
  in
  Ok
    {
      answers =
        (if List.length ordered = List.length answers then ordered else answers);
      usage;
      native =
        Some
          (obj
             [
               ( metadata_key,
                 obj
                   ([ ("model", Option.value (field "model" data) ~default:Json.Null) ]
                   @ opt_field "usage" usage_json) );
             ]);
    }

(* --- Google Decisions (protocols/google-decisions.ts) --- *)

let encode_google ~provider ~route ~model_id ~native ~http_body parts questions =
  let resolution =
    Option.bind native (str_field "mediaResolution")
  in
  let native_rest =
    match native with
    | Some (Json.Object fields) ->
        Some
          (obj (List.filter (fun (k, _) -> k <> "mediaResolution") fields))
    | other -> other
  in
  let input_part = function
    | Text t -> Ok (obj [ ("type", str "text"); ("text", str t) ])
    | Json_part value ->
        Ok (obj [ ("type", str "text"); ("text", str (Json.to_string value)) ])
    | Media_part { media = asset; _ } ->
        let kind =
          if List.mem asset.kind [ "image"; "audio"; "video" ] then
            Some asset.kind
          else if String.lowercase_ascii asset.media_type = "application/pdf"
          then Some "document"
          else None
        in
        (match kind with
         | None ->
             Error
               (unsupported ~provider ~route
                  ("Google Decisions takes images, audio, video and PDFs; got "
                  ^ asset.media_type))
         | Some kind ->
             let block =
               [ ("type", str kind); ("mime_type", str (String.lowercase_ascii asset.media_type)) ]
               @ (match resolution with
                  | Some r
                    when kind = "image" || (kind = "video" && r <> "ultra_high") ->
                      [ ("resolution", str r) ]
                  | _ -> [])
             in
             (match asset.base64 with
              | Some base64 -> Ok (obj (block @ [ ("data", str base64) ]))
              | None -> (
                  match asset.url with
                  | Some url
                    when String.starts_with ~prefix:"https://"
                           (String.lowercase_ascii url) ->
                      Ok (obj (block @ [ ("uri", str url) ]))
                  | _ -> (
                      match (asset.ref_provider, asset.ref_id) with
                      | Some "google", Some id ->
                          Ok (obj (block @ [ ("uri", str id) ]))
                      | _ ->
                          Error
                            (invalid_request
                               "Google Decisions accepts inline media, public HTTPS URLs and Google Files API URIs; materialize media first")))))
  in
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | part :: rest -> (
        match input_part part with
        | Ok item -> go (item :: acc) rest
        | Error e -> Error e)
  in
  Result.bind (go [] parts) (fun blocks ->
      let blocks =
        List.mapi
          (fun i block ->
            if
              str_field "type" block = Some "text"
              && i > 0
              && str_field "type" (List.nth blocks (i - 1)) = Some "text"
            then
              match block with
              | Json.Object fields ->
                  obj
                    (List.map
                       (fun (k, v) ->
                         if k = "text" then
                           match v with
                           | Json.String t -> (k, str ("\n" ^ t))
                           | _ -> (k, v)
                         else (k, v))
                       fields)
              | other -> other
            else block)
          blocks
      in
      Result.map
        (fun questions_json ->
          let overrides =
            List.filter_map
              (fun question ->
                if str_field "type" question <> Some "predicate" then None
                else
                  match field "criteria" question with
                  | None -> None
                  | Some criteria ->
                      Some
                        ( Option.value (str_field "name" question) ~default:"",
                          obj
                            [
                              ("type", str "noul");
                              ( "instructions",
                                str
                                  (Option.value
                                     (str_field "instructions" question)
                                     ~default:"") );
                              ( "criteria",
                                obj
                                  (opt_field "true_description"
                                     (field "true" criteria)
                                  @ opt_field "false_description"
                                      (field "false" criteria)) );
                            ] ))
              questions
          in
          let questions_json =
            match questions_json with
            | Json.Object fields ->
                obj
                  (List.map
                     (fun (k, v) ->
                       (k, Option.value (List.assoc_opt k overrides) ~default:v))
                     fields)
            | other -> other
          in
          obj
            (merge_records native_rest http_body
            @ [
                ("model", str model_id);
                ("input", Json.Array blocks);
                ("questions", questions_json);
              ]))
        (encode_questions questions))

let decode_google ~metadata_key questions data =
  let answers = field "answers" data in
  let names = List.filter_map (str_field "name") questions in
  let keys =
    match answers with Some (Json.Object entries) -> List.map fst entries | _ -> []
  in
  if
    List.length keys <> List.length names
    || not (List.for_all (fun name -> List.mem name keys) names)
  then
    Error (invalid_output "Google Decisions answers do not match the requested questions")
  else
    let usage_json = field "usage" data in
    Ok
      {
        answers =
          List.map
            (fun question ->
              let name = Option.value (str_field "name" question) ~default:"" in
              to_answer question
                (Option.value (Option.bind answers (field name)) ~default:Json.Null))
            questions;
        usage =
          Option.map
            (fun usage ->
              let input = num_field "total_input_tokens" usage in
              let output = num_field "total_output_tokens" usage in
              obj
                (opt_field "inputTokens" (Option.map num input)
                @ opt_field "outputTokens" (Option.map num output)
                @ opt_field "totalTokens"
                    (Option.map num
                       (total_tokens input output
                          (num_field "total_tokens" usage)))))
            usage_json;
        native =
          Option.map
            (fun usage -> obj [ (metadata_key, obj [ ("usage", usage) ]) ])
            usage_json;
      }

(* --- Cloudflare Run (protocols/cloudflare-run-decisions.ts) --- *)

let encode_cloudflare ~provider ~route ~model_id ~native ~http_body parts
    questions =
  Result.map
    (fun input -> obj [ ("model", str model_id); ("input", input) ])
    (encode_system_one ~provider ~route ~media_input:"root" ~native ~http_body
       parts questions)

let decode_cloudflare ~metadata_key questions data =
  match field "result" data with
  | Some result ->
      let inner =
        if field "answers" result <> None then result
        else Option.value (field "result" result) ~default:Json.Null
      in
      decode_system_one ~metadata_key questions inner
  | None -> Error (invalid_output "Cloudflare Run response has no result")

(* --- generate with injected transport (decision-client.ts) --- *)

let path_of_api = function
  | "system-one" -> "/systemone"
  | "openai-decisions" | "google-decisions" -> "/decisions"
  | _ -> ""

let generate ~send model ~native ~http_body ~query parts questions =
  Result.bind (validate_questions questions) (fun () ->
      let media_input =
        Option.value model.media_input
          ~default:
            (match model.provider with
             | "openrouter" -> "state"
             | "baseten" -> "state.messages"
             | "openai-compatible" -> "root"
             | _ -> "assets")
      in
      let encoded =
        match model.api with
        | "system-one" ->
            Result.map
              (fun body ->
                match body with
                | Json.Object fields -> obj (fields @ [ ("model", str model.model_id) ])
                | other -> other)
              (encode_system_one ~provider:model.provider ~route:model.api
                 ~media_input ~native ~http_body parts questions)
        | "openai-decisions" ->
            encode_openai ~provider:model.provider ~route:model.api
              ~model_id:model.model_id ~native ~http_body parts questions
        | "google-decisions" ->
            encode_google ~provider:model.provider ~route:model.api
              ~model_id:model.model_id ~native ~http_body parts questions
        | "cloudflare-run-decisions" ->
            encode_cloudflare ~provider:model.provider ~route:model.api
              ~model_id:model.model_id ~native ~http_body parts questions
        | api -> Error (invalid_request ("unknown decision api: " ^ api))
      in
      Result.bind encoded (fun body ->
          let url =
            Ai_core.trim_base_url model.base_url ^ path_of_api model.api
          in
          let url =
            match query with
            | [] -> url
            | _ ->
                Ai_core.apply_query url
                  (List.map (fun (k, v) -> (k, [ v ])) query)
          in
          Result.bind (send url body) (fun data ->
              let decoded =
                match model.api with
                | "system-one" ->
                    decode_system_one ~metadata_key:model.metadata_key questions
                      data
                | "openai-decisions" ->
                    decode_openai ~metadata_key:model.metadata_key questions data
                | "google-decisions" ->
                    decode_google ~metadata_key:model.metadata_key questions data
                | _ ->
                    decode_cloudflare ~metadata_key:model.metadata_key questions
                      data
              in
              Result.bind decoded (fun response ->
                  if answers_match questions response.answers then Ok response
                  else
                    Error
                      (invalid_output
                         "Decision answers do not match the requested questions")))))
