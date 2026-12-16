(* Embedding protocols from opencode packages/ai (read as text only):
   src/embedding.ts, src/embedding-client.ts,
   src/protocols/openai-embeddings.ts,
   src/protocols/google-embed-content.ts,
   src/protocols/google-vertex-embed-content.ts,
   src/protocols/google-vertex-predict-embeddings.ts,
   src/protocols/utils/gemini-embed-content.ts and the embedding
   bindings in src/providers/google-vertex.ts. The Effect/HTTP layer
   becomes an injected send function; request shaping, batching,
   decoding and error wording match the original. *)

type value =
  | Text of string
  | Media of {
      media_type : string;
      kind : string;
      (* inline base64 payload, when materialized *)
      data : string option;
      (* provider file handle / remote URL reference *)
      file_uri : string option;
      source_type : string;
    }

let text s = Text s

let media_bytes ~media_type data =
  (* Media.bytes: inline bytes; stored base64 like the original asset *)
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let buf = Buffer.create ((String.length data + 2) / 3 * 4) in
  let n = String.length data in
  let rec go i =
    if i < n then begin
      let a = Char.code data.[i] in
      let b = if i + 1 < n then Char.code data.[i + 1] else 0 in
      let c = if i + 2 < n then Char.code data.[i + 2] else 0 in
      Buffer.add_char buf alphabet.[a lsr 2];
      Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      Buffer.add_char buf
        (if i + 1 < n then alphabet.[((b land 15) lsl 2) lor (c lsr 6)]
         else '=');
      Buffer.add_char buf (if i + 2 < n then alphabet.[c land 63] else '=');
      go (i + 3)
    end
  in
  go 0;
  Media
    {
      media_type;
      kind = "image";
      data = Some (Buffer.contents buf);
      file_uri = None;
      source_type = "bytes";
    }

let media_base64 ~media_type data =
  Media
    {
      media_type;
      kind = "image";
      data = Some data;
      file_uri = None;
      source_type = "base64";
    }

type error = {
  tag : string;
  operation : string option;
  provider : string option;
  route : string option;
  message : string;
}

let make_error ~tag ?operation ?provider ?route message =
  { tag; operation; provider; route; message }

type usage = { input_tokens : float option; total_tokens : float option }

type response = {
  embeddings : float list list;
  usage : usage option;
  native : Json.t option;
}

type model = {
  provider : string;
  metadata_key : string;
  model_id : string;
  api_name : string;
  base_url : string;
  path : string;
  auth_header : (string * string) option;
  headers : (string * string) list;
  body_defaults : Json.t option;
  max_values : int option;
}

type request = {
  model : model;
  values : value list;
  dimensions : int option;
  input_type : string option;
  native : Json.t option;
  http_body : Json.t option;
}

let request ~model ~values ?dimensions ?input_type ?native ?http_body () =
  { model; values; dimensions; input_type; native; http_body }

(* mergeJsonRecords (schema/options.ts): later records win, nested
   records merge recursively, arrays/primitives/null replace. *)
let rec merge_json_records items =
  let defined = List.filter_map (fun x -> x) items in
  match defined with
  | [] -> None
  | _ ->
      let fields =
        List.fold_left
          (fun acc item ->
            match item with
            | Json.Object entries ->
                List.fold_left
                  (fun acc (key, value) ->
                    match List.assoc_opt key acc with
                    | Some (Json.Object _ as existing) -> (
                        match value with
                        | Json.Object _ ->
                            let merged =
                              Option.value
                                (merge_json_records [ Some existing; Some value ])
                                ~default:value
                            in
                            (key, merged)
                            :: List.remove_assoc key acc
                        | _ -> (key, value) :: List.remove_assoc key acc)
                    | _ -> (key, value) :: List.remove_assoc key acc)
                  acc entries
            | _ -> acc)
          [] defined
      in
      if fields = [] then None else Some (Json.Object (List.rev fields))

(* mergeNativeOptions is the same deep merge (compile.test.ts). *)
let merge_native_options items = merge_json_records items

let obj fields = Json.Object fields
let str s = Json.String s
let num f = Json.Number (Printf.sprintf "%g" f)
let int_num i = Json.Number (string_of_int i)

let fields_of = function
  | Some (Json.Object fields) -> fields
  | _ -> []

let effective_http_body req =
  merge_json_records [ req.model.body_defaults; req.http_body ]

let unsupported_media req message =
  Error
    (make_error ~tag:"Unsupported" ~operation:"embedding.media"
       ~provider:req.model.provider ~route:req.model.api_name message)

let texts_only req name =
  let texts =
    List.filter_map (function Text s -> Some s | Media _ -> None) req.values
  in
  if List.length texts <> List.length req.values then
    unsupported_media req
      (Printf.sprintf
         "%s embeds text only; pass media values to a host with a multimodal \
          embedding API"
         name)
  else Ok texts

(* GeminiEmbedContent.content / mediaPart *)
let gemini_content name = function
  | Text s -> Ok (obj [ ("parts", Json.Array [ obj [ ("text", str s) ] ]) ])
  | Media m -> (
      let file_uri =
        match m.file_uri with
        | Some uri -> Some uri
        | None -> None
      in
      match file_uri with
      | Some uri ->
          Ok
            (obj
               [
                 ( "parts",
                   Json.Array
                     [
                       obj
                         [
                           ( "fileData",
                             obj
                               [
                                 ("mimeType", str m.media_type);
                                 ("fileUri", str uri);
                               ] );
                         ];
                     ] );
               ])
      | None -> (
          match m.data with
          | Some data ->
              Ok
                (obj
                   [
                     ( "parts",
                       Json.Array
                         [
                           obj
                             [
                               ( "inlineData",
                                 obj
                                   [
                                     ("mimeType", str m.media_type);
                                     ("data", str data);
                                   ] );
                             ];
                         ] );
                   ])
          | None ->
              Error
                (make_error ~tag:"InvalidRequest"
                   (Printf.sprintf
                      "%s requires inline media (bytes or base64); %s sources \
                       must be materialized first"
                      name m.source_type))))

let task_type_of = function
  | Some "query" -> Some "RETRIEVAL_QUERY"
  | Some "document" -> Some "RETRIEVAL_DOCUMENT"
  | _ -> None

(* GeminiEmbedContent.config: inputType mapping, dimensions, then
   native fields replace (a native taskType wins). *)
let gemini_config req =
  let base =
    (match task_type_of req.input_type with
     | Some t -> [ ("taskType", str t) ]
     | None -> [])
    @ (match req.dimensions with
       | Some d -> [ ("outputDimensionality", int_num d) ]
       | None -> [])
  in
  fields_of
    (merge_json_records [ Some (obj base); req.native ])

let rec map_result f = function
  | [] -> Ok []
  | x :: xs -> (
      match f x with
      | Error e -> Error e
      | Ok y -> (
          match map_result f xs with
          | Error e -> Error e
          | Ok ys -> Ok (y :: ys)))

(* ---------- request bodies ---------- *)

let openai_body req =
  match texts_only req "OpenAI Embeddings" with
  | Error e -> Error e
  | Ok input ->
      let merged =
        merge_json_records
          [
            Some
              (obj
                 (("encoding_format", str "float") :: fields_of req.native));
            effective_http_body req;
          ]
      in
      let fields = fields_of merged in
      let fields =
        List.remove_assoc "model" (List.remove_assoc "input" fields)
      in
      Ok
        (obj
           (fields
           @ [
               ("model", str req.model.model_id);
               ("input", Json.Array (List.map str input));
             ]
           @ (match req.dimensions with
              | Some d -> [ ("dimensions", int_num d) ]
              | None -> [])))

let google_body req =
  match map_result (gemini_content "Google embedContent") req.values with
  | Error e -> Error e
  | Ok contents ->
      let fields = gemini_config req in
      let requests =
        List.map
          (fun content ->
            obj
              (( "model", str ("models/" ^ req.model.model_id) )
              :: ("content", content) :: fields))
          contents
      in
      Ok
        (Option.value
           (merge_json_records
              [
                Some (obj [ ("requests", Json.Array requests) ]);
                effective_http_body req;
              ])
           ~default:(obj []))

let vertex_embed_content_body req =
  match
    map_result (gemini_content "Google Vertex embedContent") req.values
  with
  | Error e -> Error e
  | Ok contents ->
      let fields = gemini_config req in
      let content = match contents with c :: _ -> c | [] -> obj [] in
      let base =
        ("content", content)
        :: (if fields = [] then []
            else [ ("embedContentConfig", obj fields) ])
      in
      Ok
        (Option.value
           (merge_json_records [ Some (obj base); effective_http_body req ])
           ~default:(obj []))

let vertex_predict_body req =
  let texts =
    List.filter_map (function Text s -> Some s | Media _ -> None) req.values
  in
  if List.length texts <> List.length req.values then
    unsupported_media req
      (Printf.sprintf
         "%s on Vertex :predict embeds text only; use gemini-embedding-2 for \
          media values"
         req.model.model_id)
  else
    let native_fields = fields_of req.native in
    let task_type = List.assoc_opt "taskType" native_fields in
    let title = List.assoc_opt "title" native_fields in
    let parameters =
      List.filter
        (fun (k, _) -> k <> "taskType" && k <> "title")
        native_fields
    in
    let instance =
      (match task_type with
       | Some t -> [ ("task_type", t) ]
       | None -> (
           match task_type_of req.input_type with
           | Some t -> [ ("task_type", str t) ]
           | None -> []))
      @ (match title with Some t -> [ ("title", t) ] | None -> [])
    in
    let merged_params =
      fields_of
        (merge_json_records
           [
             Some
               (obj
                  (match req.dimensions with
                   | Some d -> [ ("outputDimensionality", int_num d) ]
                   | None -> []));
             Some (obj parameters);
           ])
    in
    let base =
      [
        ( "instances",
          Json.Array
            (List.map
               (fun content -> obj (("content", str content) :: instance))
               texts) );
      ]
      @ (if merged_params = [] then []
         else [ ("parameters", obj merged_params) ])
    in
    Ok
      (Option.value
         (merge_json_records [ Some (obj base); effective_http_body req ])
         ~default:(obj []))

let body_of req =
  match req.model.api_name with
  | "openai-embeddings" -> openai_body req
  | "google-embed-content" -> google_body req
  | "google-vertex-embed-content" -> vertex_embed_content_body req
  | "google-vertex-predict-embeddings" -> vertex_predict_body req
  | other ->
      Error
        (make_error ~tag:"Unsupported"
           (Printf.sprintf "unknown embedding api %s" other))

(* ---------- response decoding ---------- *)

let invalid_output req message =
  Error (make_error ~tag:"InvalidOutput" ~route:req.model.api_name message)

let numbers_of = function
  | Json.Array items ->
      List.filter_map Json.as_float items
  | _ -> []

let base64_decode s =
  let value_of = function
    | 'A' .. 'Z' as c -> Char.code c - Char.code 'A'
    | 'a' .. 'z' as c -> Char.code c - Char.code 'a' + 26
    | '0' .. '9' as c -> Char.code c - Char.code '0' + 52
    | '+' -> 62
    | '/' -> 63
    | _ -> -1
  in
  let clean =
    String.concat ""
      (List.filter_map
         (fun c ->
           if c = ' ' || c = '\n' || c = '\r' || c = '\t' then None
           else Some (String.make 1 c))
         (List.init (String.length s) (String.get s)))
  in
  let n = String.length clean in
  if n mod 4 <> 0 then None
  else
    let buf = Buffer.create (n / 4 * 3) in
    let ok = ref true in
    let i = ref 0 in
    while !ok && !i < n do
      let quad = String.sub clean !i 4 in
      let pad =
        if quad.[3] = '=' then if quad.[2] = '=' then 2 else 1 else 0
      in
      let vals =
        List.init 4 (fun k ->
            if quad.[k] = '=' then 0 else value_of quad.[k])
      in
      if List.exists (fun v -> v < 0) vals then ok := false
      else begin
        let a, b, c, d =
          (List.nth vals 0, List.nth vals 1, List.nth vals 2, List.nth vals 3)
        in
        Buffer.add_char buf (Char.chr ((a lsl 2) lor (b lsr 4)));
        if pad < 2 then
          Buffer.add_char buf (Char.chr (((b land 15) lsl 4) lor (c lsr 2)));
        if pad < 1 then
          Buffer.add_char buf (Char.chr (((c land 3) lsl 6) lor d))
      end;
      i := !i + 4
    done;
    if !ok then Some (Buffer.contents buf) else None

let float32_le bytes offset =
  let bits =
    Int32.logor
      (Int32.of_int (Char.code bytes.[offset]))
      (Int32.logor
         (Int32.shift_left (Int32.of_int (Char.code bytes.[offset + 1])) 8)
         (Int32.logor
            (Int32.shift_left (Int32.of_int (Char.code bytes.[offset + 2])) 16)
            (Int32.shift_left (Int32.of_int (Char.code bytes.[offset + 3])) 24)))
  in
  Int32.float_of_bits bits

let native_obj req fields =
  Some (obj [ (req.model.metadata_key, obj fields) ])

let decode_openai req json =
  let data =
    match Json.find "data" json with
    | Some (Json.Array items) -> items
    | _ -> []
  in
  let indexed =
    List.mapi
      (fun position item ->
        let index =
          match Json.find "index" item with
          | Some v -> Option.value (Json.as_int v) ~default:position
          | None -> position
        in
        (index, Json.find "embedding" item))
      data
  in
  let sorted = List.sort (fun (a, _) (b, _) -> compare a b) indexed in
  let decode_one = function
    | _, Some (Json.Array _ as arr) -> Ok (numbers_of arr)
    | _, Some (Json.String encoded) -> (
        match base64_decode encoded with
        | None ->
            invalid_output req
              "OpenAI Embeddings returned an invalid base64 embedding"
        | Some bytes ->
            let len = String.length bytes in
            if len mod 4 <> 0 then
              invalid_output req
                (Printf.sprintf
                   "OpenAI Embeddings returned an invalid base64 embedding: \
                    byte length %d is not a multiple of 4"
                   len)
            else
              Ok
                (List.init (len / 4) (fun i -> float32_le bytes (i * 4))))
    | _ -> Ok []
  in
  match map_result decode_one sorted with
  | Error e -> Error e
  | Ok embeddings ->
      let usage_json = Json.find "usage" json in
      let prompt =
        Option.bind usage_json (fun u ->
            Option.bind (Json.find "prompt_tokens" u) Json.as_float)
      in
      let total =
        Option.bind usage_json (fun u ->
            Option.bind (Json.find "total_tokens" u) Json.as_float)
      in
      let usage =
        match prompt with
        | None -> None
        | Some p -> Some { input_tokens = Some p; total_tokens = total }
      in
      let native_fields =
        (match Json.find "model" json with
         | Some m -> [ ("model", m) ]
         | None -> [])
        @ (match usage_json with Some u -> [ ("usage", u) ] | None -> [])
      in
      Ok { embeddings; usage; native = native_obj req native_fields }

let gemini_usage metadata =
  match
    Option.bind metadata (fun m ->
        Option.bind (Json.find "promptTokenCount" m) Json.as_float)
  with
  | None -> None
  | Some count -> Some { input_tokens = Some count; total_tokens = None }

let decode_google req json =
  let embeddings =
    match Json.find "embeddings" json with
    | Some (Json.Array items) ->
        List.map
          (fun item ->
            match Json.find "values" item with
            | Some arr -> numbers_of arr
            | None -> [])
          items
    | _ -> []
  in
  let metadata = Json.find "usageMetadata" json in
  Ok
    {
      embeddings;
      usage = gemini_usage metadata;
      native =
        native_obj req
          (match metadata with
           | Some m -> [ ("usageMetadata", m) ]
           | None -> []);
    }

let decode_vertex_embed_content req json =
  let values =
    match Json.find "embedding" json with
    | Some embedding -> (
        match Json.find "values" embedding with
        | Some arr -> numbers_of arr
        | None -> [])
    | None -> []
  in
  let metadata = Json.find "usageMetadata" json in
  let native_fields =
    (match metadata with
     | Some m -> [ ("usageMetadata", m) ]
     | None -> [])
    @ (match Json.find "truncated" json with
       | Some t -> [ ("truncated", t) ]
       | None -> [])
  in
  Ok
    {
      embeddings = [ values ];
      usage = gemini_usage metadata;
      native = native_obj req native_fields;
    }

let decode_vertex_predict req json =
  let predictions =
    match Json.find "predictions" json with
    | Some (Json.Array items) -> items
    | _ -> []
  in
  let embeddings_of prediction =
    match Json.find "embeddings" prediction with
    | Some e -> e
    | None -> obj []
  in
  let embeddings =
    List.map
      (fun p ->
        match Json.find "values" (embeddings_of p) with
        | Some arr -> numbers_of arr
        | None -> [])
      predictions
  in
  let statistics =
    List.map
      (fun p ->
        Option.value (Json.find "statistics" (embeddings_of p))
          ~default:(obj []))
      predictions
  in
  let tokens =
    List.map
      (fun s -> Option.bind (Json.find "token_count" s) Json.as_float)
      statistics
  in
  let usage =
    if List.for_all Option.is_some tokens && tokens <> [] then
      Some
        {
          input_tokens =
            Some
              (List.fold_left
                 (fun acc t -> acc +. Option.value t ~default:0.)
                 0. tokens);
          total_tokens = None;
        }
    else None
  in
  let native_fields =
    [ ("statistics", Json.Array statistics) ]
    @ (match Json.find "metadata" json with
       | Some m -> [ ("metadata", m) ]
       | None -> [])
  in
  Ok { embeddings; usage; native = native_obj req native_fields }

let decode req json =
  match req.model.api_name with
  | "openai-embeddings" -> decode_openai req json
  | "google-embed-content" -> decode_google req json
  | "google-vertex-embed-content" -> decode_vertex_embed_content req json
  | "google-vertex-predict-embeddings" -> decode_vertex_predict req json
  | other ->
      Error
        (make_error ~tag:"Unsupported"
           (Printf.sprintf "unknown embedding api %s" other))

(* ---------- client: split, join, count (embedding-client.ts) ---------- *)

let url_of req =
  let base = req.model.base_url in
  let base =
    if String.length base > 0 && base.[String.length base - 1] = '/' then
      String.sub base 0 (String.length base - 1)
    else base
  in
  base ^ req.model.path

let headers_of req =
  (match req.model.auth_header with Some h -> [ h ] | None -> [])
  @ req.model.headers

let add_usage total step =
  match (total, step) with
  | None, s -> s
  | t, None -> t
  | Some t, Some s ->
      let add a b =
        match (a, b) with
        | None, None -> None
        | _ -> Some (Option.value a ~default:0. +. Option.value b ~default:0.)
      in
      Some
        {
          input_tokens = add t.input_tokens s.input_tokens;
          total_tokens = add t.total_tokens s.total_tokens;
        }

let join_responses (responses : response list) =
  match responses with
  | [ single ] -> single
  | _ ->
      let embeddings =
        List.concat_map (fun r -> r.embeddings) responses
      in
      let usage =
        if List.for_all (fun r -> r.usage <> None) responses then
          List.fold_left
            (fun acc r -> add_usage acc r.usage)
            None responses
        else None
      in
      let keys =
        List.fold_left
          (fun acc (r : response) ->
            match r.native with
            | Some (Json.Object fields) ->
                List.fold_left
                  (fun acc (k, _) ->
                    if List.mem k acc then acc else acc @ [ k ])
                  acc fields
            | _ -> acc)
          [] responses
      in
      let native =
        if keys = [] then None
        else
          Some
            (obj
               (List.map
                  (fun key ->
                    ( key,
                      obj
                        [
                          ( "responses",
                            Json.Array
                              (List.map
                                 (fun (r : response) ->
                                   match r.native with
                                   | Some native ->
                                       Option.value (Json.find key native)
                                         ~default:(obj [])
                                   | None -> obj [])
                                 responses) );
                        ] ))
                  keys))
      in
      { embeddings; usage; native }

let chunks_of max_values values =
  let rec go acc rest =
    match rest with
    | [] -> List.rev acc
    | _ ->
        let rec take n xs =
          if n = 0 then ([], xs)
          else
            match xs with
            | [] -> ([], [])
            | x :: tl ->
                let taken, remaining = take (n - 1) tl in
                (x :: taken, remaining)
        in
        let chunk, remaining = take max_values rest in
        go (chunk :: acc) remaining
  in
  go [] values

(* send: url -> headers -> body -> response json *)
let generate ~send req =
  if req.values = [] then
    Error
      (make_error ~tag:"InvalidRequest" "Embedding values must not be empty")
  else
    let parts =
      match req.model.max_values with
      | Some max when List.length req.values > max ->
          List.map (fun values -> { req with values }) (chunks_of max req.values)
      | _ -> [ req ]
    in
    let run_part part =
      match body_of part with
      | Error e -> Error e
      | Ok body -> (
          match send (url_of part) (headers_of part) body with
          | Error e -> Error e
          | Ok json -> decode part json)
    in
    match map_result run_part parts with
    | Error e -> Error e
    | Ok responses ->
        let response = join_responses responses in
        if List.length response.embeddings = List.length req.values then
          Ok response
        else
          invalid_output req
            (Printf.sprintf "Expected %d embeddings, got %d"
               (List.length req.values)
               (List.length response.embeddings))

(* ---------- provider model constructors ---------- *)

let openai_model ?(provider = "openai") ?metadata_key ?base_url ?api_key
    ?headers ?body_defaults model_id =
  {
    provider;
    metadata_key = Option.value metadata_key ~default:provider;
    model_id;
    api_name = "openai-embeddings";
    base_url = Option.value base_url ~default:"https://api.openai.com/v1";
    path = "/embeddings";
    auth_header =
      Option.map (fun key -> ("authorization", "Bearer " ^ key)) api_key;
    headers = Option.value headers ~default:[];
    body_defaults;
    max_values = None;
  }

let google_model ?api_key ?headers ?body_defaults model_id =
  {
    provider = "google";
    metadata_key = "google";
    model_id;
    api_name = "google-embed-content";
    base_url = "https://generativelanguage.googleapis.com/v1beta";
    path = "/models/" ^ model_id ^ ":batchEmbedContents";
    auth_header = Option.map (fun key -> ("x-goog-api-key", key)) api_key;
    headers = Option.value headers ~default:[];
    body_defaults;
    max_values = Some 100;
  }

let vertex_host = function
  | "global" -> "aiplatform.googleapis.com"
  | ("eu" | "us") as location ->
      Printf.sprintf "aiplatform.%s.rep.googleapis.com" location
  | location -> location ^ "-aiplatform.googleapis.com"

let starts_with prefix s =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

(* providers/google-vertex/embeddings.ts model() plus the publisher /
   express-mode binding in google-vertex.ts. *)
let vertex_model ?api_key ?access_token ?project ?location ?base_url model_id =
  let api_name =
    if starts_with "gemini-embedding-2" model_id then
      "google-vertex-embed-content"
    else "google-vertex-predict-embeddings"
  in
  let tuned = starts_with "endpoints/" model_id in
  let express = api_key <> None && access_token = None in
  if express && api_name = "google-vertex-embed-content" && base_url = None
     && not tuned
  then
    Error
      (make_error ~tag:"InvalidRequest"
         "Google Vertex embedContent does not support Express Mode API keys; \
          use project credentials")
  else if express && tuned then
    Error
      (make_error ~tag:"InvalidRequest"
         "Google Vertex tuned models do not support Express Mode API keys")
  else
    let location = Option.value location ~default:"global" in
    let base =
      match base_url with
      | Some base -> Ok base
      | None -> (
          match api_key with
          | Some key when key <> "" && access_token = None ->
              Ok "https://aiplatform.googleapis.com/v1/publishers/google"
          | _ -> (
              match project with
              | None ->
                  Error
                    (make_error ~tag:"InvalidRequest"
                       "Google Vertex requires a project when baseURL is not \
                        configured")
              | Some project ->
                  Ok
                    (Printf.sprintf
                       "https://%s/v1beta1/projects/%s/locations/%s%s"
                       (vertex_host location) project location
                       (if tuned then "" else "/publishers/google"))))
    in
    match base with
    | Error e -> Error e
    | Ok base_url ->
        let path =
          if api_name = "google-vertex-embed-content" then
            "/models/" ^ model_id ^ ":embedContent"
          else
            "/"
            ^ (if tuned then model_id else "models/" ^ model_id)
            ^ ":predict"
        in
        let max_values =
          if api_name = "google-vertex-embed-content" then Some 1
          else if starts_with "gemini-embedding-001" model_id then Some 1
          else Some 250
        in
        Ok
          {
            provider = "google-vertex";
            metadata_key = "vertex";
            model_id;
            api_name;
            base_url;
            path;
            auth_header =
              (match access_token with
               | Some token -> Some ("authorization", "Bearer " ^ token)
               | None ->
                   Option.map (fun key -> ("x-goog-api-key", key)) api_key);
            headers = [];
            body_defaults = None;
            max_values;
          }
