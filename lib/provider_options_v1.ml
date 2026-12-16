(* v1/config/provider-options.ts (ConfigProviderOptionsV1): splitting
   v1 provider/model option overlays into package settings, headers and
   request body without changing the package settings. Options are
   JSON objects; entry order is preserved as written. *)

type provider_result = {
  settings : (string * Json.t) list;
  headers : (string * string) list option;
  body : (string * Json.t) list option;
}

let is_record = function Json.Object _ -> true | _ -> false

let provider options =
  let entries = match options with Json.Object entries -> entries | _ -> [] in
  let headers = List.assoc_opt "headers" entries in
  let body = List.assoc_opt "body" entries in
  let settings =
    List.filter (fun (key, _) -> key <> "headers" && key <> "body") entries
  in
  let header_overlay =
    match headers with
    | Some (Json.Object entries) ->
        Some
          (List.filter_map
             (fun (key, value) ->
               match value with Json.String value -> Some (key, value) | _ -> None)
             entries)
    | _ -> None
  in
  let body_overlay =
    match body with Some (Json.Object entries) -> Some entries | _ -> None
  in
  { settings; headers = header_overlay; body = body_overlay }

let model options = options

(* Model options read before the request is built; v1's
   @ai-sdk/openai-compatible sent every other one verbatim in the
   request body. *)
let compatible_keys =
  [
    "apiKey";
    "baseURL";
    "headers";
    "body";
    "extraBody";
    "timeout";
    "chunkTimeout";
    "headerTimeout";
    "disabled";
    "reasoningEffort";
    "textVerbosity";
    "user";
    "strictJsonSchema";
  ]

type compatible_result = {
  compatible_settings : (string * Json.t) list;
  compatible_body : (string * Json.t) list option;
}

let compatible_model options =
  let entries = match options with Json.Object entries -> entries | _ -> [] in
  let body =
    List.filter (fun (key, _) -> not (List.mem key compatible_keys)) entries
  in
  {
    compatible_settings =
      List.filter (fun (key, _) -> List.mem key compatible_keys) entries;
    compatible_body = (if body = [] then None else Some body);
  }
