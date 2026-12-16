(* Port of opencode packages/ai/src/api.ts (read as text only):
   Api.with merging, Api.http / Api.make records, compileRequest's
   name/body for custom APIs, resolveApiKey (route/credential.ts),
   and the request normalization a custom API receives. Capabilities,
   compatibility and options are JSON objects, merged with the
   original rules: capabilities one level deep, compatibility per
   key, options per key with native deep-merged. *)

type by_model = Fixed of Json.t | By_model of (string -> Json.t option)

type auth_kind =
  | Bearer of string (* fixture key for the header shape *)
  | Header of string * string
  | Custom_auth (* signing / OAuth / token flows: no api key *)
  | No_auth

type api = {
  name : string;
  kind : string;
  protocol : string;
  path : string;
  base_url : string option;
  (* deferred base URL, read when the request is sent *)
  base_url_lazy : (unit -> string) option;
  query : (string * string) list option;
  headers : (string * string) list;
  auth : auth_kind option;
  metadata_key : string option;
  capabilities : by_model option;
  compatibility : by_model option;
  options : by_model option;
  (* Api.make stream function: request + resolved api key -> events *)
  custom_stream :
    (Ai_loop.request -> string option -> Ai_loop.event list) option;
}

let make_api ?(kind = "language") ?(path = "") ?base_url ?base_url_lazy
    ?query ?(headers = []) ?auth ?metadata_key ?capabilities ?compatibility
    ?options ?custom_stream ~name ~protocol () =
  {
    name;
    kind;
    protocol;
    path;
    base_url;
    base_url_lazy;
    query;
    headers;
    auth;
    metadata_key;
    capabilities;
    compatibility;
    options;
    custom_stream;
  }

type patch = {
  p_base_url : string option option;
  (* outer None = unset, Some None = explicit undefined: both ignored *)
  p_base_url_lazy : (unit -> string) option;
  p_query : (string * string option) list option;
  p_auth : auth_kind option;
  p_metadata_key : string option;
  p_capabilities : by_model option;
  p_compatibility : by_model option;
  p_options : by_model option;
  p_headers : (string * string option) list option;
}

let empty_patch =
  {
    p_base_url = None;
    p_base_url_lazy = None;
    p_query = None;
    p_auth = None;
    p_metadata_key = None;
    p_capabilities = None;
    p_compatibility = None;
    p_options = None;
    p_headers = None;
  }

let defined pairs =
  List.filter_map
    (fun (key, value) -> Option.map (fun value -> (key, value)) value)
    pairs

let merge_record base next =
  match next with
  | None -> base
  | Some next ->
      let clean = defined next in
      Some
        (match base with
        | None -> clean
        | Some base ->
            List.fold_left
              (fun acc (key, value) ->
                (key, value) :: List.remove_assoc key acc)
              (List.rev base) clean
            |> List.rev)

let obj_fields = function Json.Object fields -> fields | _ -> []

let is_record = function Json.Object _ -> true | _ -> false

(* mergeCapabilities: later fields replace earlier, one level deep. *)
let merge_capabilities layers =
  let defined_layers = List.filter_map Fun.id layers in
  match defined_layers with
  | [] -> None
  | _ ->
      let merged =
        List.fold_left
          (fun acc layer ->
            List.fold_left
              (fun acc (key, after) ->
                match List.assoc_opt key acc with
                | Some before when is_record before && is_record after ->
                    let inner =
                      List.fold_left
                        (fun inner (k, v) ->
                          (k, v) :: List.remove_assoc k inner)
                        (List.rev (obj_fields before))
                        (obj_fields after)
                      |> List.rev
                    in
                    (key, Json.Object inner) :: List.remove_assoc key acc
                | _ -> (key, after) :: List.remove_assoc key acc)
              acc (obj_fields layer))
          [] defined_layers
      in
      Some (Json.Object (List.rev merged))

(* mergeRequestOptions: later wins per key, native deep-merged,
   empty result is undefined. *)
let merge_request_options items =
  let items = List.filter_map Fun.id items in
  let native =
    Embedding.merge_native_options
      (List.map (fun item -> List.assoc_opt "native" (obj_fields item)) items)
  in
  let merged =
    List.fold_left
      (fun acc item ->
        List.fold_left
          (fun acc (key, value) ->
            if key = "native" then acc
            else (key, value) :: List.remove_assoc key acc)
          acc (obj_fields item))
      [] items
    |> List.rev
  in
  let merged =
    match native with
    | Some native -> merged @ [ ("native", native) ]
    | None -> merged
  in
  match merged with [] -> None | _ -> Some (Json.Object merged)

let merge_compatibility base next =
  match (base, next) with
  | None, _ -> next
  | _, None -> base
  | Some base, Some next ->
      let merged =
        List.fold_left
          (fun acc (key, value) -> (key, value) :: List.remove_assoc key acc)
          (List.rev (obj_fields base))
          (obj_fields next)
        |> List.rev
      in
      Some (Json.Object merged)

let by_model_value value model_id =
  match value with
  | Fixed json -> Some json
  | By_model f -> f model_id

(* Fixed defaults merge once; when either is by model ID, they merge
   for each model. *)
let merge_by_model base next merge =
  match (base, next) with
  | None, _ -> next
  | _, None -> base
  | Some (Fixed a), Some (Fixed b) ->
      Option.map (fun json -> Fixed json) (merge (Some a) (Some b))
  | Some base, Some next ->
      Some
        (By_model
           (fun model_id ->
             merge
               (by_model_value base model_id)
               (by_model_value next model_id)))

(* Api.with for language APIs: a copy; explicit undefined fields are
   ignored, query merges, options/capabilities/compatibility merge
   over the API's. A spread variant keeps its own fields because
   [with_] copies the record it is given. *)
let with_language (api : api) (patch : patch) : api =
  {
    api with
    base_url =
      (match patch.p_base_url with
      | Some (Some url) -> Some url
      | _ -> api.base_url);
    base_url_lazy =
      (match patch.p_base_url_lazy with
      | Some _ as lazy_url -> lazy_url
      | None -> api.base_url_lazy);
    query = merge_record api.query patch.p_query;
    auth =
      (match patch.p_auth with Some _ as auth -> auth | None -> api.auth);
    metadata_key =
      (match patch.p_metadata_key with
      | Some _ as key -> key
      | None -> api.metadata_key);
    options =
      merge_by_model api.options patch.p_options (fun base next ->
          merge_request_options [ base; next ]);
    capabilities =
      merge_by_model api.capabilities patch.p_capabilities (fun base next ->
          merge_capabilities [ base; next ]);
    compatibility =
      merge_by_model api.compatibility patch.p_compatibility
        merge_compatibility;
  }

(* Api.with for media/decision/embedding APIs: headers merge. *)
let with_media (api : api) (patch : patch) : api =
  let merged = with_language api { patch with p_options = None;
    p_capabilities = None; p_compatibility = None } in
  {
    merged with
    headers =
      (match merge_record (Some api.headers) patch.p_headers with
      | Some headers -> headers
      | None -> api.headers);
  }

(* Options a model on this API starts from. *)
let model_options (api : api) model_id =
  Option.bind api.options (fun options -> by_model_value options model_id)

let resolved_base_url (api : api) =
  match api.base_url_lazy with
  | Some lazy_url -> Some (lazy_url ())
  | None -> api.base_url

(* The URL a request sends to: base + path + merged query. *)
let request_url (api : api) : (string, string) result =
  match resolved_base_url api with
  | None -> Error "needs a baseURL"
  | Some base ->
      let base =
        if String.ends_with ~suffix:"/" base then
          String.sub base 0 (String.length base - 1)
        else base
      in
      let url = base ^ api.path in
      (match api.query with
      | None | Some [] -> Ok url
      | Some query ->
          Ok
            (url ^ "?"
            ^ String.concat "&"
                (List.map (fun (k, v) -> k ^ "=" ^ v) query)))

(* compileRequest for an HTTP API: missing baseURL fails naming the
   provider and API. *)
let compile_http ~provider (api : api) : (string, string * string) result =
  match request_url api with
  | Ok url -> Ok url
  | Error _ ->
      Error
        ( "InvalidRequest",
          provider ^ "/" ^ api.name ^ " needs a baseURL" )

(* ---- resolveApiKey (route/credential.ts) ---- *)

type auth_source =
  | Key_source of string (* explicit provider key, may be placeholder *)
  | Env_source of string list (* env var names, first set wins *)
  | Keyless_source (* apiKey: false *)
  | Token_source (* authToken *)
  | Custom_source (* SigV4 / OAuth / custom handler *)
  | No_source

(* The resolved API key: the request's, else the provider's key or
   environment variable. Undefined when no key is configured or the
   provider uses non-key auth; an empty or redacted explicit key
   fails Authentication. Env defaults that are unset are undefined,
   not an error. *)
let resolve_api_key ~env (source : auth_source)
    (request_key : string option) : (string option, string * string) result =
  let explicit value =
    if value = "" then
      Error ("Authentication", "Missing auth credential: apiKey")
    else if value = "<redacted>" then
      Error
        ( "Authentication",
          "The API key is the \"<redacted>\" placeholder a printed key \
           leaves" )
    else Ok (Some value)
  in
  match request_key with
  | Some key -> explicit key
  | None -> (
      match source with
      | Key_source key -> explicit key
      | Env_source vars ->
          let rec go = function
            | [] -> Ok None
            | var :: rest -> (
                match env var with
                | Some value when value <> "" -> Ok (Some value)
                | _ -> go rest)
          in
          go vars
      | Keyless_source | Token_source | Custom_source | No_source -> Ok None)

(* ---- Api.make normalization ---- *)

let escape_system_update text =
  let buf = Buffer.create (String.length text) in
  String.iter
    (function
      | '&' -> Buffer.add_string buf "&amp;"
      | '<' -> Buffer.add_string buf "&lt;"
      | '>' -> Buffer.add_string buf "&gt;"
      | c -> Buffer.add_char buf c)
    text;
  Buffer.contents buf

let wrap_system_update texts =
  "<system-update>\n"
  ^ escape_system_update (String.concat "\n" texts)
  ^ "\n</system-update>"

(* The request a custom API gets: tool updates folded into
   request.tools, namespaces flattened, chronological system
   messages sent as <system-update> user text in place. *)
let normalize (req : Ai_loop.request) : Ai_loop.request =
  let flat = Ai_loop.fold_tool_updates req in
  let tools =
    List.map
      (fun (d : Tool_updates.definition) -> Tool_updates.Definition d)
      (Tool_updates.flatten_tools flat.tools)
  in
  let messages =
    List.map
      (fun (msg : Ai_loop.message) ->
        if msg.role <> "system" then msg
        else
          let texts =
            List.filter_map
              (function Ai_loop.Text text -> Some text | _ -> None)
              msg.content
          in
          Ai_loop.user (wrap_system_update texts))
      flat.messages
  in
  { flat with tools; messages }

(* Api.make: streams the function's events over the normalized
   request with the resolved key; a stream ending without finish is
   a Provider incomplete-stream failure. *)
let run_custom ~env (api : api) (source : auth_source)
    (request_key : string option) (req : Ai_loop.request) :
    (Ai_loop.event list, string * string) result =
  match api.custom_stream with
  | None -> Error ("Provider", "not a custom API")
  | Some stream -> (
      match resolve_api_key ~env source request_key with
      | Error _ as error -> error
      | Ok api_key ->
          let events = stream (normalize req) api_key in
          let finished =
            List.exists
              (function Ai_loop.Finish _ -> true | _ -> false)
              events
          in
          if finished then Ok events
          else Error ("Provider", "incomplete-stream"))

(* compileRequest for a custom API: its name as api and protocol,
   the whole request as body, metadata key defaulting to provider. *)
let compile_custom ~provider (api : api) (req : Ai_loop.request) =
  let metadata_key =
    match api.metadata_key with Some key -> key | None -> provider
  in
  let body =
    Json.Object
      [
        ( "messages",
          Json.Array
            (List.map
               (fun (msg : Ai_loop.message) ->
                 Json.Object [ ("role", Json.String msg.role) ])
               req.messages) );
      ]
  in
  (api.name, api.name, metadata_key, body)
