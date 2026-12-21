(* WellKnown sources (core/src/wellknown.ts): manifests at
   <origin>/.well-known/opencode carrying an auth command, embedded
   config and a remote config URL with {env:NAME} substitution.
   Sources persist in one KV value; entries skip unreachable
   sources, keeping the last manifest so remote config still loads
   after a restart. HTTP, KV and the Updated publish are injected;
   the 15 second request timeout belongs to the transport. *)

type auth = { command : string list; env : string }

type remote_config = {
  url : string;
  headers : (string * string) list option;
}

type manifest = {
  auth : auth option;
  config : Json.t option; (* object; None covers absent and null *)
  remote_config : remote_config option;
}

type entry = { origin : string; integration_id : string; manifest : manifest }

(* GET returning (status, body); Error is the transport failure. *)
type http = {
  get :
    url:string ->
    headers:(string * string) list ->
    (int * string, string) result;
}

type kv = {
  get : string -> Json.t option;
  set : string -> Json.t -> unit;
  remove : string -> unit;
}

let sources_key = "wellknown:sources"
let manifest_key origin = "wellknown:manifest:" ^ origin
let config_key origin = "wellknown:config:" ^ origin
let updated_event = "wellknown.updated"

let strip_trailing_slashes value =
  let len = ref (String.length value) in
  while !len > 0 && value.[!len - 1] = '/' do
    decr len
  done;
  String.sub value 0 !len

let strings_of_json = function
  | Json.Array items ->
      List.fold_right
        (fun item acc ->
          match (item, acc) with
          | Json.String value, Some rest -> Some (value :: rest)
          | _ -> None)
        items (Some [])
  | _ -> None

let manifest_of_json = function
  | Json.Object fields ->
      let auth =
        match List.assoc_opt "auth" fields with
        | None -> Some None
        | Some (Json.Object auth_fields) -> (
            match
              ( Option.bind
                  (List.assoc_opt "command" auth_fields)
                  strings_of_json,
                Option.bind (List.assoc_opt "env" auth_fields) Json.as_string
              )
            with
            | Some command, Some env -> Some (Some { command; env })
            | _ -> None)
        | Some _ -> None
      in
      let config =
        match List.assoc_opt "config" fields with
        | None | Some Json.Null -> Some None
        | Some (Json.Object _ as value) -> Some (Some value)
        | Some _ -> None
      in
      let remote_config =
        match List.assoc_opt "remote_config" fields with
        | None -> Some None
        | Some (Json.Object remote_fields) -> (
            match
              Option.bind (List.assoc_opt "url" remote_fields) Json.as_string
            with
            | None -> None
            | Some url ->
                let headers =
                  match List.assoc_opt "headers" remote_fields with
                  | None -> Some None
                  | Some (Json.Object pairs) ->
                      List.fold_right
                        (fun (key, value) acc ->
                          match (Json.as_string value, acc) with
                          | Some value, Some rest -> Some ((key, value) :: rest)
                          | _ -> None)
                        pairs (Some [])
                      |> Option.map Option.some
                  | Some _ -> None
                in
                Option.map
                  (fun headers -> Some { url; headers })
                  headers)
        | Some _ -> None
      in
      (match (auth, config, remote_config) with
      | Some auth, Some config, Some remote_config ->
          Some { auth; config; remote_config }
      | _ -> None)
  | _ -> None

let manifest_to_json manifest =
  Json.Object
    ((match manifest.auth with
      | None -> []
      | Some auth ->
          [
            ( "auth",
              Json.Object
                [
                  ( "command",
                    Json.Array
                      (List.map (fun item -> Json.String item) auth.command) );
                  ("env", Json.String auth.env);
                ] );
          ])
    @ (match manifest.config with
      | None -> []
      | Some config -> [ ("config", config) ])
    @
    match manifest.remote_config with
    | None -> []
    | Some remote ->
        [
          ( "remote_config",
            Json.Object
              (( "url", Json.String remote.url)
              ::
              (match remote.headers with
              | None -> []
              | Some headers ->
                  [
                    ( "headers",
                      Json.Object
                        (List.map
                           (fun (key, value) -> (key, Json.String value))
                           headers) );
                  ])) );
        ])

(* HttpClient.filterStatusOk + schemaBodyJson, with the original
   error wording. *)
let fetch_json http ~url ~headers ~what =
  match (http : http).get ~url ~headers with
  | Error cause -> Error (Printf.sprintf "Failed to load %s from %s: %s" what url cause)
  | Ok (status, _) when status < 200 || status >= 300 ->
      Error
        (Printf.sprintf "Failed to load %s from %s: status %d" what url status)
  | Ok (_, body) -> (
      match Json.parse body with
      | Ok value -> Ok value
      | Error error ->
          Error
            (Printf.sprintf "Failed to load %s from %s: %s" what url
               (Json.error_to_string error)))

let inspect http origin =
  let url = strip_trailing_slashes origin ^ "/.well-known/opencode" in
  match
    fetch_json http ~url ~headers:[ ("accept", "application/json") ]
      ~what:"wellknown manifest"
  with
  | Error _ as error -> error
  | Ok value -> (
      match manifest_of_json value with
      | Some manifest -> Ok manifest
      | None ->
          Error
            (Printf.sprintf "Failed to load wellknown manifest from %s" url))

let substitute variables value =
  let buf = Buffer.create (String.length value) in
  let len = String.length value in
  let rec go at =
    if at < len then
      if
        at + 5 < len
        && String.sub value at 5 = "{env:"
      then
        match String.index_from_opt value (at + 5) '}' with
        | Some close when close > at + 5 ->
            let name = String.sub value (at + 5) (close - at - 5) in
            let replacement =
              match List.assoc_opt name variables with
              | Some value -> value
              | None -> Option.value (Sys.getenv_opt name) ~default:""
            in
            Buffer.add_string buf replacement;
            go (close + 1)
        | _ ->
            Buffer.add_char buf value.[at];
            go (at + 1)
      else begin
        Buffer.add_char buf value.[at];
        go (at + 1)
      end
  in
  go 0;
  Buffer.contents buf

let resolve_entry http entry variables =
  let configs =
    match entry.manifest.config with Some config -> [ config ] | None -> []
  in
  match entry.manifest.remote_config with
  | None -> Ok configs
  | Some remote ->
      let url = substitute variables remote.url in
      let headers =
        ("accept", "application/json")
        :: List.map
             (fun (key, value) -> (key, substitute variables value))
             (Option.value remote.headers ~default:[])
      in
      (match
         fetch_json http ~url ~headers ~what:"wellknown remote config"
       with
      | Error _ as error -> error
      | Ok (Json.Object _ as remote_json) -> (
          match Json.find "config" remote_json with
          | Some (Json.Object _ as config) -> Ok (configs @ [ config ])
          | _ -> Ok (configs @ [ remote_json ]))
      | Ok _ ->
          Error
            (Printf.sprintf "Failed to load wellknown remote config from %s"
               url))

let resolve http ~origin ?(variables = []) () =
  match inspect http origin with
  | Error _ as error -> error
  | Ok manifest ->
      resolve_entry http
        {
          origin;
          integration_id = strip_trailing_slashes origin;
          manifest;
        }
        variables

(* ---------- service ---------- *)

type service = {
  http : http;
  kv : kv;
  publish : unit -> unit;
  cache : (string, entry) Hashtbl.t;
  lock : Mutex.t;
}

let make_service ~http ~kv ~publish =
  { http; kv; publish; cache = Hashtbl.create 8; lock = Mutex.create () }

let with_lock service run =
  Mutex.lock service.lock;
  Fun.protect ~finally:(fun () -> Mutex.unlock service.lock) run

let read_origins service =
  match service.kv.get sources_key with
  | Some value -> Option.value (strings_of_json value) ~default:[]
  | None -> []

let load_entry service origin =
  match inspect service.http origin with
  | Ok manifest ->
      service.kv.set (manifest_key origin) (manifest_to_json manifest);
      Ok { origin; integration_id = origin; manifest }
  | Error error -> (
      (* An unreachable source keeps its last manifest so its remote
         config still loads after a restart. *)
      match
        Option.bind (service.kv.get (manifest_key origin)) manifest_of_json
      with
      | Some manifest -> Ok { origin; integration_id = origin; manifest }
      | None -> Error error)

let load_source service origin =
  match load_entry service origin with Ok entry -> Some entry | Error _ -> None

let entries service =
  let origins = read_origins service in
  let loaded =
    List.filter_map
      (fun origin ->
        match Hashtbl.find_opt service.cache origin with
        | Some entry -> Some entry
        | None -> load_source service origin)
      origins
  in
  Hashtbl.clear service.cache;
  List.iter
    (fun entry -> Hashtbl.replace service.cache entry.origin entry)
    loaded;
  loaded

let snapshot service =
  Hashtbl.fold (fun _ entry acc -> entry :: acc) service.cache []
  |> List.sort (fun a b -> String.compare a.origin b.origin)

let entry_equal a b =
  a.origin = b.origin
  && Json.equal (manifest_to_json a.manifest) (manifest_to_json b.manifest)

let refresh service =
  with_lock service (fun () ->
      let origins = read_origins service in
      if origins = [] then false
      else
        let loaded = List.filter_map (load_source service) origins in
        let current = snapshot service in
        let changed =
          List.length current <> List.length loaded
          || not (List.for_all2 entry_equal current loaded)
        in
        if not changed then false
        else begin
          Hashtbl.clear service.cache;
          List.iter
            (fun entry -> Hashtbl.replace service.cache entry.origin entry)
            loaded;
          service.publish ();
          true
        end)

let add service value =
  with_lock service (fun () ->
      let origin = strip_trailing_slashes value in
      match load_entry service origin with
      | Error _ as error -> error
      | Ok entry ->
          if entry.manifest.auth = None then
            Error (Printf.sprintf "No authentication method found at %s" origin)
          else begin
            let origins = read_origins service in
            let origins =
              if List.mem origin origins then origins else origins @ [ origin ]
            in
            service.kv.set sources_key
              (Json.Array (List.map (fun item -> Json.String item) origins));
            Hashtbl.replace service.cache origin entry;
            service.publish ();
            Ok entry
          end)

let remove service value =
  with_lock service (fun () ->
      let origin = strip_trailing_slashes value in
      let origins = read_origins service in
      service.kv.set sources_key
        (Json.Array
           (List.map
              (fun item -> Json.String item)
              (List.filter (fun item -> item <> origin) origins)));
      service.kv.remove (manifest_key origin);
      service.kv.remove (config_key origin);
      Hashtbl.remove service.cache origin;
      service.publish ())

let resolve_service service entry variables =
  match resolve_entry service.http entry variables with
  | Error _ as error -> error
  | Ok configs ->
      service.kv.set (config_key entry.origin) (Json.Array configs);
      Ok configs

let cached service origin =
  match service.kv.get (config_key origin) with
  | Some (Json.Array items)
    when List.for_all (function Json.Object _ -> true | _ -> false) items ->
      items
  | _ -> []

let clear_cached service origin = service.kv.remove (config_key origin)

let origins service = read_origins service

(* wellknown/plugin.ts: the integration is named by the origin's
   hostname (new URL(origin).hostname). *)
let hostname_of_origin origin =
  let rest =
    match String.index_opt origin ':' with
    | Some colon
      when colon + 2 < String.length origin
           && String.sub origin (colon + 1) 2 = "//" ->
        String.sub origin (colon + 3) (String.length origin - colon - 3)
    | _ -> origin
  in
  let stop =
    List.fold_left
      (fun acc char ->
        match (String.index_opt rest char, acc) with
        | Some index, Some current -> Some (min index current)
        | Some index, None -> Some index
        | None, current -> current)
      None [ '/'; ':'; '?'; '#' ]
  in
  let host =
    match stop with
    | Some index -> String.sub rest 0 index
    | None -> rest
  in
  if host = "" then origin else host
