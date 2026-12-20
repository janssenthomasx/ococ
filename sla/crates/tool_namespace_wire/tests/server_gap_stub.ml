(* Stub: lib/server_gap.ml surface tool_namespace_wire uses.
   The artifact bundle/manifest/inline functions are verbatim
   from the real module (including artifact_invalid response
   shape); state/collection/automations_enabled_for/registry_of
   keep the real semantics over a lite state; artifact_handler
   and automation_handler are scripted response queues (the
   server routes themselves are host behavior; the wire only
   branches on status/body and forwards operation/params/body,
   all logged with a state snapshot). *)

type scripted_response = {
  status : int;
  body : string;
  set_collection : (string * Json.t list) option;
}

type state = {
  mutable machines_enabled : bool;
  mutable directory : string;
  mutable project_id : string;
  collections : (string, Json.t list ref) Hashtbl.t;
  mutable flags : Json.t;
  mutable registry : Machine_link.registry option;
  mutable automation_directory_config : (string -> bool option) option;
  mutable artifact_queue : scripted_response option list;
  mutable automation_queue : scripted_response option list;
  log : string list ref;
}

let make_state () =
  {
    machines_enabled = false;
    directory = "";
    project_id = "";
    collections = Hashtbl.create 4;
    flags = Json.Object [];
    registry = None;
    automation_directory_config = None;
    artifact_queue = [];
    automation_queue = [];
    log = Log.entries;
  }

let collection state name =
  match Hashtbl.find_opt state.collections name with
  | Some items -> items
  | None ->
      let items = ref [] in
      Hashtbl.replace state.collections name items;
      items

let seed state name items = (collection state name) := items

let registry_of state =
  match state.registry with
  | Some registry -> registry
  | None ->
      state.log := !(state.log) @ [ "server.registry_of create" ];
      let registry = Machine_link.make_registry () in
      state.registry <- Some registry;
      registry

let automations_on state =
  Json.find "automations" state.flags <> Some (Json.Bool false)

let automations_enabled_for state directory =
  state.log :=
    !(state.log)
    @ [ "server.automations_enabled_for directory=" ^ directory ];
  match state.automation_directory_config with
  | Some hook -> (
      match hook directory with
      | Some enabled -> enabled
      | None -> automations_on state)
  | None -> automations_on state

(* --- error responses (real shapes) --- *)

let json ?status value = Http_server.json_response ?status value

let error tag fields message =
  let status =
    match tag with
    | "InvalidRequestError" -> 400
    | "ForbiddenError" -> 403
    | "UnauthorizedError" -> 401
    | "ConflictError" -> 409
    | "ServiceUnavailableError" -> 503
    | _ -> 500
  in
  let ordered =
    match tag with
    | "InvalidRequestError" | "ConflictError" | "ServiceUnavailableError"
    | "UnknownError" ->
        ("message", Json.String message) :: fields
    | "RpcError" | "RpcInternalError" ->
        let type_field = List.filter (fun (k, _) -> k = "type") fields in
        let rest = List.filter (fun (k, _) -> k <> "type") fields in
        type_field @ [ ("message", Json.String message) ] @ rest
    | _ -> fields @ [ ("message", Json.String message) ]
  in
  json ~status (Json.Object (("_tag", Json.String tag) :: ordered))

let invalid ?field ?kind message =
  error "InvalidRequestError"
    ((match kind with
      | Some kind -> [ ("kind", Json.String kind) ]
      | None -> [])
     @
     match field with
     | Some field -> [ ("field", Json.String field) ]
     | None -> [])
    message

let artifact_invalid ?field message =
  invalid ~kind:"artifact_invalid" ?field message

(* --- artifact bundle (verbatim from lib/server_gap.ml) --- *)

let artifact_manifest_file = "artifact.json"

let normalize_artifact_path raw =
  let trimmed = String.map (fun c -> if c = '\\' then '/' else c) raw in
  let rec strip_prefix prefix value =
    if
      String.length value >= String.length prefix
      && String.sub value 0 (String.length prefix) = prefix
    then
      strip_prefix prefix
        (String.sub value (String.length prefix)
           (String.length value - String.length prefix))
    else value
  in
  let trimmed = strip_prefix "./" trimmed in
  let trimmed = strip_prefix "/" trimmed in
  if trimmed = "" || String.contains trimmed '\x00' then
    Error
      (artifact_invalid ~field:"files"
         (Printf.sprintf "Invalid artifact file path: %s"
            (Json.to_string (Json.String raw))))
  else
    let segments = String.split_on_char '/' trimmed in
    if
      List.exists
        (fun part -> part = "" || part = "." || part = "..")
        segments
    then
      Error
        (artifact_invalid ~field:"files"
           (Printf.sprintf "Artifact file path must stay relative: %s"
              (Json.to_string (Json.String raw))))
    else Ok (String.concat "/" segments)

let normalize_artifact_files files =
  if files = [] then
    Error
      (artifact_invalid ~field:"files"
         "Artifact must include at least one file")
  else
    let rec go acc = function
      | [] -> Ok (List.rev acc)
      | (path, content) :: rest -> (
          match normalize_artifact_path path with
          | Error _ as error -> error
          | Ok clean ->
              go
                ((clean, content)
                 :: List.filter (fun (name, _) -> name <> clean) acc)
                rest)
    in
    go [] files

type artifact_manifest = {
  assets : string option;
  spa : bool;
  server : string option;
  bindings : Json.t list;
  crons : Json.t list;
}

let empty_manifest =
  { assets = None; spa = false; server = None; bindings = []; crons = [] }

let manifest_json manifest =
  Json.Object
    ((match manifest.assets with
      | Some assets -> [ ("assets", Json.String assets) ]
      | None -> [])
     @ [ ("spa", Json.Bool manifest.spa) ]
     @ (match manifest.server with
        | Some server -> [ ("server", Json.String server) ]
        | None -> [])
     @ [
         ("bindings", Json.Array manifest.bindings);
         ("crons", Json.Array manifest.crons);
       ])

let manifest_of_json = function
  | Some (Json.Object fields) ->
      let string name =
        match List.assoc_opt name fields with
        | Some (Json.String value) -> Some value
        | _ -> None
      in
      let array name =
        match List.assoc_opt name fields with
        | Some (Json.Array items) -> items
        | _ -> []
      in
      {
        assets = string "assets";
        spa = List.assoc_opt "spa" fields = Some (Json.Bool true);
        server = string "server";
        bindings = array "bindings";
        crons = array "crons";
      }
  | _ -> empty_manifest

let read_artifact_manifest raw =
  let invalid_manifest message =
    Error
      (artifact_invalid ~field:"files"
         ("Invalid artifact.json: " ^ message))
  in
  match Json.parse raw with
  | Error message -> invalid_manifest (Json.error_to_string message)
  | Ok (Json.Object fields) -> (
      let opt_string name =
        match List.assoc_opt name fields with
        | None -> Ok None
        | Some (Json.String value) -> Ok (Some value)
        | Some _ -> invalid_manifest (name ^ " must be a string")
      in
      let opt_bool name =
        match List.assoc_opt name fields with
        | None -> Ok false
        | Some (Json.Bool value) -> Ok value
        | Some _ -> invalid_manifest (name ^ " must be a boolean")
      in
      let opt_array name =
        match List.assoc_opt name fields with
        | None -> Ok []
        | Some (Json.Array items) -> Ok items
        | Some _ -> invalid_manifest (name ^ " must be an array")
      in
      let validate_bindings bindings =
        let rec go index = function
          | [] -> Ok bindings
          | Json.Object fields :: rest ->
              let name_ok =
                match List.assoc_opt "name" fields with
                | Some (Json.String _) -> true
                | _ -> false
              in
              let kind_ok =
                match List.assoc_opt "kind" fields with
                | Some (Json.String ("sqlite" | "kv" | "blob")) -> true
                | _ -> false
              in
              let migrations_ok =
                match List.assoc_opt "migrations" fields with
                | None -> true
                | Some (Json.Array items) ->
                    List.for_all
                      (function Json.String _ -> true | _ -> false)
                      items
                | Some _ -> false
              in
              if not name_ok then
                invalid_manifest
                  (Printf.sprintf "bindings[%d].name must be a string" index)
              else if not kind_ok then
                invalid_manifest
                  (Printf.sprintf
                     "bindings[%d].kind must be one of sqlite, kv, blob"
                     index)
              else if not migrations_ok then
                invalid_manifest
                  (Printf.sprintf
                     "bindings[%d].migrations must be an array of strings"
                     index)
              else go (index + 1) rest
          | _ :: _ ->
              invalid_manifest
                (Printf.sprintf "bindings[%d] must be an object" index)
        in
        go 0 bindings
      in
      let validate_crons crons =
        let rec go index = function
          | [] -> Ok crons
          | Json.Object fields :: rest ->
              let schedule_ok =
                match List.assoc_opt "schedule" fields with
                | Some (Json.String _) -> true
                | _ -> false
              in
              let path_ok =
                match List.assoc_opt "path" fields with
                | None | Some (Json.String _) -> true
                | Some _ -> false
              in
              if not schedule_ok then
                invalid_manifest
                  (Printf.sprintf "crons[%d].schedule must be a string" index)
              else if not path_ok then
                invalid_manifest
                  (Printf.sprintf "crons[%d].path must be a string" index)
              else go (index + 1) rest
          | _ :: _ ->
              invalid_manifest
                (Printf.sprintf "crons[%d] must be an object" index)
        in
        go 0 crons
      in
      let bindings_result =
        match opt_array "bindings" with
        | Ok bindings -> validate_bindings bindings
        | Error _ as error -> error
      in
      let crons_result =
        match opt_array "crons" with
        | Ok crons -> validate_crons crons
        | Error _ as error -> error
      in
      match
        ( opt_string "assets",
          opt_string "server",
          opt_bool "spa",
          bindings_result,
          crons_result )
      with
      | Ok assets, Ok server, Ok spa, Ok bindings, Ok crons ->
          let normalize_opt = function
            | None -> Ok None
            | Some value -> (
                match normalize_artifact_path value with
                | Ok clean -> Ok (Some clean)
                | Error _ as error -> error)
          in
          (match (normalize_opt assets, normalize_opt server) with
           | Ok assets, Ok server ->
               let migrations =
                 List.concat_map
                   (fun binding ->
                     match binding with
                     | Json.Object fields -> (
                         match List.assoc_opt "migrations" fields with
                         | Some (Json.Array items) ->
                             List.filter_map Json.as_string items
                         | _ -> [])
                     | _ -> [])
                   bindings
               in
               let rec normalize_all acc = function
                 | [] -> Ok (List.rev acc)
                 | value :: rest -> (
                     match normalize_artifact_path value with
                     | Ok clean -> normalize_all (clean :: acc) rest
                     | Error _ as error -> error)
               in
               (match normalize_all [] migrations with
                | Ok migrations ->
                    Ok ({ assets; spa; server; bindings; crons }, migrations)
                | Error _ as error -> error)
           | Error _ as error, _ -> error
           | _, (Error _ as error) -> error)
      | Error _ as error, _, _, _, _ -> error
      | _, (Error _ as error), _, _, _ -> error
      | _, _, (Error _ as error), _, _ -> error
      | _, _, _, (Error _ as error), _ -> error
      | _, _, _, _, (Error _ as error) -> error)
  | Ok _ -> invalid_manifest "expected an object"

let artifact_within root path =
  path = root
  || (String.length path > String.length root
      && String.sub path 0 (String.length root + 1) = root ^ "/")

let resolve_artifact_entry files requested =
  match requested with
  | Some entry -> (
      match normalize_artifact_path entry with
      | Error _ as error -> error
      | Ok clean ->
          if List.mem_assoc clean files then Ok clean
          else
            Error
              (artifact_invalid ~field:"entry"
                 ("Entry file not found in files: " ^ clean)))
  | None ->
      if List.mem_assoc "index.html" files then Ok "index.html"
      else if List.mem_assoc "index.md" files then Ok "index.md"
      else if List.length files = 1 then Ok (fst (List.hd files))
      else
        Error
          (artifact_invalid ~field:"entry"
             "Include \"index.html\" or \"index.md\", or specify \
              \"entry\" when publishing multiple files")

type artifact_bundle = {
  entry : string;
  manifest : artifact_manifest;
  published : (string * string) list;
  needs : string list;
  assets : (string * string) list;
  server_files : (string * string) list;
}

let bundle_needs manifest has_assets =
  (if has_assets then [ "static" ] else [])
  @ (if manifest.spa then [ "spa" ] else [])
  @ (if manifest.server = None then [] else [ "server-code" ])
  @ List.filter_map
      (fun binding ->
        match binding with
        | Json.Object fields -> (
            match List.assoc_opt "kind" fields with
            | Some (Json.String kind) -> Some kind
            | _ -> None)
        | _ -> None)
      manifest.bindings
  @ if manifest.crons = [] then [] else [ "cron" ]

let read_artifact_bundle files requested previous =
  match List.assoc_opt artifact_manifest_file files with
  | None ->
      let requested =
        match requested with
        | Some _ as value -> value
        | None -> (
            match previous with
            | Some entry when List.mem_assoc entry files -> Some entry
            | _ -> None)
      in
      (match resolve_artifact_entry files requested with
       | Error _ as error -> error
       | Ok entry ->
           Ok
             {
               entry;
               manifest = empty_manifest;
               published = files;
               needs = bundle_needs empty_manifest true;
               assets = files;
               server_files = [];
             })
  | Some raw -> (
      match read_artifact_manifest raw with
      | Error _ as error -> error
      | Ok (manifest, migrations) ->
          let invalid reason =
            Error (artifact_invalid ~field:"files" reason)
          in
          if manifest.assets = None && manifest.server = None then
            invalid
              "artifact.json must name an assets folder, a server \
               bundle, or both"
          else if
            manifest.server = None
            && (manifest.bindings <> [] || manifest.crons <> [])
          then
            invalid
              "artifact.json's bindings and crons need a server bundle"
          else
            let roots =
              List.filter_map Fun.id [ manifest.assets; manifest.server ]
              @ migrations @ [ artifact_manifest_file ]
            in
            let rec overlap = function
              | [] -> None
              | root :: rest -> (
                  match
                    List.find_opt
                      (fun other ->
                        artifact_within root other
                        || artifact_within other root)
                      rest
                  with
                  | Some other -> Some (root, other)
                  | None -> overlap rest)
            in
            (match overlap roots with
             | Some (a, b) ->
                 invalid
                   (Printf.sprintf
                      "artifact.json's %s and %s overlap; keep assets, \
                       server and migrations apart"
                      a b)
             | None ->
                 let asset_files =
                   match manifest.assets with
                   | None -> []
                   | Some assets ->
                       List.filter_map
                         (fun (path, content) ->
                           let prefix = assets ^ "/" in
                           if
                             String.length path > String.length prefix
                             && String.sub path 0 (String.length prefix)
                                = prefix
                           then
                             Some
                               ( String.sub path (String.length prefix)
                                   (String.length path
                                   - String.length prefix),
                                 content )
                           else None)
                         files
                 in
                 if manifest.assets <> None && asset_files = [] then
                   invalid
                     (Printf.sprintf
                        "artifact.json's assets folder %s has no files"
                        (Option.value manifest.assets ~default:""))
                 else if
                   manifest.server <> None
                   && not
                        (List.mem_assoc
                           (Option.value manifest.server ~default:"")
                           files)
                 then
                   invalid
                     (Printf.sprintf
                        "artifact.json's server bundle %s is missing"
                        (Option.value manifest.server ~default:""))
                 else
                   let empty_migration =
                     List.find_opt
                       (fun root ->
                         not
                           (List.exists
                              (fun (path, _) ->
                                artifact_within root path && path <> root)
                              files))
                       migrations
                   in
                   (match empty_migration with
                    | Some root ->
                        invalid
                          (Printf.sprintf
                             "artifact.json's migrations folder %s has \
                              no files"
                             root)
                    | None ->
                        if
                          manifest.spa
                          && not (List.mem_assoc "index.html" asset_files)
                        then
                          invalid
                            (Printf.sprintf
                               "A single-page app needs %s/index.html"
                               (Option.value manifest.assets
                                  ~default:"its assets folder"))
                        else
                          let server_roots =
                            List.filter_map Fun.id [ manifest.server ]
                            @ migrations
                          in
                          let server_files =
                            List.filter
                              (fun (path, _) ->
                                List.exists
                                  (fun root -> artifact_within root path)
                                  server_roots)
                              files
                          in
                          let entry_result =
                            if manifest.spa then Ok "index.html"
                            else if manifest.assets = None then
                              Ok
                                (Option.value manifest.server
                                   ~default:artifact_manifest_file)
                            else
                              let requested =
                                match requested with
                                | Some _ as value -> value
                                | None -> (
                                    match previous with
                                    | Some entry
                                      when List.mem_assoc entry asset_files ->
                                        Some entry
                                    | _ -> None)
                              in
                              resolve_artifact_entry asset_files requested
                          in
                          (match entry_result with
                           | Error _ as error -> error
                           | Ok entry ->
                               let published =
                                 List.filter
                                   (fun (path, _) ->
                                     path = artifact_manifest_file
                                     || (match manifest.assets with
                                         | Some assets ->
                                             artifact_within assets path
                                         | None -> false)
                                     || List.mem_assoc path server_files)
                                   files
                               in
                               Ok
                                 {
                                   entry;
                                   manifest;
                                   published;
                                   needs =
                                     bundle_needs manifest
                                       (asset_files <> []);
                                   assets = asset_files;
                                   server_files;
                                 }))))

(* Tool_edit.is_valid_utf8 (verbatim algorithm). *)
let is_valid_utf8 s =
  let n = String.length s in
  let cont i = i < n && Char.code s.[i] land 0xC0 = 0x80 in
  let rec go i =
    if i >= n then true
    else
      let c = Char.code s.[i] in
      if c < 0x80 then go (i + 1)
      else if c >= 0xC2 && c <= 0xDF then cont (i + 1) && go (i + 2)
      else if c = 0xE0 then
        i + 2 < n
        && Char.code s.[i + 1] >= 0xA0
        && Char.code s.[i + 1] <= 0xBF
        && cont (i + 2) && go (i + 3)
      else if c >= 0xE1 && c <= 0xEC then
        cont (i + 1) && cont (i + 2) && go (i + 3)
      else if c = 0xED then
        i + 2 < n
        && Char.code s.[i + 1] >= 0x80
        && Char.code s.[i + 1] <= 0x9F
        && cont (i + 2) && go (i + 3)
      else if c >= 0xEE && c <= 0xEF then
        cont (i + 1) && cont (i + 2) && go (i + 3)
      else if c = 0xF0 then
        i + 3 < n
        && Char.code s.[i + 1] >= 0x90
        && Char.code s.[i + 1] <= 0xBF
        && cont (i + 2) && cont (i + 3) && go (i + 4)
      else if c >= 0xF1 && c <= 0xF3 then
        cont (i + 1) && cont (i + 2) && cont (i + 3) && go (i + 4)
      else if c = 0xF4 then
        i + 3 < n
        && Char.code s.[i + 1] >= 0x80
        && Char.code s.[i + 1] <= 0x8F
        && cont (i + 2) && cont (i + 3) && go (i + 4)
      else false
  in
  go 0

let inline_artifact_files files entry =
  let sorted =
    List.sort
      (fun (a, _) (b, _) ->
        match (a = entry, b = entry) with
        | true, false -> -1
        | false, true -> 1
        | _ -> String.compare a b)
      files
  in
  let total = ref 0 in
  List.fold_left
    (fun (included, omitted) (path, content) ->
      let size = String.length content in
      if
        size > 64 * 1024
        || !total + size > 256 * 1024
        || not (is_valid_utf8 content)
      then (included, (path, Json.Number (string_of_int size)) :: omitted)
      else begin
        total := !total + size;
        ((path, Json.String content) :: included, omitted)
      end)
    ([], []) sorted
  |> fun (included, omitted) -> (List.rev included, List.rev omitted)

(* --- scripted server handlers --- *)

let snapshot state =
  Printf.sprintf "flags=%s directory=%s project=%s machines_enabled=%b"
    (Json.to_string state.flags) state.directory state.project_id
    state.machines_enabled

let run_scripted state queue request operation params =
  state.log :=
    !(state.log)
    @ [
        Printf.sprintf
          "server.call operation=%s params=[%s] method=%s path=%s body=%s %s"
          operation
          (String.concat ","
             (List.map (fun (k, v) -> k ^ "=" ^ v) params))
          request.Http_server.method_ request.Http_server.path
          request.Http_server.body (snapshot state);
      ];
  match queue with
  | [] -> (None, [])
  | scripted :: rest -> (
      match scripted with
      | None -> (None, rest)
      | Some response ->
          (match response.set_collection with
           | Some (name, items) -> seed state name items
           | None -> ());
          ( Some
              {
                Http_server.status = response.status;
                headers = [ ("content-type", "application/json") ];
                body = response.body;
              },
            rest ))

let artifact_handler state request operation params =
  let response, rest =
    run_scripted state state.artifact_queue request operation params
  in
  state.artifact_queue <- rest;
  response

let automation_handler state request operation params =
  let response, rest =
    run_scripted state state.automation_queue request operation params
  in
  state.automation_queue <- rest;
  response
