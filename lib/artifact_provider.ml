(* Artifact providers, mirroring opencode's artifact.ts provider
   registry and plugin/provider/opencode-artifacts.ts (the Console
   provider): providers register with capabilities/audiences and a
   prompt, one is the default, and artifact_create's description is
   rendered from the active set. The local provider serves from
   this server; the console provider publishes to OpenCode Console
   (prepare -> missing blobs -> publish, slug from the title). *)

(* plugin/effect/artifact.ts ArtifactPublishInput *)
type publish_input = {
  id : string;
  title : string;
  entry : string;
  visibility : string;
  destination : string;
  manifest : Json.t;
  (* Asset path -> bytes. *)
  assets : (string * string) list;
  (* Server bundle/migration files, never served. *)
  server_files : (string * string) list;
  (* What the last create/update returned. *)
  receipt : Json.t option;
  session_id : string option;
}

(* plugin/effect/artifact.ts ArtifactTarget: where publishing
   would go for this artifact right now. *)
type target = { id : string; title : string; receipt : Json.t option }

(* ArtifactPublished: the url, and the receipt saved with the
   artifact and passed back to every later call. *)
type published = { url : string option; receipt : Json.t option }

type provider = {
  id : string;
  name : string;
  capabilities : string list;
  audiences : string list;
  default_audience : string;
  prompt : string;
  (* Where publishing goes, for the artifact_publish permission
     resource [<destination>:<visibility>]. *)
  destination : target -> (string, string) result;
  create : publish_input -> (published, string) result;
  update : string -> publish_input -> (published, string) result;
  read : string -> Json.t option -> ((string * string) list, string) result;
  delete : string -> Json.t option -> (unit, string) result;
}

type registry = {
  mutable providers : provider list;
  mutable default_id : string option;
}

let create_registry () = { providers = []; default_id = None }

(* The active registry (artifact.ts State): the CLI fills it with
   the local provider plus plugin providers; the tool namespace
   and the server artifact routes read the same set. *)
let active : registry ref = ref (create_registry ())

let add registry provider =
  registry.providers <-
    List.filter (fun existing -> existing.id <> provider.id) registry.providers
    @ [ provider ]

let remove registry id =
  registry.providers <-
    List.filter (fun existing -> existing.id <> id) registry.providers;
  if registry.default_id = Some id then registry.default_id <- None

let set_default registry id = registry.default_id <- Some id

let get registry id =
  List.find_opt (fun provider -> provider.id = id) registry.providers

let default_provider registry =
  match registry.default_id with
  | Some id -> (
      match get registry id with
      | Some _ as provider -> provider
      | None -> List.nth_opt registry.providers 0)
  | None -> List.nth_opt registry.providers 0

(* artifact.ts prompts(): the default provider and the others. *)
let prompts registry =
  match default_provider registry with
  | None -> None
  | Some default ->
      Some
        ( default,
          List.filter
            (fun provider -> provider.id <> default.id)
            registry.providers )

(* tool/plugin/artifact.ts renderCreateDescription. *)
let render_create_description registry =
  match prompts registry with
  | None -> None
  | Some (default, others) ->
      let describe provider =
        Printf.sprintf "%s [%s; %s]" provider.id
          (String.concat ", " provider.capabilities)
          (String.concat ", " provider.audiences)
      in
      let lines =
        [
          "Publish a new artifact to the default artifact provider or a named override.";
          Printf.sprintf "Default provider (%s): %s" (describe default)
            default.prompt;
        ]
        @ (if others = [] then []
           else
             [
               Printf.sprintf
                 "Other active providers (pass provider to override): %s."
                 (String.concat ", " (List.map describe others));
             ])
        @ [
            "Without artifact.json, every file is served as is. With it, only the assets folder is public: {\"assets\": \"dist\", \"spa\": true, \"server\": \"server.js\", \"bindings\": [{\"name\": \"DB\", \"kind\": \"sqlite\" | \"kv\" | \"blob\", \"migrations\": [\"migrations\"]}], \"crons\": [{\"schedule\": \"0 * * * *\", \"path\": \"/tasks/hourly\"}]}. Every key is optional, but name assets, server, or both, and keep them, migrations and artifact.json apart. A provider refuses what its capabilities lack.";
          ]
      in
      Some (String.concat "\n" lines)

(* The local provider descriptor (artifact.ts local provider). *)
let local_prompt =
  "Artifacts are served as HTML by this OpenCode server under a path of its own, so link assets relatively (./app.js, Vite's base: './'). Only people who can reach this server can open them."

(* --- Console provider (opencode-artifacts.ts) --- *)

let console_header = "x-opencode-artifacts"
let console_provider_id = "console"

(* Console's slug rules: lowercase letters, digits and single
   dashes, at most 54 characters. *)
let slugify name =
  let buffer = Buffer.create (String.length name) in
  let pending_dash = ref false in
  String.iter
    (fun c ->
      let c = Char.lowercase_ascii c in
      if (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '-' then (
        if c = '-' then pending_dash := Buffer.length buffer > 0
        else (
          if !pending_dash then Buffer.add_char buffer '-';
          pending_dash := false;
          Buffer.add_char buffer c))
      else pending_dash := Buffer.length buffer > 0)
    name;
  let slug = Buffer.contents buffer in
  let slug =
    if String.length slug > 54 then String.sub slug 0 54 else slug
  in
  let rec strip value =
    if value <> "" && value.[String.length value - 1] = '-' then
      strip (String.sub value 0 (String.length value - 1))
    else value
  in
  match strip slug with "" -> None | slug -> Some slug

(* The Console workspace a credential publishes to: the one its
   sign-in chose, or for an API key a fingerprint of the key.
   Another Console server is named too. *)
let workspace_of credential =
  match credential with
  | None | Some (Credential.External _) ->
      Error "OpenCode Console is not connected"
  | Some value ->
      let metadata =
        Option.value
          (match value with
          | Credential.Key { metadata; _ } -> metadata
          | Credential.OAuth { metadata; _ } -> metadata
          | Credential.External { metadata; _ } -> metadata)
          ~default:[]
      in
      let workspace =
        match List.assoc_opt "orgID" metadata with
        | Some (Json.String org_id) -> Some org_id
        | _ -> (
            match value with
            | Credential.Key { key; _ } ->
                Some
                  ("key-"
                  ^ String.sub (Provider_bedrock.sha256_hex key) 0 12)
            | _ -> (
                match List.assoc_opt "accountID" metadata with
                | Some (Json.String account_id) ->
                    Some ("account-" ^ account_id)
                | _ -> None))
      in
      (match workspace with
      | None -> Error "OpenCode Console's sign-in names no workspace"
      | Some workspace ->
          let server = Connect.console_server metadata in
          if server = Connect.console_default_server then
            Ok ("console:" ^ workspace)
          else
            let host =
              let without_scheme =
                match String.index_opt server '/' with
                | Some index
                  when index + 2 < String.length server
                       && String.sub server index 3 = "://" ->
                    String.sub server (index + 3)
                      (String.length server - index - 3)
                | _ -> server
              in
              match String.index_opt without_scheme '/' with
              | Some index -> String.sub without_scheme 0 index
              | None -> without_scheme
            in
            Ok ("console:" ^ host ^ ":" ^ workspace))

(* Transport: method, path, body (JSON text or raw bytes) ->
   (status, body). Headers/credential are the host's concern. *)
type console_transport =
  method_:string ->
  path:string ->
  body:string option ->
  (int * string, string) result

let problem_of body =
  match Json.parse body with
  | Ok json ->
      ( (match Json.find "message" json with
        | Some (Json.String message) -> Some message
        | _ -> None),
        match Json.find "owner" json with
        | Some (Json.String owner) -> Some owner
        | _ -> None )
  | Error _ -> (None, None)

(* Sends Console requests; a refusal fails in plain words about the
   artifact slug. Deleting one Console no longer has succeeds. *)
let console_send transport ~slug ~method_ ~path ?body () =
  match transport ~method_ ~path ~body with
  | Error _ as error -> error
  | Ok (status, response_body) ->
      if status < 300 || (method_ = "DELETE" && status = 404) then
        Ok response_body
      else
        let message, owner = problem_of response_body in
        Error
          (match owner with
          | Some owner ->
              Printf.sprintf
                "%s already shared an OpenCode Console artifact named %s; give this one another title"
                owner slug
          | None ->
              if status = 404 then
                if method_ = "GET" then
                  "OpenCode Console has no artifact named " ^ slug
                else "Artifacts are off for this OpenCode Console workspace"
              else
                Option.value message
                  ~default:
                    (Printf.sprintf "OpenCode Console answered %d" status))

let console_publish transport ~slug ~replace ~wakes_session input =
  (* Console opens an artifact at its root index.html or index.md. *)
  if input.entry <> "index.html" && input.entry <> "index.md" then
    Error
      (Printf.sprintf
         "OpenCode Console opens artifacts at index.html or index.md, not %s"
         input.entry)
  else
    let files =
      List.map
        (fun (path, bytes) ->
          (path, bytes, Provider_bedrock.sha256_hex bytes))
        input.assets
    in
    let prepare_body =
      Json.Object
        ([
           ("slug", Json.String slug);
           ( "files",
             Json.Array
               (List.map
                  (fun (path, bytes, sha256) ->
                    Json.Object
                      [
                        ("path", Json.String path);
                        ("sha256", Json.String sha256);
                        ("bytes", Json.Number (string_of_int (String.length bytes)));
                      ])
                  files) );
         ]
        @ if replace then [ ("replace", Json.Bool true) ] else [])
    in
    match
      console_send transport ~slug ~method_:"POST"
        ~path:"/api/artifacts/prepare"
        ~body:(Json.to_string prepare_body) ()
    with
    | Error _ as error -> error
    | Ok prepared -> (
        let missing =
          match Json.parse prepared with
          | Ok json -> (
              match Json.find "missing" json with
              | Some (Json.Array items) ->
                  List.filter_map
                    (function Json.String sha -> Some sha | _ -> None)
                    items
              | _ -> [])
          | Error _ -> []
        in
        (* Files with the same bytes upload once. *)
        let uploads =
          files
          |> List.filter (fun (_, _, sha256) -> List.mem sha256 missing)
          |> List.fold_left
               (fun acc (_, bytes, sha256) ->
                 if List.mem_assoc sha256 acc then acc
                 else (sha256, bytes) :: acc)
               []
          |> List.rev
        in
        let rec upload = function
          | [] -> Ok ()
          | (sha256, bytes) :: rest -> (
              match
                console_send transport ~slug ~method_:"PUT"
                  ~path:("/api/artifacts/blobs/" ^ sha256)
                  ~body:bytes ()
              with
              | Ok _ -> upload rest
              | Error _ as error -> error)
        in
        match upload uploads with
        | Error _ as error -> error
        | Ok () ->
            let title =
              let title =
                if String.length input.title > 200 then
                  String.sub input.title 0 200
                else input.title
              in
              String.trim title
            in
            let publish_body =
              Json.Object
                ([
                   ("title", Json.String title);
                   ( "files",
                     Json.Array
                       (List.map
                          (fun (path, _, sha256) ->
                            Json.Object
                              [
                                ("path", Json.String path);
                                ("sha256", Json.String sha256);
                              ])
                          files) );
                 ]
                @ (if replace then [ ("replace", Json.Bool true) ] else [])
                @
                match wakes_session with
                | Some session_id -> [ ("sessionID", Json.String session_id) ]
                | None -> [])
            in
            (match
               console_send transport ~slug ~method_:"PUT"
                 ~path:("/api/artifacts/" ^ slug)
                 ~body:(Json.to_string publish_body) ()
             with
            | Error _ as error -> error
            | Ok published -> (
                match Json.parse published with
                | Ok json -> (
                    match Json.find "url" json with
                    | Some (Json.String url) -> Ok url
                    | _ ->
                        Error "OpenCode Console returned no artifact URL")
                | Error _ ->
                    Error "OpenCode Console returned an invalid response")))

(* The console provider. [storage] keeps artifact-slug:<id>;
   [wakes] makes comments wake the session (root session resolved by
   the host into [wakes_session]). *)
let console_provider ~transport ~credential ~storage_get ~storage_set
    ~storage_remove ~wakes =
  let slug_key id = "artifact-slug:" ^ id in
  let slug_of id =
    match storage_get (slug_key id) with
    | Some slug -> Ok slug
    | None -> Error ("No OpenCode Console artifact for " ^ id)
  in
  {
    id = console_provider_id;
    name = "OpenCode Console";
    capabilities = [ "static" ];
    audiences = [ "private" ];
    default_audience = "private";
    prompt =
      "Artifacts are private pages the workspace's members open and comment on inside OpenCode Console. Each needs an index.html or index.md at its root."
      ^ if wakes then " Comments wake this session." else "";
    destination = (fun _target -> workspace_of (credential ()));
    create =
      (fun input ->
        (* A suffix from the ID, so two artifacts with one title
           never publish over each other. *)
        let base =
          match slugify input.title with
          | Some slug ->
              let slug =
                if String.length slug > 47 then String.sub slug 0 47
                else slug
              in
              let rec strip value =
                if value <> "" && value.[String.length value - 1] = '-' then
                  strip (String.sub value 0 (String.length value - 1))
                else value
              in
              strip slug
          | None -> "artifact"
        in
        let suffix =
          let id = input.id in
          let tail =
            if String.length id > 6 then
              String.sub id (String.length id - 6) 6
            else id
          in
          String.lowercase_ascii tail
        in
        let slug = base ^ "-" ^ suffix in
        match
          console_publish transport ~slug ~replace:false
            ~wakes_session:(if wakes then input.session_id else None)
            input
        with
        | Error _ as error -> error
        | Ok url ->
            storage_set (slug_key input.id) slug;
            Ok { url = Some url; receipt = None });
    update =
      (fun id input ->
        match slug_of id with
        | Error _ as error -> error
        | Ok slug -> (
            match
              console_publish transport ~slug ~replace:true
                ~wakes_session:(if wakes then input.session_id else None)
                input
            with
            | Error _ as error -> error
            | Ok url -> Ok { url = Some url; receipt = None }));
    read =
      (fun id _receipt ->
        match slug_of id with
        | Error _ as error -> error
        | Ok slug -> (
            match
              console_send transport ~slug ~method_:"GET"
                ~path:("/api/artifacts/" ^ slug ^ "/files") ()
            with
            | Error _ as error -> error
            | Ok listing -> (
                match Json.parse listing with
                | Error _ ->
                    Error "OpenCode Console returned an invalid response"
                | Ok json ->
                    let revision =
                      match Json.find "revision" json with
                      | Some (Json.Number text) -> text
                      | _ -> "0"
                    in
                    let files =
                      match Json.find "files" json with
                      | Some (Json.Array items) -> items
                      | _ -> []
                    in
                    let rec collect acc = function
                      | [] -> Ok (List.rev acc)
                      | item :: rest -> (
                          match item with
                          | Json.Object fields -> (
                              match
                                ( List.assoc_opt "path" fields,
                                  List.assoc_opt "sha256" fields,
                                  List.assoc_opt "text" fields )
                              with
                              | Some (Json.String path), _, Some (Json.String text) ->
                                  collect ((path, text) :: acc) rest
                              | Some (Json.String path), Some (Json.String sha256), _ -> (
                                  match
                                    console_send transport ~slug
                                      ~method_:"GET"
                                      ~path:
                                        ("/api/artifacts/" ^ slug
                                       ^ "/blobs/" ^ sha256 ^ "?revision="
                                       ^ revision)
                                      ()
                                  with
                                  | Ok bytes ->
                                      collect ((path, bytes) :: acc) rest
                                  | Error _ as error -> error)
                              | _ -> collect acc rest)
                          | _ -> collect acc rest)
                    in
                    collect [] files)));
    delete =
      (fun id _receipt ->
        match slug_of id with
        | Error _ as error -> error
        | Ok slug -> (
            match
              console_send transport ~slug ~method_:"DELETE"
                ~path:("/api/artifacts/" ^ slug) ()
            with
            | Error _ as error -> error
            | Ok _ ->
                storage_remove (slug_key id);
                Ok ()));
  }
