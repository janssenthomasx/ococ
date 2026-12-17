(* Plugin load wiring: discovery + configured entries -> Plugin_js
   host -> hook dispatch + tool registration into the tool loop.

   Semantics transcribed from the original (read as plain text):
   - core/config/plugin/source.ts: discovered plugins first,
     explicit config last (it can remove auto-discovered ones with
     "-target"); "./" "../" resolve against the config directory,
     "file://" unwraps; a configured local path that is a file is
     warned about ("configured plugin path must be a directory")
     and skipped, while auto-discovered standalone .ts/.js files
     are the legacy form and still load.
   - core/plugin/source-directory.ts: each config directory's
     "plugin"/"plugins" children, sorted by target path.
   - core/plugin/module.ts: a directory loads its server
     entrypoint; failures become Plugin.Info state failed with the
     original message, never abort the remaining plugins.
   - core/plugin/hooks.ts: callbacks run in registration (load)
     order over a shared mutable event; provider-scoped callbacks
     only run for that provider; only tool execute.before may
     fail and reject the call, every other failure is swallowed.
   - plugin tool transform: tools a plugin adds join the tool
     registry by name and execute through the same settlement as
     built-in tools (tool/runtime.ts content normalization:
     string content becomes one text part).

   Package (npm/git) specifiers install through the caller's
   installer (Cli_wire.load_plugins ~install, Npm.add) and then
   load as installed {directory, name}; without an installer they
   are reported failed with the entrypoint wording. *)

type target_kind = Discovered | Configured

type plan_item = {
  target : string;
  options : (string * Json.t) list;
  kind : target_kind;
  (* Installed package name (plugin/module.ts Host.resolve
     installed {directory, name, ...}); [None] for local targets,
     whose manifest name only applies with declared exports. *)
  name : string option;
}

type plan = { items : plan_item list; diagnostics : string list }

(* Lexical cleanup so "./mine" resolved against the config
   directory and a discovered path naming the same directory
   compare equal for remove operations. *)
let normalize_path path =
  let parts = String.split_on_char '/' path in
  let rec go acc = function
    | [] -> List.rev acc
    | "." :: rest -> go acc rest
    | ".." :: rest -> (
        match acc with
        | [] -> go [ ".." ] rest
        | ".." :: _ -> go (".." :: acc) rest
        | "" :: _ -> go acc rest
        | _ :: tail -> go tail rest)
    | part :: rest -> go (part :: acc) rest
  in
  String.concat "/" (go [] parts)

let is_local_path target =
  String.starts_with ~prefix:"/" target
  || String.starts_with ~prefix:"./" target
  || String.starts_with ~prefix:"../" target
  || Sys.file_exists target

(* Build the load plan: discovery across [config_directories] in
   order, then configured [entries] resolved against
   [config_directory]; remove operations and skipped targets
   (wildcards, builtin ids) drop out through Plugin.apply_operations
   and Plugin.is_skipped_target. *)
let plan ~config_directories ~config_directory (entries : Plugin.entry list) :
    plan =
  let discovered =
    List.concat_map Plugin.discover_in config_directories
    |> List.map normalize_path
    |> List.map (fun target ->
           ( Plugin.Add { target; options = [] },
             { target; options = []; kind = Discovered; name = None } ))
  in
  let diagnostics = ref [] in
  let configured =
    List.filter_map
      (fun entry ->
        match Plugin.operation_of_entry entry with
        | Error message ->
            diagnostics := message :: !diagnostics;
            None
        | Ok operation ->
            let operation =
              match
                Plugin.operation_resolved ~config_directory operation
              with
              | Plugin.Add { target; options } ->
                  Plugin.Add { target = normalize_path target; options }
              | Plugin.Remove target -> Plugin.Remove (normalize_path target)
            in
            let item =
              match operation with
              | Plugin.Add { target; options } ->
                  Some { target; options; kind = Configured; name = None }
              | Plugin.Remove _ -> None
            in
            Some (operation, item))
      entries
  in
  let operations =
    List.map fst discovered @ List.map fst configured
    |> Plugin.apply_operations
  in
  let lookup target kind =
    let pool =
      match kind with
      | Discovered -> List.map snd discovered
      | Configured -> List.filter_map snd configured
    in
    List.find_opt (fun item -> item.target = target) pool
  in
  (* apply_operations keeps Add order; recover each surviving Add's
     origin so configured-file warnings only apply to configured
     targets. A target present in both keeps the configured item
     (explicit config wins, matching source.ts layering). *)
  let items =
    List.filter_map
      (function
        | Plugin.Remove _ -> None
        | Plugin.Add { target; options } ->
            if Plugin.is_skipped_target target then None
            else
              let item =
                match lookup target Configured with
                | Some item -> { item with options }
                | None -> (
                    match lookup target Discovered with
                    | Some item -> item
                    | None -> { target; options; kind = Configured; name = None })
              in
              if
                item.kind = Configured && is_local_path target
                && Sys.file_exists target && not (Sys.is_directory target)
              then begin
                diagnostics :=
                  Plugin.configured_path_must_be_directory :: !diagnostics;
                None
              end
              else Some item)
      operations
  in
  { items; diagnostics = List.rev !diagnostics }

(* ---------- loaded set ---------- *)

type loaded_plugin = {
  info : Plugin.info;
  loaded : Plugin_js.loaded option;
  (* Process serving this plugin: its own OCaml plugin process,
     or the shared legacy JS host for JS entries under
     OPENCODE_PLUGIN_RUNTIME=legacy. *)
  host : Plugin_js.host option;
  plugin_target : string;
  plugin_revision : string;
  dispose_transforms : unit -> unit;
}

type t = {
  host : Plugin_js.host option;
  plugins : loaded_plugin list;
  diagnostics : string list;
  registry : Plugin_transform.domain_registry;
  (* Generation reuse (plugin supervisor): a retained wiring's host
     survives context close and is reused by the next load with an
     unchanged plan; only a superseding generation disposes it. *)
  retained : bool ref;
}


(* experimental.artifact reload: the host replays transform
   callbacks and pushes the fresh provider snapshot through the
   artifact.reload reverse RPC; the loaded record updates in
   place and listeners (the cli artifact registry) refresh
   without waiting for the next refresh_artifact_providers. *)
let artifact_loaded_by_id : (string, Plugin_js.loaded) Hashtbl.t =
  Hashtbl.create 8

let artifact_reload_listener : (unit -> unit) option ref = ref None

(* A reload issued from setup arrives before load returns and the
   plugin is registered; stash its snapshot for registration. *)
let artifact_reload_pending : (string, Json.t) Hashtbl.t = Hashtbl.create 8

let on_artifact_reload listener = artifact_reload_listener := Some listener

let on_reverse method_name params =
    if method_name = "vcs.reload" || method_name = "worktree.reload" then begin
      let kind =
        if method_name = "vcs.reload" then "vcs" else "worktree"
      in
      (match Json.find "pluginID" params with
       | Some (Json.String plugin_id) -> (
           match Hashtbl.find_opt artifact_loaded_by_id plugin_id with
           | Some loaded ->
               Plugin_js.apply_callback_reload loaded kind params
           | None -> Hashtbl.replace artifact_reload_pending plugin_id params)
       | _ -> ());
      Ok Json.Null
    end
    else if method_name = "artifact.reload" then begin
      (match Json.find "pluginID" params with
       | Some (Json.String plugin_id) -> (
           match Hashtbl.find_opt artifact_loaded_by_id plugin_id with
           | Some loaded ->
               Plugin_js.apply_artifact_reload loaded params;
               Option.iter (fun listener -> listener ())
                 !artifact_reload_listener
           | None -> Hashtbl.replace artifact_reload_pending plugin_id params)
       | _ -> ());
      Ok Json.Null
    end
    else Error ("Unknown reverse method: " ^ method_name)

let spawn_host ?runtime () = Plugin_js.spawn ?runtime ~on_reverse ()

let spawn_ocaml_host ~program () =
  Plugin_js.spawn_ocaml ~on_reverse ~program ()

let register_artifact_loaded (loaded : Plugin_js.loaded) =
  Hashtbl.replace artifact_loaded_by_id loaded.id loaded;
  match Hashtbl.find_opt artifact_reload_pending loaded.id with
  | Some params ->
      Hashtbl.remove artifact_reload_pending loaded.id;
      Plugin_js.apply_artifact_reload loaded params;
      Option.iter (fun listener -> listener ()) !artifact_reload_listener
  | None -> ()

let infos wiring = List.map (fun plugin -> plugin.info) wiring.plugins

let active wiring =
  List.filter_map
    (fun plugin ->
      match plugin.loaded with
      | Some loaded -> Some (plugin, loaded)
      | None -> None)
    wiring.plugins

let entrypoint_of (item : plan_item) =
  if not (is_local_path item.target) then
    Error (Plugin.no_entrypoint_package item.target)
  else if not (Sys.file_exists item.target) then
    Error (Plugin.entrypoint_not_found item.target)
  else if Sys.is_directory item.target then
    (* OCaml executable entry wins; a JS-only directory is an
       explicit migration failure unless legacy JS is opted in. *)
    match Plugin_ocaml.resolve_server_entry item.target with
    | Some path -> Ok path
    | None -> (
        match (Plugin.resolve_entrypoints ?name:item.name item.target).server with
        | Some path ->
            if Plugin_ocaml.legacy_allowed () then Ok path
            else Error (Plugin_ocaml.migration_error path)
        | None -> Error (Plugin.entrypoint_not_found item.target))
  else
    match Plugin_ocaml.classify item.target with
    | Plugin_ocaml.Js_entry when not (Plugin_ocaml.legacy_allowed ()) ->
        Error (Plugin_ocaml.migration_error item.target)
    | Plugin_ocaml.Ocaml_source ->
        Error (Plugin_ocaml.source_error item.target)
    | _ -> Ok item.target

let features_of (item : plan_item) =
  if is_local_path item.target && Sys.file_exists item.target
     && Sys.is_directory item.target
  then
    let entrypoints = Plugin.resolve_entrypoints ?name:item.name item.target in
    {
      Plugin.server =
        entrypoints.server <> None
        || Plugin_ocaml.resolve_server_entry item.target <> None;
      tui =
        entrypoints.tui <> None
        || Plugin_ocaml.resolve_tui_entry item.target <> None;
      rpc = entrypoints.rpc <> None;
      gui = entrypoints.gui <> None;
    }
  else { Plugin.no_features with server = true }

let source_of (item : plan_item) =
  if is_local_path item.target then Plugin.Local item.target
  else
    Plugin.Package
      { target = item.target; version = None; outdated = false; updating = false }

(* plugin/module.ts package branch: Npm.add/resolve yields the
   installed directory and package name; Host.resolve then reads
   entrypoints under that name. *)
let installed item ~directory ~name =
  { item with target = directory; name }

(* Load every planned plugin: OCaml plugins each spawn their
   own process; JS entries (legacy opt-in only) share one JS
   host, spawned lazily. One plugin's failure is its own failed
   state; the rest still load, in plan order. *)
let load ?runtime ?host:given_host ?timeout_ms ?(location = Json.Object [])
    ?registry_seed ?on_registry_event ?registry:given_registry
    ?(state = Json.Object []) (plan : plan) : t =
  let registry =
    match given_registry with
    | Some registry -> registry
    | None ->
        Plugin_transform.create_registry ?seed:registry_seed
          ?on_event:on_registry_event ()
  in
  (* Explicit [state] wins for every plugin; otherwise each plugin
     loads over the registry as merged so far (seeded from
     [registry_seed], then each transform snapshot applied), as
     core/state.ts replay presents the live registries. *)
  let state_of () =
    if state = Json.Object [] then
      Plugin_transform.registry_seed_json registry
    else state
  in
  let host = ref given_host in
  let host_error = ref None in
  let ensure_host () =
    match (!host, !host_error) with
    | Some host, _ -> Ok host
    | None, Some message -> Error message
    | None, None -> (
        match spawn_host ?runtime () with
        | Ok spawned ->
            host := Some spawned;
            Ok spawned
        | Error message ->
            host_error := Some message;
            Error message)
  in
  let plugins =
    List.map
      (fun (item : plan_item) ->
        let base_info =
          {
            Plugin.id = None;
            source = source_of item;
            features = features_of item;
            state = Plugin.Active;
          }
        in
        let revision =
          match entrypoint_of item with
          | Ok path ->
              let bytes =
                match open_in_bin path with
                | exception Sys_error _ -> ""
                | channel ->
                    Fun.protect
                      ~finally:(fun () -> close_in_noerr channel)
                      (fun () -> In_channel.input_all channel)
              in
              Digest.to_hex
                (Digest.string
                   (bytes ^ Json.to_string (Json.Object item.options)))
          | Error _ -> ""
        in
        let failed error =
          {
            info = { base_info with state = Plugin.failed_state error };
            loaded = None;
            host = None;
            plugin_target = item.target;
            plugin_revision = revision;
            dispose_transforms = (fun () -> ());
          }
        in
        match entrypoint_of item with
        | Error message -> failed message
        | Ok path -> (
            let host_result =
              match Plugin_ocaml.classify path with
              | Plugin_ocaml.Ocaml_executable ->
                  spawn_ocaml_host ~program:path ()
              | _ -> ensure_host ()
            in
            match host_result with
            | Error message -> failed message
            | Ok host -> (
                match
                  Plugin_js.load ?timeout_ms ~state:(state_of ())
                    ~options:(Json.Object item.options) ~location host ~path
                with
                | Error message ->
                    (if host.Plugin_js.runtime = Plugin_js.Ocaml then
                       Plugin_js.shutdown host);
                    failed message
                | Ok loaded ->
                    register_artifact_loaded loaded;
                    let diagnostics = ref [] in
                    let dispose_transforms =
                      Plugin_transform.apply_snapshot registry
                        ~report:(fun state cause ->
                          diagnostics :=
                            Printf.sprintf
                              "plugin %s transform failed in %s: %s" loaded.id
                              state cause
                            :: !diagnostics)
                        loaded.transforms
                    in
                    {
                      info = { base_info with id = Some loaded.id };
                      loaded = Some loaded;
                      host = Some host;
                      plugin_target = item.target;
                      plugin_revision = revision;
                      dispose_transforms;
                    })))
      plan.items
  in
  { host = !host; plugins; diagnostics = plan.diagnostics; registry;
    retained = ref false }

let retain wiring = wiring.retained := true

let shutdown wiring =
  if !(wiring.retained) then ()
  else begin
    let seen = Hashtbl.create 8 in
    let stop = function
      | Some (host : Plugin_js.host) when not (Hashtbl.mem seen host.pid) ->
          Hashtbl.replace seen host.pid ();
          Plugin_js.shutdown host
      | _ -> ()
    in
    stop wiring.host;
    List.iter (fun (plugin : loaded_plugin) -> stop (plugin : loaded_plugin).host) wiring.plugins
  end

(* Dispose a superseded retained generation. *)
let dispose wiring =
  wiring.retained := false;
  shutdown wiring

(* ---------- hook dispatch ---------- *)

let has_hook loaded ~domain ~name ~provider_id =
  List.exists
    (fun (hook : Plugin_js.hook_registration) ->
      hook.domain = domain && hook.name = name
      && (hook.provider_id = None || hook.provider_id = provider_id))
    loaded.Plugin_js.hooks

(* Thread the mutable event through every active plugin that
   registered this hook point, in load order. Only tool
   execute.before propagates an error (rejecting the call); any
   other failure keeps the event as it was before that plugin. *)
(* Whether any active plugin registered this hook point
   (PluginHooks.has); the push watcher only takes the hook path
   when one exists, otherwise the send stays inline. *)
let has_hook_point wiring ~domain ~name =
  List.exists
    (fun (_, loaded) -> has_hook loaded ~domain ~name ~provider_id:None)
    (active wiring)

let trigger ?timeout_ms ?provider_id wiring ~domain ~name event =
  let may_fail = Plugin.hook_may_fail domain name in
  let rec go event = function
    | [] -> Ok event
    | (plugin, loaded) :: rest ->
        if not (has_hook loaded ~domain ~name ~provider_id) then
          go event rest
        else (
          match (plugin : loaded_plugin).host with
          | None -> go event rest
          | Some host -> (
              match
                Plugin_js.trigger_hook ?timeout_ms ?provider_id host
                  ~plugin_id:loaded.id ~domain ~name event
              with
              | Ok mutated -> go mutated rest
              | Error message ->
                  if may_fail then Error message else go event rest))
  in
  go event (active wiring)

(* ---------- tool registration into the tool loop ---------- *)

type plugin_tool = {
  plugin_id : string;
  info : Plugin_js.tool_info;
  host : Plugin_js.host option;
}

let plugin_tools wiring =
  List.concat_map
    (fun (plugin, loaded) ->
      List.map
        (fun info ->
          { plugin_id = loaded.Plugin_js.id; info; host = (plugin : loaded_plugin).host })
        loaded.tools)
    (active wiring)

(* Registry view: built-ins first, plugin tools appended by name;
   a plugin tool shadowing a built-in name is dropped, matching
   the transform editor applying over the existing registry. *)
let definitions wiring : Tool_loop.definition list =
  let builtin_names = Tool_loop.names in
  let extra =
    plugin_tools wiring
    |> List.filter (fun tool -> not (List.mem tool.info.name builtin_names))
    |> List.map (fun tool ->
           {
             Tool_loop.name = tool.info.name;
             id = tool.plugin_id ^ "." ^ tool.info.name;
             description = tool.info.description;
             permission_action = tool.info.name;
             codemode = Tool_loop.Codemode;
             namespace = None;
             leaf_name = tool.info.name;
             idempotent = false;
             pinned = false;
             async_ = tool.info.async_;
             native =
               Option.map
                 (fun json ->
                   let rec convert : Json.t -> Message.json = function
                     | Json.Null -> Message.Null
                     | Json.Bool value -> Message.Bool value
                     | Json.Number text -> (
                         match int_of_string_opt text with
                         | Some value -> Message.Int value
                         | None -> (
                             match float_of_string_opt text with
                             | Some value -> Message.Float value
                             | None -> Message.String text))
                     | Json.String text -> Message.String text
                     | Json.Array items ->
                         Message.Array (List.map convert items)
                     | Json.Object fields ->
                         Message.Object
                           (List.map
                              (fun (key, value) -> (key, convert value))
                              fields)
                   in
                   convert json)
                 tool.info.native;
             freeform = tool.info.freeform;
           })
  in
  Tool_loop.registry @ extra

let find_plugin_tool wiring name =
  List.find_opt (fun tool -> tool.info.name = name) (plugin_tools wiring)

let rec json_of_message : Message.json -> Json.t = function
  | Message.Null -> Json.Null
  | Message.Bool value -> Json.Bool value
  | Message.Int value -> Json.Number (string_of_int value)
  | Message.Float value -> Json.Number (Printf.sprintf "%g" value)
  | Message.String value -> Json.String value
  | Message.Array items -> Json.Array (List.map json_of_message items)
  | Message.Object fields ->
      Json.Object
        (List.map (fun (key, value) -> (key, json_of_message value)) fields)

let rec message_of_json : Json.t -> Message.json = function
  | Json.Null -> Message.Null
  | Json.Bool value -> Message.Bool value
  | Json.Number text -> (
      match int_of_string_opt text with
      | Some value -> Message.Int value
      | None -> (
          match float_of_string_opt text with
          | Some value -> Message.Float value
          | None -> Message.String text))
  | Json.String value -> Message.String value
  | Json.Array items -> Message.Array (List.map message_of_json items)
  | Json.Object fields ->
      Message.Object
        (List.map (fun (key, value) -> (key, message_of_json value)) fields)

(* experimental.artifact providers from JS plugins: metadata
   registered here, callbacks invoked in the host through
   Plugin_js.artifact_call (bytes base64 on the wire). *)
let artifact_providers wiring : Artifact_provider.provider list =
  List.concat_map
    (fun (plugin, (loaded : Plugin_js.loaded)) ->
      match (plugin : loaded_plugin).host with
      | None -> []
      | Some host ->
          List.map
            (fun (info : Plugin_js.artifact_provider_info) ->
              let call op input =
                Plugin_js.artifact_call host ~plugin_id:loaded.id
                  ~provider_id:info.artifact_id ~op ~input
              in
              let target_input (target : Artifact_provider.target) =
                Json.Object
                  ([
                     ("id", Json.String target.id);
                     ("title", Json.String target.title);
                   ]
                  @
                  match target.receipt with
                  | Some receipt -> [ ("receipt", receipt) ]
                  | None -> [])
              in
              let publish_input (input : Artifact_provider.publish_input) =
                Json.Object
                  ([
                     ("id", Json.String input.id);
                     ("title", Json.String input.title);
                     ("entry", Json.String input.entry);
                     ("visibility", Json.String input.visibility);
                     ("destination", Json.String input.destination);
                     ("manifest", input.manifest);
                     ( "assets",
                       Json.Object
                         (List.map
                            (fun (path, bytes) ->
                              ( path,
                                Json.Object
                                  [
                                    ( "bytesBase64",
                                      Json.String
                                        (Catalog_fetch.base64_encode bytes)
                                    );
                                    ( "contentType",
                                      Json.String
                                        (Option.value (Mime.file_media_type bytes path) ~default:"application/octet-stream") );
                                  ] ))
                            input.assets) );
                     ( "serverFiles",
                       Json.Object
                         (List.map
                            (fun (path, bytes) ->
                              ( path,
                                Json.String
                                  (Catalog_fetch.base64_encode bytes) ))
                            input.server_files) );
                   ]
                  @ (match input.receipt with
                     | Some receipt -> [ ("receipt", receipt) ]
                     | None -> [])
                  @
                  match input.session_id with
                  | Some session_id ->
                      [ ("sessionID", Json.String session_id) ]
                  | None -> [])
              in
              let published result =
                Result.map
                  (fun json ->
                    {
                      Artifact_provider.url =
                        (match Json.find "url" json with
                         | Some (Json.String url) -> Some url
                         | _ -> None);
                      receipt = Json.find "receipt" json;
                    })
                  result
              in
              {
                Artifact_provider.id = info.artifact_id;
                name = info.artifact_name;
                capabilities = info.capabilities;
                audiences = info.audiences;
                default_audience = info.default_audience;
                prompt = info.prompt;
                destination =
                  (fun target ->
                    match call "destination" (target_input target) with
                    | Ok json -> (
                        match Json.find "destination" json with
                        | Some (Json.String destination) -> Ok destination
                        | _ ->
                            Error
                              "Artifact provider returned no destination")
                    | Error _ as error -> error);
                create =
                  (fun input -> published (call "create" (publish_input input)));
                update =
                  (fun _id input ->
                    published (call "update" (publish_input input)));
                read =
                  (fun id receipt ->
                    if not info.has_read then
                      Error
                        ("Artifact provider does not support read: "
                        ^ info.artifact_id)
                    else
                      match
                        call "read"
                          (Json.Object
                             ([ ("id", Json.String id) ]
                             @
                             match receipt with
                             | Some receipt -> [ ("receipt", receipt) ]
                             | None -> []))
                      with
                      | Error _ as error -> error
                      | Ok json -> (
                          match Json.find "files" json with
                          | Some (Json.Object fields) ->
                              Ok
                                (List.filter_map
                                   (fun (path, value) ->
                                     match value with
                                     | Json.String encoded ->
                                         Option.map
                                           (fun bytes -> (path, bytes))
                                           (Catalog_fetch.base64_decode
                                              encoded)
                                     | _ -> None)
                                   fields)
                          | _ -> Ok []));
                delete =
                  (fun id receipt ->
                    match
                      call "delete"
                        (Json.Object
                           ([ ("id", Json.String id) ]
                           @
                           match receipt with
                           | Some receipt -> [ ("receipt", receipt) ]
                           | None -> []))
                    with
                    | Ok _ -> Ok ()
                    | Error _ as error -> error);
              })
            loaded.Plugin_js.artifact_providers)
        (active wiring)

(* The last plugin artifact default.set wins, as transform replay
   order in the original. *)
let artifact_default wiring =
  List.fold_left
    (fun acc (_, loaded) ->
      match loaded.Plugin_js.artifact_default with
      | Some _ as default -> default
      | None -> acc)
    None (active wiring)

(* tool/runtime.ts normalization: a string result (or {content:
   string}) is one text part; {content: [...]} parts pass through
   text/file shapes; anything else is kept as structured output. *)
let normalize_result (result : Json.t) :
    Message.tool_content list * Message.json option =
  let text_part text = [ Message.ToolText { text } ] in
  match result with
  | Json.String text -> (text_part text, None)
  | Json.Object _ -> (
      let output =
        match Json.find "output" result with
        | Some value -> Some (message_of_json value)
        | None -> None
      in
      match Json.find "content" result with
      | Some (Json.String text) -> (text_part text, output)
      | Some (Json.Array parts) ->
          let content =
            List.filter_map
              (fun part ->
                match Json.find "type" part with
                | Some (Json.String "text") -> (
                    match Json.find "text" part with
                    | Some (Json.String text) ->
                        Some (Message.ToolText { text })
                    | _ -> None)
                | Some (Json.String "file") -> (
                    match (Json.find "uri" part, Json.find "mime" part) with
                    | Some (Json.String uri), Some (Json.String mime) ->
                        Some
                          (Message.ToolFile
                             {
                               uri;
                               mime;
                               name =
                                 (match Json.find "name" part with
                                  | Some (Json.String name) -> Some name
                                  | _ -> None);
                             })
                    | _ -> None)
                | _ -> None)
              parts
          in
          (content, output)
      | _ -> ([], Some (message_of_json result)))
  | other -> ([], Some (message_of_json other))

(* Execute one call with plugin hooks around it: execute.before
   may mutate the input or reject the call; plugin tools run in
   the host, built-ins delegate to Tool_loop.execute_call;
   execute.after observes (and may annotate) the settled output
   but cannot fail the call. *)
let execute_call ?timeout_ms wiring (context : Tool_loop.context)
    (call : Tool_loop.call) : Tool_loop.settled =
  let before_event =
    Json.Object
      [
        ("tool", Json.String call.name);
        ("sessionID", Json.String context.session_id);
        ("callID", Json.String call.id);
        ("input", json_of_message call.input);
      ]
  in
  match
    trigger ?timeout_ms wiring ~domain:"tool" ~name:"execute.before"
      before_event
  with
  | Error message -> Tool_loop.failed call "tool.execution" message
  | Ok mutated ->
      let call =
        match Json.find "input" mutated with
        | Some input -> { call with input = message_of_json input }
        | None -> call
      in
      let settled =
        match find_plugin_tool wiring call.name with
        | None -> Tool_loop.execute_call context call
        | Some tool -> (
            if call.provider_executed then
              Tool_loop.settle call (Tool_loop.Failed Tool_loop.result_missing)
            else if
              context.last_step && Some call.name <> context.ends_turn_tool
            then
              Tool_loop.failed call "tool.execution"
                "Tools are disabled on the last step."
            else
              match tool.host with
              | None ->
                  Tool_loop.failed call "tool.execution"
                    "Plugin host is not running"
              | Some host -> (
                  let tool_context =
                    Json.Object
                      [
                        ("sessionID", Json.String context.session_id);
                        ("callID", Json.String call.id);
                        ("directory", Json.String context.cwd);
                      ]
                  in
                  match
                    Plugin_js.call_tool ?timeout_ms ~context:tool_context host
                      ~plugin_id:tool.plugin_id ~name:call.name
                      ~input:(json_of_message call.input)
                  with
                  | Error message ->
                      Tool_loop.failed call "tool.execution" message
                  | Ok result ->
                      let content, output = normalize_result result in
                      Tool_loop.settle call
                        (Tool_loop.Completed
                           { content; metadata = None; output })))
      in
      let after_event =
        Json.Object
          [
            ("tool", Json.String call.name);
            ("sessionID", Json.String context.session_id);
            ("callID", Json.String call.id);
            ("input", json_of_message call.input);
            ( "output",
              match settled.outcome with
              | Tool_loop.Completed { output = Some output; _ } ->
                  json_of_message output
              | Tool_loop.Completed { content; _ } ->
                  Json.Array
                    (List.map
                       (fun part ->
                         match part with
                         | Message.ToolText { text } ->
                             Json.Object
                               [
                                 ("type", Json.String "text");
                                 ("text", Json.String text);
                               ]
                         | Message.ToolFile { uri; mime; name } ->
                             Json.Object
                               ([
                                  ("type", Json.String "file");
                                  ("uri", Json.String uri);
                                  ("mime", Json.String mime);
                                ]
                               @
                               match name with
                               | Some name -> [ ("name", Json.String name) ]
                               | None -> []))
                       content)
              | Tool_loop.Failed error -> Json.String error.message
              | Tool_loop.Declined ->
                  Json.String Tool_loop.declined_error.message );
          ]
      in
      ignore
        (trigger ?timeout_ms wiring ~domain:"tool" ~name:"execute.after"
           after_event);
      settled

(* Code Mode execute hooks (codemode/tool.ts progressHooks over the
   registry): inner tool calls fire the plugin tool
   execute.before/after points once. The hooks type cannot carry a
   mutated input back, so a before-hook input rewrite is observed
   but not applied (the direct-call path above applies it); a
   before failure rejects the inner call. *)
let codemode_hooks wiring ~session_id : Codemode_exec.hooks =
  {
    tool_before =
      Some
        (fun (invocation : Codemode_exec.tool_invocation) ->
          let event =
            Json.Object
              [
                ("tool", Json.String invocation.name);
                ("sessionID", Json.String session_id);
                ("callID", Json.String invocation.key);
                ("input", json_of_message invocation.input);
              ]
          in
          match
            trigger wiring ~domain:"tool" ~name:"execute.before" event
          with
          | Ok _ -> Ok ()
          | Error message -> Error message);
    tool_after =
      Some
        (fun (invocation : Codemode_exec.tool_invocation) result ->
          let output =
            match result with
            | Codemode_exec.Success_result value -> json_of_message value
            | Codemode_exec.Failure_result diagnostic ->
                Json.String diagnostic.message
            | Codemode_exec.Interrupted_result ->
                Json.String Tool_loop.declined_error.message
          in
          let event =
            Json.Object
              [
                ("tool", Json.String invocation.name);
                ("sessionID", Json.String session_id);
                ("callID", Json.String invocation.key);
                ("input", json_of_message invocation.input);
                ("output", output);
              ]
          in
          ignore
            (trigger wiring ~domain:"tool" ~name:"execute.after" event));
    extension_before = None;
    extension_after = None;
  }

(* A step's calls in order, with the same decline short-circuit
   as Tool_loop.execute_calls. *)
let execute_calls ?timeout_ms wiring context calls =
  let rec go declined acc = function
    | [] -> List.rev acc
    | call :: rest ->
        if declined then
          go true
            (Tool_loop.settle call (Tool_loop.Failed Tool_loop.tools_interrupted)
             :: acc)
            rest
        else
          let settled = execute_call ?timeout_ms wiring context call in
          go (settled.outcome = Tool_loop.Declined) (settled :: acc) rest
  in
  go false [] calls

(* ---------- generation activation (core/src/plugin.ts,
   core/src/plugin/supervisor.ts) ---------- *)

(* Supervisor resolve: operations select already-known generations
   by id selector ("*", "<prefix>.*", exact, "opencode.*" builtin
   ids), remove drops non-guarded matches, other targets load.
   A failed load keeps the running generation in place and records
   a failure; blocked drops the target; pending waits for install.
   Duplicate ids keep the first in boot order and fail the rest. *)
type generation = {
  id : string;
  revision : string;
  source : Plugin.source option;
  features : Plugin.features option;
}

type load_outcome =
  | Loaded of generation
  | Blocked
  | Pending
  | Load_failed of string

type resolve_result = {
  plugins : generation list;
  packages : (string * generation) list;
  failures : Plugin.info list;
  pending : string list;
}

let selector_matches selector target =
  selector = "*"
  || (String.ends_with ~suffix:".*" selector
      && String.starts_with
           ~prefix:(String.sub selector 0 (String.length selector - 1))
           target)
  || selector = target

let resolve ~pre ~post ~guarded ~running ~load operations =
  let definitions = pre @ post in
  let enabled = ref (List.map (fun plugin -> plugin.id) definitions) in
  let packages = ref [] in
  let pending = ref [] in
  let failures = ref [] in
  let plugins () = definitions @ List.map snd !packages in
  let enable id =
    if not (List.mem id !enabled) then enabled := !enabled @ [ id ]
  in
  let disable id = enabled := List.filter (fun other -> other <> id) !enabled in
  List.iter
    (function
      | Plugin.Remove target ->
          if target = "*" then failures := [];
          plugins ()
          |> List.filter (fun plugin ->
                 selector_matches target plugin.id
                 && not (List.mem plugin.id guarded))
          |> List.iter (fun plugin -> disable plugin.id)
      | Plugin.Add { target; _ } ->
          let matched =
            List.filter
              (fun plugin -> selector_matches target plugin.id)
              (plugins ())
          in
          let selects =
            matched <> [] || target = "*"
            || String.ends_with ~suffix:".*" target
            || String.starts_with ~prefix:"opencode." target
          in
          if selects then List.iter (fun plugin -> enable plugin.id) matched
          else (
            match load target with
            | Blocked ->
                (match List.assoc_opt target !packages with
                 | Some previous -> disable previous.id
                 | None -> ());
                packages := List.remove_assoc target !packages;
                failures := List.remove_assoc target !failures
            | Pending -> pending := target :: !pending
            | Load_failed error ->
                failures :=
                  ( target,
                    {
                      Plugin.id = None;
                      source =
                        (if is_local_path target then Plugin.Local target
                         else
                           Plugin.Package
                             {
                               target;
                               version = None;
                               outdated = false;
                               updating = false;
                             });
                      features = { Plugin.no_features with server = true };
                      state = Plugin.failed_state error;
                    } )
                  :: List.remove_assoc target !failures;
                (* The new revision never became a generation, so the
                   one already running keeps its place. *)
                let retained =
                  match List.assoc_opt target !packages with
                  | Some _ as found -> found
                  | None -> List.assoc_opt target running
                in
                (match retained with
                 | Some kept ->
                     packages :=
                       (target, kept) :: List.remove_assoc target !packages;
                     enable kept.id
                 | None -> ())
            | Loaded plugin ->
                failures := List.remove_assoc target !failures;
                (match List.assoc_opt target !packages with
                 | Some previous -> disable previous.id
                 | None -> ());
                packages :=
                  (target, plugin) :: List.remove_assoc target !packages;
                enable plugin.id))
    operations;
  let ordered =
    List.filter (fun plugin -> List.mem plugin.id !enabled) pre
    @ List.filter
        (fun plugin -> List.mem plugin.id !enabled)
        (List.map snd (List.rev !packages))
    @ List.filter (fun plugin -> List.mem plugin.id !enabled) post
  in
  let seen = ref [] in
  let kept, duplicates =
    List.partition
      (fun plugin ->
        if List.mem plugin.id !seen then false
        else begin
          seen := plugin.id :: !seen;
          true
        end)
      ordered
  in
  {
    plugins = kept;
    packages =
      List.filter (fun (_, plugin) -> List.mem plugin.id !enabled) !packages;
    failures =
      List.map snd (List.rev !failures)
      @ List.map
          (fun plugin ->
            {
              Plugin.id = Some plugin.id;
              source = Option.value plugin.source ~default:Plugin.Builtin;
              features =
                Option.value plugin.features
                  ~default:{ Plugin.no_features with server = true };
              state =
                Plugin.failed_state ("Duplicate plugin ID: " ^ plugin.id);
            })
          duplicates;
    pending = List.rev !pending;
  }

(* Registry activation: only the unchanged prefix (same id and
   revision, index-aligned) stays alive; the suffix closes in
   reverse order and reloads in order. A failed new revision
   restores the previous activation when there is one; a failed
   revision is not retried until it changes. Duplicate ids are a
   hard error, as in Plugin.activate. *)
type 'a generation_def = {
  def_id : string;
  def_revision : string;
  def_load : unit -> ('a, string) result;
  def_close : 'a -> unit;
}

type 'a slot = {
  slot_def : 'a generation_def;
  slot_value : 'a option;
  slot_error : string option;
  slot_failed_revision : bool;
}

type 'a registry = { mutable slots : 'a slot list }

let create_registry () = { slots = [] }

let activate registry (definitions : 'a generation_def list) :
    (unit, string) result =
  let ids = List.map (fun def -> def.def_id) definitions in
  match
    List.find_opt
      (fun id -> List.length (List.filter (fun other -> other = id) ids) > 1)
      ids
  with
  | Some id -> Error ("Duplicate plugin ID: " ^ id)
  | None ->
      let current = registry.slots in
      let rec prefix_length index = function
        | [] -> index
        | def :: rest -> (
            match List.nth_opt current index with
            | Some slot
              when slot.slot_def.def_id = def.def_id
                   && slot.slot_def.def_revision = def.def_revision ->
                prefix_length (index + 1) rest
            | _ -> index)
      in
      let prefix = prefix_length 0 definitions in
      if prefix = List.length definitions
         && List.length current = List.length definitions
      then begin
        registry.slots <-
          List.map2
            (fun slot def -> { slot with slot_def = def })
            current definitions;
        Ok ()
      end
      else begin
        let prefix_slots =
          List.filteri (fun index _ -> index < prefix) current
          |> List.mapi (fun index slot ->
                 { slot with slot_def = List.nth definitions index })
        in
        let previous =
          List.filteri (fun index _ -> index >= prefix) current
        in
        (* Close the suffix in reverse order; a failing finalizer
           must not abort the swap. *)
        List.iter
          (fun slot ->
            match slot.slot_value with
            | Some value when not slot.slot_failed_revision ->
                (try slot.slot_def.def_close value with _ -> ())
            | _ -> ())
          (List.rev previous);
        let suffix_defs =
          List.filteri (fun index _ -> index >= prefix) definitions
        in
        let suffix_slots =
          List.map
            (fun def ->
              let slot =
                List.find_opt
                  (fun slot -> slot.slot_def.def_id = def.def_id)
                  previous
              in
              match slot with
              | Some slot
                when slot.slot_failed_revision
                     && slot.slot_def.def_revision = def.def_revision ->
                  { slot with slot_def = def }
              | _ -> (
                  match def.def_load () with
                  | Ok value ->
                      {
                        slot_def = def;
                        slot_value = Some value;
                        slot_error = None;
                        slot_failed_revision = false;
                      }
                  | Error error -> (
                      (* Restore the previous activation if it was
                         healthy; the requested revision stays failed. *)
                      match slot with
                      | Some
                          {
                            slot_value = Some _;
                            slot_def = old;
                            slot_failed_revision = false;
                            _;
                          } -> (
                          match old.def_load () with
                          | Ok value ->
                              {
                                slot_def = def;
                                slot_value = Some value;
                                slot_error = Some error;
                                slot_failed_revision = false;
                              }
                          | Error _ ->
                              {
                                slot_def = def;
                                slot_value = None;
                                slot_error = Some error;
                                slot_failed_revision = true;
                              })
                      | _ ->
                          {
                            slot_def = def;
                            slot_value = None;
                            slot_error = Some error;
                            slot_failed_revision = true;
                          })))
            suffix_defs
        in
        registry.slots <- prefix_slots @ suffix_slots;
        Ok ()
      end

let registry_slots registry = registry.slots

(* Reload the wiring against a new plan: unchanged target+revision
   plugins keep running, removed/changed ones dispose in reverse
   order, new/changed ones load in plan order, and a failed reload
   keeps the previously running plugin with a failed info. *)
let reload ?timeout_ms ?(location = Json.Object []) (previous : t)
    (plan : plan) : t =
  (* Never spawn a JS host eagerly: OCaml plugins spawn their
     own process in load, legacy JS only on demand there. *)
  let host = previous.host in
  let revision_of (item : plan_item) =
    match entrypoint_of item with
    | Ok path ->
        let bytes =
          match open_in_bin path with
          | exception Sys_error _ -> ""
          | channel ->
              Fun.protect
                ~finally:(fun () -> close_in_noerr channel)
                (fun () -> In_channel.input_all channel)
        in
        Digest.to_hex
          (Digest.string (bytes ^ Json.to_string (Json.Object item.options)))
    | Error _ -> ""
  in
  let wanted =
    List.map (fun (item : plan_item) -> (item.target, revision_of item)) plan.items
  in
  let keep plugin =
    List.exists
      (fun (target, revision) ->
        target = plugin.plugin_target && revision = plugin.plugin_revision
        && plugin.loaded <> None)
      wanted
  in
  previous.plugins
  |> List.filter (fun plugin -> not (keep plugin))
  |> List.rev
  |> List.iter (fun plugin ->
         plugin.dispose_transforms ();
         match ((plugin : loaded_plugin).host, plugin.loaded) with
         | Some host, Some loaded ->
             ignore
               (Plugin_js.dispose ?timeout_ms host ~plugin_id:loaded.id);
             if host.Plugin_js.runtime = Plugin_js.Ocaml then
               Plugin_js.shutdown host
         | _ -> ());
  let plugins =
    List.map
      (fun (item : plan_item) ->
        let revision = revision_of item in
        let existing =
          List.find_opt
            (fun plugin ->
              plugin.plugin_target = item.target && plugin.plugin_revision = revision
              && plugin.loaded <> None)
            previous.plugins
        in
        match existing with
        | Some plugin -> plugin
        | None -> (
            let old =
              List.find_opt
                (fun plugin ->
                  plugin.plugin_target = item.target && plugin.loaded <> None)
                previous.plugins
            in
            let fresh =
              load ?host ?timeout_ms ~location ~registry:previous.registry
                { items = [ item ]; diagnostics = [] }
            in
            match fresh.plugins with
            | [ plugin ] when plugin.loaded <> None -> plugin
            | [ plugin ] -> (
                match old with
                | Some old ->
                    {
                      old with
                      info =
                        {
                          old.info with
                          state =
                            (match plugin.info.state with
                             | Plugin.Failed _ as state -> state
                             | Plugin.Active -> old.info.state);
                        };
                    }
                | None -> plugin)
            | _ -> assert false))
      plan.items
  in
  let host =
    match host with
    | Some _ as found -> found
    | None ->
        List.find_map
          (fun plugin ->
            match (plugin : loaded_plugin).host with
            | Some h when h.Plugin_js.runtime <> Plugin_js.Ocaml ->
                Some h
            | _ -> None)
          plugins
  in
  { host; plugins; diagnostics = plan.diagnostics;
    registry = previous.registry; retained = previous.retained }

(* Host serving [rpc_id]: the plugin that registered it (its
   own OCaml process or the legacy JS host). *)
let host_for_rpc wiring ~rpc_id =
  match
    List.find_map
      (fun (plugin, (loaded : Plugin_js.loaded)) ->
        if List.mem rpc_id loaded.rpcs then (plugin : loaded_plugin).host else None)
      (active wiring)
  with
  | Some _ as found -> found
  | None -> wiring.host
