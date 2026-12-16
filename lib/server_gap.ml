(* Server gap handlers, 1:1 semantic replica of opencode.
   Covers the protocol routes Server_handlers does not own:
   server.pair/connect (packages/server/src/pairing.ts +
   handlers/server.ts), experimental.machine.* (handlers/machine.ts),
   and the remaining groups' handler surface (list/get/create/update/
   remove envelopes and tagged errors from packages/protocol/src/
   groups/*.ts + errors.ts). Deep service semantics that need a live
   worker/runner (machine link frames, generate, voice, space sync)
   answer with the original tagged errors instead of inventing
   payloads. PTY / persistent-PTY / shell routes run on the real
   registries (lib/pty.ml, lib/shell_registry.ml) with websocket
   connect handled in lib/pty_socket.ml. No route, name or wording
   is invented here. *)

type machine = {
  name : string;
  mutable paired : bool;
  mutable online : bool;
}

type state = {
  mutable auth : Server_auth.config;
  mutable machines_enabled : bool;
  mutable pair_denied : string option;
  mutable directory : string;
  mutable project_id : string;
  pair_codes : (string, float) Hashtbl.t;
  machines : (string, machine) Hashtbl.t;
  collections : (string, Json.t list ref) Hashtbl.t;
  mutable counter : int;
  mutable policies : Json.t list;
  mutable flags : Json.t;
  mutable registry : Machine_link.registry option;
  mutable handshakes : int;
  (* Real PTY / persistent-PTY / shell registries. Lifecycle events
     queue here for the serve loop to publish on the event bus. *)
  mutable events : (string * Json.t) list;
  mutable pty : Pty.registry option;
  mutable persistent_pty : Pty.Persistent.registry option;
  mutable shell : Shell_registry.registry option;
  tickets : Pty.Ticket.t;
  mutable migration_status : (unit -> Json.t) option;
  mutable db : Sqlite_store.t option;
  (* experimental.machine_relays from the base config (handlers/
     machine.ts machineRelays), fed to Iroh.listen / configureRelays
     when the registry is made. *)
  mutable machine_relays : Machine_iroh.relays;
  (* OPENCODE_PTY_HANDOFF inherited from the replaced server
     (cli/server-process.ts), fed to Persistent.make. *)
  mutable pty_handoff : Json.t option;
}

let record_event state type_ data =
  state.events <- state.events @ [ (type_, data) ]

let drain_events state =
  let events = state.events in
  state.events <- [];
  events

let pty_registry state =
  match state.pty with
  | Some registry -> registry
  | None ->
      let registry =
        Pty.make_registry ~on_event:(record_event state)
          ~directory:state.directory ()
      in
      state.pty <- Some registry;
      registry

let persistent_registry state =
  match state.persistent_pty with
  | Some registry -> registry
  | None ->
      let registry =
        Pty.Persistent.make ~on_event:(record_event state)
          ~root:
            (Filename.concat (Global_paths.current ()).Global_paths.state
               "pty")
          ?handoff:state.pty_handoff ()
      in
      state.persistent_pty <- Some registry;
      registry

let shell_registry state =
  match state.shell with
  | Some registry -> registry
  | None ->
      let output_dir =
        Filename.concat
          (Filename.concat (Global_paths.current ()).data
             Shell_registry.directory_name)
          (if state.project_id = "" then "global" else state.project_id)
      in
      let registry =
        Shell_registry.make ~on_event:(record_event state) ~output_dir
          ~directory:state.directory ()
      in
      state.shell <- Some registry;
      registry

let poll_registries state =
  (match state.pty with Some registry -> Pty.poll registry | None -> ());
  (match state.persistent_pty with
   | Some registry -> Pty.Persistent.poll registry
   | None -> ());
  match state.shell with
  | Some registry -> Shell_registry.poll registry
  | None -> ()

let make_state ?(password = None) ?(machines_enabled = false)
    ?pair_denied ?(directory = Sys.getcwd ()) ?(project_id = "") () =
  {
    auth = { Server_auth.password; username = "opencode" };
    machines_enabled;
    pair_denied;
    directory;
    project_id;
    pair_codes = Hashtbl.create 16;
    machines = Hashtbl.create 16;
    collections = Hashtbl.create 32;
    counter = 0;
    policies = [];
    flags = Json.Object [];
    registry = None;
    handshakes = 0;
    events = [];
    pty = None;
    persistent_pty = None;
    shell = None;
    tickets = Pty.Ticket.make ();
    migration_status = None;
    db = None;
    machine_relays = None;
    pty_handoff = None;
  }

let default_state = make_state ()

(* Space rows/epoch and machine registry/invitations persist in the
   shared database (space + machine + kv tables), as in the
   original Database-backed services. Attach before serving. *)
let attach_db state db =
  state.db <- Some db;
  Server_media.attach_db Server_media.default_state db;
  match state.registry with
  | Some registry -> Machine_link.attach_db registry db
  | None -> ()

let configure ?password ?machines_enabled ?pair_denied ?directory
    ?project_id ?db ?machine_relays ?pty_handoff () =
  (match password with
   | Some password ->
       default_state.auth <-
         { Server_auth.password = Some password; username = "opencode" }
   | None -> ());
  (match machines_enabled with
   | Some value -> default_state.machines_enabled <- value
   | None -> ());
  (match pair_denied with
   | Some message -> default_state.pair_denied <- Some message
   | None -> ());
  (match directory with
   | Some directory -> default_state.directory <- directory
   | None -> ());
  (match project_id with
   | Some project_id -> default_state.project_id <- project_id
   | None -> ());
  (match machine_relays with
   | Some relays ->
       default_state.machine_relays <- relays;
       (match default_state.registry with
        | Some registry ->
            Machine_link.configure_relays registry
              (Machine_iroh.relay_mode_of ~offline:false relays)
        | None -> ())
   | None -> ());
  (match pty_handoff with
   | Some handoff -> default_state.pty_handoff <- handoff
   | None -> ());
  match db with Some db -> attach_db default_state db | None -> ()

(* --- envelopes / errors (same shapes as Server_handlers) --- *)

let json ?status value = Http_server.json_response ?status value
let data ?status value = json ?status (Json.Object [ ("data", value) ])

let location_data state value =
  json
    (Json.Object
       [
         ( "location",
           Json.Object [ ("directory", Json.String state.directory) ] );
         ("data", value);
       ])

let no_content = { Http_server.status = 204; headers = []; body = "" }

let error tag fields message =
  let status = Option.value (Protocol.error_status tag) ~default:500 in
  json ~status
    (Json.Object
       (("_tag", Json.String tag) :: fields
       @ [ ("message", Json.String message) ]))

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

let forbidden message = error "ForbiddenError" [] message
let unauthorized message = error "UnauthorizedError" [] message

let unavailable service message =
  error "ServiceUnavailableError" [ ("service", Json.String service) ] message

let unknown_error_ref () =
  let hex = "0123456789abcdef" in
  "err_" ^ String.init 8 (fun _ -> hex.[Random.int 16])

let parse_body (request : Http_server.request) =
  let body = Http_server.trim request.body in
  if body = "" then Ok (Json.Object [])
  else
    match Json.parse body with
    | Ok (Json.Object _ as value) -> Ok value
    | Ok _ -> Error (invalid "Request body must be a JSON object")
    | Error parse_error -> Error (invalid (Json.error_to_string parse_error))

let string_field payload name =
  match Json.find name payload with
  | Some (Json.String value) -> Some value
  | _ -> None

let now_ms () = int_of_float (Unix.gettimeofday () *. 1000.)

let random_bytes count =
  let ic = open_in_bin "/dev/urandom" in
  let bytes = Bytes.create count in
  really_input ic bytes 0 count;
  close_in ic;
  Bytes.to_string bytes

(* Home identity (machine/identity.ts): raw 32-byte seed at
   <data>/machine/home-key, created owner-only, never replaced. *)
let load_home_identity () =
  let paths = Global_paths.current () in
  let dir = Filename.concat paths.data "machine" in
  let file = Filename.concat dir "home-key" in
  let invalid reason =
    failwith
      (Printf.sprintf
         "Cannot use the home key at %s: %s. Every paired machine trusts \
          this key, so it is never replaced."
         file reason)
  in
  let seed =
    if Sys.file_exists file then begin
      let ic = open_in_bin file in
      let contents = really_input_string ic (in_channel_length ic) in
      close_in ic;
      if String.length contents <> 32 then
        invalid
          (Printf.sprintf "expected 32 bytes, found %d"
             (String.length contents));
      contents
    end
    else begin
      (try Unix.mkdir paths.data 0o755 with Unix.Unix_error _ -> ());
      (try Unix.mkdir dir 0o755 with Unix.Unix_error _ -> ());
      let seed = random_bytes 32 in
      let fd =
        Unix.openfile file [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL ] 0o600
      in
      Http_server.write_all fd seed;
      Unix.close fd;
      seed
    end
  in
  match Machine_link.identity_of_seed seed with
  | Some identity -> identity
  | None -> invalid "openssl could not derive the Ed25519 public key"

let registry_of state =
  match state.registry with
  | Some registry -> registry
  | None ->
      let registry = Machine_link.make_registry (load_home_identity ()) in
      (match state.db with
       | Some db -> Machine_link.attach_db registry db
       | None -> ());
      (* handlers/machine.ts: Iroh.listen(enabled, {relays}) records
         the relay mode on the registry; without a binding the home
         logs once and links keep coming over WebSockets only. *)
      Machine_link.configure_relays registry
        (Machine_iroh.relay_mode_of ~offline:false state.machine_relays);
      ignore
        (Machine_iroh.listen registry ~admit:(fun _ -> true)
           ~relays:state.machine_relays ());
      state.registry <- Some registry;
      registry

let set_registry state registry =
  (match state.db with
   | Some db -> Machine_link.attach_db registry db
   | None -> ());
  state.registry <- Some registry

(* --- server.pair / server.connect (pairing.ts: 16 random bytes
   base64url, 5 minute TTL, single use, capacity 1000) --- *)

let pair_ttl_seconds = 300

let pair_issue state =
  match state.pair_denied with
  | Some message -> forbidden message
  | None ->
      if Hashtbl.length state.pair_codes >= 1000 then
        (* Cache capacity: oldest entries expire first in the
           original; drop expired, then refuse like a full cache. *)
        Hashtbl.filter_map_inplace
          (fun _ expires ->
            if expires > Unix.gettimeofday () then Some expires else None)
          state.pair_codes;
      let code =
        Server_auth.base64url_encode (random_bytes 16)
      in
      Hashtbl.replace state.pair_codes code
        (Unix.gettimeofday () +. float_of_int pair_ttl_seconds);
      json
        (Json.Object
           [
             ("code", Json.String code);
             ("expires_in", Json.Number (string_of_int pair_ttl_seconds));
           ])

let pair_connect state request params =
  match state.pair_denied with
  | Some message -> forbidden message
  | None -> (
      let code = Option.value (List.assoc_opt "code" params) ~default:"" in
      let accept =
        Option.value (Http_server.header request "accept") ~default:""
      in
      let contains hay needle =
        let lh = String.length hay and ln = String.length needle in
        let rec go i =
          i + ln <= lh && (String.sub hay i ln = needle || go (i + 1))
        in
        go 0
      in
      if contains accept "text/html" then
        (* Browser navigation: redirect without consuming the code. *)
        {
          Http_server.status = 302;
          headers =
            [
              ("location", "/#pair=" ^ code);
              ("cache-control", "no-store");
            ];
          body = "";
        }
      else
        let valid =
          match Hashtbl.find_opt state.pair_codes code with
          | Some expires ->
              Hashtbl.remove state.pair_codes code;
              expires > Unix.gettimeofday ()
          | None -> false
        in
        let token =
          if valid then Server_auth.issue_session state.auth ~now_ms:(now_ms ())
          else None
        in
        match token with
        | Some token -> json (Json.Object [ ("token", Json.String token) ])
        | None -> unauthorized "Pairing link expired or already used")

(* --- experimental.machine.* (handlers/machine.ts) --- *)

let valid_machine_name name =
  let len = String.length name in
  len >= 2 && len <= 63 && name <> "local"
  && name.[0] >= 'a' && name.[0] <= 'z'
  && String.for_all
       (fun c ->
         (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '-')
       name

let machine_disabled () =
  forbidden "Machines are disabled; enable experimental.machines"

let machine_not_found name =
  error "MachineNotFoundError"
    [ ("machine", Json.String name) ]
    (Printf.sprintf "No machine named %s." (Json.to_string (Json.String name)))

let machine_info machine =
  Json.Object
    [
      ("id", Json.String machine.name);
      ( "status",
        Json.Object
          [
            ( "type",
              Json.String
                (if machine.online then "online"
                 else if machine.paired then "offline"
                 else "unpaired") );
          ] );
    ]

let machine_list state =
  if not state.machines_enabled then machine_disabled ()
  else data (Machine_link.list_json (registry_of state))

let invite_ttl_ms = 5 * 60 * 1000

let machine_add state request =
  if not state.machines_enabled then machine_disabled ()
  else
    match parse_body request with
    | Error response -> response
    | Ok payload -> (
        let name = Option.value (string_field payload "name") ~default:"" in
        if not (valid_machine_name name) then
          invalid ~kind:"invalid_name" ~field:"name"
            (Printf.sprintf
               "%s is not a machine name. Use lowercase letters, digits \
                and hyphens, starting with a letter, 2 to 63 characters, \
                and not \"local\"."
               (Json.to_string (Json.String name)))
        else
          let reach =
            match Json.find "reach" payload with
            | Some (Json.Array items) -> items
            | _ -> []
          in
          let replace =
            match Json.find "replace" payload with
            | Some (Json.Bool value) -> value
            | _ -> false
          in
          let registry = registry_of state in
          match
            Machine_link.invite registry ~name ~reach ~replace
          with
          | Error (Machine_link.Already_paired machine) ->
              error "ConflictError"
                [ ("resource", Json.String machine) ]
                (Printf.sprintf
                   "%s is already paired. Use replace to pair it again."
                   (Json.to_string (Json.String machine)))
          | Error (Machine_link.Join_too_long length) ->
              invalid ~kind:"join_too_long" ~field:"reach"
                (Printf.sprintf
                   "Join string is %d characters, exceeding the %d-character \
                    limit."
                   length Machine_link.Join.max_length)
          | Error (Machine_link.Invalid_name _) ->
              invalid ~kind:"invalid_name" ~field:"name"
                (Printf.sprintf
                   "%s is not a machine name. Use lowercase letters, digits \
                    and hyphens, starting with a letter, 2 to 63 characters, \
                    and not \"local\"."
                   (Json.to_string (Json.String name)))
          | Ok (join, expires) ->
              data
                (Json.Object
                   [
                     ("name", Json.String name);
                     ("join", Json.String join);
                     ("expires", Json.Number (string_of_int expires));
                     ("reach", Json.Array reach);
                   ]))

let machine_remove state params =
  if not state.machines_enabled then machine_disabled ()
  else
    let name = Option.value (List.assoc_opt "name" params) ~default:"" in
    if Machine_link.remove (registry_of state) name then no_content
    else machine_not_found name

let valid_version version =
  match String.split_on_char '.' version with
  | [ a; b; c ] ->
      List.for_all
        (fun part ->
          part <> ""
          && String.for_all (fun ch -> ch >= '0' && ch <= '9') part
          && (part = "0" || part.[0] <> '0'))
        [ a; b; c ]
  | _ -> false

let machine_update state request params =
  if not state.machines_enabled then machine_disabled ()
  else
    let name = Option.value (List.assoc_opt "name" params) ~default:"" in
    match parse_body request with
    | Error response -> response
    | Ok payload -> (
        match string_field payload "version" with
        | Some version when not (valid_version version) ->
            invalid ~kind:"invalid_version" ~field:"version"
              (Printf.sprintf "Invalid version: %s" version)
        | version -> (
            let registry = registry_of state in
            if not (Machine_link.known registry name) then
              machine_not_found name
            else
              match Machine_link.connection_of registry name with
              | None ->
                  unavailable name
                    (Printf.sprintf
                       "%s is offline; its worker updates once it \
                        reconnects and is asked again."
                       name)
              | Some connection -> (
                  let version =
                    Option.value version ~default:Machine_link.worker_version
                  in
                  let mode = string_field payload "mode" in
                  match
                    Machine_link.remote_update connection ~version ~mode
                  with
                  | None ->
                      unavailable name
                        (Printf.sprintf
                           "Lost connection to %s; the update may or may \
                            not have started."
                           name)
                  | Some reply -> (
                      match Json.find "ok" reply with
                      | Some (Json.Bool true) ->
                          data
                            (Json.Object
                               ([
                                  ("machine", Json.String name);
                                  ("version", Json.String version);
                                  ( "state",
                                    Json.String
                                      (Option.value
                                         (string_field reply "state")
                                         ~default:"downloading") );
                                ]
                               @ (match Json.find "runningProcesses" reply with
                                  | Some value -> [ ("runningProcesses", value) ]
                                  | None -> [])
                               @
                               match Json.find "activeForwards" reply with
                               | Some value -> [ ("activeForwards", value) ]
                               | None -> []))
                      | _ ->
                          unavailable name
                            (Option.value (string_field reply "message")
                               ~default:
                                 (Printf.sprintf
                                    "Lost connection to %s; the update may \
                                     or may not have started."
                                    name))))))

(* Machine file paths: <machine>:/… or <machine>:~/… *)
let parse_machine_path text =
  match String.index_opt text ':' with
  | Some i when i > 0 ->
      let machine = String.sub text 0 i in
      let rest = String.sub text (i + 1) (String.length text - i - 1) in
      if
        (valid_machine_name machine
        || (String.length machine > 4
            && String.sub machine 0 4 = "wrk_"))
        && (String.length rest > 0 && (rest.[0] = '/' || rest.[0] = '~'))
        && not (String.contains text '\000')
      then Some (machine, rest)
      else None
  | _ -> None

let machine_file_ticket state request =
  if not state.machines_enabled then machine_disabled ()
  else
    let text =
      Option.value (Http_server.query_param request "path") ~default:""
    in
    match parse_machine_path text with
    | None ->
        invalid ~field:"path"
          (Printf.sprintf
             "Not a machine path: %s. Write <machine>:/… or \
              <machine>:~/…"
             (Json.to_string (Json.String text)))
    | Some _ -> (
        let encoded =
          (* URLSearchParams encoding for the path value. *)
          let buf = Buffer.create (String.length text) in
          String.iter
            (fun c ->
              match c with
              | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.'
              | '~' ->
                  Buffer.add_char buf c
              | ' ' -> Buffer.add_char buf '+'
              | c ->
                  Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c)))
            text;
          Buffer.contents buf
        in
        match
          Server_auth.issue_file_ticket state.auth ~path:text
            ~now_ms:(now_ms ())
        with
        | None ->
            data
              (Json.Object
                 [
                   ( "url",
                     Json.String
                       ("/api/experimental/machine/file/read?path="
                       ^ encoded) );
                 ])
        | Some (ticket, expires) ->
            data
              (Json.Object
                 [
                   ( "url",
                     Json.String
                       ("/api/experimental/machine/file/read?path="
                       ^ encoded ^ "&ticket=" ^ ticket) );
                   ("expires", Json.Number (string_of_int expires));
                 ]))

let resolve_machine_path connection rest =
  if rest = "~" then connection.Machine_link.hello.home
  else if String.length rest >= 2 && String.sub rest 0 2 = "~/" then
    connection.Machine_link.hello.home
    ^ String.sub rest 1 (String.length rest - 1)
  else rest

let machine_file_error machine text kind (fs_error : Machine_link.fs_error) =
  match fs_error.kind with
  | "not_found" | "wrong_kind" ->
      error "FileNotFoundError"
        [ ("path", Json.String text) ]
        (Printf.sprintf "%s not found: %s" kind text)
  | _ ->
      let message =
        Printf.sprintf "%s could not serve %s: %s" machine text fs_error.message
      in
      let lowered = String.lowercase_ascii fs_error.message in
      let contains needle =
        let rec go i =
          i + String.length needle <= String.length lowered
          && (String.sub lowered i (String.length needle) = needle
              || go (i + 1))
        in
        go 0
      in
      if
        contains "eacces" || contains "eperm"
        || contains "permission denied" || contains "access is denied"
      then forbidden message
      else
        error "ConflictError" [ ("resource", Json.String text) ] message

let machine_file state request ~list =
  if not state.machines_enabled then machine_disabled ()
  else
    let text =
      Option.value (Http_server.query_param request "path") ~default:""
    in
    (* file.read ticket check precedes locating the machine. *)
    let ticket = Http_server.query_param request "ticket" in
    if
      (not list) && Server_auth.required state.auth
      && ticket <> None
      && not
           (Server_auth.verify_file_ticket (Option.get ticket) ~path:text
              state.auth ~now_ms:(now_ms ()))
    then unauthorized "File ticket is invalid, expired or for another path"
    else
      match parse_machine_path text with
      | None ->
          invalid ~field:"path"
            (Printf.sprintf
               "Not a machine path: %s. Write <machine>:/… or \
                <machine>:~/…"
               (Json.to_string (Json.String text)))
      | Some (machine, rest) -> (
          let registry = registry_of state in
          if not (Machine_link.known registry machine) then
            machine_not_found machine
          else
            match Machine_link.connection_of registry machine with
            | None ->
                unavailable machine
                  (Printf.sprintf "machine %s is offline" machine)
            | Some connection ->
                let absolute = resolve_machine_path connection rest in
                if list then
                  match Machine_link.remote_list connection absolute with
                  | Error fs_error ->
                      machine_file_error machine text "Directory" fs_error
                  | Ok items ->
                      let entries =
                        items
                        |> List.filter_map (fun (name, kind) ->
                               if kind = "file" || kind = "directory" then
                                 Some
                                   ( kind,
                                     machine ^ ":"
                                     ^ (if absolute = "/" then "/" ^ name
                                        else absolute ^ "/" ^ name) )
                               else None)
                        |> List.sort (fun (kind_a, path_a) (kind_b, path_b) ->
                               if kind_a = kind_b then
                                 String.compare path_a path_b
                               else if kind_a = "directory" then -1
                               else 1)
                        |> List.map (fun (kind, path) ->
                               Json.Object
                                 [
                                   ("path", Json.String path);
                                   ("type", Json.String kind);
                                 ])
                      in
                      data (Json.Array entries)
                else
                  match Machine_link.remote_read connection absolute with
                  | Error fs_error ->
                      machine_file_error machine text "File" fs_error
                  | Ok (_info, bytes) ->
                      let name = Filename.basename absolute in
                      {
                        Http_server.status = 200;
                        headers =
                          [
                            ("content-type", "application/octet-stream");
                            ( "content-disposition",
                              Printf.sprintf "attachment; filename=%s"
                                (Json.to_string (Json.String name)) );
                          ];
                        body = bytes;
                      })

(* --- generic collections (artifact/automation/blob/secret/push/
   credential/project/worktree/shell/pty/form/permission saved) --- *)

let collection state name =
  match Hashtbl.find_opt state.collections name with
  | Some items -> items
  | None ->
      let items = ref [] in
      Hashtbl.replace state.collections name items;
      items

let seed state name items = (collection state name) := items

let set_policies state policies = state.policies <- policies
let set_flags state flags = state.flags <- flags
let set_migration_status state status = state.migration_status <- Some status

let item_id item =
  match Json.find "id" item with
  | Some (Json.String id) -> Some id
  | _ -> None

let find_item state name id =
  List.find_opt (fun item -> item_id item = Some id) !(collection state name)

let next_id state prefix =
  state.counter <- state.counter + 1;
  Printf.sprintf "%s_%d" prefix state.counter

let with_id payload id =
  match payload with
  | Json.Object fields ->
      Json.Object
        (("id", Json.String id)
        :: List.filter (fun (key, _) -> key <> "id") fields)
  | other -> other

let merge payload item =
  match (payload, item) with
  | Json.Object updates, Json.Object fields ->
      Json.Object
        (List.map
           (fun (key, value) ->
             ( key,
               Option.value (List.assoc_opt key updates) ~default:value ))
           fields
        @ List.filter
            (fun (key, _) -> not (List.mem_assoc key fields))
            updates)
  | _ -> item

(* Not-found tags/messages per group (errors.ts + handlers). *)
let strip_experimental operation =
  let prefix = "experimental." in
  if
    String.length operation > String.length prefix
    && String.sub operation 0 (String.length prefix) = prefix
  then
    String.sub operation (String.length prefix)
      (String.length operation - String.length prefix)
  else operation

let not_found operation id =
  let operation = strip_experimental operation in
  let tag, label, field =
    match operation with
    | _ when String.length operation >= 9
             && String.sub operation 0 9 = "artifact." ->
        ("ArtifactNotFoundError", "Artifact", "artifactID")
    | _ when String.length operation >= 11
             && String.sub operation 0 11 = "automation." ->
        ("AutomationNotFoundError", "Automation", "automationID")
    | _ when String.length operation >= 5
             && String.sub operation 0 5 = "blob." ->
        ("BlobNotFoundError", "Blob", "blobID")
    | _ when String.length operation >= 8
             && String.sub operation 0 8 = "project." ->
        ("ProjectNotFoundError", "Project", "projectID")
    | _ when String.length operation >= 6
             && String.sub operation 0 6 = "shell." ->
        ("ShellNotFoundError", "Shell", "id")
    | _ when String.length operation >= 4
             && String.sub operation 0 4 = "pty."
             || String.length operation >= 14
                && String.sub operation 0 14 = "persistentPty." ->
        ("PtyNotFoundError", "Pty", "ptyID")
    | _ when String.length operation >= 5
             && String.sub operation 0 5 = "push." ->
        ("PushDeviceNotFoundError", "Push device", "deviceID")
    | _ when String.length operation >= 6
             && String.sub operation 0 6 = "skill." ->
        ("SkillNotFoundError", "Skill", "skillID")
    | _ when String.length operation >= 7
             && String.sub operation 0 7 = "plugin." ->
        ("PluginNotFoundError", "Plugin", "pluginID")
    | _ when String.length operation >= 4
             && String.sub operation 0 4 = "mcp." ->
        ("McpServerNotFoundError", "MCP server", "server")
    | _ when String.length operation >= 12
             && String.sub operation 0 12 = "integration." ->
        ("IntegrationNotFoundError", "Integration", "integrationID")
    | _ when String.length operation >= 11
             && String.sub operation 0 11 = "permission." ->
        ("PermissionSavedNotFoundError", "Permission", "id")
    | _ when String.length operation >= 5
             && String.sub operation 0 5 = "form." ->
        ("FormNotFoundError", "Form", "formID")
    | _ -> ("UnknownError", "Resource", "id")
  in
  if tag = "UnknownError" then
    error tag
      [ ("ref", Json.String (unknown_error_ref ())) ]
      "Unexpected server error. Check server logs for details."
  else
    error tag [ (field, Json.String id) ]
      (Printf.sprintf "%s not found: %s" label id)

let collection_name operation =
  let operation = strip_experimental operation in
  match operation with
  | "permission.saved.list" | "permission.saved.remove" ->
      "permission_saved"
  | "permission.request.list" | "permission.request.get" -> "permission"
  | _ -> (
      match String.index_opt operation '.' with
      | Some i -> String.sub operation 0 i
      | None -> operation)

let id_param params =
  List.find_map
    (fun name -> List.assoc_opt name params)
    [
      "artifactID";
      "automationID";
      "blobID";
      "credentialID";
      "projectID";
      "ptyID";
      "deviceID";
      "skillID";
      "server";
      "integrationID";
      "id";
      "name";
    ]

(* CRUD over a named collection. [wrap] picks the envelope:
   Location.response for location-scoped groups, {data} otherwise. *)
let crud state request route params ~wrap =
  let operation = route.Protocol.operation in
  let name = collection_name operation in
  let items = collection state name in
  let suffix =
    match String.rindex_opt operation '.' with
    | Some i ->
        String.sub operation (i + 1) (String.length operation - i - 1)
    | None -> operation
  in
  match suffix with
  | "list" | "providers" -> Some (wrap (Json.Array !items))
  | "create" | "add" -> (
      match parse_body request with
      | Error response -> Some response
      | Ok payload ->
          let id =
            Option.value (string_field payload "id")
              ~default:(next_id state name)
          in
          let item = with_id payload id in
          items := !items @ [ item ];
          Some (wrap item))
  | "get" -> (
      match id_param params with
      | Some id -> (
          match find_item state name id with
          | Some item -> Some (wrap item)
          | None -> Some (not_found operation id))
      | None -> Some (invalid "id is required"))
  | "update" -> (
      match (id_param params, parse_body request) with
      | Some id, Ok payload -> (
          match find_item state name id with
          | Some item ->
              let updated = merge payload item in
              items :=
                List.map
                  (fun candidate ->
                    if item_id candidate = Some id then updated
                    else candidate)
                  !items;
              Some (wrap updated)
          | None -> Some (not_found operation id))
      | _, Error response -> Some response
      | None, _ -> Some (invalid "id is required"))
  | "remove" | "delete" -> (
      match id_param params with
      | Some id ->
          if find_item state name id = None then
            Some (not_found operation id)
          else begin
            items :=
              List.filter (fun item -> item_id item <> Some id) !items;
            Some no_content
          end
      | None -> Some (invalid "id is required"))
  | _ -> None


(* debug.heapDump (handlers/debug.ts + util/heap-snapshot.ts): write
   the snapshot into the requested absolute directory or the log
   directory, owner-only, and return path/pid/memory. The OCaml heap
   has no V8 snapshot format; the file carries Gc statistics. *)
let heap_dump state request =
  let directory = Http_server.query_param request "directory" in
  match directory with
  | Some dir when dir = "" || dir.[0] <> '/' ->
      invalid ~field:"directory" "directory must be an absolute path"
  | _ ->
      let directory =
        Option.value directory ~default:(Global_paths.current ()).log
      in
      let now = Unix.time () in
      let tm = Unix.gmtime now in
      let ms = int_of_float ((now -. floor now) *. 1000.) in
      let stamp =
        Printf.sprintf "%04d-%02d-%02dT%02d%02d%02d%03dZ" (tm.tm_year + 1900)
          (tm.tm_mon + 1) tm.tm_mday tm.tm_hour tm.tm_min tm.tm_sec ms
      in
      let pid = Unix.getpid () in
      let path =
        Filename.concat directory
          (Printf.sprintf "heap-%d-%s.heapsnapshot" pid stamp)
      in
      let rss =
        match Credential_chain.read_file "/proc/self/status" with
        | Some text ->
            List.find_map
              (fun line ->
                if String.length line > 6 && String.sub line 0 6 = "VmRSS:"
                then
                  match
                    String.split_on_char ' ' (String.trim line)
                    |> List.filter (fun part -> part <> "")
                  with
                  | _ :: kb :: _ ->
                      Option.map (fun kb -> kb * 1024) (int_of_string_opt kb)
                  | _ -> None
                else None)
              (String.split_on_char '\n' text)
        | None -> None
      in
      let stat = Gc.quick_stat () in
      let word = Sys.word_size / 8 in
      let heap_total = stat.Gc.heap_words * word in
      let heap_used = stat.Gc.live_words * word in
      (try
         let rec mkdir_p dir =
           if dir <> "/" && dir <> "." && not (Sys.file_exists dir) then begin
             mkdir_p (Filename.dirname dir);
             Unix.mkdir dir 0o755
           end
         in
         mkdir_p directory;
         let fd =
           Unix.openfile path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL ] 0o600
         in
         Unix.fchmod fd 0o600;
         Http_server.write_all fd
           (Printf.sprintf
              "{\"pid\":%d,\"rss\":%d,\"heapTotal\":%d,\"heapUsed\":%d}\n" pid
              (Option.value rss ~default:heap_total)
              heap_total heap_used);
         Unix.close fd;
         ignore state;
         json
           (Json.Object
              [
                ("path", Json.String path);
                ("pid", Json.Number (string_of_int pid));
                ( "memory",
                  Json.Object
                    [
                      ( "rss",
                        Json.Number
                          (string_of_int
                             (Option.value rss ~default:heap_total)) );
                      ("heapTotal", Json.Number (string_of_int heap_total));
                      ("heapUsed", Json.Number (string_of_int heap_used));
                      ("external", Json.Number "0");
                      ("arrayBuffers", Json.Number "0");
                    ] );
              ])
       with Unix.Unix_error (err, _, _) ->
         error "UnknownError"
           [ ("ref", Json.String (unknown_error_ref ())) ]
           ("Failed to write heap snapshot: " ^ Unix.error_message err))


(* --- pty / persistentPty / shell (handlers/{pty,persistent-pty,
   shell}.ts over the real registries) --- *)

let pty_not_found pty_id =
  error "PtyNotFoundError"
    [ ("ptyID", Json.String pty_id) ]
    ("PTY session not found: " ^ pty_id)

let shell_not_found id =
  error "ShellNotFoundError"
    [ ("id", Json.String id) ]
    ("Shell command not found: " ^ id)

let strings_field payload name =
  match Json.find name payload with
  | Some (Json.Array items) ->
      List.filter_map (function Json.String s -> Some s | _ -> None) items
  | _ -> []

let env_field payload =
  match Json.find "env" payload with
  | Some (Json.Object fields) ->
      List.filter_map
        (fun (key, value) ->
          match value with Json.String s -> Some (key, s) | _ -> None)
        fields
  | _ -> []

let size_field payload =
  match Json.find "size" payload with
  | Some size -> (
      match
        ( Option.bind (Json.find "cols" size) Json.as_int,
          Option.bind (Json.find "rows" size) Json.as_int )
      with
      | Some cols, Some rows when cols > 0 && rows > 0 -> Some (cols, rows)
      | _ -> None)
  | None -> None

let connect_token state request ~pty_id ~scope ~message ~exists =
  let header_ok =
    Http_server.header request "x-opencode-ticket" = Some "1"
    && Pty_socket.origin_allowed request
  in
  if not header_ok then forbidden message
  else if not exists then pty_not_found pty_id
  else
    let token = Pty.Ticket.issue state.tickets scope in
    location_data state (Pty.Ticket.json token)

let pty_handler state request operation params =
  let registry = pty_registry state in
  let pty_id = Option.value (List.assoc_opt "ptyID" params) ~default:"" in
  match operation with
  | "pty.list" ->
      Some
        (location_data state
           (Json.Array (List.map Pty.info_json (Pty.list registry))))
  | "pty.create" -> (
      match parse_body request with
      | Error response -> Some response
      | Ok payload -> (
          match
            Pty.create registry
              {
                Pty.command = string_field payload "command";
                args = strings_field payload "args";
                cwd = string_field payload "cwd";
                title = string_field payload "title";
                env = env_field payload;
              }
          with
          | Ok info -> Some (location_data state (Pty.info_json info))
          | Error message -> Some (unavailable "pty" message)))
  | "pty.get" -> (
      match Pty.get registry pty_id with
      | Some info -> Some (location_data state (Pty.info_json info))
      | None -> Some (pty_not_found pty_id))
  | "pty.update" -> (
      match parse_body request with
      | Error response -> Some response
      | Ok payload -> (
          match
            Pty.update registry pty_id
              ~title:(string_field payload "title")
              ~size:(size_field payload)
          with
          | Some info -> Some (location_data state (Pty.info_json info))
          | None -> Some (pty_not_found pty_id)))
  | "pty.remove" ->
      if Pty.remove registry pty_id then Some no_content
      else Some (pty_not_found pty_id)
  | "pty.connectToken" ->
      Some
        (connect_token state request ~pty_id
           ~scope:(Pty.Ticket.scope ~directory:state.directory pty_id)
           ~message:"Invalid PTY connect token request"
           ~exists:(Pty.get registry pty_id <> None))
  | _ -> None

let persistent_handler state request operation params =
  let registry = persistent_registry state in
  let pty_id = Option.value (List.assoc_opt "ptyID" params) ~default:"" in
  let session_id =
    Option.value (List.assoc_opt "sessionID" params) ~default:""
  in
  match operation with
  | "experimental.persistentPty.read" -> (
      match Http_server.query_param request "lines" with
      | Some text
        when (match int_of_string_opt text with
              | Some lines -> lines < 1 || lines > 65535
              | None -> true) ->
          Some (invalid ~field:"lines" "lines must be an integer between 1 and 65535")
      | lines ->
          let lines = Option.bind lines int_of_string_opt in
          Some
            (data
               (Option.value
                  (Pty.Persistent.read registry ~session_id ~lines)
                  ~default:Json.Null)))
  | "experimental.persistentPty.list" ->
      Some
        (data
           (Json.Array
              (Pty.Persistent.list registry (Some session_id))))
  | "experimental.persistentPty.create" -> (
      match parse_body request with
      | Error response -> Some response
      | Ok payload -> (
          let size = size_field payload in
          match
            Pty.Persistent.create registry ~session_id
              {
                Pty.Persistent.command = string_field payload "command";
                args = strings_field payload "args";
                cwd = string_field payload "cwd";
                title =
                  Option.value (string_field payload "title") ~default:"";
                env = env_field payload;
                cols = Option.map fst size;
                rows = Option.map snd size;
              }
          with
          | Ok info -> Some (data info)
          | Error (`Invalid_cwd (_, message)) ->
              Some (invalid ~kind:"invalid_cwd" ~field:"cwd" message)
          | Error (`Unavailable message) ->
              Some (unavailable "opencode-pty" message)))
  | "experimental.persistentPty.shutdown" ->
      Pty.Persistent.shutdown registry;
      Some no_content
  | "experimental.persistentPty.handoff" -> (
      (* persistent-pty-handoff.ts: mark a Code Mode handoff in
         flight whether or not a daemon exists, so running scripts
         suspend for the next server instead of being interrupted;
         a failed preparation clears the signal. Prepare the
         daemon's ticket for the next server; {handoff: null} when
         no daemon is running. *)
      ignore (Codemode_exec.begin_handoff ());
      match
        try Ok (Pty.Persistent.handoff registry)
        with Pty.Persistent.Daemon_error error -> Error error
      with
      | Ok (Some handoff) ->
          Some (json (Json.Object [ ("handoff", handoff) ]))
      | Ok None -> Some (json (Json.Object [ ("handoff", Json.Null) ]))
      | Error error ->
          Codemode_exec.clear_handoff ();
          Some (unavailable "opencode-pty" error.message))
  | "experimental.persistentPty.get" -> (
      match Pty.Persistent.get registry pty_id with
      | Some info -> Some (data info)
      | None -> Some (pty_not_found pty_id))
  | "experimental.persistentPty.update" -> (
      match parse_body request with
      | Error response -> Some response
      | Ok payload -> (
          let resized =
            match size_field payload with
            | Some (cols, rows) ->
                Pty.Persistent.resize registry pty_id ~cols ~rows
                  ~attachment_id:(string_field payload "attachmentID")
            | None -> Pty.Persistent.get registry pty_id <> None
          in
          if not resized then Some (pty_not_found pty_id)
          else
            match Json.find "title" payload with
            | None -> (
                match Pty.Persistent.get registry pty_id with
                | Some info -> Some (data info)
                | None -> Some (pty_not_found pty_id))
            | Some Json.Null -> (
                match Pty.Persistent.rename registry pty_id None with
                | Some info -> Some (data info)
                | None -> Some (pty_not_found pty_id))
            | Some (Json.String title) -> (
                match Pty.Persistent.rename registry pty_id (Some title) with
                | Some info -> Some (data info)
                | None -> Some (pty_not_found pty_id))
            | Some _ -> Some (invalid ~field:"title" "title must be a string or null")))
  | "experimental.persistentPty.snapshot" -> (
      match Pty.Persistent.snapshot registry pty_id with
      | Some snapshot -> Some (data snapshot)
      | None -> Some (pty_not_found pty_id))
  | "experimental.persistentPty.remove" ->
      if Pty.Persistent.remove registry pty_id then Some no_content
      else Some (pty_not_found pty_id)
  | "experimental.persistentPty.connectToken" ->
      Some
        (connect_token state request ~pty_id
           ~scope:(Pty.Ticket.scope pty_id)
           ~message:"Invalid persistent PTY connect token request"
           ~exists:(Pty.Persistent.get registry pty_id <> None)
        |> fun response ->
        (* Persistent tokens use the {data} envelope, not Location. *)
        match Json.parse response.Http_server.body with
        | Ok body -> (
            match Json.find "data" body with
            | Some token -> data token
            | None -> response)
        | Error _ -> response)
  | _ -> None

let shell_handler state request operation params =
  let registry = shell_registry state in
  let id = Option.value (List.assoc_opt "id" params) ~default:"" in
  match operation with
  | "shell.list" ->
      Some
        (location_data state
           (Json.Array
              (List.map Shell_registry.info_json
                 (Shell_registry.list registry))))
  | "shell.create" -> (
      match parse_body request with
      | Error response -> Some response
      | Ok payload -> (
          match string_field payload "command" with
          | None -> Some (invalid ~field:"command" "command is required")
          | Some command -> (
              match
                Shell_registry.create registry
                  {
                    Shell_registry.command;
                    cwd = string_field payload "cwd";
                    timeout_ms =
                      Option.bind (Json.find "timeout" payload) Json.as_int;
                    metadata =
                      Option.value (Json.find "metadata" payload)
                        ~default:(Json.Object []);
                  }
              with
              | Ok info ->
                  Some (location_data state (Shell_registry.info_json info))
              | Error message -> Some (unavailable "shell" message))))
  | "shell.get" -> (
      match Shell_registry.get registry id with
      | Some info -> Some (location_data state (Shell_registry.info_json info))
      | None -> Some (shell_not_found id))
  | "shell.output" -> (
      let int_param name =
        Option.bind (Http_server.query_param request name) int_of_string_opt
      in
      match
        Shell_registry.output registry id ~cursor:(int_param "cursor")
          ~limit:(int_param "limit")
      with
      | Some output -> Some (location_data state output)
      | None -> Some (shell_not_found id))
  | "shell.remove" ->
      ignore (Shell_registry.remove registry id);
      Some no_content
  | _ -> None

(* Websocket connect entry for the serve loop. Returns the live
   connection, or the HTTP response to send instead. *)
let socket_connect state ~password request route params fd =
  let pty_id = Option.value (List.assoc_opt "ptyID" params) ~default:"" in
  match route.Protocol.operation with
  | "pty.connect" ->
      Some
        (Pty_socket.connect_pty ~registry:(pty_registry state)
           ~tickets:state.tickets ~password ~directory:state.directory
           request pty_id fd)
  | "experimental.persistentPty.connect" ->
      Some
        (Pty_socket.connect_persistent
           ~registry:(persistent_registry state) ~tickets:state.tickets
           ~password request pty_id fd)
  | _ -> None

(* --- dispatch --- *)

let handler state (request : Http_server.request)
    (route : Protocol.route) params =
  let operation = route.operation in
  let loc value = location_data state value in
  let plain value = data value in
  let bare value = json value in
  match Server_media.default_handler request route params with
  | Some _ as response -> response
  | None -> (
  match operation with
  | "server.pair" -> Some (pair_issue state)
  | "server.connect" -> Some (pair_connect state request params)
  | "experimental.machine.list" -> Some (machine_list state)
  | "experimental.machine.add" -> Some (machine_add state request)
  | "experimental.machine.remove" -> Some (machine_remove state params)
  | "experimental.machine.update" ->
      Some (machine_update state request params)
  | "experimental.machine.file.ticket" ->
      Some (machine_file_ticket state request)
  | "experimental.machine.file.read" ->
      Some (machine_file state request ~list:false)
  | "experimental.machine.file.list" ->
      Some (machine_file state request ~list:true)
  | "experimental.machine.link" ->
      (* Without the flag, or for anything but the upgrade, this is
         the answer an unknown route gets (handlers/machine.ts). The
         upgrade itself is taken over by the hook below. *)
      Some { Http_server.status = 404; headers = []; body = "" }
  (* location-scoped list endpoints *)
  | "pty.list" | "pty.create" | "pty.get" | "pty.update" | "pty.remove"
  | "pty.connectToken" ->
      pty_handler state request operation params
  | "experimental.persistentPty.read" | "experimental.persistentPty.list"
  | "experimental.persistentPty.create"
  | "experimental.persistentPty.shutdown"
  | "experimental.persistentPty.handoff"
  | "experimental.persistentPty.get"
  | "experimental.persistentPty.update"
  | "experimental.persistentPty.snapshot"
  | "experimental.persistentPty.remove"
  | "experimental.persistentPty.connectToken" ->
      persistent_handler state request operation params
  | "shell.list" | "shell.create" | "shell.get" | "shell.output"
  | "shell.remove" ->
      shell_handler state request operation params
  | "command.list" | "reference.list" | "skill.list" | "form.list"
  | "websearch.providers" | "mcp.list" | "plugin.list"
  | "worktree.list" | "permission.request.list"
  | "permission.saved.list" | "integration.list" ->
      crud state request route params ~wrap:loc
  | "experimental.flag.get" -> Some (loc state.flags)
  | "usage.limits" -> Some (loc Json.Null)
  | "location.get" ->
      Some
        (bare
           (Json.Object [ ("directory", Json.String state.directory) ]))
  | "location.reload" -> Some no_content
  | "experimental.location.scratch" ->
      Some (forbidden "No project is disabled")
  | "config.shells" -> Some (bare (Json.Array []))
  | "experimental.config.update" -> Some no_content
  | "debug.heapDump" -> Some (heap_dump state request)
  | "debug.location" -> Some (bare (Json.Array []))
  | "experimental.debug.location.evict" -> Some no_content
  | "experimental.migration.v1.status" ->
      Some
        (bare
           (match state.migration_status with
            | Some status -> status ()
            | None -> Json.Object [ ("status", Json.String "completed") ]))
  | "project.list" -> crud state request route params ~wrap:plain
  | "credential.list" -> crud state request route params ~wrap:plain
  | _ -> (
      (* Remaining CRUD-shaped operations over collections. *)
      let suffix =
        match String.rindex_opt operation '.' with
        | Some i ->
            String.sub operation (i + 1)
              (String.length operation - i - 1)
        | None -> operation
      in
      match suffix with
      | "list" | "get" | "create" | "add" | "update" | "remove"
      | "delete" ->
          crud state request route params ~wrap:plain
      | _ -> None))

let default_handler request route params =
  handler default_state request route params

(* Machine link WebSocket endpoint: anyone who can reach the server
   can open it; only the Noise handshake gets past it. At most
   MAX_HANDSHAKES handshakes at once, each bounded by the 10 second
   deadline; refused handshakes close with 1008 and no reason. *)
let machine_link_upgrade state (request : Http_server.request) fd =
  if
    request.path <> Machine_link.link_path
    || not (Machine_link.is_websocket_upgrade request)
    || not state.machines_enabled
  then false
  else if state.handshakes >= Machine_link.max_handshakes then begin
    Http_server.write_all fd
      (Http_server.render_response
         { Http_server.status = 503; headers = []; body = "" });
    true
  end
  else begin
    state.handshakes <- state.handshakes + 1;
    ignore
      (Thread.create
         (fun () ->
           (try
              Unix.setsockopt_float fd Unix.SO_RCVTIMEO
                Machine_link.handshake_deadline_s;
              (match Machine_link.ws_server_carrier fd request with
               | None -> ()
               | Some carrier ->
                   ignore (Machine_link.serve (registry_of state) carrier));
              (* Handshake done: the link lives on its reader thread;
                 clear the deadline for the served connection. *)
              Unix.setsockopt_float fd Unix.SO_RCVTIMEO 0.0
            with _ ->
              (try Unix.shutdown fd Unix.SHUTDOWN_ALL with _ -> ());
              try Unix.close fd with _ -> ());
           state.handshakes <- state.handshakes - 1)
         ());
    true
  end

let () =
  Http_server.upgrade_hook := machine_link_upgrade default_state
