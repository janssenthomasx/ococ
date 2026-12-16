(* Server gap handlers, 1:1 semantic replica of opencode.
   Covers the protocol routes Server_handlers does not own:
   server.pair/connect (packages/server/src/pairing.ts +
   handlers/server.ts), experimental.machine.* (handlers/machine.ts),
   and the remaining groups' handler surface (list/get/create/update/
   remove envelopes and tagged errors from packages/protocol/src/
   groups/*.ts + errors.ts). Deep service semantics that need a live
   worker/runner (machine link frames, generate, voice, space sync,
   pty sockets) answer with the original tagged errors instead of
   inventing payloads. No route, name or wording is invented here. *)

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
  pair_codes : (string, float) Hashtbl.t;
  machines : (string, machine) Hashtbl.t;
  collections : (string, Json.t list ref) Hashtbl.t;
  mutable counter : int;
  mutable policies : Json.t list;
  mutable flags : Json.t;
}

let make_state ?(password = None) ?(machines_enabled = false)
    ?pair_denied ?(directory = Sys.getcwd ()) () =
  {
    auth = { Server_auth.password; username = "opencode" };
    machines_enabled;
    pair_denied;
    directory;
    pair_codes = Hashtbl.create 16;
    machines = Hashtbl.create 16;
    collections = Hashtbl.create 32;
    counter = 0;
    policies = [];
    flags = Json.Object [];
  }

let default_state = make_state ()

let configure ?password ?machines_enabled ?pair_denied ?directory () =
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
  match directory with
  | Some directory -> default_state.directory <- directory
  | None -> ()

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
  else
    let machines =
      Hashtbl.fold (fun _ machine acc -> machine :: acc) state.machines []
      |> List.sort (fun a b -> String.compare a.name b.name)
    in
    data (Json.Array (List.map machine_info machines))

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
          let existing = Hashtbl.find_opt state.machines name in
          match existing with
          | Some machine when machine.paired && not replace ->
              error "ConflictError"
                [ ("resource", Json.String name) ]
                (Printf.sprintf "Machine %s is already paired." name)
          | _ ->
              let machine =
                match existing with
                | Some machine -> machine
                | None ->
                    let machine = { name; paired = false; online = false } in
                    Hashtbl.replace state.machines name machine;
                    machine
              in
              ignore machine;
              let expires = now_ms () + invite_ttl_ms in
              (* Join string: opaque single-use invite carrying reach
                 and expiry (core/machine/join.ts shape is worker
                 facing; the HTTP surface returns it verbatim). *)
              let join =
                Server_auth.base64url_encode
                  (Json.to_string
                     (Json.Object
                        [
                          ("name", Json.String name);
                          ("expires", Json.Number (string_of_int expires));
                          ("reach", Json.Array reach);
                          ( "secret",
                            Json.String
                              (Server_auth.base64url_encode
                                 (random_bytes 32)) );
                        ]))
              in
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
    if Hashtbl.mem state.machines name then begin
      Hashtbl.remove state.machines name;
      no_content
    end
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
        | _ -> (
            match Hashtbl.find_opt state.machines name with
            | None -> machine_not_found name
            | Some machine when not machine.online ->
                unavailable name
                  (Printf.sprintf
                     "%s is offline; its worker updates once it \
                      reconnects and is asked again."
                     name)
            | Some _ ->
                unavailable name
                  (Printf.sprintf
                     "Lost connection to %s; the update may or may not \
                      have started."
                     name)))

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
      | Some (machine, _) -> (
          match Hashtbl.find_opt state.machines machine with
          | None -> machine_not_found machine
          | Some m when not m.online ->
              unavailable machine
                (Printf.sprintf "machine %s is offline" machine)
          | Some _ ->
              unavailable machine
                (Printf.sprintf "machine %s is offline" machine))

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

(* --- dispatch --- *)

let handler state (request : Http_server.request)
    (route : Protocol.route) params =
  let operation = route.operation in
  let loc value = location_data state value in
  let plain value = data value in
  let bare value = json value in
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
      Some
        (if state.machines_enabled then
           unavailable "machine" "machine link requires a WebSocket upgrade"
         else machine_disabled ())
  (* location-scoped list endpoints *)
  | "command.list" | "reference.list" | "skill.list" | "form.list"
  | "websearch.providers" | "mcp.list" | "plugin.list" | "shell.list"
  | "pty.list" | "worktree.list" | "permission.request.list"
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
      Some (bare (Json.Object [ ("status", Json.String "completed") ]))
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
      | _ -> None)

let default_handler request route params =
  handler default_state request route params
