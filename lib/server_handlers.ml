(* Server core handlers, 1:1 semantic replica of opencode.
   Mirrors packages/server/src/handlers/{session,message,server,model,
   provider,agent,config}.ts over the protocol contract in
   packages/protocol/src/groups/*.ts, on top of Http_server routing and
   the in-memory Session_store.

   Response envelopes follow the original schemas:
   - session endpoints wrap payloads in {data: ...}; session.list and
     session.messages add {cursor: {previous?, next?}}.
   - model/provider/agent use Location.response: {location: {directory},
     data: ...}. config.get returns the Config.Entry array directly.
   - server.info returns ServerInfo {version, pid, hostname?, urls,
     paths: {tmp}, capabilities: {persistentPty}}.
   - errors are TaggedError envelopes {_tag, ...fields, message} with
     the httpApiStatus from packages/protocol/src/errors.ts; wording
     follows handlers/session-error.ts and the provider/agent handlers
     ("Session not found: <id>", "Provider not found: <id>", ...).
   - NoContent endpoints (remove/update/switch) answer 204 empty.

   Model/provider/agent/config snapshots are injected through [context]
   as already-encoded JSON (Model.Info / Provider.Info / Agent.Info /
   Config.Entry shapes) until their core services land; this module
   owns only the handler semantics: lookup, filtering, envelopes and
   errors. Prompt admission appends the user message to the store and
   returns the Session.Inbox.User item; execution/streaming joins with
   the runner segment, so session.active is empty and interrupt
   reports {interrupted: false} for an existing idle session. *)

(* Mutation lock for long-blocking handlers (session.shell):
   serve_fd runs those outside its handler_mutex so a running
   shell stays visible over HTTP like the original async server;
   the shell handler takes this lock only around its admission
   and settle mutations, and serve_fd takes it (inside
   handler_mutex) for every other operation, so session/store
   mutations stay serialized while the shell wait itself blocks
   nobody. *)
let mutation_mutex = Mutex.create ()

let with_mutation_lock f =
  Mutex.lock mutation_mutex;
  Fun.protect ~finally:(fun () -> Mutex.unlock mutation_mutex) f

type context = {
  store : Session_store.t;
  directory : string;
  project_id : string;
  version : string;
  mutable urls : string list;
  tmp : string;
  mutable hostname : string option;
  mutable models : Json.t list;
  mutable default_model : Json.t option;
  mutable providers : Json.t list;
  (* provider.get searches the full catalog; provider.list is
     only the available providers (handlers/provider.ts). *)
  mutable all_providers : Json.t list;
  (* Catalog lists are live in the original (provider/model
     snapshot reloads on catalog refresh and background model
     discovery); when set, list handlers re-resolve them instead
     of serving the startup seed forever. *)
  mutable refresh_catalog_lists :
    (unit -> Json.t list * Json.t list * Json.t list * Json.t option)
    option;
  agents : Json.t list;
  mutable config_entries : Json.t list;
  worktree : Worktree_wire.wiring option;
  deep : Session_deep.state;
  (* execution.wake after a compaction admission: drains the
     compaction control (summary execution) when wired. *)
  compaction_wake : (string -> unit) option;
  (* execution.wake after a prompt admission (resume not false):
     starts the agent turn for the session. *)
  prompt_wake : (string -> unit) option;
  (* session.ts prompt/synthetic admission: inbox.enqueued is
     published at admission, before execution.wake, so the bus
     order is enqueued -> execution.started -> inbox.delivered. *)
  on_inbox_enqueued :
    (session_id:string ->
    inbox_id:string ->
    item:Json.t ->
    location:bool ->
    unit)
    option;
  (* execution.wake naming the admitted item, so the drain can
     publish session.inbox.delivered for it. *)
  prompt_wake_inbox :
    (session_id:string -> inbox_id:string -> unit) option;
  (* session.skill.activated published before execution resume. *)
  on_skill_activated :
    (session_id:string -> id:string -> name:string -> text:string -> unit)
    option;
  (* Per-location skill registry (location-services.ts): skills for
     a session directory, resolved fresh; resolve additionally
     confirms MCP URI addresses, Error is a SkillLoadError message. *)
  skill_registry : (directory:string -> Instructions.skill list) option;
  skill_resolve :
    (directory:string ->
     string ->
     (Instructions.skill option, string) result)
    option;
  (* durable session writes (create/update/remove/switch): the
     in-memory store alone loses serve-created sessions on exit,
     so /sessions history must persist through the wired store *)
  (* session/prompt.ts prepare: plugin session.prompt hook runs
     before admission and may rewrite prompt/metadata/delivery. *)
  prompt_hook :
    (session_id:string -> message_id:string -> event:Json.t -> Json.t)
    option;
  persist_session : (Session.t -> unit) option;
  remove_session : (string -> (unit, string) result) option;
  (* Config load defect (e.g. OPENCODE_CONFIG pointing at a
     directory): the original server still starts and location
     services fail per request; defect-response.ts answers the
     empty 500 with an UnknownError body + ref. *)
  config_defect : string option;
  (* ProjectTable.worktree by project id (session/store.ts subpath=""
     root rows); None when no project table is wired. *)
  project_worktree : (string -> string option) option;
}

let make_context ?(directory = Sys.getcwd ()) ?(project_id = "")
    ?(version = "unknown") ?(urls = []) ?(tmp = "/tmp/opencode") ?hostname
    ?(models = []) ?default_model ?(providers = []) ?all_providers
    ?(agents = [])
    ?(config_entries = []) ?worktree ?(deep = Session_deep.make_state ())
    ?compaction_wake ?prompt_wake ?on_inbox_enqueued ?prompt_wake_inbox
    ?on_skill_activated ?skill_registry ?skill_resolve ?prompt_hook ?persist_session ?remove_session ?config_defect ?project_worktree store =
  {
    store;
    directory;
    project_id;
    version;
    urls;
    tmp;
    hostname;
    models;
    default_model;
    providers;
    (* provider.get searches the full catalog; callers that only
       supply the available list get it as the catalog too. *)
    all_providers = Option.value all_providers ~default:providers;
    refresh_catalog_lists = None;
    agents;
    config_entries;
    worktree;
    deep;
    compaction_wake;
    prompt_wake;
    on_inbox_enqueued;
    prompt_wake_inbox;
    on_skill_activated;
    skill_registry;
    skill_resolve;
    prompt_hook;
    persist_session;
    remove_session;
    config_defect;
    project_worktree;
  }

(* Every inbox admission publishes session.inbox.enqueued at
   admission time (prompt/synthetic/compact/shell/background/
   automation/move); the publish layer projects the full inbox
   row down to the event item shape. *)
(* Envelope location follows the publishing context (dual-serve
   v2.5.1, par110): prompt admission and shell/background/
   automation/move synthetic publish inside a location context;
   the synthetic and compact endpoints publish globally, so their
   enqueued carries no location. *)
let publish_enqueued ctx ?(location = true) (item : Session_deep.inbox_item) =
  match ctx.on_inbox_enqueued with
  | Some publish ->
      publish ~session_id:item.session_id ~inbox_id:item.id
        ~item:(Session_deep.inbox_item_json item) ~location
  | None -> ()

(* --- envelopes --- *)

let data_response ?status value =
  Http_server.json_response ?status (Json.Object [ ("data", value) ])

let location_response ctx value =
  Http_server.json_response
    (Json.Object
       [
         ("location", Json.Object [ ("directory", Json.String ctx.directory) ]);
         ("data", value);
       ])

(* Location envelope names the requested location
   (server/src/location.ts response). *)
let location_response_for ctx request value =
  let directory =
    match Http_server.query_param request "location[directory]" with
    | Some directory when directory <> "" -> directory
    | _ -> (
        match Http_server.header request "x-opencode-directory" with
        | Some directory when directory <> "" ->
            Http_server.percent_decode directory
        | _ -> ctx.directory)
  in
  Http_server.json_response
    (Json.Object
       [
         ("location", Json.Object [ ("directory", Json.String directory) ]);
         ("data", value);
       ])

let no_content = { Http_server.status = 204; headers = []; body = "" }

(* TaggedError encode order follows protocol/errors.ts field order:
   InvalidRequest/Conflict/ServiceUnavailable/Unknown put message
   first, Rpc puts type then message then data, the rest put their
   id fields before message. *)
let error tag fields message =
  let status = Option.value (Protocol.error_status tag) ~default:500 in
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
  Http_server.json_response ~status
    (Json.Object (("_tag", Json.String tag) :: ordered))

let session_not_found session_id =
  error "SessionNotFoundError"
    [ ("sessionID", Json.String session_id) ]
    ("Session not found: " ^ session_id)

(* Session.ClosedError mapped by handlers/session.ts closedSession:
   ConflictError resource=sessionID. requireOpen gates prompt,
   shell, skill, compact and resume (session/session.ts); archived
   sessions stay open, synthetic/command are not gated. *)
let closed_conflict session_id =
  error "ConflictError"
    [ ("resource", Json.String session_id) ]
    ("Session is closed and read-only: " ^ session_id)

let require_open session =
  if Codemode_agents_wire.require_open session then Ok ()
  else Error (closed_conflict session.Session.id)

(* handlers/session-error.ts failedMessageDecode policy: UnknownError
   with a log ref err_<8 hex>. *)
let unknown_error_ref () =
  let hex = "0123456789abcdef" in
  "err_"
  ^ String.init 8 (fun _ -> hex.[Random.int 16])

let unknown_error () =
  error "UnknownError"
    [ ("ref", Json.String (unknown_error_ref ())) ]
    "Unexpected server error. Check server logs for details."

(* middleware/defect-response.ts: an unanswered defect becomes a
   500 UnknownError with a log ref (not the session-error wording). *)
let defect_error () =
  error "UnknownError"
    [ ("ref", Json.String (unknown_error_ref ())) ]
    "Server failed to handle the request. Check server logs for details."

let invalid_request ?field message =
  error "InvalidRequestError"
    (match field with
     | Some field -> [ ("field", Json.String field) ]
     | None -> [])
    message

(* Payload decode failures (Effect HttpApi): message first, then
   kind:"Payload" — verified against v2.5.1 api command. *)
let payload_error message =
  Http_server.json_response ~status:400
    (Json.Object
       [ ("_tag", Json.String "InvalidRequestError");
         ("message", Json.String message);
         ("kind", Json.String "Payload") ])

let invalid_cursor message = error "InvalidCursorError" [] message

(* Query/Params decode failures: same envelope, kind names the
   input part (Effect HttpApi). *)
let kind_error kind message =
  Http_server.json_response ~status:400
    (Json.Object
       [ ("_tag", Json.String "InvalidRequestError");
         ("message", Json.String message);
         ("kind", Json.String kind) ])

(* --- base64url (message/list cursors) --- *)

let base64url_encode s =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"
  in
  let buf = Buffer.create ((String.length s + 2) / 3 * 4) in
  let rec go i =
    if i < String.length s then begin
      let a = Char.code s.[i] in
      let b = if i + 1 < String.length s then Char.code s.[i + 1] else 0 in
      let c = if i + 2 < String.length s then Char.code s.[i + 2] else 0 in
      Buffer.add_char buf alphabet.[a lsr 2];
      Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      if i + 1 < String.length s then
        Buffer.add_char buf alphabet.[((b land 15) lsl 2) lor (c lsr 6)];
      if i + 2 < String.length s then Buffer.add_char buf alphabet.[c land 63];
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buf

let base64url_decode s =
  let value c =
    match c with
    | 'A' .. 'Z' -> Char.code c - Char.code 'A'
    | 'a' .. 'z' -> Char.code c - Char.code 'a' + 26
    | '0' .. '9' -> Char.code c - Char.code '0' + 52
    | '-' -> 62
    | '_' -> 63
    | _ -> -1
  in
  let buf = Buffer.create (String.length s * 3 / 4 + 3) in
  let rec go i acc bits =
    if i >= String.length s then Some (Buffer.contents buf)
    else if s.[i] = '=' then go (i + 1) acc bits
    else
      let v = value s.[i] in
      if v < 0 then None
      else begin
        let acc = (acc lsl 6) lor v and bits = bits + 6 in
        if bits >= 8 then begin
          let bits = bits - 8 in
          Buffer.add_char buf (Char.chr ((acc lsr bits) land 0xff));
          go (i + 1) (acc land ((1 lsl bits) - 1)) bits
        end
        else go (i + 1) acc bits
      end
  in
  go 0 0 0

(* --- payload helpers --- *)

let parse_body (request : Http_server.request) =
  let body = Http_server.trim request.body in
  if body = "" then Ok (Json.Object [])
  else
    match Json.parse body with
    | Ok (Json.Object _ as value) -> Ok value
    | Ok _ -> Error (payload_error "Expected object")
    | Error _ -> Error (payload_error "Expected a valid JSON body")

(* Effect Schema payload wording: "Expected <type>\n  at [\"field\"]"
   / "Missing key\n  at [\"field\"]", kind Payload (v2.5.1 probe). *)
let payload_expected expected path =
  payload_error
    (Printf.sprintf "Expected %s\n  at %s" expected
       (String.concat ""
          (List.map (fun key -> Printf.sprintf "[%S]" key) path)))

let payload_missing path =
  payload_error
    (Printf.sprintf "Missing key\n  at %s"
       (String.concat ""
          (List.map (fun key -> Printf.sprintf "[%S]" key) path)))

let string_field ?(expected = "string | null") payload name =
  match Json.find name payload with
  | None -> Ok None
  | Some Json.Null -> Ok None
  | Some (Json.String value) -> Ok (Some value)
  | Some _ -> Error (payload_expected expected [ name ])

let required_string_field payload name =
  match Json.find name payload with
  | None -> Error (payload_missing [ name ])
  | Some (Json.String value) -> Ok value
  | Some _ -> Error (payload_expected "string" [ name ])

let model_ref_field payload =
  match Json.find "model" payload with
  | None -> Ok None
  | Some Json.Null -> Ok None
  | Some (Json.Object _ as model) -> (
      match (Json.find "id" model, Json.find "providerID" model) with
      | Some (Json.String id), Some (Json.String providerID) ->
          let variant =
            match Json.find "variant" model with
            | Some (Json.String variant) -> Some variant
            | _ -> None
          in
          Ok (Some { Message.id; providerID; variant })
      | None, _ -> Error (payload_missing [ "model"; "id" ])
      | _, None -> Error (payload_missing [ "model"; "providerID" ])
      | Some _, _ ->
          Error (payload_expected "Model.ID" [ "model"; "id" ]))
  | Some _ -> Error (payload_expected "Model.Ref | null" [ "model" ])

let ( let* ) = Result.bind

let default_location ctx =
  {
    Session_deep.directory = ctx.directory;
    workspace_id = None;
    project_id = ctx.project_id;
    subpath = None;
  }

let location_of ctx session =
  (* Default from the session row itself, not the server cwd. *)
  Option.value
    (Session_deep.location_of ctx.deep (Session.id session))
    ~default:
      {
        Session_deep.directory = session.Session.location.directory;
        workspace_id = session.Session.location.workspaceID;
        project_id = session.Session.projectID;
        subpath = session.Session.subpath;
      }

(* Session.Info: location/projectID/subpath follow the session's
   moved location; fork and revert appear once staged/forked. *)
let info_json ctx session =
  let location = location_of ctx session in
  let base =
    Session_cmd.info_json
      {
        Session_cmd.session;
        project_id = location.project_id;
        directory = location.directory;
      }
  in
  match base with
  | Json.Object fields ->
      let extra =
        (match location.subpath with
         | Some subpath when subpath <> "" ->
             [ ("subpath", Json.String subpath) ]
         | _ -> [])
        @ (match Session_deep.fork_of ctx.deep (Session.id session) with
           | Some (parent_id, boundary_type, boundary_id) ->
               [
                 ( "fork",
                   Json.Object
                     [
                       ("sessionID", Json.String parent_id);
                       ( "boundary",
                         Json.Object
                           [
                             ("type", Json.String boundary_type);
                             ("messageID", Json.String boundary_id);
                           ] );
                     ] );
               ]
           | None -> [])
        @
        match Session_deep.revert_of ctx.deep (Session.id session) with
        | Some revert -> [ ("revert", Session_deep.revert_json revert) ]
        | None -> []
      in
      (* extra overrides base keys, no duplicates; merged fields
         are emitted in PublicSessionInfo wire order (Session.Info
         order with location last, dual-serve v2.5.1, par114) so
         deep-store subpath/fork/revert land at their wire slots
         instead of after location. *)
      let merged =
        List.map
          (fun (key, value) ->
            (key, Option.value (List.assoc_opt key extra) ~default:value))
          fields
        @ List.filter (fun (key, _) -> not (List.mem_assoc key fields)) extra
      in
      let wire_order =
        [
          "id"; "parentID"; "fork"; "projectID"; "agent"; "model"; "cost";
          "tokens"; "outcome"; "time"; "title"; "subpath"; "metadata";
          "permissions"; "revert"; "location";
        ]
      in
      let rank key =
        let rec go index = function
          | [] -> List.length wire_order
          | head :: _ when head = key -> index
          | _ :: rest -> go (index + 1) rest
        in
        go 0 wire_order
      in
      Json.Object
        (List.stable_sort
           (fun (a, _) (b, _) -> compare (rank a) (rank b))
           merged)
  | other -> other

let param params name = List.assoc_opt name params

let query_int (request : Http_server.request) name =
  match Http_server.query_param request name with
  | None -> Ok None
  | Some "" -> Ok (Some 0)
  | Some raw -> (
      match int_of_string_opt raw with
      | Some value -> Ok (Some value)
      | None ->
          Error
            (kind_error "Query"
               (Printf.sprintf "Expected an integer\n  at [%S]" name)))

(* Session.ListCursor (schema/session.ts): base64url of the JSON
   list filter plus anchor; the canonical session list cursor. *)
type list_cursor = {
  search : string option;
  order : string option;
  parent_id : string option option; (* None absent, Some None = null *)
  archived : bool option;
  directory : string option;
  project : string option;
  subpath : string option;
  anchor_id : string;
  anchor_time : float;
  anchor_direction : string;
}

let list_cursor_make cursor =
  let fields =
    (match cursor.order with
     | Some order -> [ ("order", Json.String order) ]
     | None -> [])
    @ (match cursor.search with
       | Some search -> [ ("search", Json.String search) ]
       | None -> [])
    @ (match cursor.parent_id with
       | Some (Some parent) -> [ ("parentID", Json.String parent) ]
       | Some None -> [ ("parentID", Json.String "null") ]
       | None -> [])
    @ (match cursor.archived with
       | Some archived ->
           [ ("archived", Json.String (if archived then "true" else "false")) ]
       | None -> [])
    @ (match cursor.directory with
       | Some directory -> [ ("directory", Json.String directory) ]
       | None -> [])
    (* ListCursorInput is a union tried directory-first
       (schema/session.ts): with a directory the project/subpath
       keys are excess and stripped on encode, even though the
       first page's store query applied them. *)
    @ (match (cursor.directory, cursor.project) with
       | None, Some project -> [ ("project", Json.String project) ]
       | _ -> [])
    @ (match (cursor.directory, cursor.project, cursor.subpath) with
       | None, Some _, Some subpath -> [ ("subpath", Json.String subpath) ]
       | _ -> [])
    @ [
        ( "anchor",
          Json.Object
            [
              ("id", Json.String cursor.anchor_id);
              ( "time",
                Json.Number
                  (if Float.is_integer cursor.anchor_time then
                     string_of_int (int_of_float cursor.anchor_time)
                   else string_of_float cursor.anchor_time) );
              ("direction", Json.String cursor.anchor_direction);
            ] );
      ]
  in
  base64url_encode (Json.to_string (Json.Object fields))

(* ListCursor.parse (schema/session.ts): base64url JSON decoded
   against the ListCursorInput union -- directory variant first,
   then project (+ optional subpath), then bare filter. Struct
   excess keys are stripped, so keys outside the matched variant
   (including wrongly-typed ones) are ignored; the shared filter
   fields and the anchor must decode strictly. Optional fields
   accept an absent key or JSON null (Schema.optional encoded
   form). Duplicate JSON keys keep the last value (JSON.parse). *)
let list_cursor_parse raw =
  let invalid = Error "Invalid cursor" in
  match base64url_decode raw with
  | None -> invalid
  | Some text -> (
      match Json.parse text with
      | Error _ -> invalid
      | Ok (Json.Object fields) -> (
          let find name =
            List.fold_left
              (fun acc (key, value) ->
                if key = name then Some value else acc)
              None fields
          in
          let anchor =
            match find "anchor" with
            | Some (Json.Object anchor_fields) -> (
                let afind name =
                  List.fold_left
                    (fun acc (key, value) ->
                      if key = name then Some value else acc)
                    None anchor_fields
                in
                match (afind "id", afind "time", afind "direction") with
                | Some (Json.String id), Some time,
                  Some (Json.String direction)
                  when String.length id >= 3
                       && String.sub id 0 3 = "ses"
                       && (direction = "previous" || direction = "next") -> (
                    match Json.as_float time with
                    | Some anchor_time when Float.is_finite anchor_time ->
                        Some (id, anchor_time, direction)
                    | _ -> None)
                | _ -> None)
            | _ -> None
          in
          (* Shared ListFilterFields: [Some value] decodes, [None]
             fails the whole cursor. *)
          let order =
            match find "order" with
            | None | Some Json.Null -> Some None
            | Some (Json.String ("asc" | "desc" as order)) -> Some (Some order)
            | Some _ -> None
          in
          let search =
            match find "search" with
            | None | Some Json.Null -> Some None
            | Some (Json.String search) -> Some (Some search)
            | Some _ -> None
          in
          let parent_id =
            match find "parentID" with
            | None | Some Json.Null -> Some None
            | Some (Json.String "null") -> Some (Some None)
            | Some (Json.String parent)
              when String.length parent >= 3
                   && String.sub parent 0 3 = "ses" ->
                Some (Some (Some parent))
            | Some _ -> None
          in
          let archived =
            match find "archived" with
            | None | Some Json.Null -> Some None
            | Some (Json.String "true") -> Some (Some true)
            | Some (Json.String "false") -> Some (Some false)
            | Some _ -> None
          in
          match (anchor, order, search, parent_id, archived) with
          | Some (anchor_id, anchor_time, anchor_direction), Some order,
            Some search, Some parent_id, Some archived ->
              let directory, project, subpath =
                match find "directory" with
                | Some (Json.String directory) ->
                    (Some directory, None, None)
                | _ -> (
                    match find "project" with
                    | Some (Json.String project) ->
                        let subpath =
                          match find "subpath" with
                          | Some (Json.String subpath) -> Some (Some subpath)
                          | None | Some Json.Null -> Some None
                          | Some _ -> None
                        in
                        (match subpath with
                         | Some subpath -> (None, Some project, subpath)
                         | None -> (None, None, None))
                    | _ -> (None, None, None))
              in
              (* A project variant with a wrongly-typed subpath
                 falls through to the bare variant: project and
                 subpath are stripped there. *)
              Ok
                {
                  search;
                  order;
                  parent_id;
                  archived;
                  directory;
                  project;
                  subpath;
                  anchor_id;
                  anchor_time;
                  anchor_direction;
                }
          | _ -> invalid)
      | Ok _ -> invalid)

(* --- session list --- *)

let duplicate_query request name =
  List.length (List.filter (fun (n, _) -> n = name) request.Http_server.query)
  > 1

let session_list ctx request =
  (* SessionsQuery decode (protocol/groups/session.ts) runs before
     the handler in schema field order -- limit, order, search,
     parentID, archived, directory, project, subpath, cursor -- so
     an invalid filter is a 400 even beside a cursor that would
     make the handler ignore it, and a repeated parameter decodes
     as an array where a string is expected. *)
  let q name = Http_server.query_param request name in
  let q_dup name =
    if duplicate_query request name then
      Error
        (kind_error "Query"
           (Printf.sprintf "Expected string\n  at [%S]" name))
    else Ok ()
  in
  let* () = q_dup "limit" in
  (* limit: NumberFromString then PositiveInt -- JS Number parsing
     (1e3, 0x10, surrounding space), integer-valued, greater than 0,
     no upper bound. *)
  let* limit =
    match q "limit" with
    | None -> Ok 50
    | Some raw -> (
        match Http_server.js_number_of_string raw with
        | Some value when Float.is_finite value && Float.is_integer value ->
            if value <= 0. then
              Error
                (kind_error "Query"
                   "Expected a value greater than 0\n  at [\"limit\"]")
            else if value >= float_of_int (max_int / 2) then Ok max_int
            else Ok (int_of_float value)
        | _ ->
            Error
              (kind_error "Query" "Expected an integer\n  at [\"limit\"]"))
  in
  let* () = q_dup "order" in
  let* () =
    match q "order" with
    | None | Some "asc" | Some "desc" -> Ok ()
    | Some _ ->
        Error
          (kind_error "Query" "Expected \"asc\" | \"desc\"\n  at [\"order\"]")
  in
  let* () = q_dup "search" in
  let* () = q_dup "parentID" in
  let* () =
    match q "parentID" with
    | None | Some "null" -> Ok ()
    | Some id when String.length id >= 3 && String.sub id 0 3 = "ses" ->
        Ok ()
    | Some _ ->
        Error
          (kind_error "Query"
             "Expected a string starting with \"ses\"\n  at [\"parentID\"]")
  in
  let* () = q_dup "archived" in
  let* () =
    match q "archived" with
    | None | Some "true" | Some "false" -> Ok ()
    | Some _ ->
        Error
          (kind_error "Query"
             "Expected \"true\" | \"false\"\n  at [\"archived\"]")
  in
  let* () = q_dup "directory" in
  let* () = q_dup "project" in
  let* () = q_dup "subpath" in
  let* () = q_dup "cursor" in
  (* Cursor carries all filters + order + anchor (schema/session.ts);
     with a cursor, query filters other than limit are ignored. *)
  let cursor =
    match q "cursor" with
    | None -> Ok None
    | Some raw -> (
        match list_cursor_parse raw with
        | Ok cursor -> Ok (Some cursor)
        | Error _ -> Error (invalid_cursor "Invalid cursor"))
  in
    let* cursor = cursor in
    let filters =
      match cursor with
      | Some c ->
          Ok
            ( (match c.order with
               | Some "asc" -> Session_store.Asc
               | _ -> Session_store.Desc),
              (match c.parent_id with
               | None -> Session_store.All
               | Some None -> Session_store.Root
               | Some (Some parent) -> Session_store.Parent parent),
              c.search, c.archived, c.directory, c.project, c.subpath )
      | None -> (
          let order =
            match Http_server.query_param request "order" with
            | None | Some "desc" -> Ok Session_store.Desc
            | Some "asc" -> Ok Session_store.Asc
            | Some _ ->
                Error
                  (kind_error "Query" "Expected \"asc\" | \"desc\"\n  at [\"order\"]")
          in
          let archived =
            match Http_server.query_param request "archived" with
            | None -> Ok None
            | Some "true" -> Ok (Some true)
            | Some "false" -> Ok (Some false)
            | Some _ ->
                Error
                  (kind_error "Query"
                     "Expected \"true\" | \"false\"\n  at [\"archived\"]")
          in
          match (order, archived) with
          | Ok order, Ok archived ->
              Ok
                ( order,
                  (match Http_server.query_param request "parentID" with
                   | None -> Session_store.All
                   | Some "null" -> Session_store.Root
                   | Some parent -> Session_store.Parent parent),
                  Http_server.query_param request "search",
                  archived,
                  Http_server.query_param request "directory",
                  Http_server.query_param request "project",
                  Http_server.query_param request "subpath" )
          | Error e, _ -> Error e
          | _, Error e -> Error e)
    in
    let* order, parent, search, archived, directory, project, subpath =
      filters
    in
    (* subpath only applies together with project (store.ts). *)
    let subpath = if project = None then None else subpath in
    let all =
      Session_store.list ctx.store ~order ~parent ?search ?directory
        ?project_id:project
        ?subpath:(if subpath = Some "" then None else subpath)
        ?archived ~limit:max_int ()
      |> List.filter (fun session ->
             (* subpath="" also matches root rows: path null and
                directory = the project's worktree (store.ts
                ProjectTable subquery; a missing project row matches
                nothing). Without a wired project table only the
                server's own project resolves, to the server dir. *)
             match (project, subpath) with
             | Some project_id, Some "" ->
                 let worktree =
                   match (ctx : context).project_worktree with
                   | Some lookup -> lookup project_id
                   | None ->
                       if project_id = (ctx : context).project_id then
                         Some (ctx : context).directory
                       else None
                 in
                 session.Session.subpath = Some ""
                 || (session.Session.subpath = None
                    && Some session.Session.location.Session.directory
                       = worktree)
             | _ -> true)
    in
    (* (time_updated, id) tuple boundary in sort order. *)
    let key session =
      (Int64.to_float session.Session.time_updated, Session.id session)
    in
    let before_anchor session anchor_time anchor_id =
      let time, id = key session in
      match order with
      | Session_store.Asc ->
          time < anchor_time || (time = anchor_time && id < anchor_id)
      | Session_store.Desc ->
          time > anchor_time || (time = anchor_time && id > anchor_id)
    in
    let after_anchor session anchor_time anchor_id =
      let time, id = key session in
      match order with
      | Session_store.Asc ->
          time > anchor_time || (time = anchor_time && id > anchor_id)
      | Session_store.Desc ->
          time < anchor_time || (time = anchor_time && id < anchor_id)
    in
    let page =
      match cursor with
      | None -> Session_store.take limit all
      | Some c when c.anchor_direction = "next" ->
          all
          |> List.filter (fun s -> after_anchor s c.anchor_time c.anchor_id)
          |> Session_store.take limit
      | Some c ->
          (* previous: nearest page before anchor, in sort order *)
          let before =
            List.filter
              (fun s -> before_anchor s c.anchor_time c.anchor_id)
              all
          in
          let n = List.length before in
          List.filteri (fun i _ -> i >= n - limit) before
    in
    let make_cursor direction session =
      list_cursor_make
        {
          search;
          order =
            (match cursor with
             | Some c -> c.order
             | None -> Http_server.query_param request "order");
          parent_id =
            (match parent with
             | Session_store.All -> None
             | Session_store.Root -> Some None
             | Session_store.Parent parent -> Some (Some parent));
          archived;
          directory;
          project;
          subpath;
          anchor_id = Session.id session;
          anchor_time = Int64.to_float session.Session.time_updated;
          anchor_direction = direction;
        }
    in
    (* Both cursors always present; empty page: both null. *)
    let cursor_fields =
      match page with
      | [] -> [ ("previous", Json.Null); ("next", Json.Null) ]
      | first :: _ ->
          let last = List.nth page (List.length page - 1) in
          [
            ("previous", Json.String (make_cursor "previous" first));
            ("next", Json.String (make_cursor "next" last));
          ]
    in
    Ok
      (Http_server.json_response
         (Json.Object
            [
              ("data", Json.Array (List.map (info_json ctx) page));
              ("cursor", Json.Object cursor_fields);
            ]))

(* --- session create / get / remove / update --- *)

(* projectID for a session location: the server project when the
   directory is in the same project (same git root, or under the
   server directory), else that directory's own project id
   (project.ts resolve, dual-serve v2.5.1 par115: create/import
   outside the server project carry the other project's id). *)
let project_id_for_directory ctx directory =
  if ctx.project_id = "" then None
  else
    let directory = Session_deep.normalize_path directory in
    let server = Session_deep.normalize_path ctx.directory in
    let same_project =
      directory = server
      || (match
            ( Session_deep.find_git_root directory,
              Session_deep.find_git_root server )
          with
         | Some a, Some b -> a = b
         | _ ->
             String.length directory > String.length server
             && String.sub directory 0 (String.length server + 1)
                = server ^ "/")
    in
    if same_project then Some ctx.project_id
    else Some (Project_id.resolve directory)

let session_create ctx request =
  let* payload = parse_body request in
  let* id = string_field payload "id" in
  let* parentID = string_field payload "parentID" in
  let* title = string_field payload "title" in
  let* agent =
    string_field ~expected:"Agent.ID | null" payload "agent"
  in
  let* location =
    match Json.find "location" payload with
    | None | Some Json.Null -> Ok None
    | Some (Json.Object _ as loc) -> (
        match Json.find "directory" loc with
        | Some (Json.String directory)
          when directory = "" || directory.[0] <> '/' ->
            (* AbsolutePath brand passes decode, then location
               resolution defects: 500 UnknownError (v2.5.1). *)
            Error (defect_error ())
        | _ ->
        Ok
          (Some
             {
               Session.directory =
                 (match Json.find "directory" loc with
                  | Some (Json.String directory) -> directory
                  | _ -> (ctx : context).directory);
               workspaceID =
                 (match Json.find "workspaceID" loc with
                  | Some (Json.String workspace) -> Some workspace
                  | _ -> None);
             }))
    | Some _ ->
        Error (payload_expected "Location.PublicRef | null" [ "location" ])
  in
  let* model = model_ref_field payload in
  (* No explicit location: the session row takes the server location
     (info_json reads the row, par52), not the process cwd. Parent
     inheritance in the store still wins for children. *)
  let location =
    match (location, parentID) with
    | Some _, _ | None, Some _ -> location
    | None, None ->
        Some { Session.directory = (ctx : context).directory; workspaceID = None }
  in
  (* Project resolves from the session location (dual-serve
     v2.5.1, par115): a location in another project carries that
     project's id, not the server's; a child without a location
     inherits the parent's. Same-project locations keep the
     server project id. *)
  let projectID =
    match location with
    | None -> None
    | Some loc -> project_id_for_directory ctx loc.directory
  in
  let permissions =
    match Json.find "permissions" payload with
    | Some (Json.Array _ as value) -> Some value
    | _ -> None
  in
  let metadata =
    match Json.find "metadata" payload with
    | Some (Json.Object fields) -> Some fields
    | _ -> None
  in
  (* session.ts create: subpath = location relative to project
     root ("" at root, omitted from Info, carried by created). *)
  let subpath =
    Option.map
      (fun (loc : Session.location) ->
        Session_deep.subpath_of_directory loc.directory)
      location
  in
  match
    Session_store.create ctx.store ?id ?parentID ?projectID ?agent ?model
      ?title ?location ?subpath ?metadata ?permissions ()
  with
  | Ok session ->
      Option.iter (fun persist -> persist session) ctx.persist_session;
      Ok (data_response (info_json ctx session))
  | Error (Session_store.Not_found parent_id) ->
      Error (session_not_found parent_id)

let with_session ctx params f =
  match param params "sessionID" with
  | None -> Error (invalid_request "sessionID is required")
  | Some session_id -> (
      match Session_store.get ctx.store session_id with
      | None -> Error (session_not_found session_id)
      | Some session -> f session_id session)

let session_get ctx params =
  with_session ctx params (fun _ session ->
      Ok (data_response (info_json ctx session)))

let session_remove ctx params =
  match param params "sessionID" with
  | None -> Error (invalid_request "sessionID is required")
  | Some session_id -> (
      let result =
        match ctx.remove_session with
        | Some remove -> (
            match remove session_id with
            | Ok () -> Ok no_content
            | Error _ -> Error (session_not_found session_id))
        | None -> (
            match Session_store.remove ctx.store session_id with
            | Ok () -> Ok no_content
            | Error (Session_store.Not_found id) ->
                Error (session_not_found id))
      in
      (match result with
       | Ok _ -> Goal_wire.notify_deleted session_id
       | Error _ -> ());
      result)

let session_update ctx request params =
  with_session ctx params (fun _ session ->
      let* payload = parse_body request in
      let* title = string_field payload "title" in
      let changed = ref false in
      (match title with
       | Some title when title <> "" ->
           session.Session.title <- Some title;
           changed := true
       | _ -> ());
      (match Json.find "permissions" payload with
       | Some (Json.Array _ as value) ->
           session.Session.permissions <- Some value;
           changed := true
       | _ -> ());
      (match Json.find "metadata" payload with
       | Some (Json.Object fields) ->
           (* cwd-store writeStored: a metadata update preserves
              the stored session cwd. *)
           let cwd = Session.cwd session in
           session.Session.metadata <-
             (if fields = [] then None else Some fields);
           Session.set_cwd session cwd;
           changed := true
       | _ -> ());
      (* session.archive/unarchive (session/session.ts): idempotent
         -- archiving an archived session (or unarchiving a live
         one) is a no-op with no stamp change and no event; a real
         transition stamps/clears time.archived and bumps
         time.updated (dual-serve v2.5.1, par113). *)
      (match Json.find "archived" payload with
       | Some (Json.Bool true) when session.Session.time_archived = None ->
           session.Session.time_archived <- Some (Message.now_ms ());
           changed := true
       | Some (Json.Bool false) when session.Session.time_archived <> None ->
           session.Session.time_archived <- None;
           changed := true
       | _ -> ());
      if !changed then begin
        Session.touch session;
        Option.iter (fun persist -> persist session) ctx.persist_session
      end;
      Ok no_content)

let session_switch_agent ctx request params =
  with_session ctx params (fun _ session ->
      let* payload = parse_body request in
      let* agent = string_field payload "agent" in
      match agent with
      | Some agent ->
          (* switchAgent: same agent (stored, or last assistant's
             when unset) is a no-op: no write, no event. *)
          let current =
            match session.Session.agent with
            | Some _ as value -> value
            | None ->
                Session.history session
                |> List.rev
                |> List.find_map (function
                     | Message.Assistant { agent; _ } -> Some agent
                     | _ -> None)
          in
          if current <> Some agent then begin
            session.Session.agent <- Some agent;
            Session.touch session;
            Option.iter (fun persist -> persist session)
              ctx.persist_session
          end;
          Ok no_content
      | None ->
          Error (invalid_request ~field:"agent" "agent is required"))

let session_switch_model ctx request params =
  with_session ctx params (fun _ session ->
      let* payload = parse_body request in
      let* model = model_ref_field payload in
      match model with
      | Some model ->
          if Session.switch_model session model then
            Option.iter (fun persist -> persist session)
              ctx.persist_session;
          Ok no_content
      | None ->
          Error (invalid_request ~field:"model" "model is required"))

(* --- prompt admission --- *)

let find_message_owner ctx message_id =
  Session_store.find_message_owner ctx.store message_id


(* session/prompt.ts prepare: requested skill attachments resolve by
   id; the first mention materializes as {id, name, text:
   Skill.prepare output, mention?}, repeats keep only {id, name,
   mention?}; skills: [] omits the field; an unknown or policy-denied
   id fails the prompt with InvalidRequestError field "skills". *)
let skill_load_error id message =
  error "SkillLoadError" [ ("skill", Json.String id) ] message

let registry_skills ctx directory =
  match ctx.skill_registry with
  | Some registry -> registry ~directory
  | None ->
      !(Server_gap.collection Server_gap.default_state "skill")
      |> List.filter_map (fun item ->
             match Option.bind (Json.find "id" item) Json.as_string with
             | None -> None
             | Some id ->
                 (match
                    Option.bind (Json.find "origin" item) (fun origin ->
                        Option.bind (Json.find "version" origin) Json.as_string)
                  with
                 | Some version ->
                     Instructions.register_origin_version id version
                 | None -> ());
                 Some
                   ({
                      Instructions.id;
                      name =
                        Option.value
                          (Option.bind (Json.find "name" item) Json.as_string)
                          ~default:id;
                      description =
                        Option.bind (Json.find "description" item)
                          Json.as_string;
                      autoinvoke = None;
                      path =
                        Option.value
                          (Option.bind (Json.find "path" item) Json.as_string)
                          ~default:("skill://" ^ id ^ "/SKILL.md");
                      content =
                        Option.value
                          (Option.bind (Json.find "content" item)
                             Json.as_string)
                          ~default:"";
                      files =
                        (match Json.find "files" item with
                         | Some (Json.Array files) ->
                             List.filter_map
                               (fun file ->
                                 Option.map
                                   (fun name -> (name, ""))
                                   (Json.as_string file))
                               files
                         | _ -> []);
                      origin_server =
                        Option.bind (Json.find "origin" item) (fun origin ->
                            Option.bind (Json.find "server" origin)
                              Json.as_string);
                    }
                     : Instructions.skill))

let materialize_prompt_skills ctx directory payload =
  match Json.find "skills" payload with
  | Some (Json.Array []) -> Ok None
  | Some (Json.Array items) ->
      let seen = ref [] in
      let mention item =
        match Json.find "mention" item with
        | Some value -> [ ("mention", value) ]
        | None -> []
      in
      let rec go acc = function
        | [] -> Ok (Some (Json.Array (List.rev acc)))
        | item :: rest -> (
            match Option.bind (Json.find "id" item) Json.as_string with
            | None -> go acc rest
            | Some id -> (
                match List.assoc_opt id !seen with
                | Some (canonical, name) ->
                    go
                      (Json.Object
                         ([
                            ("id", Json.String canonical);
                            ("name", Json.String name);
                          ]
                         @ mention item)
                      :: acc)
                      rest
                | None -> (
                    let resolved =
                      if
                        Server_gap.policy_effect Server_gap.default_state
                          "skill.use" id
                        = Some "deny"
                      then Ok None
                      else
                        match
                          List.find_opt
                            (fun (skill : Instructions.skill) ->
                              skill.id = id)
                            (registry_skills ctx directory)
                        with
                        | Some _ as found -> Ok found
                        | None -> (
                            match ctx.skill_resolve with
                            | Some resolve -> resolve ~directory id
                            | None -> Ok None)
                    in
                    match resolved with
                    | Error message -> Error (skill_load_error id message)
                    | Ok None ->
                        Error
                          (invalid_request ~field:"skills"
                             ("Skill not found: " ^ id))
                    | Ok (Some skill) ->
                        if
                          Server_gap.policy_effect
                            Server_gap.default_state "skill.use" skill.id
                          = Some "deny"
                        then
                          Error
                            (invalid_request ~field:"skills"
                               ("Skill not found: " ^ id))
                        else (
                          seen :=
                            (id, (skill.id, skill.name))
                            :: (skill.id, (skill.id, skill.name))
                            :: !seen;
                          let _directory, text =
                            Instructions.prepare skill
                          in
                          go
                            (Json.Object
                               ([
                                  ("id", Json.String skill.id);
                                  ("name", Json.String skill.name);
                                  ("text", Json.String text);
                                ]
                               @ mention item)
                            :: acc)
                            rest))))
      in
      go [] items
  | _ -> Ok None

let session_prompt ctx request params =
  with_session ctx params (fun session_id session ->
      let* payload = parse_body request in
      let* id = string_field payload "id" in
      let* text = required_string_field payload "text" in
      let* delivery = string_field payload "delivery" in
      let delivery = Option.value delivery ~default:"steer" in
      if delivery <> "steer" && delivery <> "queue" then
        Error
          (invalid_request ~field:"delivery"
             "delivery must be steer or queue")
      else
        let* () = require_open session in
        match Some text with
        | None -> Error (payload_missing [ "text" ])
        | Some text -> (
            let pending =
              match id with
              | Some id -> Session_deep.find_inbox ctx.deep id
              | None -> None
            in
            match pending with
            | Some item
              when item.Session_deep.session_id <> session_id || item.kind <> "user" ->
                let id = Option.get id in
                Error
                  (error "ConflictError"
                     [ ("resource", Json.String id) ]
                     ("Prompt message ID conflicts with an existing durable \
                       record: " ^ id))
            | Some item ->
                (* Idempotent retry: first admission wins. *)
                Ok (data_response (Session_deep.inbox_item_json item))
            | None -> (
            let existing =
              match id with
              | Some id -> find_message_owner ctx id
              | None -> None
            in
            match existing with
            | Some (owner, _) when owner <> session_id ->
                let id = Option.get id in
                Error
                  (error "ConflictError"
                     [ ("resource", Json.String id) ]
                     ("Prompt message ID conflicts with an existing durable \
                       record: " ^ id))
            | Some (_, Message.User m) ->
                (* Idempotent retry: first admission wins. *)
                Ok
                  (data_response
                     (Json.Object
                        [
                          ("id", Json.String m.base.id);
                          ("sessionID", Json.String session_id);
                          ( "time",
                            Json.Object
                              [
                                ( "created",
                                  Json.Number
                                    (Int64.to_string m.base.time_created) );
                              ] );
                          ("type", Json.String "user");
                          ( "payload",
                            Json.Object [ ("text", Json.String m.text) ] );
                          ("delivery", Json.String delivery);
                        ]))
            | _ ->
                let message_id =
                  Option.value id ~default:(Message.create_id ())
                in
                let text, delivery, payload =
                  match ctx.prompt_hook with
                  | None -> (text, delivery, payload)
                  | Some hook ->
                      let prompt_fields =
                        [ ("text", Json.String text) ]
                        @ (match Json.find "files" payload with
                           | Some value -> [ ("files", value) ]
                           | None -> [])
                        @ (match Json.find "agents" payload with
                           | Some value -> [ ("agents", value) ]
                           | None -> [])
                        @ (match Json.find "skills" payload with
                           | Some value -> [ ("skills", value) ]
                           | None -> [])
                      in
                      let event =
                        Json.Object
                          ([
                             ("sessionID", Json.String session_id);
                             ("messageID", Json.String message_id);
                             ("prompt", Json.Object prompt_fields);
                             ("delivery", Json.String delivery);
                           ]
                          @ (match Json.find "metadata" payload with
                             | Some value -> [ ("metadata", value) ]
                             | None -> []))
                      in
                      let edited =
                        hook ~session_id ~message_id ~event
                      in
                      let edited_prompt =
                        Option.value (Json.find "prompt" edited)
                          ~default:(Json.Object prompt_fields)
                      in
                      let text =
                        match Json.find "text" edited_prompt with
                        | Some (Json.String value) -> value
                        | _ -> text
                      in
                      let delivery =
                        match Json.find "delivery" edited with
                        | Some (Json.String ("steer" | "queue" as value)) ->
                            value
                        | _ -> delivery
                      in
                      let payload =
                        Json.Object
                          ([
                             ("text", Json.String text);
                             ("delivery", Json.String delivery);
                           ]
                          @ (match Json.find "files" edited_prompt with
                             | Some value -> [ ("files", value) ]
                             | None -> [])
                          @ (match Json.find "agents" edited_prompt with
                             | Some value -> [ ("agents", value) ]
                             | None -> [])
                          @ (match Json.find "skills" edited_prompt with
                             | Some value -> [ ("skills", value) ]
                             | None -> [])
                          @ (match Json.find "metadata" edited with
                             | Some value -> [ ("metadata", value) ]
                             | None -> [])
                          @ (match Json.find "resume" payload with
                             | Some value -> [ ("resume", value) ]
                             | None -> []))
                      in
                      (text, delivery, payload)
                in
                match materialize_prompt_skills ctx session.Session.location.directory payload with
                | Error _ as error -> error
                | Ok materialized_skills ->
                let files =
                  match Json.find "files" payload with
                  | Some (Json.Array items) ->
                      Some (List.map Session_cmd.message_json_of_json items)
                  | _ -> None
                in
                let agents =
                  match Json.find "agents" payload with
                  | Some (Json.Array items) ->
                      Some (List.map Session_cmd.message_json_of_json items)
                  | _ -> None
                in
                let skills =
                  match materialized_skills with
                  | Some (Json.Array items) ->
                      Some (List.map Session_cmd.message_json_of_json items)
                  | _ -> None
                in
                let metadata =
                  match Json.find "metadata" payload with
                  | Some (Json.Object fields) ->
                      Some
                        (List.map
                           (fun (k, v) ->
                             (k, Session_cmd.message_json_of_json v))
                           fields)
                  | _ -> None
                in
                let message =
                  Message.User
                    {
                      base =
                        {
                          Message.id = message_id;
                          metadata;
                          time_created = Message.now_ms ();
                        };
                      text;
                      files;
                      agents;
                      skills;
                    }
                in
                (* A staged revert commits before admitting new work
                   (session/session.ts prompt). *)
                ignore
                  (Session_deep.commit_revert ctx.deep ctx.store
                     ~session_id);
                let payload_fields =
                  [ ("text", Json.String text) ]
                  @ (match Json.find "files" payload with
                     | Some value -> [ ("files", value) ]
                     | None -> [])
                  @ (match Json.find "agents" payload with
                     | Some value -> [ ("agents", value) ]
                     | None -> [])
                  @ (match materialized_skills with
                     | Some value -> [ ("skills", value) ]
                     | None -> [])
                  @
                  match Json.find "metadata" payload with
                  | Some value -> [ ("metadata", value) ]
                  | None -> []
                in
                let item_json =
                  Json.Object
                    [
                      ("id", Json.String (Message.id message));
                      ("sessionID", Json.String session_id);
                      ( "time",
                        Json.Object
                          [
                            ( "created",
                              Json.Number
                                (Int64.to_string
                                   (Message.time_created message)) );
                          ] );
                      ("type", Json.String "user");
                      ("payload", Json.Object payload_fields);
                      ("delivery", Json.String delivery);
                    ]
                in
                if Json.find "resume" payload = Some (Json.Bool false) then
                  (* Admit-only: stays in the inbox until the session
                     next runs. *)
                  let item =
                    Session_deep.admit ctx.deep ~session_id
                      ~id:(Message.id message) ~kind:"user"
                      ~payload:(Json.Object payload_fields) ~delivery
                      ~admitted_after:(Session.count session)
                  in
                  (match ctx.on_inbox_enqueued with
                   | Some publish ->
                       publish ~session_id
                         ~inbox_id:(Message.id message)
                         ~item:(Session_deep.inbox_item_json item)
                         ~location:true
                   | None -> ());
                  Ok (data_response (Session_deep.inbox_item_json item))
                else begin
                  ignore (Session.add_message session message);
                  (match ctx.on_inbox_enqueued with
                   | Some publish ->
                       publish ~session_id
                         ~inbox_id:(Message.id message) ~item:item_json
                         ~location:true
                   | None -> ());
                  (match ctx.prompt_wake_inbox with
                   | Some wake ->
                       wake ~session_id ~inbox_id:(Message.id message)
                   | None -> (
                       match ctx.prompt_wake with
                       | Some wake -> wake session_id
                       | None -> ()));
                  Ok (data_response item_json)
                end)))

(* --- messages --- *)

let message_cursor_encode message order direction =
  base64url_encode
    (Json.to_string
       (Json.Object
          [
            ("id", Json.String (Message.id message));
            ("order", Json.String order);
            ("direction", Json.String direction);
          ]))

let session_messages ctx request params =
  match param params "sessionID" with
  | None -> Error (invalid_request "sessionID is required")
  | Some session_id -> (
      let cursor_raw = Http_server.query_param request "cursor" in
      let order_raw = Http_server.query_param request "order" in
      if cursor_raw <> None && order_raw <> None then
        Error (invalid_cursor "Cursor cannot be combined with order")
      else
        let decoded =
          match cursor_raw with
          | None -> Ok None
          | Some raw -> (
              match base64url_decode raw with
              | Some text -> (
                  match Json.parse text with
                  | Ok json -> (
                      match
                        ( Json.find "id" json,
                          Json.find "order" json,
                          Json.find "direction" json )
                      with
                      | Some (Json.String id), Some (Json.String order),
                        Some (Json.String direction)
                        when (order = "asc" || order = "desc")
                             && (direction = "previous"
                                || direction = "next") ->
                          Ok (Some (id, order, direction))
                      | _ -> Error (invalid_cursor "Invalid cursor"))
                  | Error _ -> Error (invalid_cursor "Invalid cursor"))
              | None -> Error (invalid_cursor "Invalid cursor"))
        in
        let* decoded = decoded in
        let order_name =
          match decoded with
          | Some (_, order, _) -> order
          | None -> Option.value order_raw ~default:"desc"
        in
        if order_name <> "asc" && order_name <> "desc" then
          Error
            (kind_error "Query"
               "Expected \"asc\" | \"desc\"\n  at [\"order\"]")
        else
          let* limit = query_int request "limit" in
          let limit = Option.value limit ~default:50 in
          if limit < 1 || limit > 200 then
            Error
              (kind_error "Query"
                 (if limit < 1 then
                    "Expected a value greater than 0\n  at [\"limit\"]"
                  else
                    "Expected a value less than or equal to 200\n  at [\"limit\"]"))
          else
            let order =
              if order_name = "asc" then Session_store.Asc
              else Session_store.Desc
            in
            let type_ = Http_server.query_param request "type" in
            let valid_types =
              [ "agent-switched"; "model-switched"; "location-switched";
                "user"; "synthetic"; "system"; "skill"; "shell";
                "assistant"; "compaction"; "idle" ]
            in
            if
              match type_ with
              | Some t -> not (List.mem t valid_types)
              | None -> false
            then
              Error
                (kind_error "Query"
                   "Expected \"agent-switched\" | \"model-switched\" | \
                    \"location-switched\" | \"user\" | \"synthetic\" | \
                    \"system\" | \"skill\" | \"shell\" | \"assistant\" | \
                    \"compaction\" | \"idle\"\n  at [\"type\"]")
            else
            (* Anchor locates by seq in the unfiltered order;
               type filters after the boundary (store.ts). *)
            match Session_store.messages ctx.store session_id ~order () with
            | Error (Session_store.Not_found id) ->
                Error (session_not_found id)
            | Ok all ->
                let window =
                  match decoded with
                  | None -> all
                  | Some (id, _, direction) ->
                      let rec drop = function
                        | [] -> []
                        | message :: rest ->
                            if Message.id message = id then
                              if direction = "next" then rest
                              else
                                (* previous: page ending before anchor,
                                   returned in the same order *)
                                let before =
                                  List.filter
                                    (fun m ->
                                      Message.id m <> id
                                      && not
                                           (List.exists
                                              (fun later ->
                                                Message.id later
                                                = Message.id m)
                                              rest))
                                    all
                                in
                                before
                            else drop rest
                      in
                      drop all
                in
                let window =
                  match type_ with
                  | None -> window
                  | Some wanted ->
                      List.filter
                        (fun m -> Message.type_name m = wanted)
                        window
                in
                let page =
                  match decoded with
                  | Some (_, _, "previous") ->
                      let len = List.length window in
                      if len <= limit then window
                      else
                        List.filteri (fun i _ -> i >= len - limit) window
                  | _ -> Session_store.take limit window
                in
                let cursor_fields =
                  [
                    ( "previous",
                      match page with
                      | first :: _ ->
                          Json.String
                            (message_cursor_encode first order_name
                               "previous")
                      | [] -> Json.Null );
                    ( "next",
                      match List.rev page with
                      | last :: _ ->
                          Json.String
                            (message_cursor_encode last order_name "next")
                      | [] -> Json.Null );
                  ]
                in
                Ok
                  (Http_server.json_response
                     (Json.Object
                        [
                          ( "data",
                            Json.Array
                              (List.map
                                 (fun message ->
                                   Session_cmd.json_of_message_json
                                     (Message_json.to_json
                                        (Live_overlay.Live_tool_metadata.overlay
                                           (Live_overlay.Live_text.overlay
                                              message))))
                                 page) );
                          ("cursor", Json.Object cursor_fields);
                        ])))

let session_message ctx params =
  with_session ctx params (fun session_id session ->
      match param params "messageID" with
      | None -> Error (invalid_request "messageID is required")
      | Some message_id -> (
          match
            Session.history session
            |> List.find_opt (fun message -> Message.id message = message_id)
          with
          | Some message ->
              Ok
                (data_response
                   (Session_cmd.json_of_message_json
                      (Message_json.to_json
                         (Live_overlay.Live_tool_metadata.overlay
                            (Live_overlay.Live_text.overlay message)))))
          | None ->
              Error
                (error "MessageNotFoundError"
                   [
                     ("sessionID", Json.String session_id);
                     ("messageID", Json.String message_id);
                   ]
                   ("Message not found: " ^ message_id))))

(* --- info / model / provider / agent / config --- *)

let server_info ctx =
  let fields =
    [
      ("version", Json.String ctx.version);
      ("pid", Json.Number (string_of_int (Unix.getpid ())));
    ]
    @ (match ctx.hostname with
       | Some hostname -> [ ("hostname", Json.String hostname) ]
       | None -> [])
    @ [
        ("urls", Json.Array (List.map (fun url -> Json.String url) ctx.urls));
        ("paths", Json.Object [ ("tmp", Json.String ctx.tmp) ]);
        ( "capabilities",
          Json.Object [ ("persistentPty", Json.Bool true) ] );
      ]
  in
  Ok (Http_server.json_response (Json.Object fields))

let refresh_catalog_lists ctx =
  match ctx.refresh_catalog_lists with
  | None -> ()
  | Some refresh -> (
      try
        let models, providers, all_providers, default_model = refresh () in
        ctx.models <- models;
        ctx.providers <- providers;
        ctx.all_providers <- all_providers;
        ctx.default_model <- default_model
      with _ -> ())

let model_list ctx request =
  refresh_catalog_lists ctx;
  (* ArrayEnsure: each types value is one type, commas not split.
     Grouped in request order, deduped (core/model.ts). *)
  let types =
    request.Http_server.query
    |> List.filter_map (fun (name, value) ->
           if name = "types" then Some value else None)
  in
  let type_of model =
    match Json.find "type" model with
    | Some (Json.String type_) -> Some type_
    | _ -> None
  in
  let models =
    match types with
    | [] ->
        List.filter
          (fun m -> type_of m = None || type_of m = Some "chat")
          ctx.models
    | _ ->
        let seen = ref [] in
        List.concat_map
          (fun wanted ->
            List.filter
              (fun m ->
                type_of m = Some wanted
                &&
                let key =
                  ( Json.find "providerID" m,
                    Json.find "id" m )
                in
                if List.mem key !seen then false
                else begin
                  seen := key :: !seen;
                  true
                end)
              ctx.models)
          types
  in
  Ok (location_response ctx (Json.Array models))

let model_default ctx =
  refresh_catalog_lists ctx;
  Ok
    (location_response ctx
       (Option.value ctx.default_model ~default:Json.Null))

let find_by_id items id =
  List.find_opt
    (fun item -> Json.find "id" item = Some (Json.String id))
    items

let provider_list ctx =
  refresh_catalog_lists ctx;
  Ok (location_response ctx (Json.Array ctx.providers))

let provider_get ctx params =
  refresh_catalog_lists ctx;
  match param params "providerID" with
  | None -> Error (invalid_request "providerID is required")
  | Some provider_id -> (
      match find_by_id ctx.all_providers provider_id with
      | Some provider -> Ok (location_response ctx provider)
      | None ->
          Error
            (error "ProviderNotFoundError"
               [ ("providerID", Json.String provider_id) ]
               ("Provider not found: " ^ provider_id)))

let agent_list ctx request =
  Ok (location_response_for ctx request (Json.Array ctx.agents))

let agent_get ctx params =
  match param params "agentID" with
  | None -> Error (invalid_request "agentID is required")
  | Some agent_id -> (
      match find_by_id ctx.agents agent_id with
      | Some agent -> Ok (location_response ctx agent)
      | None ->
          Error
            (error "AgentNotFoundError"
               [ ("agentID", Json.String agent_id) ]
               ("Agent not found: " ^ agent_id)))

let config_get ctx =
  Ok (Http_server.json_response (Json.Array ctx.config_entries))

(* A config reload (config.updated) replaces the entries config.get
   serves, as the original reads them fresh per request. *)
let set_config_entries ctx entries = ctx.config_entries <- entries


(* --- deep session handlers: fork/move/compact/revert/inbox/form
   (handlers/session.ts over Session_deep) --- *)

let message_not_found session_id message_id =
  error "MessageNotFoundError"
    [
      ("sessionID", Json.String session_id);
      ("messageID", Json.String message_id);
    ]
    ("Message not found: " ^ message_id)

let session_busy session_id =
  error "SessionBusyError"
    [ ("sessionID", Json.String session_id) ]
    ("Session is busy: " ^ session_id)

let delivery_field payload =
  match Json.find "delivery" payload with
  | None -> Ok "steer"
  | Some (Json.String ("steer" | "queue" as delivery)) -> Ok delivery
  | Some _ ->
      Error
        (invalid_request ~field:"delivery" "delivery must be steer or queue")

let session_fork ctx request params =
  with_session ctx params (fun session_id _ ->
      let* payload = parse_body request in
      let* before = string_field payload "before" in
      match
        Session_deep.fork ctx.deep ctx.store ~session_id ~before
          ~default_location:(default_location ctx)
      with
      | Ok forked -> Ok (data_response (info_json ctx forked))
      | Error `Session_not_found -> Error (session_not_found session_id)
      | Error (`Fork (Session_deep.Fork_message_not_found message_id)) ->
          Error (message_not_found session_id message_id)
      | Error (`Fork Session_deep.Fork_empty) ->
          Error
            (error "InvalidRequestError"
               [ ("kind", Json.String "empty_session") ]
               ("Cannot fork empty session: " ^ session_id)))

let session_move ctx request params =
  with_session ctx params (fun session_id session ->
      let* payload = parse_body request in
      let* directory = string_field payload "directory" in
      let* delivery = delivery_field payload in
      match directory with
      | None ->
          Error (invalid_request ~field:"directory" "directory is required")
      | Some directory -> (
          let current = location_of ctx session in
          let home =
            Option.value (Sys.getenv_opt "HOME") ~default:current.directory
          in
          match
            Session_deep.resolve_destination
              ~session_directory:current.directory ~home directory
          with
          | Error (Session_deep.Destination_not_found directory) ->
              Error
                (invalid_request
                   ("Directory does not exist: " ^ directory))
          | Error (Session_deep.Destination_not_directory directory) ->
              Error (invalid_request ("Not a directory: " ^ directory))
          | Ok destination ->
              (* Idle (or source-unavailable) sessions apply the move
                 directly; active executions take the inbox handoff.
                 Children in the same directory follow. *)
              let rec move_one id (sess : Session.t) =
                let here = location_of ctx sess in
                let source_unavailable =
                  not (Sys.file_exists here.directory)
                in
                if
                  source_unavailable
                  || not (Session_deep.is_active ctx.deep id)
                then begin
                  Session_deep.apply_move ctx.deep ~session_id:id destination;
                  sess.Session.projectID <- destination.project_id;
                  sess.Session.location <-
                    {
                      Session.directory = destination.directory;
                      workspaceID = destination.workspace_id;
                    };
                  sess.Session.subpath <- destination.subpath
                end
                else
                  publish_enqueued ctx
                    (Session_deep.admit ctx.deep ~session_id:id
                       ~id:(Message.create_id ()) ~kind:"move"
                       ~payload:(Session_deep.move_payload destination)
                       ~delivery ~admitted_after:(Session.count sess));
                Session_store.children ctx.store id
                |> List.iter (fun listed ->
                       let child_location = location_of ctx listed in
                       if child_location.directory = here.directory then
                         (* move mutates the session; materialize the
                            live copy (listed may be metadata) *)
                         let child =
                           Option.value
                             (Session_store.get ctx.store (Session.id listed))
                             ~default:listed
                         in
                         move_one (Session.id child) child)
              in
              move_one session_id session;
              Ok no_content))

let session_compact ctx request params =
  with_session ctx params (fun session_id session ->
      let* payload = parse_body request in
      let* id = string_field payload "id" in
      let* delivery = delivery_field payload in
      let* () = require_open session in
      (* A repeat compact returns the pending compaction item
         (same id, or one already pending) with no new admission
         and no second session.inbox.enqueued. *)
      let already_pending =
        (match id with
         | Some id -> (
             match Session_deep.find_inbox ctx.deep id with
             | Some item ->
                 item.Session_deep.kind = "compaction"
                 && item.Session_deep.session_id = session_id
             | None -> false)
         | None -> false)
        || List.exists
             (fun (item : Session_deep.inbox_item) ->
               item.kind = "compaction")
             (Session_deep.inbox_list ctx.deep session_id)
      in
      match
        Session_deep.admit_compaction ctx.deep ctx.store ~session_id ?id
          ~delivery ()
      with
      | Session_deep.Compaction_admitted item ->
          (* Compaction admission publishes session.inbox.enqueued
             before execution wakes, like prompt/synthetic:
             enqueued -> execution.started -> inbox.delivered. *)
          if not already_pending then publish_enqueued ctx ~location:false item;
          (* Session.compact wakes execution after admission; the
             drain consumes the control and runs the summary. *)
          (match ctx.compaction_wake with
           | Some wake -> wake session_id
           | None -> ());
          Ok (data_response (Session_deep.inbox_item_json item))
      | Session_deep.Compaction_conflict input_id ->
          Error
            (error "ConflictError"
               [ ("resource", Json.String input_id) ]
               ("Compaction input ID conflicts with an existing durable \
                 record: " ^ input_id))
      | Session_deep.Compaction_session_not_found ->
          Error (session_not_found session_id))

let session_revert_stage ctx request params =
  with_session ctx params (fun session_id _ ->
      let* payload = parse_body request in
      let* message_id = string_field payload "messageID" in
      match message_id with
      | None ->
          Error (invalid_request ~field:"messageID" "messageID is required")
      | Some message_id -> (
          match
            Session_deep.stage_revert ctx.deep ctx.store ~session_id
              ~message_id
              ~files:
                (match Json.find "files" payload with
                | Some (Json.Bool value) -> value
                | _ -> true)
              ()
          with
          | Ok revert ->
              Ok (data_response (Session_deep.revert_json revert))
          | Error Session_deep.Revert_busy -> Error (session_busy session_id)
          | Error (Session_deep.Revert_message_not_found message_id) ->
              Error (message_not_found session_id message_id)))

let session_revert_clear ctx params =
  with_session ctx params (fun session_id _ ->
      match Session_deep.clear_revert ctx.deep ctx.store ~session_id with
      | Ok () ->
          (* session.ts clear always wakes execution after
             (pending inbox work drains once unreverted). *)
          Option.iter (fun wake -> wake session_id) ctx.prompt_wake;
          Ok no_content
      | Error Session_deep.Revert_busy -> Error (session_busy session_id)
      | Error (Session_deep.Revert_message_not_found message_id) ->
          Error (message_not_found session_id message_id))

let session_revert_commit ctx params =
  with_session ctx params (fun session_id _ ->
      match Session_deep.commit_revert ctx.deep ctx.store ~session_id with
      | Ok () -> Ok no_content
      | Error Session_deep.Revert_busy -> Error (session_busy session_id)
      | Error (Session_deep.Revert_message_not_found message_id) ->
          Error (message_not_found session_id message_id))

let session_inbox_list ctx params =
  with_session ctx params (fun session_id _ ->
      Ok
        (data_response
           (Json.Array
              (List.map Session_deep.inbox_item_json
                 (Session_deep.inbox_list ctx.deep session_id)))))

let session_inbox_cancel ctx params =
  with_session ctx params (fun session_id _ ->
      let inbox_id = Option.value (param params "inboxID") ~default:"" in
      Session_deep.cancel_inbox ctx.deep ~session_id ~inbox_id;
      Ok no_content)

let session_inbox_update ctx request params =
  with_session ctx params (fun session_id _ ->
      let* payload = parse_body request in
      let* delivery = delivery_field payload in
      if Json.find "delivery" payload = None then
        Error (invalid_request ~field:"delivery" "delivery is required")
      else
        let inbox_id = Option.value (param params "inboxID") ~default:"" in
        match
          Session_deep.change_delivery ctx.deep ~session_id ~inbox_id
            ~delivery
        with
        | Ok () -> Ok no_content
        | Error () ->
            Error
              (error "ConflictError"
                 [ ("resource", Json.String inbox_id) ]
                 (Printf.sprintf "Pending input cannot change to %s: %s"
                    delivery inbox_id)))

(* --- form (handlers/session.ts session.form.* + handlers/form.ts;
   the original does not require the session to exist) --- *)

let form_not_found form_id =
  error "FormNotFoundError"
    [ ("id", Json.String form_id) ]
    ("Form not found: " ^ form_id)

let form_already_settled form_id =
  error "FormAlreadySettledError"
    [ ("id", Json.String form_id) ]
    ("Form already settled: " ^ form_id)

let session_form_list ctx params =
  with_session ctx params (fun session_id _ ->
      Ok
        (data_response
           (Json.Array
              (List.map Session_deep.form_info_json
                 (Session_deep.form_list ctx.deep ~session_id ())))))

let form_list ctx =
  Ok
    (location_response ctx
       (Json.Array
          (List.map Session_deep.form_info_json
             (Session_deep.form_list ctx.deep ()))))

let session_form_create ctx request params =
  let session_id = Option.value (param params "sessionID") ~default:"" in
  let* payload = parse_body request in
  let* id = string_field payload "id" in
  let* title = string_field payload "title" in
  let fields =
    match Json.find "fields" payload with
    | Some (Json.Array fields) -> fields
    | _ -> []
  in
  match title with
  | None -> Error (invalid_request ~field:"title" "title is required")
  | Some title -> (
      match
        Session_deep.form_create ctx.deep ~id ~session_id ~title
          ~metadata:(Json.find "metadata" payload) ~fields
      with
      | Ok entry -> Ok (data_response (Session_deep.form_info_json entry))
      | Error (Session_deep.Form_already_exists form_id) ->
          Error
            (error "ConflictError"
               [ ("resource", Json.String form_id) ]
               ("Form already exists: " ^ form_id))
      | Error (Session_deep.Form_invalid message) ->
          Error (invalid_request ~field:"fields" message))

let owned_form ctx params =
  let session_id = Option.value (param params "sessionID") ~default:"" in
  let form_id = Option.value (param params "formID") ~default:"" in
  match Session_store.get ctx.store session_id with
  | None -> Error (session_not_found session_id)
  | Some _ -> (
      match Session_deep.form_get ctx.deep form_id with
      | Some entry when entry.Session_deep.session_id = session_id ->
          Ok (form_id, entry)
      | _ -> Error (form_not_found form_id))

let session_form_get ctx params =
  let* _, entry = owned_form ctx params in
  Ok (data_response (Session_deep.form_detail_json entry))

let session_form_reply ctx request params =
  let* form_id, _ = owned_form ctx params in
  let* payload = parse_body request in
  let answer =
    match Json.find "answer" payload with
    | Some (Json.Object answer) -> answer
    | _ -> []
  in
  match Session_deep.form_reply ctx.deep ~id:form_id ~answer with
  | Ok () -> Ok no_content
  | Error Session_deep.Form_not_found -> Error (form_not_found form_id)
  | Error Session_deep.Form_already_settled ->
      Error (form_already_settled form_id)
  | Error (Session_deep.Form_invalid_answer message) ->
      Error
        (error "FormInvalidAnswerError"
           [ ("id", Json.String form_id) ]
           message)

let session_form_cancel ctx request params =
  let* form_id, _ = owned_form ctx params in
  let message = Http_server.query_param request "message" in
  match Session_deep.form_cancel ctx.deep ~id:form_id ~message with
  | Ok () -> Ok no_content
  | Error Session_deep.Form_not_found -> Error (form_not_found form_id)
  | Error Session_deep.Form_already_settled ->
      Error (form_already_settled form_id)
  | Error (Session_deep.Form_invalid_answer message) ->
      Error (invalid_request message)

(* --- session permission / command / skill / synthetic / shell /
   wait / background / environment / view / context / usage / asset /
   log / stats / instructions / generate / import / export / diff ---
   handlers/{session,permission}.ts. *)

(* Pending asks live in Permission's blocking registry: asks
   raised by real tools on serve worker threads and asks created
   through this route share one pending set. *)

let permission_request_json (request : Permission.request) =
  Json.Object
    ([
       ("id", Json.String request.id);
       ("sessionID", Json.String request.session_id);
       ("action", Json.String request.action);
       ( "resources",
         Json.Array (List.map (fun r -> Json.String r) request.resources) );
     ]
    @ (match request.save with
      | Some save ->
          [ ("save", Json.Array (List.map (fun s -> Json.String s) save)) ]
      | None -> [])
    @
    (let metadata_fields =
       Permission.metadata_json_of_request request
       @ (if request.required then [ ("required", Json.Bool true) ] else [])
     in
     match metadata_fields with
     | [] -> []
     | fields -> [ ("metadata", Json.Object fields) ])
    @ (match request.source with
      | Some source ->
          [
            ( "source",
              Json.Object
                [
                  ("type", Json.String "tool");
                  ("messageID", Json.String source.message_id);
                  ("id", Json.String source.id);
                ] );
          ]
      | None -> [])
    @ (match request.message with
      | Some message -> [ ("message", Json.String message) ]
      | None -> []))

let permission_not_found request_id =
  error "PermissionNotFoundError"
    [ ("requestID", Json.String request_id) ]
    ("Permission request not found: " ^ request_id)

let session_permission_create ctx request params =
  with_session ctx params (fun session_id session ->
      let* payload = parse_body request in
      let* action = string_field payload "action" in
      let resources =
        match Json.find "resources" payload with
        | Some (Json.Array items) -> List.filter_map Json.as_string items
        | _ -> []
      in
      match action with
      | None -> Error (invalid_request ~field:"action" "action is required")
      | Some action ->
          let id =
            match Json.find "id" payload with
            | Some (Json.String id) -> Some id
            | _ -> None
          in
          (match id with
          | Some id when Permission.find_pending id <> None ->
              Error
                (error "ConflictError"
                   [ ("resource", Json.String id) ]
                   ("Permission request already pending: " ^ id))
          | _ ->
              let save =
                match Json.find "save" payload with
                | Some (Json.Array items) ->
                    Some (List.filter_map Json.as_string items)
                | _ -> None
              in
              let source =
                match Json.find "source" payload with
                | Some source -> (
                    match
                      ( Json.find "messageID" source,
                        Json.find "id" source )
                    with
                    | Some (Json.String message_id), Some (Json.String id) ->
                        Some { Permission.message_id; id }
                    | _ -> None)
                | None -> None
              in
              let metadata =
                match Json.find "metadata" payload with
                | Some (Json.Object fields) ->
                    List.filter_map
                      (fun (key, value) ->
                        match value with
                        | Json.String text -> Some (key, text)
                        | _ -> None)
                      fields
                | _ -> []
              in
              (* metadata is Record<string, unknown>: metadata.files
                 (FileDiff.Info array) is kept on the request so the
                 asked event / list / get answers carry it back. *)
              let files =
                match Json.find "metadata" payload with
                | Some metadata -> (
                    match Json.find "files" metadata with
                    | Some files ->
                        Some (Session_cmd.message_json_of_json files)
                    | None -> None)
                | None -> None
              in
              (* Original: the Permission service is per-location and
                 saved approvals load by location.project.id, so a
                 rule saved in another project never settles this
                 location's asks. Rows without a projectID (legacy
                 cache entries) fail closed. *)
              let scope =
                if ctx.project_id <> "" then ctx.project_id
                else Project_id.resolve ctx.directory
              in
              (* metadata is Record<string, unknown>: keep native
                 values on the wire (files rides separately). *)
              let metadata_json =
                match Json.find "metadata" payload with
                | Some (Json.Object fields) ->
                    Some
                      (List.filter_map
                         (fun (key, value) ->
                           if key = "files" then None
                           else
                             Some
                               (key, Session_cmd.message_json_of_json value))
                         fields)
                | _ -> None
              in
              let request =
                Permission.make_request ?id ?save ?source ~metadata
                  ?metadata_json ?files ~scope ~session_id ~action ~resources
                  ()
              in
              (* handlers/permission.ts calls the same evaluateInput
                 as tools: agent+session rules, saved approvals and
                 managed policy, in that order. *)
              let saved =
                let from_collection =
                  !(Server_gap.collection Server_gap.default_state
                      "permission_saved")
                  |> List.filter_map (fun item ->
                         match
                           ( Json.find "projectID" item,
                             Json.find "action" item,
                             Json.find "resource" item )
                         with
                         | Some (Json.String project), Some (Json.String a),
                           Some (Json.String r)
                           when project = scope ->
                             Some (a, r)
                         | _ -> None)
                in
                (* Saved approvals live in the permission table
                   (always replies); evaluate against them too. *)
                let from_db =
                  match Server_gap.default_state.Server_gap.db with
                  | None -> []
                  | Some db -> (
                      match
                        Sqlite_store.query db [ "action"; "resource" ]
                          (Printf.sprintf
                             "FROM permission WHERE project_id = %s ORDER BY \
                              time_created ASC"
                             (Sqlite_store.sql_text scope))
                      with
                      | Ok rows ->
                          List.filter_map
                            (function
                              | [ Some a; Some r ] -> Some (a, r)
                              | _ -> None)
                            rows
                      | Error _ -> [])
                in
                from_db
                @ List.filter (fun pair -> not (List.mem pair from_db))
                    from_collection
              in
              let agent_id =
                Option.value session.Session.agent ~default:"build"
              in
              let rules =
                match
                  List.find_opt
                    (fun agent ->
                      Json.find "id" agent = Some (Json.String agent_id))
                    ctx.agents
                with
                | Some agent -> (
                    match Json.find "permissions" agent with
                    | Some (Json.Array items) ->
                        List.filter_map
                          (fun item ->
                            match
                              ( Json.find "action" item,
                                Json.find "resource" item,
                                Json.find "effect" item )
                            with
                            | ( Some (Json.String action),
                                Some (Json.String resource),
                                Some (Json.String effect) ) ->
                                Option.map
                                  (fun effect ->
                                    { Permission.action; resource; effect })
                                  (Permission.effect_of_string effect)
                            | _ -> None)
                          items
                    | _ -> [])
                | None -> []
              in
              let managed =
                Managed_policy.statements_of_json
                  Server_gap.default_state.Server_gap.policies
              in
              let effect, pending =
                match
                  Permission.decide ~managed
                    ~policy:
                      (Permission.policy_for rules session.Session.permissions)
                    ~saved request
                with
                | Permission.Allowed -> ("allow", request)
                | Permission.Denied _ -> ("deny", request)
                | Permission.Asking pending ->
                    ignore (Permission.register_pending pending);
                    ("ask", pending)
              in
              Ok
                (data_response
                   (Json.Object
                      [
                        ("id", Json.String pending.id);
                        ("effect", Json.String effect);
                      ]))))

let session_permission_list ctx params =
  with_session ctx params (fun session_id _session ->
      let requests =
        List.filter_map
          (fun request ->
            if request.Permission.session_id = session_id then
              Some (permission_request_json request)
            else None)
          (Permission.pending_requests ())
      in
      Ok (data_response (Json.Array requests)))

let owned_permission ctx params =
  let request_id = Option.value (param params "requestID") ~default:"" in
  match param params "sessionID" with
  | None -> Error (invalid_request "sessionID is required")
  | Some session_id -> (
      match Session_store.get ctx.store session_id with
      | None -> Error (session_not_found session_id)
      | Some _ -> (
          match Permission.find_pending request_id with
          | Some request when request.Permission.session_id = session_id ->
              Ok request
          | _ -> Error (permission_not_found request_id)))

let session_permission_get ctx params =
  let* request = owned_permission ctx params in
  Ok (data_response (permission_request_json request))

let session_permission_reply ctx request params =
  let* pending = owned_permission ctx params in
  let* payload = parse_body request in
  let* decision = string_field payload "decision" in
  match decision with
  | Some ("once" | "always" | "reject" as decision) ->
      let reply =
        match decision with
        | "once" -> Permission.Once
        | "always" -> Permission.Always
        | _ -> Permission.Reject
      in
      let message =
        match Json.find "message" payload with
        | Some (Json.String message) -> Some message
        | _ -> None
      in
      (* An always reply saves its patterns per project
         (permission/saved.ts), including asks created through
         this route with no tool waiter to persist them. *)
      (if reply = Permission.Always && not pending.required then
         match pending.save with
         | Some resources -> (
             match Server_gap.default_state.Server_gap.db with
             | None -> ()
             | Some db ->
                 let scope =
                   match pending.scope with
                   | Some scope when scope <> "" -> scope
                   | _ ->
                       if ctx.project_id <> "" then ctx.project_id
                       else Project_id.resolve ctx.directory
                 in
                 let now = int_of_float (Unix.gettimeofday () *. 1000.) in
                 List.iter
                   (fun resource ->
                     ignore
                       (Sqlite_store.exec db
                          (Printf.sprintf
                             "INSERT INTO permission (id, project_id, \
                              action, resource, time_created, time_updated) \
                              SELECT %s, %s, %s, %s, %d, %d WHERE NOT EXISTS \
                              (SELECT 1 FROM permission WHERE project_id = \
                              %s AND action = %s AND resource = %s);"
                             (Sqlite_store.sql_text
                                ("psv_" ^ Message.Identifier.ascending ()))
                             (Sqlite_store.sql_text scope)
                             (Sqlite_store.sql_text pending.action)
                             (Sqlite_store.sql_text resource) now now
                             (Sqlite_store.sql_text scope)
                             (Sqlite_store.sql_text pending.action)
                             (Sqlite_store.sql_text resource))))
                   resources)
         | None -> ());
      ignore
        (Permission.resolve_pending ~request_id:pending.id ~reply ?message
           ());
      Ok no_content
  | _ ->
      Error
        (invalid_request ~field:"decision"
           "decision must be once, always or reject")

let command_hook :
    (session_id:string ->
     name:string ->
     text:string ->
     payload:Json.t ->
     (unit, string * string) result)
    option
    ref =
  ref None

let session_command ctx request params =
  with_session ctx params (fun session_id _session ->
      let* payload = parse_body request in
      let* name = string_field payload "name" in
      let* text = string_field payload "text" in
      let* delivery = string_field payload "delivery" in
      let command_not_found name =
        Error
          (error "CommandNotFoundError"
             [ ("command", Json.String name) ]
             ("Command not found: " ^ name))
      in
      let command_execution_error name message =
        Error
          (error "CommandExecutionError"
             [ ("command", Json.String name) ]
             message)
      in
      (* The goal plugin registers /goal on the same command
         registry (plugin/goal.ts ctx.command.transform), after
         the init/review builtins and before the config/plugin
         commands that may replace it by name. The cli hook's
         registry carries those later registrations, so /goal
         executes here only when the hook has no such command:
         set/pause/resume/clear/status run against the loaded
         goal instance, and its failures surface verbatim as
         CommandExecutionError. *)
      let wake () =
        match ctx.prompt_wake with Some wake -> wake session_id | None -> ()
      in
      let execute_goal name text =
        match
          Goal_wire.execute_server_command ~session_id ~name ~text ~payload
        with
        | Some (Ok drives) ->
            if drives then wake ();
            Ok no_content
        | Some (Error message) -> command_execution_error name message
        | None -> command_not_found name
      in
      match delivery with
      | Some delivery when delivery <> "steer" && delivery <> "queue" ->
          Error
            (invalid_request ~field:"delivery"
               "delivery must be steer or queue")
      | _ -> (
          match (name, text) with
          | Some name, Some text -> (
              match !command_hook with
              | Some hook -> (
                  match hook ~session_id ~name ~text ~payload with
                  | Ok () ->
                      wake ();
                      Ok no_content
                  | Error ("not_found", _) -> execute_goal name text
                  | Error (_, message) ->
                      command_execution_error name message)
              | None -> execute_goal name text)
          | None, _ -> Error (payload_missing [ "name" ])
          | _, None -> Error (payload_missing [ "text" ])))

let session_skill ctx request params =
  with_session ctx params (fun session_id session ->
      let* () = require_open session in
      let* payload = parse_body request in
        let* id = string_field payload "id" in
        match id with
        | None -> Error (invalid_request ~field:"id" "id is required")
        | Some skill_id ->
            (* Session.skill uses get, not resolve: MCP URI
               addresses are SkillNotFound here; registry is the
               session location's, fresh per request. *)
            match
              if
                Server_gap.policy_effect Server_gap.default_state "skill.use"
                  skill_id
                = Some "deny"
              then None
              else
                List.find_opt
                  (fun (skill : Instructions.skill) -> skill.id = skill_id)
                  (registry_skills ctx session.Session.location.directory)
            with
            | None ->
                Error
                  (error "SkillNotFoundError"
                     [ ("skill", Json.String skill_id) ]
                     ("Skill not found: " ^ skill_id))
            | Some skill ->
                let name = skill.name in
                let text = Instructions.instructions_text skill in
                ignore
                  (Session.add_message session
                     (Message.skill ~skill:skill_id ~name text));
                (match ctx.on_skill_activated with
                 | Some publish ->
                     publish ~session_id ~id:skill_id ~name ~text
                 | None ->
                     Server_gap.record_event Server_gap.default_state
                       "session.skill.activated"
                       (Json.Object
                          [
                            ("sessionID", Json.String session_id);
                            ("id", Json.String skill_id);
                            ("name", Json.String name);
                            ("text", Json.String text);
                          ]));
                Option.iter (fun persist -> persist session)
                  ctx.persist_session;
                if Json.find "resume" payload <> Some (Json.Bool false) then
                  Option.iter (fun wake -> wake session_id) ctx.prompt_wake;
                Ok no_content)

let session_synthetic ctx request params =
  with_session ctx params (fun session_id session ->
      let* payload = parse_body request in
      let* text = string_field payload "text" in
      let* description = string_field payload "description" in
      let* delivery = string_field payload "delivery" in
      match text with
      | None -> Error (invalid_request ~field:"text" "text is required")
      | Some text ->
          let id =
            match Json.find "id" payload with
            | Some (Json.String id) -> id
            | _ -> Message.create_id ()
          in
          (match Session_deep.find_inbox ctx.deep id with
          | Some item
            when not
                   (item.Session_deep.kind = "synthetic"
                   && item.Session_deep.session_id = session_id) ->
              Error
                (error "ConflictError"
                   [ ("resource", Json.String id) ]
                   ("Synthetic input ID conflicts with an existing durable \
                     record: " ^ id))
          | Some item ->
              Ok (data_response (Session_deep.inbox_item_json item))
          | None ->
              let delivery = Option.value delivery ~default:"steer" in
              let synthetic_payload =
                Json.Object
                  ([ ("text", Json.String text) ]
                  @ (match description with
                    | Some description ->
                        [ ("description", Json.String description) ]
                    | None -> [])
                  @ match Json.find "metadata" payload with
                    | Some metadata -> [ ("metadata", metadata) ]
                    | None -> [])
              in
              let item =
                Session_deep.admit ctx.deep ~session_id ~id
                  ~kind:"synthetic" ~payload:synthetic_payload ~delivery
                  ~admitted_after:(List.length (Session.history session))
              in
              (match ctx.on_inbox_enqueued with
               | Some publish ->
                   publish ~session_id ~inbox_id:id
                     ~item:(Session_deep.inbox_item_json item)
                     ~location:false
               | None -> ());
              if Json.find "resume" payload <> Some (Json.Bool false) then
                (match ctx.prompt_wake_inbox with
                 | Some wake -> wake ~session_id ~inbox_id:id
                 | None -> (
                     match ctx.prompt_wake with
                     | Some wake -> wake session_id
                     | None -> ()));
              Ok (data_response (Session_deep.inbox_item_json item))))

(* ShellResult.userNotification (core/shell/result.ts): the
   synthetic text/metadata recorded when a user shell command ends,
   and the failed-to-start synthetic. *)
let shell_user_notification (info : Shell_registry.info) _output_text =
  let text, truncated =
    Tool_bash.truncate_file ~full_output_path:info.Shell_registry.file
      info.Shell_registry.file
  in
  let notification =
    Shell_result.user_notification
      {
        Shell_result.info =
          {
            id = info.Shell_registry.id;
            status = info.Shell_registry.status;
            command = info.Shell_registry.command;
            cwd = info.Shell_registry.cwd;
            shell = info.Shell_registry.shell;
            file = info.Shell_registry.file;
            exit = info.Shell_registry.exit;
            signal = info.Shell_registry.signal;
          };
        capture =
          Some
            {
              output = text;
              truncated;
              killed = info.Shell_registry.killed;
            };
      }
  in
  (notification.text, Json.Object notification.metadata)
let session_shell ctx request params =
  with_session ctx params (fun session_id session ->
        let* payload = parse_body request in
        let* command = required_string_field payload "command" in
        let* () = require_open session in
        match Some command with
        | None -> Error (payload_missing [ "command" ])
        | Some command ->
            (* Session.shell (core/session/session.ts): start on the
               shell registry (timeout 0, background metadata),
               publish session.shell.started, wait for the terminal
               state, publish session.shell.ended with the 1MiB
               output preview, then admit the synthetic user
               notification (resume false). A start failure admits
               the error synthetic and answers ServiceUnavailable. *)
            let directory = (location_of ctx session).directory in
            let registry =
              Server_gap.shell_registry Server_gap.default_state
            in
            let admit_synthetic text description metadata =
              let id = Message.create_id () in
              let item =
                Session_deep.admit ctx.deep ~session_id ~id
                  ~kind:"synthetic"
                  ~payload:
                    (Json.Object
                       ([
                          ("text", Json.String text);
                          ("metadata", metadata);
                        ]
                       @
                       match description with
                       | Some description ->
                           [ ("description", Json.String description) ]
                       | None -> []))
                  ~delivery:"steer"
                  ~admitted_after:
                    (List.length (Session.history session))
              in
              (* synthetic admission publishes session.inbox.enqueued
                 (session.ts synthetic -> inbox admit), after
                 session.shell.ended on the success path. Queued on
                 the same event queue as shell.started/ended so the
                 bus order stays started -> ended -> enqueued; the
                 event item is {type, delivery, payload}. *)
              Server_gap.record_event Server_gap.default_state
                "session.inbox.enqueued"
                (Json.Object
                   [
                     ("inboxID", Json.String id);
                     ("sessionID", Json.String session_id);
                     ( "item",
                       Json.Object
                         [
                           ("type", Json.String item.Session_deep.kind);
                           ( "delivery",
                             Json.String item.Session_deep.delivery );
                           ("payload", item.Session_deep.payload);
                         ] );
                   ])
            in
            (* payload id (SessionMessage.ID, optional): the shell
               message carries it and the started event id is the
               same id with msg_ swapped to evt_
               (message-updater.ts shell.started fold:
               id = SessionMessage.ID.fromEvent(event.id)). *)
            let message_id =
              match Json.find "id" payload with
              | Some (Json.String id) -> id
              | _ -> Message.create_id ()
            in
            let started_event_id =
              if
                String.length message_id >= 4
                && String.sub message_id 0 4 = "msg_"
              then
                "evt_"
                ^ String.sub message_id 4 (String.length message_id - 4)
              else message_id
            in
            let persist () =
              Option.iter (fun persist -> persist session)
                ctx.persist_session
            in
            (* Admission under the mutation lock; the wait below
               runs unlocked so other HTTP requests observe the
               running shell (original async handler). *)
            let admission =
              with_mutation_lock (fun () ->
                  match
                    Shell_registry.create registry
                 {
                   Shell_registry.command;
                   cwd = Some directory;
                   timeout_ms = None;
                   metadata =
                     Json.Object
                       [
                         ("sessionID", Json.String session_id);
                         ("background", Json.Bool true);
                       ];
                 }
             with
             | Error message ->
                 admit_synthetic
                   ("User shell command failed to start:\n" ^ command
                    ^ "\n\n" ^ message)
                   (Some command)
                   (Json.Object
                      [
                        ("source", Json.String "shell");
                        ("state", Json.String "error");
                      ]);
                 Error
                   (error "ServiceUnavailableError"
                      [ ("service", Json.String "shell") ]
                      message)
                  | Ok info ->
                 (* message-updater.ts: session.shell.started appends
                    the Shell message (running, metadata
                    background:true from the shell metadata) so the
                    message list shows it immediately, in transcript
                    order; session.shell.ended settles it in place. *)
                 let created = Message.now_ms () in
                 ignore
                   (Session.add_message session
                      (Message.shell ~id:message_id
                         ~metadata:[ ("background", Message.Bool true) ]
                         ~time_created:created
                         ~shellID:info.Shell_registry.id ~command
                         ~status:info.Shell_registry.status ()));
                 (* Queue started before persisting: the serve loop
                    drains the queue concurrently, and a slow persist
                    would let shell.exited overtake started and the
                    mutable info status settle before serialization. *)
                 Server_gap.record_event_id Server_gap.default_state
                   ~id:started_event_id "session.shell.started"
                   (Json.Object
                      [
                        ("sessionID", Json.String session_id);
                        ("shell", Shell_registry.info_json info);
                      ]);
                 persist ();
                 Ok (info, created))
            in
            match admission with
            | Error _ as error -> error
            | Ok (info, created) ->
                 let rec wait () =
                   match Shell_registry.get registry info.Shell_registry.id with
                   | Some current
                     when current.Shell_registry.status = "running" ->
                       Unix.sleepf 0.01;
                       wait ()
                   | Some current -> current
                   | None -> info
                 in
                 let terminal = wait () in
                 let preview =
                   match
                     Shell_registry.output registry
                       info.Shell_registry.id ~cursor:(Some 0)
                       ~limit:(Some (1024 * 1024))
                   with
                   | Some output -> output
                   | None ->
                       Json.Object
                         [
                           ( "output",
                             Json.String
                               "Shell command output is no longer \
                                available." );
                           ("cursor", Json.Number "45");
                           ("size", Json.Number "45");
                           ("truncated", Json.Bool false);
                         ]
                 in
                 with_mutation_lock (fun () ->
                 Server_gap.record_event Server_gap.default_state
                   "session.shell.ended"
                   (Json.Object
                      [
                        ("sessionID", Json.String session_id);
                        ("shell", Shell_registry.info_json terminal);
                        ("output", preview);
                      ]);
                 (* message-updater.ts shell.ended fold: status,
                    exit, output preview and time.completed settle
                    on the same message id. *)
                 let preview_output =
                   let text_field name =
                     match Json.find name preview with
                     | Some (Json.String text) -> text
                     | _ -> ""
                   in
                   let int_field name =
                     match Json.find name preview with
                     | Some (Json.Number text) ->
                         Option.value (int_of_string_opt text) ~default:0
                     | _ -> 0
                   in
                   {
                     Message.output = text_field "output";
                     cursor = int_field "cursor";
                     size = int_field "size";
                     truncated =
                       Json.find "truncated" preview
                       = Some (Json.Bool true);
                   }
                 in
                 ignore
                   (Session.replace_message session
                      (Message.shell ~id:message_id
                         ~metadata:[ ("background", Message.Bool true) ]
                         ~time_created:created
                         ~shellID:terminal.Shell_registry.id ~command
                         ~status:terminal.Shell_registry.status
                         ?exit:
                           (Option.map float_of_int
                              terminal.Shell_registry.exit)
                         ~output:preview_output
                         ~time_completed:
                           (match terminal.Shell_registry.completed with
                            | Some completed -> Int64.of_int completed
                            | None -> Message.now_ms ())
                         ()));
                 persist ();
                 let output_text =
                   match Json.find "output" preview with
                   | Some (Json.String text) -> text
                   | _ -> ""
                 in
                 let text, metadata =
                   shell_user_notification terminal output_text
                 in
                 admit_synthetic text None metadata;
                 Ok no_content))

(* Session.wait delegates to SessionExecution.awaitIdle. *)
let session_wait ctx params =
  with_session ctx params (fun session_id _session ->
      Session_execution.await_idle session_id;
      Ok no_content)

let session_background ctx params =
  with_session ctx params (fun session_id session ->
      let backgrounded = Background_jobs.background_all session_id in
      if backgrounded <> [] then
        publish_enqueued ctx
          (Session_deep.admit ctx.deep ~session_id
             ~id:(Message.create_id ()) ~kind:"synthetic"
             ~payload:
               (Json.Object
                  [
                    ( "text",
                      Json.String
                        (Background_jobs.background_synthetic_text
                           backgrounded) );
                  ])
             ~delivery:"steer"
             ~admitted_after:(List.length (Session.history session)));
      Ok no_content)

(* SessionEnvironment global service; cleared on session remove. *)

let session_environment ctx request params =
  with_session ctx params (fun session_id _session ->
      let* payload = parse_body request in
      match Json.find "variables" payload with
      | Some (Json.Object fields) ->
          let variables =
            List.filter_map
              (fun (key, value) ->
                match value with
                | Json.String value -> Some (key, value)
                | _ -> None)
              fields
          in
          Session_environment.set Session_environment.global session_id variables;
          Ok no_content
      | _ ->
          Error
            (invalid_request ~field:"variables" "variables is required"))

let session_view ctx request params =
  with_session ctx params (fun _session_id session ->
      let* payload = parse_body request in
      match Json.find "idle" payload with
      | Some idle -> (
          match Json.as_int idle with
          | Some millis ->
              Session_view.apply_view session
                ~idle:(Int64.of_int millis);
              Ok no_content
          | None ->
              Error (invalid_request ~field:"idle" "idle must be a number"))
      | None -> Error (invalid_request ~field:"idle" "idle is required"))

let context_messages session =
  (* Active context: messages after the latest completed compaction
     checkpoint, mirroring Compaction.window_history. *)
  Compaction.window_history (Session.history session)

let session_context ctx params =
  with_session ctx params (fun _session_id session ->
      Ok
        (data_response
           (Json.Array
              (List.map (fun m -> Session_cmd.json_of_message_json (Message_json.to_json m)) (context_messages session)))))

let message_chars message =
  String.length (Json.to_string (Session_cmd.json_of_message_json (Message_json.to_json message)))

let session_context_usage ctx request params =
  with_session ctx params (fun session_id session ->
      let top_items =
        Option.value
          (Option.bind (Http_server.query_param request "topItems")
             int_of_string_opt)
          ~default:12
      in
      ignore top_items;
      let history = Session.history session in
      let messages = context_messages session in
      let estimated =
        List.fold_left (fun acc m -> acc + (message_chars m / 4)) 0 messages
      in
      let compactions =
        List.fold_left
          (fun acc message ->
            match message with
            | Message.Compaction _ -> acc + 1
            | _ -> acc)
          0 history
      in
      Ok
        (data_response
           (Json.Object
              [
                ("sessionID", Json.String session_id);
                ( "throughSeq",
                  Json.Number (string_of_int (List.length history)) );
                ("compacted", Json.Bool (compactions > 0));
                ("compactionCount", Json.Number (string_of_int compactions));
                ("estimatedTotal", Json.Number (string_of_int estimated));
                ("window", Json.Number "0");
                ("cache", Json.Object []);
                ("media", Json.Object []);
                ("prompt", Json.Object []);
                ("buckets", Json.Array []);
                ("steps", Json.Array []);
              ])))

let session_context_raw ctx params =
  with_session ctx params (fun session_id session ->
      let messages = context_messages session in
      let parts =
        List.mapi
          (fun index message ->
            let chars = message_chars message in
            Json.Object
              [
                ("index", Json.Number (string_of_int index));
                ("slot", Json.String "messages");
                ("wire", Json.String (Message.type_name message));
                ( "role",
                  Json.String
                    (match message with
                    | Message.User _ -> "user"
                    | Message.Assistant _ -> "assistant"
                    | _ -> "system") );
                ("category", Json.String (Message.type_name message));
                ("title", Json.String (Message.type_name message));
                ("chars", Json.Number (string_of_int chars));
                ("tokens", Json.Number (string_of_int (chars / 4)));
                ("offsetTokens", Json.Number "0");
              ])
          messages
      in
      Ok
        (data_response
           (Json.Object
              [
                ("sessionID", Json.String session_id);
                ( "throughSeq",
                  Json.Number
                    (string_of_int (List.length (Session.history session))) );
                ("source", Json.String "history");
                ("measuredPrompt", Json.Number "0");
                ("parts", Json.Array parts);
              ])))

let session_asset_info (row : Sqlite_store.asset_row) =
  let opt name value fields =
    match value with
    | Some value -> fields @ [ (name, Json.String value) ]
    | None -> fields
  in
  let opt_int name value fields =
    match value with
    | Some value -> fields @ [ (name, Json.Number (string_of_int value)) ]
    | None -> fields
  in
  let fields =
    [
      ("id", Json.String row.asset_id);
      ("sessionID", Json.String row.asset_session_id);
      ("messageID", Json.String row.asset_message_id);
    ]
    |> opt "callID" row.asset_call_id
    |> fun fields ->
    fields
    @ [
        ("source", Json.String row.asset_source);
        ("type", Json.String row.asset_type);
        ("mime", Json.String row.asset_mime);
      ]
    |> opt "name" row.asset_name
    |> fun fields -> fields @ [ ("key", Json.String row.asset_key) ]
    |> opt "blobID" row.asset_blob_id
    |> opt "path" row.asset_path
    |> opt "environmentID" row.asset_environment_id
    |> opt_int "bytes" row.asset_bytes
    |> fun fields ->
    (match (row.asset_width, row.asset_height) with
     | Some width, Some height ->
         fields
         @ [
             ( "size",
               Json.Object
                 [
                   ("width", Json.Number (string_of_int width));
                   ("height", Json.Number (string_of_int height));
                 ] );
           ]
     | _ -> fields)
    |> opt_int "durationMs" row.asset_duration_ms
    |> opt "text" row.asset_text
    |> fun fields ->
    fields
    @ [
        ( "time",
          Json.Object
            [
              ( "created",
                Json.Number (Int64.to_string row.asset_time_created) );
              ( "updated",
                Json.Number (Int64.to_string row.asset_time_updated) );
            ] );
      ]
  in
  Json.Object fields

(* experimental.session.asset (session/asset.ts list): filters,
   distinct first appearance by key, type filter, order, keyset
   cursor (seq.position), limit default 100, counts over the
   distinct set. Rows come from the write-time index; a staged
   revert hides its message onward (sqlite query). *)
let session_asset ctx request params =
  if not (Server_gap.flag_enabled Server_gap.default_state "session_asset")
  then
    Error
      (error "ServiceUnavailableError"
         [ ("service", Json.String "session_asset") ]
         "Session assets are off. Turn on the session_asset flag.")
  else
    with_session ctx params (fun session_id _session ->
        let rows =
          match Server_gap.db_of Server_gap.default_state with
          | None -> []
          | Some db ->
              (* asset.ts list: follow the session (durable events
                 keep it current from here) and catch the index up
                 first, publishing the Added/Updated/Removed diff
                 (staged-revert hidden rows stay unpublished). *)
              Server_gap.set_asset_publish Server_gap.default_state
                (fun type_ sid row ->
                  if type_ = "session.asset.removed" then
                    Server_gap.record_event Server_gap.default_state type_
                      (Json.Object
                         [
                           ("sessionID", Json.String sid);
                           ("assetID", Json.String row.asset_id);
                         ])
                  else
                    Server_gap.record_event Server_gap.default_state type_
                      (Json.Object
                         [
                           ("sessionID", Json.String sid);
                           ("asset", session_asset_info row);
                         ]));
              ignore (Server_gap.asset_follow Server_gap.default_state session_id);
              Server_gap.asset_follow_sync Server_gap.default_state
                session_id;
              (match Sqlite_store.list_session_assets db session_id with
               | Ok rows -> rows
               | Error _ -> [])
        in
        let source = Http_server.query_param request "source" in
        let message_id = Http_server.query_param request "messageID" in
        let rows =
          List.filter
            (fun (row : Sqlite_store.asset_row) ->
              (match source with
               | None -> true
               | Some source -> row.asset_source = source)
              &&
              match message_id with
              | None -> true
              | Some id -> row.asset_message_id = id)
            rows
        in
        let distinct =
          if Http_server.query_param request "distinct" = Some "true" then
            let seen = Hashtbl.create 16 in
            List.filter
              (fun (row : Sqlite_store.asset_row) ->
                if Hashtbl.mem seen row.asset_key then false
                else begin
                  Hashtbl.add seen row.asset_key ();
                  true
                end)
              rows
          else rows
        in
        let types =
          List.filter_map
            (fun (name, value) -> if name = "type" then Some value else None)
            request.Http_server.query
        in
        let typed =
          match types with
          | [] -> distinct
          | _ ->
              List.filter
                (fun (row : Sqlite_store.asset_row) ->
                  List.mem row.asset_type types)
                distinct
        in
        let desc = Http_server.query_param request "order" = Some "desc" in
        let ordered = if desc then List.rev typed else typed in
        let after =
          match Http_server.query_param request "cursor" with
          | Some cursor -> (
              match String.split_on_char '.' cursor with
              | [ seq; position ] -> (
                  match (int_of_string_opt seq, int_of_string_opt position) with
                  | Some seq, Some position -> Some (seq, position)
                  | _ -> None)
              | _ -> None)
          | None -> None
        in
        let remaining =
          match after with
          | None -> ordered
          | Some (seq, position) ->
              let rec drop = function
                | [] -> []
                | (row : Sqlite_store.asset_row) :: rest ->
                    let sign =
                      compare (row.asset_seq, row.asset_position)
                        (seq, position)
                    in
                    if (if desc then sign < 0 else sign > 0) then row :: rest
                    else drop rest
              in
              drop ordered
        in
        let limit =
          match
            Option.bind (Http_server.query_param request "limit")
              int_of_string_opt
          with
          | Some limit when limit > 0 -> limit
          | _ -> 100
        in
        let page = List.filteri (fun i _ -> i < limit) remaining in
        let more = List.length remaining > List.length page in
        let cursor =
          match (more, List.rev page) with
          | true, (last : Sqlite_store.asset_row) :: _ ->
              Json.Object
                [
                  ( "next",
                    Json.String
                      (Printf.sprintf "%d.%d" last.asset_seq
                         last.asset_position) );
                ]
          | _ -> Json.Object []
        in
        let counts =
          if Http_server.query_param request "counts" = Some "true" then
            let count type_ =
              List.length
                (List.filter
                   (fun (row : Sqlite_store.asset_row) ->
                     row.asset_type = type_)
                   distinct)
            in
            [
              ( "counts",
                Json.Object
                  [
                    ("image", Json.Number (string_of_int (count "image")));
                    ("video", Json.Number (string_of_int (count "video")));
                    ("audio", Json.Number (string_of_int (count "audio")));
                    ( "document",
                      Json.Number (string_of_int (count "document")) );
                  ] );
            ]
          else []
        in
        Ok
          (Http_server.json_response
             (Json.Object
                ([
                   ( "data",
                     Json.Array (List.map session_asset_info page) );
                   ("cursor", cursor);
                 ]
                @ counts))))

let session_log_frame session_id (event : Sqlite_store.durable_event) =
  "data: "
  ^ Json.to_string
      (Json.Object
         [
           ("id", Json.String event.event_id);
           ("type", Json.String event.type_);
           ("aggregateID", Json.String session_id);
           ("seq", Json.Number (string_of_int event.seq));
           ("created", Json.Number (Int64.to_string event.created));
           ("data", event.data);
         ])
  ^ "\n\n"

(* Replay frames + watermark for session.log; the serve loop's
   follow tail reuses the frame shape for live durable rows. *)
let session_log_replay session_id after =
  match Server_gap.db_of Server_gap.default_state with
  | None -> ([], None)
  | Some db ->
      let watermark = Sqlite_store.event_latest_seq db session_id in
      let rec read cursor acc =
        let page =
          Sqlite_store.event_log_read db ~aggregate_id:session_id
            ~after:cursor ~limit:512 ()
        in
        match page with
        | [] -> List.rev acc
        | _ ->
            let last = List.nth page (List.length page - 1) in
            let acc = List.rev_append page acc in
            (match watermark with
             | Some target when last.Sqlite_store.seq >= target ->
                 List.rev acc
             | _ -> read last.Sqlite_store.seq acc)
      in
      (read after [], watermark)

let session_log_synced_frame session_id watermark =
  "data: "
  ^ Json.to_string
      (Json.Object
         ([
            ("type", Json.String "log.synced");
            ("aggregateID", Json.String session_id);
          ]
         @
         match watermark with
         | Some seq when seq >= 0 ->
             [ ("seq", Json.Number (string_of_int seq)) ]
         | _ -> []))
  ^ "\n\n"

let session_log ctx request params =
  with_session ctx params (fun session_id _session ->
      (* bus.ts log: replay durable rows with seq > after (default
         -1) through the captured watermark, then one log.synced
         marker (seq omitted when the log is empty). follow=true
         is taken over by the serve loop (server_events), which
         replays the same watermark then tails live durable rows;
         this handler answers the replay alone. *)
      let after =
        Option.value
          (Option.bind (Http_server.query_param request "after")
             int_of_string_opt)
          ~default:(-1)
      in
      let events, watermark = session_log_replay session_id after in
      let frames = List.map (session_log_frame session_id) events in
      let synced = session_log_synced_frame session_id watermark in
      Ok
        {
          Http_server.status = 200;
          headers =
            [
              ("content-type", "text/event-stream");
              ("cache-control", "no-cache");
            ];
          body = String.concat "" frames ^ synced;
        })

let stats_local_date timezone ms =
  (* Activity day in the requested zone: TZ env + localtime. *)
  let previous = Sys.getenv_opt "TZ" in
  Unix.putenv "TZ" timezone;
  let tm = Unix.localtime (float_of_int ms /. 1000.) in
  (match previous with
   | Some value -> Unix.putenv "TZ" value
   | None -> Unix.putenv "TZ" "UTC");
  Printf.sprintf "%04d-%02d-%02d" (tm.Unix.tm_year + 1900)
    (tm.Unix.tm_mon + 1) tm.Unix.tm_mday

let session_stats ctx request =
  let timezone =
    Option.value (Http_server.query_param request "timezone")
      ~default:"UTC"
  in
  let timezone_ok =
    timezone = "UTC"
    || Sys.file_exists ("/usr/share/zoneinfo/" ^ timezone)
  in
  if not timezone_ok then
    Error (invalid_request ("Invalid time zone: " ^ timezone))
  else
    let now = int_of_float (Unix.gettimeofday () *. 1000.) in
    (* NumberFromString: fractional milliseconds parse, then the
       range math is on the number; a non-number is a schema
       rejection (kind Query), not a silent default. *)
    let number_param name =
      match Http_server.query_param request name with
      | None -> Ok None
      | Some raw -> (
          match float_of_string_opt raw with
          | Some value when Float.is_finite value ->
              Ok (Some (int_of_float value))
          | _ -> Error (defect_error ()))
    in
    match (number_param "from", number_param "to") with
    | Error response, _ | _, Error response -> Error response
    | Ok explicit_from, Ok explicit_to ->
    let to_ = Option.value explicit_to ~default:now in
    match explicit_from with
    | Some from when from >= to_ ->
        Error (invalid_request "Stats range must end after it starts")
    | _ ->
        (* projectID = input.projectID || undefined: empty is absent. *)
        let project =
          match Http_server.query_param request "project" with
          | Some "" | None -> None
          | some -> some
        in
        let sessions =
          Session_store.list ctx.store ~limit:max_int ()
          |> List.filter (fun session ->
                 match project with
                 | None -> true
                 | Some project -> session.Session.projectID = project)
        in
        (* Fork rule: a forked session counts only messages at or
           after its creation. *)
        let in_scope session message =
          match session.Session.fork with
          | None -> true
          | Some _ ->
              Message.time_created message >= session.Session.time_created
        in
        let messages =
          List.concat_map
            (fun listed ->
              (* listed may be metadata; scan history uncached *)
              let session =
                Option.value
                  (Session_store.load_uncached ctx.store listed.Session.id)
                  ~default:listed
              in
              Session.history session
              |> List.filter (in_scope session)
              |> List.map (fun message -> (session, message)))
            sessions
        in
        let from =
          match explicit_from with
          | Some from -> from
          | None ->
              let times =
                List.filter_map
                  (fun (_session, message) ->
                    match message with
                    | Message.User _ | Message.Assistant _ ->
                        let time =
                          Int64.to_int (Message.time_created message)
                        in
                        if time < to_ then Some time else None
                    | _ -> None)
                  messages
              in
              (match times with
               | [] -> to_
               | first :: rest -> List.fold_left min first rest)
        in
        let in_range message =
          let time = Int64.to_int (Message.time_created message) in
          time >= from && time < to_
        in
        let ranged =
          List.filter (fun (_s, m) -> in_range m) messages
        in
        let session_ids = Hashtbl.create 16 in
        let subagent_ids = Hashtbl.create 16 in
        let prompts = ref 0 in
        let steps = ref 0 in
        let clamp value = max 0. value in
        let tokens = ref Session.zero_tokens in
        let add_tokens (value : Message.tokens) =
          let current = !tokens in
          tokens :=
            {
              Session.input =
                current.input + int_of_float (clamp value.input);
              output = current.output + int_of_float (clamp value.output);
              reasoning =
                current.reasoning + int_of_float (clamp value.reasoning);
              cache_read =
                current.cache_read + int_of_float (clamp value.cache_read);
              cache_write =
                current.cache_write
                + int_of_float (clamp value.cache_write);
            }
        in
        let cost = ref 0. in
        let activity = Hashtbl.create 16 in
        let models = Hashtbl.create 16 in
        let model_order = ref [] in
        let tools = Hashtbl.create 16 in
        let tool_order = ref [] in
        let unnamed_tool_totals = ref (0, 0, 0, 0) in
        (* Main totals from SQL aggregation when the database backs
           these sessions (stats.ts); the memory loop below then
           only feeds activity/models/tools. Compaction usage is
           added on top either way. *)
        let sql_main =
          match Server_gap.db_of Server_gap.default_state with
          | None -> None
          | Some db ->
              Sqlite_store.stats_main_usage db
                ~session_ids:
                  (List.map (fun session -> session.Session.id) sessions)
                ~from_ms:from ~to_ms:to_
        in
        (* Activity/models/tools from SQL too (stats.ts queries);
           activity day grouping is SQL only for UTC, other zones
           keep the localtime day key in the memory loop. *)
        let sql_detail =
          match (sql_main, Server_gap.db_of Server_gap.default_state) with
          | Some _, Some db ->
              let ids =
                List.map (fun session -> session.Session.id) sessions
              in
              (match
                 ( Sqlite_store.stats_models db ~session_ids:ids
                     ~from_ms:from ~to_ms:to_,
                   Sqlite_store.stats_tools db ~session_ids:ids
                     ~from_ms:from ~to_ms:to_ )
               with
               | Some models_sql, Some tools_sql ->
                   let activity_sql =
                     if timezone = "UTC" then
                       Sqlite_store.stats_activity db ~session_ids:ids
                         ~from_ms:from ~to_ms:to_
                         ~day_expr:
                           "date(m.time_created / 1000, 'unixepoch')"
                     else None
                   in
                   Some (activity_sql, models_sql, tools_sql)
               | _ -> None)
          | _ -> None
        in
        (match sql_main with
         | Some main ->
             prompts := main.Sqlite_store.main_prompts;
             steps := main.Sqlite_store.main_steps;
             tokens :=
               {
                 Session.input = int_of_float main.main_input;
                 output = int_of_float main.main_output;
                 reasoning = int_of_float main.main_reasoning;
                 cache_read = int_of_float main.main_cache_read;
                 cache_write = int_of_float main.main_cache_write;
               };
             cost := main.main_cost
         | None -> ());
        List.iter
          (fun (session, message) ->
            match message with
            | Message.User _ ->
                if session.Session.parentID = None then begin
                  Hashtbl.replace session_ids session.Session.id ();
                  if sql_main = None then incr prompts
                end
                else Hashtbl.replace subagent_ids session.Session.id ()
            | Message.Assistant assistant ->
                if session.Session.parentID = None then
                  Hashtbl.replace session_ids session.Session.id ()
                else Hashtbl.replace subagent_ids session.Session.id ();
                if sql_main = None then incr steps;
                (match sql_detail with
                 | Some (Some _, _, _) -> ()
                 | _ ->
                     let day =
                       stats_local_date timezone
                         (Int64.to_int (Message.time_created message))
                     in
                     Hashtbl.replace activity day
                       (Option.value (Hashtbl.find_opt activity day)
                          ~default:0
                       + 1));
                let message_tokens =
                  Option.value assistant.tokens
                    ~default:
                      {
                        Message.input = 0.;
                        output = 0.;
                        reasoning = 0.;
                        cache_read = 0.;
                        cache_write = 0.;
                      }
                in
                if sql_main = None then add_tokens message_tokens;
                let message_cost = Option.value assistant.cost ~default:0. in
                if sql_main = None then cost := !cost +. message_cost;
                (* Rows without provider/model count as steps only;
                   an empty variant is no variant. *)
                if
                  sql_detail = None
                  && assistant.model.providerID <> ""
                  && assistant.model.id <> ""
                then begin
                let variant =
                  match assistant.model.variant with
                  | Some "" | None -> None
                  | some -> some
                in
                let model_ref = { assistant.model with variant } in
                let model_key =
                  model_ref.providerID ^ "/" ^ model_ref.id ^ "#"
                  ^ Option.value variant ~default:""
                in
                if not (Hashtbl.mem models model_key) then
                  model_order := model_key :: !model_order;
                let entry =
                  Option.value (Hashtbl.find_opt models model_key)
                    ~default:(model_ref, 0, Session.zero_tokens, 0.)
                in
                let model, model_steps, model_tokens, model_cost = entry in
                Hashtbl.replace models model_key
                  ( model,
                    model_steps + 1,
                    {
                      Session.input =
                        model_tokens.input
                        + int_of_float (clamp message_tokens.input);
                      output =
                        model_tokens.output
                        + int_of_float (clamp message_tokens.output);
                      reasoning =
                        model_tokens.reasoning
                        + int_of_float (clamp message_tokens.reasoning);
                      cache_read =
                        model_tokens.cache_read
                        + int_of_float (clamp message_tokens.cache_read);
                      cache_write =
                        model_tokens.cache_write
                        + int_of_float (clamp message_tokens.cache_write);
                    },
                    model_cost +. message_cost )
                end;
                if sql_detail = None then
                List.iter
                  (function
                    | Message.Tool tool when tool.name <> "" ->
                        if not (Hashtbl.mem tools tool.name) then
                          tool_order := tool.name :: !tool_order;
                        let calls, succeeded, failed, unfinished, durations =
                          Option.value (Hashtbl.find_opt tools tool.name)
                            ~default:(0, 0, 0, 0, [])
                        in
                        let status = Message.tool_state_status tool.state in
                        let duration =
                          match tool.time_completed with
                          | Some completed ->
                              let started =
                                Option.value tool.time_ran
                                  ~default:tool.time_created
                              in
                              Some
                                (Int64.to_float
                                   (Int64.sub completed started))
                          | None -> None
                        in
                        Hashtbl.replace tools tool.name
                          ( calls + 1,
                            succeeded + (if status = "completed" then 1 else 0),
                            failed + (if status = "error" then 1 else 0),
                            unfinished
                            + (if status <> "completed" && status <> "error"
                               then 1
                               else 0),
                            (match duration with
                             | Some duration -> duration :: durations
                             | None -> durations) )
                    | Message.Tool tool ->
                        let status = Message.tool_state_status tool.state in
                        let c, s, f, u = !unnamed_tool_totals in
                        unnamed_tool_totals :=
                          ( c + 1,
                            s + (if status = "completed" then 1 else 0),
                            f + (if status = "error" then 1 else 0),
                            u
                            + if status <> "completed" && status <> "error"
                              then 1
                              else 0 )
                    | _ -> ())
                  assistant.content
            | _ -> ())
          ranged;
        (match sql_detail with
         | None -> ()
         | Some (activity_sql, models_sql, tools_sql) ->
             (match activity_sql with
              | Some days ->
                  List.iter
                    (fun (day, steps) -> Hashtbl.replace activity day steps)
                    days
              | None -> ());
             List.iter
               (fun (model : Sqlite_store.stats_model) ->
                 let model_ref : Message.model_ref =
                   {
                     providerID = model.model_provider;
                     id = model.model_id;
                     variant = model.model_variant;
                   }
                 in
                 let key =
                   model.model_provider ^ "/" ^ model.model_id ^ "#"
                   ^ Option.value model.model_variant ~default:""
                 in
                 if not (Hashtbl.mem models key) then
                   model_order := key :: !model_order;
                 Hashtbl.replace models key
                   ( model_ref,
                     model.model_steps,
                     {
                       Session.input = int_of_float model.model_input;
                       output = int_of_float model.model_output;
                       reasoning = int_of_float model.model_reasoning;
                       cache_read = int_of_float model.model_cache_read;
                       cache_write =
                         int_of_float model.model_cache_write;
                     },
                     model.model_cost ))
               models_sql;
             List.iter
               (fun (tool : Sqlite_store.stats_tool) ->
                 match tool.tool_name with
                 | Some name ->
                     if not (Hashtbl.mem tools name) then
                       tool_order := name :: !tool_order;
                     Hashtbl.replace tools name
                       ( tool.tool_calls,
                         tool.tool_succeeded,
                         tool.tool_failed,
                         tool.tool_unfinished,
                         tool.tool_durations )
                 | None ->
                     unnamed_tool_totals :=
                       ( tool.tool_calls,
                         tool.tool_succeeded,
                         tool.tool_failed,
                         tool.tool_unfinished ))
               tools_sql);
        (* Compaction usage: durable session.usage.recorded with
           source=compaction adds tokens/cost only. *)
        (match Server_gap.db_of Server_gap.default_state with
         | None -> ()
         | Some db -> (
             let project_sessions =
               List.map (fun session -> session.Session.id) sessions
             in
             (* SQL aggregation over the durable log; the memory
                scan below is only the fallback when the SQL
                aggregate is unavailable. *)
             match
               Sqlite_store.stats_compaction_usage db
                 ~session_ids:project_sessions ~from_ms:from ~to_ms:to_
             with
             | Some usage ->
                 add_tokens
                   {
                     Message.input = usage.Sqlite_store.usage_input;
                     output = usage.Sqlite_store.usage_output;
                     reasoning = usage.Sqlite_store.usage_reasoning;
                     cache_read = usage.Sqlite_store.usage_cache_read;
                     cache_write = usage.Sqlite_store.usage_cache_write;
                   };
                 cost := !cost +. usage.Sqlite_store.usage_cost
             | None ->
                 Sqlite_store.event_scan_type db
                   ~type_:"session.usage.recorded"
                 |> List.iter (fun (event : Sqlite_store.durable_event) ->
                        let created = Int64.to_int event.created in
                        let finite name value =
                          match Json.find name value with
                          | Some (Json.Number raw) ->
                              Option.map Float.is_finite
                                (float_of_string_opt raw)
                              = Some true
                          | _ -> false
                        in
                        let decodes =
                          Json.find "source" event.data
                          = Some (Json.String "compaction")
                          && finite "cost" event.data
                          &&
                          match Json.find "tokens" event.data with
                          | Some tokens_json ->
                              finite "input" tokens_json
                              && finite "output" tokens_json
                              && finite "reasoning" tokens_json
                              &&
                              (match Json.find "cache" tokens_json with
                               | Some cache ->
                                   finite "read" cache
                                   && finite "write" cache
                               | None -> false)
                          | None -> false
                        in
                        if
                          created >= from && created < to_ && decodes
                          && List.mem event.aggregate_id project_sessions
                        then begin
                          (match Json.find "tokens" event.data with
                           | Some tokens_json ->
                               let number name =
                                 Option.value
                                   (Option.bind
                                      (Json.find name tokens_json)
                                      Json.as_float)
                                   ~default:0.
                               in
                               let cache =
                                 Option.value
                                   (Json.find "cache" tokens_json)
                                   ~default:Json.Null
                               in
                               let cache_number name =
                                 Option.value
                                   (Option.bind (Json.find name cache)
                                      Json.as_float)
                                   ~default:0.
                               in
                               add_tokens
                                 {
                                   Message.input = number "input";
                                   output = number "output";
                                   reasoning = number "reasoning";
                                   cache_read = cache_number "read";
                                   cache_write = cache_number "write";
                                 }
                           | None -> ());
                          cost :=
                            !cost
                            +. Option.value
                                 (Option.bind
                                    (Json.find "cost" event.data)
                                    Json.as_float)
                                 ~default:0.
                        end)));
        let activity_list =
          Hashtbl.fold (fun day steps acc -> (day, steps) :: acc) activity []
          |> List.sort (fun (a, _) (b, _) -> String.compare a b)
        in
        let streak =
          let day_number date =
            match
              ( int_of_string_opt (String.sub date 0 4),
                int_of_string_opt (String.sub date 5 2),
                int_of_string_opt (String.sub date 8 2) )
            with
            | Some year, Some month, Some day ->
                let tm =
                  {
                    Unix.tm_sec = 0;
                    tm_min = 0;
                    tm_hour = 12;
                    tm_mday = day;
                    tm_mon = month - 1;
                    tm_year = year - 1900;
                    tm_wday = 0;
                    tm_yday = 0;
                    tm_isdst = false;
                  }
                in
                int_of_float (fst (Unix.mktime tm) /. 86400.)
            | _ -> 0
          in
          let rec go best current previous = function
            | [] -> max best current
            | (date, _) :: rest ->
                let number = day_number date in
                let current =
                  if previous = Some (number - 1) then current + 1 else 1
                in
                go (max best current) current (Some number) rest
          in
          go 0 0 None activity_list
        in
        let tokens_json (value : Session.tokens) =
          Json.Object
            [
              ("input", Json.Number (string_of_int value.input));
              ("output", Json.Number (string_of_int value.output));
              ("reasoning", Json.Number (string_of_int value.reasoning));
              ( "cache",
                Json.Object
                  [
                    ("read", Json.Number (string_of_int value.cache_read));
                    ( "write",
                      Json.Number (string_of_int value.cache_write) );
                  ] );
            ]
        in
        let tools_mode =
          Option.value (Http_server.query_param request "tools")
            ~default:"summary"
        in
        if
          tools_mode <> "none" && tools_mode <> "summary"
          && tools_mode <> "detail"
        then
          Error
            (invalid_request ~field:"tools"
               (Printf.sprintf
                  "Expected \"none\" | \"summary\" | \"detail\" for tools, got %s"
                  tools_mode))
        else
        let tool_totals =
          let named =
            Hashtbl.fold
              (fun _ (calls, succeeded, failed, unfinished, _) acc ->
                let c, s, f, u = acc in
                (c + calls, s + succeeded, f + failed, u + unfinished))
              tools (0, 0, 0, 0)
          in
          let c, s, f, u = named in
          let uc, us, uf, uu = !unnamed_tool_totals in
          (c + uc, s + us, f + uf, u + uu)
        in
        let totals_json =
          let calls, succeeded, failed, unfinished = tool_totals in
          Json.Object
            [
              ("calls", Json.Number (string_of_int calls));
              ("succeeded", Json.Number (string_of_int succeeded));
              ("failed", Json.Number (string_of_int failed));
              ("unfinished", Json.Number (string_of_int unfinished));
            ]
        in
        let median durations =
          match List.sort compare durations with
          | [] -> None
          | sorted ->
              let count = List.length sorted in
              if count mod 2 = 1 then Some (List.nth sorted (count / 2))
              else
                Some
                  ((List.nth sorted ((count / 2) - 1)
                   +. List.nth sorted (count / 2))
                  /. 2.)
        in
        let tools_json =
          if tools_mode = "none" then
            Json.Object [ ("mode", Json.String "none") ]
          else if tools_mode = "detail" then
            Json.Object
              [
                ("mode", Json.String "detail");
                ("totals", totals_json);
                ( "usage",
                  Json.Array
                    (List.rev !tool_order
                    |> List.filter_map (fun name ->
                           Option.map
                             (fun entry -> (name, entry))
                             (Hashtbl.find_opt tools name))
                    |> List.fold_left
                       (fun acc
                            (name, (calls, succeeded, failed, unfinished, durations)) ->
                         ( calls,
                           Json.Object
                             ([
                                ("name", Json.String name);
                                ("calls", Json.Number (string_of_int calls));
                                ( "succeeded",
                                  Json.Number (string_of_int succeeded) );
                                ( "failed",
                                  Json.Number (string_of_int failed) );
                                ( "unfinished",
                                  Json.Number (string_of_int unfinished) );
                              ]
                             @
                             match median durations with
                             | Some value ->
                                 [
                                   ( "durationP50",
                                     Json.Number (Printf.sprintf "%g" value)
                                   );
                                 ]
                             | None -> []) )
                         :: acc)
                       []
                    |> List.rev
                    |> List.stable_sort (fun (a, _) (b, _) -> compare b a)
                    |> List.map snd) );
              ]
          else
            Json.Object
              [
                ("mode", Json.String "summary");
                ("totals", totals_json);
              ]
        in
        let models_json =
          List.rev !model_order
          |> List.filter_map (fun key -> Hashtbl.find_opt models key)
          |> List.fold_left
            (fun acc ((model : Message.model_ref), steps, model_tokens, model_cost) ->
              let total =
                model_tokens.Session.input + model_tokens.output
                + model_tokens.reasoning + model_tokens.cache_read
                + model_tokens.cache_write
              in
              ( total,
                Json.Object
                  [
                    ( "model",
                      Json.Object
                        ([
                           ("id", Json.String model.id);
                           ( "providerID",
                             Json.String model.providerID );
                         ]
                        @
                        match model.variant with
                        | Some variant ->
                            [ ("variant", Json.String variant) ]
                        | None -> []) );
                    ("steps", Json.Number (string_of_int steps));
                    ("tokens", tokens_json model_tokens);
                    ("cost", Json.Number (Printf.sprintf "%g" model_cost));
                  ] )
              :: acc)
            []
          |> List.rev
          |> List.stable_sort (fun (a, _) (b, _) -> compare b a)
          |> List.map snd
        in
        Ok
          (data_response
             (Json.Object
                [
                  ( "range",
                    Json.Object
                      [
                        ("from", Json.Number (string_of_int from));
                        ("to", Json.Number (string_of_int to_));
                      ] );
                  (* Row-driven counting (stats.ts): a session with
                     no user/assistant message in range (empty,
                     synthetic-only, fork history before creation)
                     counts in neither bucket. The SQL aggregate is
                     the same join the original runs, so prefer it
                     over the memory scan when it answered. *)
                  ( "sessions",
                    Json.Number
                      (string_of_int
                         (match sql_main with
                          | Some main -> main.Sqlite_store.main_sessions
                          | None -> Hashtbl.length session_ids)) );
                  ( "subagents",
                    Json.Number
                      (string_of_int
                         (match sql_main with
                          | Some main -> main.Sqlite_store.main_subagents
                          | None -> Hashtbl.length subagent_ids)) );
                  ("prompts", Json.Number (string_of_int !prompts));
                  ("steps", Json.Number (string_of_int !steps));
                  ("tokens", tokens_json !tokens);
                  ("cost", Json.Number (Printf.sprintf "%g" !cost));
                  ("tools", tools_json);
                  ( "activeDays",
                    Json.Number (string_of_int (List.length activity_list))
                  );
                  ("streak", Json.Number (string_of_int streak));
                  ( "activity",
                    Json.Array
                      (List.map
                         (fun (date, steps) ->
                           Json.Object
                             [
                               ("date", Json.String date);
                               ("steps", Json.Number (string_of_int steps));
                             ])
                         activity_list) );
                  ("models", Json.Array models_json);
                ]))


let instruction_entries : (string, (string * Json.t) list) Hashtbl.t =
  Hashtbl.create 16

let session_instructions_list ctx params =
  with_session ctx params (fun session_id _session ->
      let entries =
        Option.value (Hashtbl.find_opt instruction_entries session_id)
          ~default:[]
        |> List.sort (fun (a, _) (b, _) -> String.compare a b)
        |> List.map (fun (key, value) ->
               Json.Object [ ("key", Json.String key); ("value", value) ])
      in
      Ok (data_response (Json.Array entries)))

let session_instructions_put ctx request params =
  with_session ctx params (fun session_id _session ->
      let key = Option.value (param params "key") ~default:"" in
      let* payload = parse_body request in
      match Json.find "value" payload with
      | None -> Error (invalid_request ~field:"value" "value is required")
      | Some value ->
          let bytes = String.length (Json.to_string value) in
          if bytes > 262144 then
            Error
              (Http_server.json_response ~status:413
                 (Json.Object
                    [
                      ( "_tag",
                        Json.String "InstructionEntryValueTooLargeError" );
                      ("actualBytes", Json.Number (string_of_int bytes));
                      ("maxBytes", Json.Number "262144");
                      ( "message",
                        Json.String
                          (Printf.sprintf
                             "Instruction entry value is %d bytes; the \
                              limit is %d bytes"
                             bytes 262144) );
                    ]))
          else begin
            let entries =
              Option.value (Hashtbl.find_opt instruction_entries session_id)
                ~default:[]
            in
            Hashtbl.replace instruction_entries session_id
              ((key, value) :: List.remove_assoc key entries);
            Ok no_content
          end)

let session_instructions_remove ctx params =
  with_session ctx params (fun session_id _session ->
      let key = Option.value (param params "key") ~default:"" in
      let entries =
        Option.value (Hashtbl.find_opt instruction_entries session_id)
          ~default:[]
      in
      Hashtbl.replace instruction_entries session_id
        (List.remove_assoc key entries);
      Ok no_content)

let generate_hook :
    (session_id:string ->
     prompt:string ->
     payload:Json.t ->
     (Json.t, string) result)
    option
    ref =
  ref None

let session_generate ctx request params =
  with_session ctx params (fun session_id _session ->
      let* payload = parse_body request in
      let* prompt = string_field payload "prompt" in
      match prompt with
      | None -> Error (invalid_request ~field:"prompt" "prompt is required")
      | Some prompt -> (
          match !generate_hook with
          | Some hook -> (
              match hook ~session_id ~prompt ~payload with
              | Ok result -> Ok (data_response result)
              | Error message ->
                  Error
                    (error "ServiceUnavailableError"
                       [ ("service", Json.String "session generation") ]
                       message))
          | None ->
              Error
                (error "ServiceUnavailableError"
                   [ ("service", Json.String "session generation") ]
                   "Session generation is unavailable")))

let session_import ctx request =
  let* payload = parse_body request in
  match (Json.find "info" payload, Json.find "messages" payload) with
  | Some info, Some (Json.Array _messages) -> (
      match Json.find "id" info with
      | Some (Json.String id) ->
          if Session_store.get ctx.store id <> None then
            Error
              (error "ConflictError"
                 [ ("resource", Json.String id) ]
                 ("Session already exists: " ^ id))
          else
            (* transfer.ts import: agent/model/cost/tokens/metadata/
               permissions/time.created and settled messages are
               preserved. Location is the payload location, else
               the server directory; info.location and
               info.projectID are ignored, project/subpath resolve
               from that location (dual-serve v2.5.1, par115).
               Session_cmd import_into is the shared
               implementation. *)
            let directory =
              match Json.find "location" payload with
              | Some loc -> (
                  match Json.find "directory" loc with
                  | Some (Json.String directory) -> Some directory
                  | _ -> Some ctx.directory)
              | None -> Some ctx.directory
            in
            let project_id =
              Option.bind directory (project_id_for_directory ctx)
            in
            (match
               Session_cmd.import_into ?directory ?project_id ctx.store
                 (Json.to_string payload)
             with
            | Ok (Session_cmd.Imported session_id) -> (
                match Session_store.get ctx.store session_id with
                | Some session ->
                    (match directory with
                    | Some directory ->
                        session.Session.subpath <-
                          Some (Session_deep.subpath_of_directory directory)
                    | None -> ());
                    Option.iter
                      (fun persist -> persist session)
                      ctx.persist_session;
                    Ok (data_response (info_json ctx session))
                | None -> Error (session_not_found session_id))
            | Ok Session_cmd.Already_exists ->
                Error
                  (error "ConflictError"
                     [ ("resource", Json.String id) ]
                     ("Session already exists: " ^ id))
            | Error message -> (
                (* import_into error strings: parent lookup and
                   message-id conflicts keep their HTTP shapes. *)
                let prefix = "Session not found: " in
                let conflict_prefix = "Session messages already exist: " in
                if
                  String.length message > String.length conflict_prefix
                  && String.sub message 0 (String.length conflict_prefix)
                     = conflict_prefix
                then
                  Error
                    (error "ConflictError"
                       [ ("resource", Json.String id) ]
                       message)
                else if
                  String.length message > String.length prefix
                  && String.sub message 0 (String.length prefix) = prefix
                then
                  Error
                    (session_not_found
                       (String.sub message (String.length prefix)
                          (String.length message - String.length prefix)))
                else Error (invalid_request message)))
      | _ -> Error (invalid_request ~field:"info" "info.id is required"))
  | _ ->
      Error (invalid_request "info and messages are required")

let session_export ctx request params =
  let sanitize =
    match Http_server.query_param request "sanitize" with
    | None | Some "false" -> Ok false
    | Some "true" -> Ok true
    | Some _ ->
        Error
          (kind_error "Query"
             "Expected \"true\" | \"false\"\n  at [\"sanitize\"]")
  in
  let* sanitize = sanitize in
  with_session ctx params (fun _session_id session ->
      let messages =
        Session.history session
        |> List.filter Session_cmd.is_settled
        |> List.map (fun m ->
               if sanitize then Session_cmd.sanitize_message m else m)
      in
      let info =
        let raw = info_json ctx session in
        if not sanitize then raw
        else
          (* transfer.ts sanitize info: title/metadata/location
             directory/revert files redacted (dual-serve v2.5.1,
             par118); Session_cmd.export does the same for CLI. *)
          let redact kind value =
            if String.trim value = "" then value
            else Printf.sprintf "[redacted:%s:%s]" kind _session_id
          in
          match raw with
          | Json.Object fields ->
              Json.Object
                (List.map
                   (fun (key, value) ->
                     match (key, value) with
                     | "title", Json.String title ->
                         (key, Json.String (redact "session-title" title))
                     | "metadata", Json.Object (_ :: _) ->
                         ( key,
                           Json.Object
                             [
                               ( "redacted",
                                 Json.String
                                   ("session-metadata:" ^ _session_id) );
                             ] )
                     | "location", Json.Object loc ->
                         ( key,
                           Json.Object
                             (List.map
                                (fun (k, v) ->
                                  match (k, v) with
                                  | "directory", Json.String directory ->
                                      ( k,
                                        Json.String
                                          ("/"
                                          ^ redact "session-directory"
                                              directory) )
                                  | _ -> (k, v))
                                loc) )
                     | "revert", Json.Object revert ->
                         ( key,
                           Json.Object
                             (List.map
                                (fun (k, v) ->
                                  match (k, v) with
                                  | "files", Json.Array files ->
                                      ( k,
                                        Json.Array
                                          (List.mapi
                                             (fun index file ->
                                               match file with
                                               | Json.Object ff ->
                                                   Json.Object
                                                     (List.map
                                                        (fun (fk, fv) ->
                                                          match (fk, fv) with
                                                          | ( "file",
                                                              Json.String t )
                                                            ->
                                                              ( fk,
                                                                Json.String
                                                                  (if
                                                                     String.trim
                                                                       t
                                                                     = ""
                                                                   then t
                                                                   else
                                                                     Printf
                                                                     .sprintf
                                                                       "[redacted:revert-file:%d]"
                                                                       index)
                                                              )
                                                          | ( "patch",
                                                              Json.String t )
                                                            ->
                                                              ( fk,
                                                                Json.String
                                                                  (if
                                                                     String.trim
                                                                       t
                                                                     = ""
                                                                   then t
                                                                   else
                                                                     Printf
                                                                     .sprintf
                                                                       "[redacted:revert-patch:%d]"
                                                                       index)
                                                              )
                                                          | _ -> (fk, fv))
                                                        ff)
                                               | other -> other)
                                             files) )
                                  | _ -> (k, v))
                                revert) )
                     | _ -> (key, value))
                   fields)
          | other -> other
      in
      Ok
        (data_response
           (Json.Object
              [
                ("info", info);
                ( "messages",
                  Json.Array
                    (List.map
                       (fun m ->
                         Session_cmd.json_of_message_json
                           (Message_json.to_json m))
                       messages) );
              ])))

let session_diff ctx request params =
  with_session ctx params (fun session_id session ->
      (* session/diff.ts SessionDiff.turn: diff the files changed
         by the turn containing a user message (from = latest user
         message by default, to extends through a later turn),
         comparing the range's first recorded start snapshot with
         its last recorded end snapshot; only a step still running
         in the active session compares against the working copy.
         No user message / no recorded snapshots answers []. *)
      let history = Session.history session in
      let indexed = List.mapi (fun index message -> (index, message)) history in
      let resolve field id =
        match
          List.find_opt (fun (_, message) -> Message.id message = id) indexed
        with
        | None -> Error (message_not_found session_id id)
        | Some (_, Message.User _) as found -> Ok found
        | Some _ ->
            Error
              (invalid_request ~field
                 (Printf.sprintf "Message %s is not a user message" id))
      in
      let empty = Ok (data_response (Json.Array [])) in
      let anchor_result =
        match Http_server.query_param request "from" with
        | Some id -> (
            match resolve "from" id with
            | Ok (Some found) -> Ok (Some found)
            | Ok None -> Ok None
            | Error _ as error -> error)
        | None ->
            Ok
              (List.fold_left
                 (fun acc ((_, message) as entry) ->
                   match message with
                   | Message.User _ -> Some entry
                   | _ -> acc)
                 None indexed)
      in
      match anchor_result with
      | Error _ as error -> error
      | Ok None -> empty
      | Ok (Some ((anchor_index, anchor_message) as anchor)) -> (
          let last_result =
            match Http_server.query_param request "to" with
            | Some id -> resolve "to" id
            | None -> Ok (Some anchor)
          in
          match last_result with
          | Error _ as error -> error
          | Ok None -> empty
          | Ok (Some (last_index, last_message)) ->
              if last_index < anchor_index then
                Error
                  (invalid_request ~field:"to"
                     (Printf.sprintf "Message %s precedes %s"
                        (Message.id last_message)
                        (Message.id anchor_message)))
              else
                let users =
                  List.filter_map
                    (fun (index, message) ->
                      match message with
                      | Message.User _ -> Some index
                      | _ -> None)
                    indexed
                in
                let markers =
                  List.filter_map
                    (fun (index, message) ->
                      match message with
                      | Message.Idle _ -> Some index
                      | _ -> None)
                    indexed
                in
                let legacy = markers = [] in
                let opened =
                  List.fold_left
                    (fun acc index ->
                      if index < anchor_index then index else acc)
                    (-1) markers
                in
                let start =
                  if legacy then anchor_index
                  else
                    Option.value
                      (List.find_opt (fun index -> index > opened) users)
                      ~default:anchor_index
                in
                let end_ =
                  if legacy then
                    List.find_opt (fun index -> index > last_index) users
                  else List.find_opt (fun index -> index > last_index) markers
                in
                let steps =
                  List.filter_map
                    (fun (index, message) ->
                      match message with
                      | Message.Assistant assistant
                        when index > start
                             && (match end_ with
                                 | None -> true
                                 | Some end_ -> index < end_) ->
                          Some
                            ( index,
                              assistant.snapshot,
                              assistant.time_completed )
                      | _ -> None)
                    indexed
                in
                let snapshot_start snapshot =
                  Option.bind snapshot (fun snapshot -> snapshot.Message.start)
                in
                let snapshot_end snapshot =
                  Option.bind snapshot (fun snapshot -> snapshot.Message.end_)
                in
                (match (steps, List.find_map (fun (_, snapshot, _) -> snapshot_start snapshot) steps) with
                 | [], _ | _, None -> empty
                 | (first_index, _, _) :: _, Some from ->
                     let final_index, _, final_completed =
                      List.hd (List.rev steps)
                    in
                     let switches =
                       List.filter_map
                         (fun (index, message) ->
                           match message with
                           | Message.LocationSwitched _ -> Some index
                           | _ -> None)
                         indexed
                     in
                     if
                       List.exists
                         (fun index -> index > first_index && index < final_index)
                         switches
                     then
                       Error
                         (invalid_request ~field:"to"
                            "Turn range spans a location change")
                     else
                       let recorded =
                         List.fold_left
                           (fun acc (_, snapshot, _) ->
                             match snapshot_end snapshot with
                             | Some _ as found -> found
                             | None -> acc)
                           None steps
                       in
                       let running =
                         Session_deep.is_active ctx.deep session_id
                         && final_completed = None
                       in
                       (match Session_deep.snapshot_of ctx.deep with
                        | None -> empty
                        | Some service ->
                            let to_ =
                              if running then
                                match Snapshot.capture service with
                                | Some _ as captured -> captured
                                | None -> recorded
                              else recorded
                            in
                            (match to_ with
                             | None -> empty
                             | Some to_ ->
                                 let context =
                                   Option.bind
                                     (Http_server.query_param request "context")
                                     int_of_string_opt
                                 in
                                 (match
                                    Snapshot.diff service ~from ~to_
                                      ~context:
                                        (Option.value context
                                           ~default:1_000_000)
                                      ()
                                  with
                                  | Ok diffs ->
                                      Ok
                                        (data_response
                                           (Json.Array
                                              (List.map
                                                 (fun (diff : Tool_edit.file_diff) ->
                                                   Json.Object
                                                     [
                                                       ( "file",
                                                         Json.String diff.file );
                                                       ( "patch",
                                                         Json.String diff.patch );
                                                       ( "additions",
                                                         Json.Number
                                                           (string_of_int
                                                              diff.additions) );
                                                       ( "deletions",
                                                         Json.Number
                                                           (string_of_int
                                                              diff.deletions) );
                                                       ( "status",
                                                         Json.String
                                                           (Tool_edit
                                                            .status_to_string
                                                              diff.status) );
                                                     ])
                                                 diffs)))
                                  | Error _ -> Error (unknown_error ())))))))

(* --- dispatch --- *)


(* Push watcher session lookup + automation prompt admission over
   this context's store, registered for the gap handlers. *)
let register_gap_hooks ctx =
  Server_gap.set_push_session_lookup Server_gap.default_state
    (fun session_id ->
      match Session_store.get ctx.store session_id with
      | None -> None
      | Some session ->
          let history = Session.history session in
          let last_assistant =
            List.fold_left
              (fun acc message ->
                match message with
                | Message.Assistant _ -> Some message
                | _ -> acc)
              None history
          in
          Some
            {
              Push_sender.id = session.Session.id;
              parent_id = session.Session.parentID;
              title = Option.value session.Session.title ~default:"";
              directory = session.Session.location.directory;
              last_text =
                Option.map Message.text_of last_assistant;
              last_message_id = Option.map Message.id last_assistant;
              background = [];
              subagent_running = false;
            });
  Server_gap.set_automation_prompt Server_gap.default_state
    (fun automation run_number prompt target ->
      let automation_id =
        Option.value
          (match Json.find "id" automation with
           | Some (Json.String id) -> Some id
           | _ -> None)
          ~default:""
      in
      let message_id =
        "msg_" ^ automation_id ^ "_" ^ string_of_int run_number
      in
      let admit session =
        let metadata =
          Json.Object
            [
              ( "source",
                Json.Object
                  [
                    ("type", Json.String "automation");
                    ("id", Json.String automation_id);
                    ( "name",
                      Json.String
                        (Option.value
                           (match Json.find "name" automation with
                            | Some (Json.String name) -> Some name
                            | _ -> None)
                           ~default:"") );
                    ("run", Json.Number (string_of_int run_number));
                  ] );
            ]
        in
        publish_enqueued ctx
          (Session_deep.admit ctx.deep
             ~session_id:session.Session.id ~id:message_id
             ~kind:"synthetic"
             ~payload:
               (Json.Object
                  [
                    ("text", Json.String prompt);
                    ("metadata", metadata);
                  ])
             ~delivery:"steer"
             ~admitted_after:(Session.count session));
        Ok ("fired", None, Some message_id)
      in
      match target with
      | Json.Object fields -> (
          match
            ( List.assoc_opt "session" fields,
              List.assoc_opt "subagent" fields )
          with
          | Some (Json.String session_id), _ -> (
              match Session_store.get ctx.store session_id with
              | None ->
                  Error
                    ("Automation target session no longer exists: "
                    ^ session_id)
              | Some session ->
                  (* automation.ts promptTarget: requireOpen(target);
                     archived targets stay admissible. *)
                  if not (Codemode_agents_wire.require_open session) then
                    Error
                      ("Session is closed and read-only: " ^ session_id)
                  else admit session)
          | _, Some (Json.String agent) -> (
              let owner_id =
                match Json.find "sessionID" automation with
                | Some (Json.String id) -> Some id
                | _ -> None
              in
              match
                Option.bind owner_id (Session_store.get ctx.store)
              with
              | None ->
                  Error
                    "The session that created this automation no                      longer exists"
              | Some owner ->
                  let child_id =
                    "ses_" ^ automation_id ^ "_"
                    ^ string_of_int run_number
                  in
                  let model =
                    Option.bind
                      (match List.assoc_opt "model" fields with
                       | Some (Json.String model) -> Some model
                       | _ -> None)
                      (fun model ->
                        try Some (Message.parse_model_ref model)
                        with _ -> None)
                  in
                  (match
                     Session_store.create ctx.store ~id:child_id
                       ~parentID:owner.Session.id
                       ~projectID:owner.Session.projectID ~agent
                       ?model ~location:owner.Session.location ()
                   with
                   | Ok child -> admit child
                   | Error _ ->
                       Error
                         "Automation subagent session could not be                           created"))
          | _ -> Error "automation prompt target is required")
      | _ -> Error "automation prompt target is required")


(* --- payload schema validation (Effect HttpApi decode wording) ---
   Field-level decode failures answer before the handler runs (except
   session-location middleware routes, gated by the caller):
   {"_tag":"InvalidRequestError","message":"Expected <type>\n  at
   [\"field\"]","kind":"Payload"} / "Missing key\n  at [\"field\"]".
   Schema.optional fields accept null and report "<type> | null" on a
   type mismatch (an enum's wrong string reports just "<type>");
   optional() helper fields reject null and report plain "<type>".
   Verified against the v2.5.1 serve binary endpoint by endpoint. *)

let pv_segs segs = String.concat "" (List.map (fun s -> "[" ^ s ^ "]") segs)
let pv_k name = Printf.sprintf "%S" name

let pv_expected expected segs =
  Some
    (payload_error
       (Printf.sprintf "Expected %s\n  at %s" expected (pv_segs segs)))

let pv_missing segs =
  Some (payload_error ("Missing key\n  at " ^ pv_segs segs))

let pv_first checks = List.find_map (fun check -> check) checks

let pv_suffix null_ok expected =
  if null_ok then expected ^ " | null" else expected

let pv_req_string ?(expected = "string") ?(prefix = []) payload name =
  match Json.find name payload with
  | None -> pv_missing (prefix @ [ pv_k name ])
  | Some (Json.String _) -> None
  | Some _ -> pv_expected expected (prefix @ [ pv_k name ])

let pv_opt_string ?(expected = "string") ?(null_ok = false) ?(prefix = [])
    ?starts_with payload name =
  match Json.find name payload with
  | None -> None
  | Some Json.Null when null_ok -> None
  | Some (Json.String value) -> (
      match starts_with with
      | Some start
        when not
               (String.length value >= String.length start
               && String.sub value 0 (String.length start) = start) ->
          pv_expected
            (Printf.sprintf "a string starting with %S" start)
            (prefix @ [ pv_k name ])
      | _ -> None)
  | Some _ -> pv_expected (pv_suffix null_ok expected) (prefix @ [ pv_k name ])

let pv_req_bool ?(expected = "boolean") payload name =
  match Json.find name payload with
  | None -> pv_missing [ pv_k name ]
  | Some (Json.Bool _) -> None
  | Some _ -> pv_expected expected [ pv_k name ]

let pv_opt_bool ?(expected = "boolean") ?(null_ok = false) ?(prefix = [])
    payload name =
  match Json.find name payload with
  | None -> None
  | Some Json.Null when null_ok -> None
  | Some (Json.Bool _) -> None
  | Some _ -> pv_expected (pv_suffix null_ok expected) (prefix @ [ pv_k name ])

let pv_req_number ?(expected = "number") ?(prefix = []) payload name =
  match Json.find name payload with
  | None -> pv_missing (prefix @ [ pv_k name ])
  | Some (Json.Number _) -> None
  | Some _ -> pv_expected expected (prefix @ [ pv_k name ])

let pv_opt_number ?(expected = "number") ?(null_ok = false) payload name =
  match Json.find name payload with
  | None -> None
  | Some Json.Null when null_ok -> None
  | Some (Json.Number _) -> None
  | Some _ -> pv_expected (pv_suffix null_ok expected) [ pv_k name ]

let pv_req_enum ~expected values payload name =
  match Json.find name payload with
  | None -> pv_missing [ pv_k name ]
  | Some (Json.String value) when List.mem value values -> None
  | Some _ -> pv_expected expected [ pv_k name ]

let pv_opt_enum ~expected ?(null_ok = false) ?(prefix = []) values payload
    name =
  match Json.find name payload with
  | None -> None
  | Some Json.Null when null_ok -> None
  | Some (Json.String value) when List.mem value values -> None
  | Some (Json.String _) -> pv_expected expected (prefix @ [ pv_k name ])
  | Some _ -> pv_expected (pv_suffix null_ok expected) (prefix @ [ pv_k name ])

let pv_req_object ?(expected = "object") payload name =
  match Json.find name payload with
  | None -> pv_missing [ pv_k name ]
  | Some (Json.Object _) -> None
  | Some _ -> pv_expected expected [ pv_k name ]

let pv_opt_object ?(expected = "object") ?(null_ok = false) ?(prefix = [])
    payload name =
  match Json.find name payload with
  | None -> None
  | Some Json.Null when null_ok -> None
  | Some (Json.Object _) -> None
  | Some _ -> pv_expected (pv_suffix null_ok expected) (prefix @ [ pv_k name ])


(* Deep union members (schema/prompt.ts, prompt-input.ts, form.ts):
   a valid tag/type selects the variant and nested field failures
   report at their own path; an invalid tag reports the union name
   at the member. Wording probed against v2.5.1. *)

let pv_mention at item =
  match Json.find "mention" item with
  | None -> None
  | Some (Json.Object _ as mention) ->
      pv_first
        [ pv_req_number ~prefix:(at @ [ pv_k "mention" ]) mention "start";
          pv_req_number ~prefix:(at @ [ pv_k "mention" ]) mention "end";
          pv_req_string ~prefix:(at @ [ pv_k "mention" ]) mention "text" ]
  | Some _ -> pv_expected "Prompt.Mention" (at @ [ pv_k "mention" ])

let pv_file_source at item =
  match Json.find "source" item with
  | None -> None
  | Some (Json.Object _ as source) -> (
      match Json.find "type" source with
      | Some (Json.String "inline") -> None
      | Some (Json.String "uri") ->
          pv_req_string ~prefix:(at @ [ pv_k "source" ]) source "uri"
      | _ -> pv_expected "Prompt.FileSource" (at @ [ pv_k "source" ]))
  | Some _ -> pv_expected "Prompt.FileSource" (at @ [ pv_k "source" ])

let pv_nonneg_int at item name =
  match Json.find name item with
  | None -> None
  | Some (Json.Number text) -> (
      match float_of_string_opt text with
      | Some value when value <> Float.floor value ->
          pv_expected "an integer" (at @ [ pv_k name ])
      | Some value when value < 0. ->
          pv_expected "a value greater than or equal to 0" (at @ [ pv_k name ])
      | _ -> None)
  | Some _ -> pv_expected "number" (at @ [ pv_k name ])

let pv_form_options ~required at item =
  match Json.find "options" item with
  | None -> if required then pv_missing (at @ [ pv_k "options" ]) else None
  | Some (Json.Array options) ->
      List.find_map
        (fun (index, option) ->
          let oat = at @ [ pv_k "options"; string_of_int index ] in
          match option with
          | Json.Object _ ->
              pv_first
                [ pv_req_string ~prefix:oat option "value";
                  pv_req_string ~prefix:oat option "label";
                  pv_opt_string ~prefix:oat option "description" ]
          | _ -> pv_expected "Form.Option" oat)
        (List.mapi (fun index option -> (index, option)) options)
  | Some _ -> pv_expected "array" (at @ [ pv_k "options" ])

let pv_form_when at item =
  match Json.find "when" item with
  | None -> None
  | Some (Json.Array conditions) ->
      List.find_map
        (fun (index, condition) ->
          let wat = at @ [ pv_k "when"; string_of_int index ] in
          match condition with
          | Json.Object _ ->
              pv_first
                [ pv_req_string ~prefix:wat condition "key";
                  (match Json.find "op" condition with
                   | None -> pv_missing (wat @ [ pv_k "op" ])
                   | Some (Json.String ("eq" | "neq")) -> None
                   | Some _ ->
                       pv_expected "\"eq\" | \"neq\"" (wat @ [ pv_k "op" ]));
                  (match Json.find "value" condition with
                   | None -> pv_missing (wat @ [ pv_k "value" ])
                   | Some (Json.String _ | Json.Number _ | Json.Bool _) -> None
                   | Some _ ->
                       pv_expected
                         "string | number | \"Infinity\" | \"-Infinity\" | \"NaN\" | boolean"
                         (wat @ [ pv_k "value" ])) ]
          | _ -> pv_expected "Form.When" wat)
        (List.mapi (fun index condition -> (index, condition)) conditions)
  | Some _ -> pv_expected "array" (at @ [ pv_k "when" ])

let pv_form_field at item =
  match Json.find "type" item with
  | Some
      (Json.String
         (("string" | "number" | "integer" | "boolean" | "multiselect"
          | "external") as type_)) ->
      let base =
        if type_ = "external" then
          [ pv_req_string ~prefix:at item "key";
            pv_req_string ~prefix:at item "url";
            pv_opt_string ~prefix:at item "title";
            pv_opt_string ~prefix:at item "description" ]
        else
          [ pv_req_string ~prefix:at item "key";
            pv_opt_string ~prefix:at item "title";
            pv_opt_string ~prefix:at item "description";
            pv_opt_bool ~prefix:at item "required";
            pv_opt_bool ~prefix:at item "hidden";
            pv_form_when at item ]
      in
      let variant =
        match type_ with
        | "string" ->
            [ pv_opt_enum
                ~expected:"\"email\" | \"uri\" | \"date\" | \"date-time\""
                ~prefix:at [ "email"; "uri"; "date"; "date-time" ] item
                "format";
              pv_nonneg_int at item "minLength";
              pv_nonneg_int at item "maxLength";
              pv_opt_string ~prefix:at item "pattern";
              pv_opt_string ~prefix:at item "placeholder";
              pv_opt_string ~prefix:at item "default";
              pv_form_options ~required:false at item;
              pv_opt_bool ~prefix:at item "custom" ]
        | "number" | "integer" ->
            let number_field name =
              match Json.find name item with
              | None | Some (Json.Number _) -> None
              | Some _ ->
                  pv_expected "\"Infinity\" | \"-Infinity\" | \"NaN\""
                    (at @ [ pv_k name ])
            in
            [ number_field "minimum"; number_field "maximum";
              number_field "default" ]
        | "boolean" -> [ pv_opt_bool ~prefix:at item "default" ]
        | "multiselect" ->
            [ pv_form_options ~required:true at item;
              pv_nonneg_int at item "minItems";
              pv_nonneg_int at item "maxItems";
              pv_opt_bool ~prefix:at item "custom";
              (match Json.find "default" item with
               | None -> None
               | Some (Json.Array values) ->
                   List.find_map
                     (fun (index, value) ->
                       match value with
                       | Json.String _ -> None
                       | _ ->
                           pv_expected "string"
                             (at @ [ pv_k "default"; string_of_int index ]))
                     (List.mapi (fun index value -> (index, value)) values)
               | Some _ -> pv_expected "array" (at @ [ pv_k "default" ])) ]
        | _ -> []
      in
      pv_first (base @ variant)
  | _ -> pv_expected "Form.Field" at

(* Array field; [elem] names the element schema for non-object
   elements, [elem_string] requires string elements. *)
let pv_array ?(expected = "array") ?elem ?(elem_string = false)
    ?(required = false) ?(null_ok = false) ?(prefix = []) payload name =
  match Json.find name payload with
  | None -> if required then pv_missing (prefix @ [ pv_k name ]) else None
  | Some Json.Null when null_ok -> None
  | Some (Json.Array items) ->
      List.find_map
        (fun (index, item) ->
          let at = prefix @ [ pv_k name; string_of_int index ] in
          if elem_string then
            match item with
            | Json.String _ -> None
            | _ -> pv_expected "string" at
          else
            match (elem, item) with
            | Some elem, Json.Object _ -> (
                match elem with
                | "PromptInput.FileAttachment" ->
                    pv_first
                      [ pv_req_string ~prefix:at item "uri";
                        pv_file_source at item;
                        pv_opt_string ~prefix:at item "name";
                        pv_opt_string ~prefix:at item "description";
                        pv_mention at item ]
                | "Prompt.AgentAttachment" ->
                    pv_first
                      [ pv_req_string ~prefix:at item "name";
                        pv_mention at item ]
                | "PromptInput.SkillAttachment" ->
                    pv_first
                      [ pv_req_string ~expected:"Skill.ID" ~prefix:at item
                          "id";
                        pv_mention at item ]
                | "Form.Field" -> pv_form_field at item
                | "Permission.Rule" ->
                    pv_first
                      [ pv_req_string ~prefix:at item "action";
                        pv_req_string ~prefix:at item "resource";
                        pv_opt_enum ~expected:"Permission.Effect" ~prefix:at
                          [ "allow"; "deny"; "ask" ] item "effect";
                        (match Json.find "effect" item with
                         | None -> pv_missing (at @ [ pv_k "effect" ])
                         | Some _ -> None) ]
                | _ -> None)
            | Some elem, _ -> pv_expected elem at
            | None, _ -> None)
        (List.mapi (fun index item -> (index, item)) items)
  | Some _ -> pv_expected (pv_suffix null_ok expected) (prefix @ [ pv_k name ])

(* Record<string,string> field (environment variables, pty env). *)
let pv_record ?(required = false) payload name =
  match Json.find name payload with
  | None -> if required then pv_missing [ pv_k name ] else None
  | Some (Json.Object fields) ->
      List.find_map
        (fun (key, value) ->
          match value with
          | Json.String _ -> None
          | _ -> pv_expected "string" [ pv_k name; pv_k key ])
        fields
  | Some _ -> pv_expected "object" [ pv_k name ]

(* Model.Ref: {id, providerID, variant?}, all plain strings nested. *)
let pv_model ?(required = false) ?(null_ok = false) payload name =
  match Json.find name payload with
  | None -> if required then pv_missing [ pv_k name ] else None
  | Some Json.Null when null_ok -> None
  | Some (Json.Object _ as model) ->
      pv_first
        [ pv_req_string ~prefix:[ pv_k name ] model "id";
          pv_req_string ~expected:"Provider.ID" ~prefix:[ pv_k name ] model
            "providerID";
          pv_opt_string ~prefix:[ pv_k name ] model "variant" ]
  | Some _ ->
      pv_expected (pv_suffix null_ok "Model.Ref") [ pv_k name ]

(* Location.PublicRef: {directory: AbsolutePath, ...}. *)
let pv_location ?(required = false) ?(null_ok = false) payload name =
  match Json.find name payload with
  | None -> if required then pv_missing [ pv_k name ] else None
  | Some Json.Null when null_ok -> None
  | Some (Json.Object _ as location) ->
      pv_req_string ~expected:"AbsolutePath" ~prefix:[ pv_k name ] location
        "directory"
  | Some _ ->
      pv_expected (pv_suffix null_ok "Location.PublicRef") [ pv_k name ]

let pv_delivery ?(required = false) payload =
  if required then
    pv_req_enum ~expected:"Session.Inbox.Delivery" [ "steer"; "queue" ]
      payload "delivery"
  else
    pv_opt_enum ~expected:"Session.Inbox.Delivery" ~null_ok:true
      [ "steer"; "queue" ] payload "delivery"

(* Parse the request body for validation; [None] payload means the
   body itself failed decode and the response is ready. *)
let pv_payload (request : Http_server.request) =
  if Http_server.trim request.body = "" then
    (None, Some (payload_error "Expected object"))
  else
  match parse_body request with
  | Ok payload -> (Some payload, None)
  | Error response -> (None, Some response)

let pv_permissions payload =
  pv_array ~expected:"Permission.Ruleset" ~elem:"Permission.Rule"
    ~null_ok:true payload "permissions"

let pv_prompt_attachments payload =
  [ pv_array ~elem:"PromptInput.FileAttachment" payload "files";
    pv_array ~elem:"Prompt.AgentAttachment" payload "agents";
    pv_array ~elem:"PromptInput.SkillAttachment" payload "skills" ]

(* Payload decode table for the operations this module owns, in
   schema field order. [None] = operation has no payload schema
   checked here (or the payload decoded cleanly). *)
let pv_validate operation (request : Http_server.request) =
  let q name = Http_server.query_param request name in
  let q_error message = Some (kind_error "Query" message) in
  let q_dup name =
    if List.length (List.filter (fun (n, _) -> n = name) request.query) > 1
    then q_error (Printf.sprintf "Expected string\n  at [%S]" name)
    else None
  in
  let q_enum name expected values =
    match q name with
    | None -> None
    | Some value when List.mem value values -> None
    | Some _ ->
        q_error (Printf.sprintf "Expected %s\n  at [%S]" expected name)
  in
  let q_bool name =
    q_enum name "\"true\" | \"false\"" [ "true"; "false" ]
  in
  let q_int_range name ~min ~max =
    match q name with
    | None -> None
    | Some raw -> (
        match Http_server.js_number_of_string raw with
        | Some value when value = Float.floor value && Float.is_finite value ->
            if value < float_of_int min then
              q_error
                (Printf.sprintf
                   "Expected a value greater than or equal to %d\n  at [%S]"
                   min name)
            else if value > float_of_int max then
              q_error
                (Printf.sprintf
                   "Expected a value less than or equal to %d\n  at [%S]"
                   max name)
            else None
        | _ ->
            q_error (Printf.sprintf "Expected an integer\n  at [%S]" name))
  in
  let q_prefix name prefix =
    match q name with
    | None -> None
    | Some value
      when String.length value >= String.length prefix
           && String.sub value 0 (String.length prefix) = prefix -> None
    | Some _ ->
        q_error
          (Printf.sprintf "Expected a string starting with %S\n  at [%S]"
             prefix name)
  in
  let with_payload checks =
    match pv_payload request with
    | None, error -> error
    | Some payload, _ -> pv_first (checks payload)
  in
  match operation with
  | "session.create" ->
      with_payload (fun p ->
          [ pv_opt_string ~expected:"Session.ID" ~null_ok:true ~starts_with:"ses" p
              "id";
            pv_opt_string ~expected:"Session.ID" ~null_ok:true ~starts_with:"ses" p
              "parentID";
            pv_opt_string ~null_ok:true p "title";
            pv_opt_string ~expected:"Agent.ID" ~null_ok:true p "agent";
            pv_model ~null_ok:true p "model";
            pv_location ~null_ok:true p "location";
            pv_opt_object ~expected:"Session.Metadata" ~null_ok:true p
              "metadata";
            pv_permissions p ])
  | "session.update" ->
      with_payload (fun p ->
          [ pv_opt_string ~null_ok:true p "title";
            pv_opt_object ~expected:"Session.Metadata" ~null_ok:true p
              "metadata";
            pv_permissions p;
            pv_opt_bool ~null_ok:true p "archived" ])
  | "session.fork" ->
      with_payload (fun p ->
          [ pv_opt_string ~expected:"Session.Message.ID" ~null_ok:true
              ~starts_with:"msg_" p
              "before" ])
  | "session.switchAgent" ->
      with_payload (fun p -> [ pv_req_string ~expected:"Agent.ID" p "agent" ])
  | "session.switchModel" ->
      with_payload (fun p -> [ pv_model ~required:true p "model" ])
  | "session.move" ->
      with_payload (fun p ->
          [ pv_req_string ~expected:"AbsolutePath" p "directory";
            pv_delivery p ])
  | "session.prompt" ->
      with_payload (fun p ->
          [ pv_opt_string ~expected:"Session.Message.ID" ~null_ok:true
              ~starts_with:"msg_" p
              "id";
            pv_req_string p "text" ]
          @ pv_prompt_attachments p
          @ [ pv_opt_object p "metadata"; pv_delivery p;
              pv_opt_bool ~null_ok:true p "resume" ])
  | "session.command" ->
      with_payload (fun p ->
          [ pv_req_string p "name"; pv_req_string p "text" ]
          @ pv_prompt_attachments p @ [ pv_delivery p ])
  | "experimental.session.skill" ->
      with_payload (fun p ->
          [ pv_req_string ~expected:"Skill.ID" p "id";
            pv_opt_bool ~null_ok:true p "resume" ])
  | "session.synthetic" ->
      with_payload (fun p ->
          [ pv_opt_string ~expected:"Session.Message.ID" ~null_ok:true
              ~starts_with:"msg_" p
              "id";
            pv_req_string p "text";
            pv_opt_string ~null_ok:true p "description";
            pv_opt_object p "metadata"; pv_delivery p;
            pv_opt_bool ~null_ok:true p "resume" ])
  | "session.shell" ->
      with_payload (fun p ->
          [ pv_opt_string ~expected:"Session.Message.ID" ~null_ok:true
              ~starts_with:"msg_" p
              "id";
            pv_req_string p "command" ])
  | "session.compact" ->
      with_payload (fun p ->
          [ pv_opt_string ~expected:"Session.Message.ID" ~null_ok:true
              ~starts_with:"msg_" p
              "id";
            pv_delivery p ])
  | "session.revert.stage" ->
      with_payload (fun p ->
          [ pv_req_string ~expected:"Session.Message.ID" p "messageID";
            pv_opt_bool ~null_ok:true p "files" ])
  | "session.inbox.update" ->
      with_payload (fun p -> [ pv_delivery ~required:true p ])
  | "session.form.create" ->
      with_payload (fun p ->
          [ pv_opt_string ~expected:"Form.ID" ~null_ok:true ~starts_with:"frm_" p "id";
            pv_req_string p "title";
            pv_opt_object ~expected:"Form.Metadata" p "metadata";
            (match Json.find "fields" p with
             | Some (Json.Array []) ->
                 pv_missing [ pv_k "fields"; "0" ]
             | _ ->
                 pv_array ~expected:"Form.Fields" ~elem:"Form.Field"
                   ~required:true p "fields") ])
  | "session.form.reply" ->
      with_payload (fun p ->
          [ pv_req_object ~expected:"Form.Answer" p "answer" ])
  | "session.permission.create" ->
      with_payload (fun p ->
          [ pv_opt_string ~expected:"Permission.ID" ~null_ok:true ~starts_with:"per" p "id";
            pv_req_string p "action";
            pv_array ~required:true ~elem_string:true p "resources";
            pv_array ~elem_string:true p "save";
            pv_opt_object p "metadata";
            (match Json.find "source" p with
             | None -> None
             | Some (Json.Object _ as source)
               when Json.find "type" source = Some (Json.String "tool") ->
                 pv_first
                   [ pv_req_string ~prefix:[ pv_k "source" ] source
                       "messageID";
                     pv_req_string ~prefix:[ pv_k "source" ] source "id" ]
             | Some _ -> pv_expected "Permission.Source" [ pv_k "source" ]);
            pv_opt_string ~expected:"Agent.ID" ~null_ok:true p "agent" ])
  | "session.permission.reply" ->
      with_payload (fun p ->
          [ pv_req_enum ~expected:"Permission.Reply"
              [ "once"; "always"; "reject" ] p "decision";
            pv_opt_string ~null_ok:true p "message" ])
  | "session.environment" ->
      with_payload (fun p -> [ pv_record ~required:true p "variables" ])
  | "session.view" ->
      with_payload (fun p -> [ pv_req_number p "idle" ])
  | "session.generate" ->
      (* v2.5.1 payload is {prompt} only: files/skills/model/history/
         system/output are excess keys and stripped, not decoded
         (probed: files:[1] reaches the model, no Payload error). *)
      with_payload (fun p -> [ pv_req_string p "prompt" ])
  | "experimental.session.import" ->
      with_payload (fun p ->
          [ (match Json.find "info" p with
             | None -> pv_missing [ pv_k "info" ]
             | Some (Json.Object _ as info) ->
                 pv_first
                   [ (match Json.find "id" info with
                      | None -> pv_missing [ pv_k "info"; pv_k "id" ]
                      | Some (Json.String id)
                        when String.length id >= 3
                             && String.sub id 0 3 = "ses" ->
                          None
                      | Some (Json.String _) ->
                          pv_expected "a string starting with \"ses\""
                            [ pv_k "info"; pv_k "id" ]
                      | Some _ ->
                          pv_expected "Session.ID" [ pv_k "info"; pv_k "id" ]);
                     pv_req_string ~prefix:[ pv_k "info" ] info "projectID" ]
             | Some _ -> pv_expected "Session.Info" [ pv_k "info" ]);
            (match Json.find "messages" p with
             | Some (Json.Array items) ->
                 List.find_map
                   (fun (index, item) ->
                     let at = [ pv_k "messages"; string_of_int index ] in
                     match item with
                     | Json.Object _ -> (
                         (* Message union decode: no type tag reports
                            the union; a tagged message reports its
                            id field (dual-serve v2.5.1, par118). *)
                         match Json.find "type" item with
                         | Some (Json.String _) -> (
                             match Json.find "id" item with
                             | None -> pv_missing (at @ [ pv_k "id" ])
                             | Some (Json.String id)
                               when String.length id >= 4
                                    && String.sub id 0 4 = "msg_" ->
                                 None
                             | Some (Json.String _) ->
                                 pv_expected
                                   "a string starting with \"msg_\""
                                   (at @ [ pv_k "id" ])
                             | Some _ ->
                                 pv_expected "Session.Message.ID"
                                   (at @ [ pv_k "id" ]))
                         | _ -> pv_expected "Session.Message.Info" at)
                     | _ -> pv_expected "Session.Message.Info" at)
                   (List.mapi (fun i x -> (i, x)) items)
             | _ -> pv_array ~required:true p "messages");
            pv_location ~null_ok:true p "location" ])
  | "experimental.session.instructions.entry.put" ->
      with_payload (fun p ->
          [ (match Json.find "value" p with
             | None -> pv_missing [ pv_k "value" ]
             | Some _ -> None) ])
  | "worktree.create" ->
      with_payload (fun p ->
          [ pv_req_string ~expected:"Project.ID" p "projectID";
            pv_opt_string ~expected:"AbsolutePath" p "from";
            (match Json.find "branch" p with
             | None -> None
             | Some (Json.String branch)
               when String.trim branch <> "" -> None
             | Some (Json.String _) ->
                 pv_expected "a non-empty string" [ pv_k "branch" ]
             | Some _ -> pv_expected "string" [ pv_k "branch" ]);
            pv_opt_string ~expected:"AbsolutePath" p "directory";
            pv_opt_string p "name" ])
  | "worktree.remove" ->
      with_payload (fun p ->
          [ pv_req_string ~expected:"Project.ID" p "projectID";
            pv_req_string ~expected:"AbsolutePath" p "directory";
            pv_req_bool p "force" ])
  | "worktree.refresh" ->
      with_payload (fun p ->
          [ pv_req_string ~expected:"Project.ID" p "projectID" ])
  | "experimental.session.asset" ->
      pv_first
        [
          (request.query
           |> List.filter (fun (name, _) -> name = "type")
           |> List.find_map (fun (_, value) ->
                  if
                    List.mem value
                      [ "image"; "video"; "audio"; "document" ]
                  then None
                  else
                    q_error
                      "Expected \"image\" | \"video\" | \"audio\" | \
                       \"document\"\n  at [\"type\"]"));
          q_enum "order" "\"asc\" | \"desc\"" [ "asc"; "desc" ];
          q_bool "counts";
          q_bool "distinct";
          q_enum "source"
            "\"user\" | \"tool\" | \"generated\" | \"reply\" | \
             \"written\""
            [ "user"; "tool"; "generated"; "reply"; "written" ];
          q_prefix "messageID" "msg_";
          q_int_range "limit" ~min:1 ~max:max_int;
          (match q "cursor" with
           | None -> None
           | Some cursor ->
               let valid =
                 match String.split_on_char '.' cursor with
                 | [ a; b ] ->
                     a <> "" && b <> ""
                     && String.for_all
                          (fun c -> c >= '0' && c <= '9')
                          (a ^ b)
                 | _ -> false
               in
               if valid then None
               else
                 q_error
                   "Expected a string matching the RegExp ^\\d+\\.\\d+$\n\
                   \  at [\"cursor\"]");
        ]
  | "experimental.session.contextUsage" ->
      pv_first
        [ q_int_range "topItems" ~min:1 ~max:50; q_bool "includeText" ]
  | "experimental.session.contextRaw" -> q_bool "includePrompt"
  | "experimental.session.log" ->
      pv_first [ q_int_range "after" ~min:0 ~max:max_int; q_bool "follow" ]
  | "session.diff" ->
      pv_first
        [
          q_prefix "from" "msg_";
          q_prefix "to" "msg_";
          q_int_range "context" ~min:0 ~max:max_int;
        ]
  | "experimental.session.stats" ->
      (* from/to are Number()-parsed in the handler; a non-number
         becomes NaN and defects there (500), not a Query rejection. *)
      q_enum "tools" "\"none\" | \"summary\" | \"detail\""
        [ "none"; "summary"; "detail" ]
  | "plugin.gui" -> q_dup "id"
  | "worktree.list" -> q_dup "projectID"
  | "fs.list" -> q_dup "path"
  | "debug.heapDump" -> q_dup "directory"
  | "vcs.init" -> q_dup "provider"
  | _ -> None

(* Session-location middleware routes decode the payload only after
   the session resolves; the rest decode first. *)
let pv_middleware_operation = function
  | "session.prompt" | "session.command" | "experimental.session.skill"
  | "session.shell" | "session.revert.stage" | "session.generate"
  | "session.form.create" | "session.form.reply"
  | "session.permission.create" | "session.permission.reply" -> true
  | _ -> false

let handler ctx (request : Http_server.request) (route : Protocol.route)
    params =
  match ctx.config_defect with
  | Some _ when route.operation <> "server.info" -> Some (defect_error ())
  | _ ->
  register_gap_hooks ctx;
  (match
     match Http_server.query_param request "location[directory]" with
     | Some directory when directory <> "" -> Some directory
     | _ -> (
         match Http_server.header request "x-opencode-directory" with
         | Some directory when directory <> "" ->
             Some (Http_server.percent_decode directory)
         | _ -> None)
   with
   | Some directory
     when (try Sys.is_directory directory with Sys_error _ -> false) ->
       ignore (Server_gap.opened_locations Server_gap.default_state);
       Server_gap.record_location Server_gap.default_state directory
   | _ -> ());
  (* Params decode (Effect HttpApi): branded ID schemas reject
     before the handler runs, kind "Params". Patterns probed
     against the v2.5.1 binary. *)
  let param_pattern_error =
    let starts prefix value =
      String.length value >= String.length prefix
      && String.sub value 0 (String.length prefix) = prefix
    in
    let hex c =
      (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')
    in
    let alnum c =
      (c >= '0' && c <= '9') || (c >= 'a' && c <= 'z')
      || (c >= 'A' && c <= 'Z')
    in
    let check name expected valid =
      match param params name with
      | Some value when not (valid value) ->
          Some
            (kind_error "Params"
               (Printf.sprintf "Expected %s\n  at [%S]" expected name))
      | _ -> None
    in
    let prefix_check name prefix =
      check name
        (Printf.sprintf "a string starting with %S" prefix)
        (starts prefix)
    in
    let id_regex prefix =
      let pattern =
        Printf.sprintf "^%s_[0-9a-f]{12}[0-9A-Za-z]{14}$" prefix
      in
      ( Printf.sprintf "a string matching the RegExp %s" pattern,
        fun value ->
          String.length value = String.length prefix + 27
          && starts (prefix ^ "_") value
          && String.for_all hex
               (String.sub value (String.length prefix + 1) 12)
          && String.for_all alnum
               (String.sub value (String.length prefix + 13) 14) )
    in
    let blob_expected, blob_valid = id_regex "blob" in
    let video_expected, video_valid = id_regex "video" in
    List.find_map
      (fun check -> check)
      [ prefix_check "requestID" "per";
        prefix_check "formID" "frm_";
        prefix_check "inboxID" "msg_";
        prefix_check "messageID" "msg_";
        prefix_check "ptyID" "pty";
        prefix_check "automationID" "aut_";
        prefix_check "artifactID" "art_";
        (if
           starts "shell." route.operation
         then prefix_check "id" "sh_"
         else None);
        check "blobID" blob_expected blob_valid;
        (if route.operation = "experimental.generate.video.get" then
           check "id" video_expected video_valid
         else None);
        check "hash"
          "a string matching the RegExp ^[0-9a-f]{64}$"
          (fun value ->
            String.length value = 64 && String.for_all hex value);
        check "deviceID"
          "a string matching the RegExp \
           ^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$"
          (fun value ->
            String.length value = 36
            && List.for_all
                 (fun i -> value.[i] = '-')
                 [ 8; 13; 18; 23 ]
            && String.for_all
                 (fun c -> c = '-' || hex c)
                 value) ]
  in
  (* Query decode for required query keys / enums. *)
  let query_pattern_error =
    let missing name =
      match Http_server.query_param request name with
      | None ->
          Some
            (kind_error "Query"
               (Printf.sprintf "Missing key\n  at [%S]" name))
      | Some _ -> None
    in
    match route.operation with
    | "fs.find" -> missing "query"
    | "plugin.gui" -> missing "id"
    | "worktree.list" -> missing "projectID"
    | "vcs.diff" -> (
        match Http_server.query_param request "mode" with
        | None -> missing "mode"
        | Some ("working" | "branch" | "committed") -> None
        | Some _ ->
            Some (kind_error "Query" "Expected Vcs.Mode\n  at [\"mode\"]"))
    | _ -> None
  in
  let pv_error =
    let inbox_param_error =
      match (route.operation, param params "inboxID") with
      | ("session.inbox.update" | "session.inbox.cancel"), Some inbox_id
        when not
               (String.length inbox_id >= 4
               && String.sub inbox_id 0 4 = "msg_") ->
          Some
            (Http_server.json_response ~status:400
               (Json.Object
                  [ ("_tag", Json.String "InvalidRequestError");
                    ( "message",
                      Json.String
                        "Expected a string starting with \"msg_\"\n  at [\"inboxID\"]" );
                    ("kind", Json.String "Params") ]))
      | _ -> None
    in
    let session_param_error =
      match param params "sessionID" with
      | Some session_id
        when not
               (String.length session_id >= 3
               && String.sub session_id 0 3 = "ses") ->
          Some
            (if
               List.mem route.operation
                 [
                   "session.prompt";
                   "session.command";
                   "session.skill";
                   "session.shell";
                   "session.generate";
                   "session.form.list";
                   "session.form.create";
                   "session.form.get";
                   "session.form.reply";
                   "session.form.cancel";
                   "session.permission.create";
                   "session.permission.get";
                   "session.permission.reply";
                   "session.revert.stage";
                   "session.revert.clear";
                 ]
             then
               invalid_request ~field:"sessionID" "Invalid session ID"
             else
               Http_server.json_response ~status:400
                 (Json.Object
                    [ ("_tag", Json.String "InvalidRequestError");
                      ( "message",
                        Json.String
                          "Expected a string starting with \"ses\"\n  at [\"sessionID\"]" );
                      ("kind", Json.String "Params") ]))
      | _ -> None
    in
    match session_param_error with
    | Some _ as error -> error
    | None -> (
    match param_pattern_error with
    | Some _ as error -> error
    | None -> (
    match query_pattern_error with
    | Some _ as error -> error
    | None -> (
    match inbox_param_error with
    | Some _ as error -> error
    | None ->
        if pv_middleware_operation route.operation then
          match param params "sessionID" with
          | Some session_id
            when Session_store.get ctx.store session_id = None ->
              (* session-location middleware resolves before payload
                 decode (handlers/session.ts middleware). *)
              Some (session_not_found session_id)
          | _ -> pv_validate route.operation request
        else pv_validate route.operation request)))
  in
  match pv_error with
  | Some response -> Some response
  | None ->
  let result =
    match route.operation with
    | "server.info" -> Some (server_info ctx)
    | "session.list" -> Some (session_list ctx request)
    | "session.create" -> Some (session_create ctx request)
    | "session.get" -> Some (session_get ctx params)
    | "session.remove" -> Some (session_remove ctx params)
    | "session.update" -> Some (session_update ctx request params)
    | "session.switchAgent" ->
        Some (session_switch_agent ctx request params)
    | "session.switchModel" ->
        Some (session_switch_model ctx request params)
    | "session.prompt" -> Some (session_prompt ctx request params)
    | "session.messages" -> Some (session_messages ctx request params)
    | "session.message" -> Some (session_message ctx params)
    | "session.active" ->
        Some
          (Ok
             (data_response
                (Json.Object
                   (List.map
                      (fun id ->
                        ( id,
                          Json.Object
                            [ ("type", Json.String "running") ] ))
                      (List.sort_uniq String.compare
                         (Session_execution.active ()
                          @ Session_deep.active_sessions ctx.deep))))))
    | "session.interrupt" -> (
        match Http_server.query_param request "resume" with
        | Some ("true" | "false") | None ->
            Some
              (with_session ctx params (fun session_id _ ->
                   let interrupted =
                     Session_execution.interrupt session_id
                     || Session_deep.is_active ctx.deep session_id
                   in
                   if interrupted then begin
                     ignore (Session_execution.interrupt session_id);
                     Session_execution.settle_asks session_id
                   end;
                   Ok
                     (Http_server.json_response
                        (Json.Object
                           [ ("interrupted", Json.Bool interrupted) ]))))
        | Some _ ->
            Some
              (Error
                 (kind_error "Query"
                    "Expected \"true\" | \"false\"\n  at [\"resume\"]")))
    | "session.fork" -> Some (session_fork ctx request params)
    | "session.move" -> Some (session_move ctx request params)
    | "session.compact" -> Some (session_compact ctx request params)
    | "session.revert.stage" ->
        Some (session_revert_stage ctx request params)
    | "session.revert.clear" -> Some (session_revert_clear ctx params)
    | "session.revert.commit" -> Some (session_revert_commit ctx params)
    | "session.inbox.list" -> Some (session_inbox_list ctx params)
    | "session.inbox.cancel" -> Some (session_inbox_cancel ctx params)
    | "session.inbox.update" ->
        Some (session_inbox_update ctx request params)
    | "session.form.list" -> Some (session_form_list ctx params)
    | "session.form.create" ->
        Some (session_form_create ctx request params)
    | "session.form.get" -> Some (session_form_get ctx params)
    | "session.form.reply" -> Some (session_form_reply ctx request params)
    | "session.form.cancel" ->
        Some (session_form_cancel ctx request params)
    | "session.permission.create" ->
        Some (session_permission_create ctx request params)
    | "session.permission.list" -> Some (session_permission_list ctx params)
    | "session.permission.get" -> Some (session_permission_get ctx params)
    | "session.permission.reply" ->
        Some (session_permission_reply ctx request params)
    | "session.command" -> Some (session_command ctx request params)
    | "experimental.session.skill" ->
        Some (session_skill ctx request params)
    | "session.synthetic" -> Some (session_synthetic ctx request params)
    | "session.shell" -> Some (session_shell ctx request params)
    | "experimental.session.wait" -> Some (session_wait ctx params)
    | "session.background" -> Some (session_background ctx params)
    | "session.environment" ->
        Some (session_environment ctx request params)
    | "session.view" -> Some (session_view ctx request params)
    | "session.context" -> Some (session_context ctx params)
    | "experimental.session.contextUsage" ->
        Some (session_context_usage ctx request params)
    | "experimental.session.contextRaw" ->
        Some (session_context_raw ctx params)
    | "experimental.session.asset" ->
        Some (session_asset ctx request params)
    | "experimental.session.log" -> Some (session_log ctx request params)
    | "experimental.session.stats" -> Some (session_stats ctx request)
    | "experimental.session.instructions.entry.list" ->
        Some (session_instructions_list ctx params)
    | "experimental.session.instructions.entry.put" ->
        Some (session_instructions_put ctx request params)
    | "experimental.session.instructions.entry.remove" ->
        Some (session_instructions_remove ctx params)
    | "session.generate" -> Some (session_generate ctx request params)
    | "experimental.session.import" -> Some (session_import ctx request)
    | "experimental.session.export" ->
        Some (session_export ctx request params)
    | "session.diff" -> Some (session_diff ctx request params)
    | "form.list" -> Some (form_list ctx)
    | "model.list" -> Some (model_list ctx request)
    | "model.default" -> Some (model_default ctx)
    | "provider.list" -> Some (provider_list ctx)
    | "provider.get" -> Some (provider_get ctx params)
    | "agent.list" -> Some (agent_list ctx request)
    | "agent.get" -> Some (agent_get ctx params)
    | "config.get" -> Some (config_get ctx)
    | "worktree.list" | "worktree.create" | "worktree.remove"
    | "worktree.refresh" -> (
        match ctx.worktree with
        | Some wiring -> (
            match Worktree_wire.handle wiring request route with
            | Some response -> Some (Ok response)
            | None -> None)
        | None -> None)
    | _ -> None
  in
  match result with
  | None -> Server_gap.default_handler request route params
  | Some (Ok response) -> Some response
  | Some (Error response) -> Some response
