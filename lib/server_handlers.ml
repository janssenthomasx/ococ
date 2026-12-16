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

type context = {
  store : Session_store.t;
  directory : string;
  project_id : string;
  version : string;
  urls : string list;
  tmp : string;
  hostname : string option;
  models : Json.t list;
  default_model : Json.t option;
  providers : Json.t list;
  agents : Json.t list;
  config_entries : Json.t list;
  worktree : Worktree_wire.wiring option;
  deep : Session_deep.state;
}

let make_context ?(directory = Sys.getcwd ()) ?(project_id = "")
    ?(version = "unknown") ?(urls = []) ?(tmp = "/tmp/opencode") ?hostname
    ?(models = []) ?default_model ?(providers = []) ?(agents = [])
    ?(config_entries = []) ?worktree ?(deep = Session_deep.make_state ())
    store =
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
    agents;
    config_entries;
    worktree;
    deep;
  }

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

let no_content = { Http_server.status = 204; headers = []; body = "" }

let error tag fields message =
  let status = Option.value (Protocol.error_status tag) ~default:500 in
  Http_server.json_response ~status
    (Json.Object
       (("_tag", Json.String tag) :: fields
       @ [ ("message", Json.String message) ]))

let session_not_found session_id =
  error "SessionNotFoundError"
    [ ("sessionID", Json.String session_id) ]
    ("Session not found: " ^ session_id)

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

let invalid_request ?field message =
  error "InvalidRequestError"
    (match field with
     | Some field -> [ ("field", Json.String field) ]
     | None -> [])
    message

let invalid_cursor message = error "InvalidCursorError" [] message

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
    | Ok _ -> Error (invalid_request "Request body must be a JSON object")
    | Error parse_error ->
        Error (invalid_request (Json.error_to_string parse_error))

let string_field payload name =
  match Json.find name payload with
  | None -> Ok None
  | Some (Json.String value) -> Ok (Some value)
  | Some _ -> Error (invalid_request ~field:name (name ^ " must be a string"))

let model_ref_field payload =
  match Json.find "model" payload with
  | None -> Ok None
  | Some (Json.Object _ as model) -> (
      match (Json.find "id" model, Json.find "providerID" model) with
      | Some (Json.String id), Some (Json.String providerID) ->
          let variant =
            match Json.find "variant" model with
            | Some (Json.String variant) -> Some variant
            | _ -> None
          in
          Ok (Some { Message.id; providerID; variant })
      | _ ->
          Error
            (invalid_request ~field:"model"
               "model must have id and providerID"))
  | Some _ ->
      Error (invalid_request ~field:"model" "model must be an object")

let ( let* ) = Result.bind

let default_location ctx =
  {
    Session_deep.directory = ctx.directory;
    workspace_id = None;
    project_id = ctx.project_id;
    subpath = None;
  }

let location_of ctx session =
  Option.value
    (Session_deep.location_of ctx.deep (Session.id session))
    ~default:(default_location ctx)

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
         | Some subpath -> [ ("subpath", Json.String subpath) ]
         | None -> [])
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
      Json.Object (fields @ extra)
  | other -> other

let param params name = List.assoc_opt name params

let query_int (request : Http_server.request) name =
  match Http_server.query_param request name with
  | None -> Ok None
  | Some raw -> (
      match int_of_string_opt raw with
      | Some value -> Ok (Some value)
      | None ->
          Error (invalid_request ~field:name (name ^ " must be an integer")))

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
    @ (match cursor.project with
       | Some project -> [ ("project", Json.String project) ]
       | None -> [])
    @ (match cursor.subpath with
       | Some subpath -> [ ("subpath", Json.String subpath) ]
       | None -> [])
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

let list_cursor_parse raw =
  match base64url_decode raw with
  | None -> Error "Invalid cursor"
  | Some text -> (
      match Json.parse text with
      | Error _ -> Error "Invalid cursor"
      | Ok json -> (
          let anchor = Json.find "anchor" json in
          match anchor with
          | Some anchor -> (
              match
                ( Json.find "id" anchor,
                  Json.find "time" anchor,
                  Json.find "direction" anchor )
              with
              | Some (Json.String id), Some time, Some (Json.String direction)
                when direction = "previous" || direction = "next" -> (
                  match Json.as_float time with
                  | Some anchor_time ->
                      let order =
                        match Json.find "order" json with
                        | Some (Json.String ("asc" | "desc" as order)) ->
                            Some order
                        | _ -> None
                      in
                      Ok
                        {
                          search =
                            (match Json.find "search" json with
                             | Some (Json.String s) -> Some s
                             | _ -> None);
                          order;
                          parent_id =
                            (match Json.find "parentID" json with
                             | Some (Json.String "null") -> Some None
                             | Some (Json.String parent) -> Some (Some parent)
                             | _ -> None);
                          archived =
                            (match Json.find "archived" json with
                             | Some (Json.String "true") -> Some true
                             | Some (Json.String "false") -> Some false
                             | _ -> None);
                          directory =
                            (match Json.find "directory" json with
                             | Some (Json.String s) -> Some s
                             | _ -> None);
                          project =
                            (match Json.find "project" json with
                             | Some (Json.String s) -> Some s
                             | _ -> None);
                          subpath =
                            (match Json.find "subpath" json with
                             | Some (Json.String s) -> Some s
                             | _ -> None);
                          anchor_id = id;
                          anchor_time;
                          anchor_direction = direction;
                        }
                  | None -> Error "Invalid cursor")
              | _ -> Error "Invalid cursor")
          | None -> Error "Invalid cursor"))

(* --- session list --- *)

let session_list ctx request =
  let order =
    match Http_server.query_param request "order" with
    | None | Some "desc" -> Ok Session_store.Desc
    | Some "asc" -> Ok Session_store.Asc
    | Some _ ->
        Error (invalid_request ~field:"order" "order must be asc or desc")
  in
  let* order = order in
  let* limit = query_int request "limit" in
  let limit = Option.value limit ~default:50 in
  if limit < 1 then
    Error (invalid_request ~field:"limit" "limit must be a positive integer")
  else
    let parent =
      match Http_server.query_param request "parentID" with
      | None -> Session_store.All
      | Some "null" -> Session_store.Root
      | Some parent_id -> Session_store.Parent parent_id
    in
    let search = Http_server.query_param request "search" in
    (* Cursor carries the anchor; other filters still apply here,
       unlike the original where the cursor carries its filters. *)
    let anchor =
      match Http_server.query_param request "cursor" with
      | None -> Ok None
      | Some raw -> (
          match base64url_decode raw with
          | Some text -> (
              match Json.parse text with
              | Ok json -> (
                  match
                    ( Json.find "anchor" json |> Option.map (Json.find "id")
                      |> Option.join,
                      Json.find "anchor" json
                      |> Option.map (Json.find "direction")
                      |> Option.join )
                  with
                  | Some (Json.String id), Some (Json.String direction) ->
                      Ok (Some (id, direction))
                  | _ -> Error (invalid_cursor "Invalid cursor"))
              | Error _ -> Error (invalid_cursor "Invalid cursor"))
          | None -> Error (invalid_cursor "Invalid cursor"))
    in
    let* anchor = anchor in
    let all =
      Session_store.list ctx.store ~order ~parent ?search ~limit:max_int ()
    in
    let window =
      match anchor with
      | None -> all
      | Some (id, direction) ->
          let rec drop = function
            | [] -> []
            | session :: rest ->
                if Session.id session = id then
                  if direction = "next" then rest else all
                else drop rest
          in
          drop all
    in
    let page = Session_store.take limit window in
    let cursor direction session =
      list_cursor_make
        {
          search;
          order =
            Some (match order with Session_store.Asc -> "asc" | Desc -> "desc");
          parent_id = None;
          archived = None;
          directory = None;
          project = None;
          subpath = None;
          anchor_id = Session.id session;
          anchor_time = Int64.to_float session.Session.time_updated;
          anchor_direction = direction;
        }
    in
    let cursor_fields =
      (match page with
       | first :: _ -> [ ("previous", Json.String (cursor "previous" first)) ]
       | [] -> [])
      @
      match List.rev page with
      | last :: _ when List.length window > limit ->
          [ ("next", Json.String (cursor "next" last)) ]
      | _ -> []
    in
    Ok
      (Http_server.json_response
         (Json.Object
            [
              ("data", Json.Array (List.map (info_json ctx) page));
              ("cursor", Json.Object cursor_fields);
            ]))

(* --- session create / get / remove / update --- *)

let session_create ctx request =
  let* payload = parse_body request in
  let* id = string_field payload "id" in
  let* parentID = string_field payload "parentID" in
  let* title = string_field payload "title" in
  let* agent = string_field payload "agent" in
  let* model = model_ref_field payload in
  match
    Session_store.create ctx.store ?id ?parentID ?agent ?model ?title ()
  with
  | Ok session -> Ok (data_response (info_json ctx session))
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
      match Session_store.remove ctx.store session_id with
      | Ok () -> Ok no_content
      | Error (Session_store.Not_found id) -> Error (session_not_found id))

let session_update ctx request params =
  with_session ctx params (fun _ session ->
      let* payload = parse_body request in
      let* title = string_field payload "title" in
      (match title with
       | Some title when title <> "" ->
           session.Session.title <- Some title;
           Session.touch session
       | _ -> ());
      Ok no_content)

let session_switch_agent ctx request params =
  with_session ctx params (fun _ session ->
      let* payload = parse_body request in
      let* agent = string_field payload "agent" in
      match agent with
      | Some agent ->
          session.Session.agent <- Some agent;
          Session.touch session;
          Ok no_content
      | None ->
          Error (invalid_request ~field:"agent" "agent is required"))

let session_switch_model ctx request params =
  with_session ctx params (fun _ session ->
      let* payload = parse_body request in
      let* model = model_ref_field payload in
      match model with
      | Some model ->
          session.Session.model <- Some model;
          Session.touch session;
          Ok no_content
      | None ->
          Error (invalid_request ~field:"model" "model is required"))

(* --- prompt admission --- *)

let find_message_owner ctx message_id =
  Session_store.list ctx.store ~limit:max_int ()
  |> List.find_map (fun session ->
         Session.history session
         |> List.find_opt (fun message -> Message.id message = message_id)
         |> Option.map (fun message -> (Session.id session, message)))

let session_prompt ctx request params =
  with_session ctx params (fun session_id session ->
      let* payload = parse_body request in
      let* id = string_field payload "id" in
      let* text = string_field payload "text" in
      let* delivery = string_field payload "delivery" in
      let delivery = Option.value delivery ~default:"steer" in
      if delivery <> "steer" && delivery <> "queue" then
        Error
          (invalid_request ~field:"delivery"
             "delivery must be steer or queue")
      else
        match text with
        | None -> Error (invalid_request ~field:"text" "text is required")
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
                  match Json.find "skills" payload with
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
                          Message.id =
                            Option.value id
                              ~default:(Message.create_id ());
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
                  @ (match Json.find "skills" payload with
                     | Some value -> [ ("skills", value) ]
                     | None -> [])
                  @
                  match Json.find "metadata" payload with
                  | Some value -> [ ("metadata", value) ]
                  | None -> []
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
                  Ok (data_response (Session_deep.inbox_item_json item))
                else begin
                  ignore (Session.add_message session message);
                  Ok
                  (data_response
                     (Json.Object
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
                        ]))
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
          Error (invalid_request ~field:"order" "order must be asc or desc")
        else
          let* limit = query_int request "limit" in
          let limit = Option.value limit ~default:50 in
          if limit < 1 || limit > 200 then
            Error
              (invalid_request ~field:"limit"
                 "limit must be between 1 and 200")
          else
            let order =
              if order_name = "asc" then Session_store.Asc
              else Session_store.Desc
            in
            let type_ = Http_server.query_param request "type" in
            match
              Session_store.messages ctx.store session_id ~order ?type_ ()
            with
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
                                let len = List.length before in
                                if len <= limit then before
                                else
                                  List.filteri
                                    (fun i _ -> i >= len - limit)
                                    before
                            else drop rest
                      in
                      drop all
                in
                let page =
                  match decoded with
                  | Some (_, _, "previous") -> window
                  | _ -> Session_store.take limit window
                in
                let cursor_fields =
                  (match page with
                   | first :: _ ->
                       [
                         ( "previous",
                           Json.String
                             (message_cursor_encode first order_name
                                "previous") );
                       ]
                   | [] -> [])
                  @
                  match List.rev page with
                  | last :: _ ->
                      [
                        ( "next",
                          Json.String
                            (message_cursor_encode last order_name "next") );
                      ]
                  | [] -> []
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
                                     (Message_json.to_json message))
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
                      (Message_json.to_json message)))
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
          Json.Object [ ("persistentPty", Json.Bool false) ] );
      ]
  in
  Ok (Http_server.json_response (Json.Object fields))

let model_list ctx request =
  let types =
    request.Http_server.query
    |> List.filter_map (fun (name, value) ->
           if name = "types" then Some value else None)
    |> List.concat_map (String.split_on_char ',')
  in
  let wanted model =
    let type_ =
      match Json.find "type" model with
      | Some (Json.String type_) -> Some type_
      | _ -> None
    in
    match types with
    | [] -> type_ = None || type_ = Some "chat"
    | _ -> (
        match type_ with
        | Some type_ -> List.mem type_ types
        | None -> false)
  in
  Ok (location_response ctx (Json.Array (List.filter wanted ctx.models)))

let model_default ctx =
  Ok
    (location_response ctx
       (Option.value ctx.default_model ~default:Json.Null))

let find_by_id items id =
  List.find_opt
    (fun item -> Json.find "id" item = Some (Json.String id))
    items

let provider_list ctx =
  Ok (location_response ctx (Json.Array ctx.providers))

let provider_get ctx params =
  match param params "providerID" with
  | None -> Error (invalid_request "providerID is required")
  | Some provider_id -> (
      match find_by_id ctx.providers provider_id with
      | Some provider -> Ok (location_response ctx provider)
      | None ->
          Error
            (error "ProviderNotFoundError"
               [ ("providerID", Json.String provider_id) ]
               ("Provider not found: " ^ provider_id)))

let agent_list ctx = Ok (location_response ctx (Json.Array ctx.agents))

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
                  ignore
                    (Session_deep.admit ctx.deep ~session_id:id
                       ~id:(Message.create_id ()) ~kind:"move"
                       ~payload:(Session_deep.move_payload destination)
                       ~delivery ~admitted_after:(Session.count sess));
                Session_store.children ctx.store id
                |> List.iter (fun child ->
                       let child_location = location_of ctx child in
                       if child_location.directory = here.directory then
                         move_one (Session.id child) child)
              in
              move_one session_id session;
              Ok no_content))

let session_compact ctx request params =
  with_session ctx params (fun session_id session ->
      let* payload = parse_body request in
      let* id = string_field payload "id" in
      let* delivery = delivery_field payload in
      (* A staged revert commits before compaction admission. *)
      ignore (Session_deep.commit_revert ctx.deep ctx.store ~session_id);
      let input_id = Option.value id ~default:(Message.create_id ()) in
      let conflict () =
        Error
          (error "ConflictError"
             [ ("resource", Json.String input_id) ]
             ("Compaction input ID conflicts with an existing durable \
               record: " ^ input_id))
      in
      match Session_deep.find_inbox ctx.deep input_id with
      | Some item when item.Session_deep.kind = "compaction" && item.session_id = session_id
        ->
          Ok (data_response (Session_deep.inbox_item_json item))
      | Some _ -> conflict ()
      | None -> (
          match find_message_owner ctx input_id with
          | Some _ -> conflict ()
          | None -> (
              (* One pending compaction per session: a second request
                 returns the pending item. *)
              match
                Session_deep.inbox_list ctx.deep session_id
                |> List.find_opt (fun (item : Session_deep.inbox_item) -> item.kind = "compaction")
              with
              | Some pending ->
                  Ok (data_response (Session_deep.inbox_item_json pending))
              | None ->
                  let item =
                    Session_deep.admit ctx.deep ~session_id ~id:input_id
                      ~kind:"compaction" ~payload:(Json.Object []) ~delivery
                      ~admitted_after:(Session.count session)
                  in
                  Ok (data_response (Session_deep.inbox_item_json item)))))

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
          with
          | Ok revert ->
              Ok (data_response (Session_deep.revert_json revert))
          | Error Session_deep.Revert_busy -> Error (session_busy session_id)
          | Error (Session_deep.Revert_message_not_found message_id) ->
              Error (message_not_found session_id message_id)))

let session_revert_clear ctx params =
  with_session ctx params (fun session_id _ ->
      match Session_deep.clear_revert ctx.deep ctx.store ~session_id with
      | Ok () -> Ok no_content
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
  let session_id = Option.value (param params "sessionID") ~default:"" in
  Ok
    (data_response
       (Json.Array
          (List.map Session_deep.form_info_json
             (Session_deep.form_list ctx.deep ~session_id ()))))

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
  match Session_deep.form_get ctx.deep form_id with
  | Some entry when entry.Session_deep.session_id = session_id -> Ok (form_id, entry)
  | _ -> Error (form_not_found form_id)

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

(* --- dispatch --- *)

let handler ctx (request : Http_server.request) (route : Protocol.route)
    params =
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
                      (Session_deep.active_sessions ctx.deep)))))
    | "session.interrupt" ->
        Some
          (with_session ctx params (fun session_id _ ->
               let interrupted = Session_deep.is_active ctx.deep session_id in
               if interrupted then
                 Session_deep.mark_active ctx.deep session_id false;
               Ok
                 (Http_server.json_response
                    (Json.Object
                       [ ("interrupted", Json.Bool interrupted) ]))))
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
    | "form.list" -> Some (form_list ctx)
    | "model.list" -> Some (model_list ctx request)
    | "model.default" -> Some (model_default ctx)
    | "provider.list" -> Some (provider_list ctx)
    | "provider.get" -> Some (provider_get ctx params)
    | "agent.list" -> Some (agent_list ctx)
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
