(* Media routes: generate / voice / space, 1:1 semantic replica of
   opencode packages/server/src/handlers/{generate,voice,space}.ts
   over packages/core/src/{generate,voice}.ts,
   packages/server/src/space-store.ts + core/src/space.ts, and
   packages/ai/src/experimental/realtime.ts.

   Space is a real store here (rows, revisions, tombstones, epoch,
   sync pages, subscribe catch-up + live delivery to attached event
   streams). With [attach_db] rows persist in the [space] table
   (core/src/space.ts SpaceRows: meta rows for the epoch and each
   space's floor live in the empty space, revision 0), reloaded on
   attach so cursors and revisions survive a restart. Generate and voice run through injected ops: the
   handler layer owns payload validation, model-ref checks, error
   mapping and envelopes exactly like the original; the ops are the
   seam where cli feeds the runner / catalog / credentials (the
   original Generate.Service / Voice.Service). Default ops answer
   with the original unavailable wording instead of inventing
   results. *)

(* --- envelopes / errors (same shapes as Server_gap) --- *)

let json ?status value = Http_server.json_response ?status value
let data value = json (Json.Object [ ("data", value) ])
let no_content = { Http_server.status = 204; headers = []; body = "" }

(* TaggedError encode order: protocol/errors.ts field order. *)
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

let unavailable ?service message =
  error "ServiceUnavailableError"
    (match service with
     | Some service -> [ ("service", Json.String service) ]
     | None -> [])
    message

(* Payload decode failures: message first, then kind:"Payload". *)
let payload_error message =
  json ~status:400
    (Json.Object
       [ ("_tag", Json.String "InvalidRequestError");
         ("message", Json.String message);
         ("kind", Json.String "Payload") ])

let parse_body (request : Http_server.request) =
  let body = Http_server.trim request.body in
  if body = "" then Ok (Json.Object [])
  else
    match Json.parse body with
    | Ok (Json.Object _ as value) -> Ok value
    | Ok _ -> Error (payload_error "Expected object")
    | Error _ -> Error (payload_error "Expected a valid JSON body")

let string_field payload name =
  match Json.find name payload with
  | Some (Json.String value) -> Some value
  | _ -> None

let now_ms () = int_of_float (Unix.gettimeofday () *. 1000.)

let random_uuid () =
  let hex = "0123456789abcdef" in
  let buf = Buffer.create 36 in
  for i = 0 to 35 do
    match i with
    | 8 | 13 | 18 | 23 -> Buffer.add_char buf '-'
    | 14 -> Buffer.add_char buf '4'
    | 19 -> Buffer.add_char buf hex.[8 + Random.int 4]
    | _ -> Buffer.add_char buf hex.[Random.int 16]
  done;
  Buffer.contents buf

let create_event_id () = "evt_" ^ Message.Identifier.ascending ()

(* ================= space (space-store.ts + core/space.ts) ================= *)

let space_batch_size = 500
let space_max_changes = 1024
let space_max_spaces = 100
let space_max_value_bytes = 1024 * 1024
let space_tombstone_limit = 10_000
let space_purge_interval = 64

type space_row = { stored : string option; revision : int }

type space_stream = {
  send : Json.t -> unit;
  covered : (string, int) Hashtbl.t;
}

type space_state = {
  db : Sqlite_store.t option ref;
  mutable epoch : string;
  rows : (string * string, space_row) Hashtbl.t;
  heads : (string, int) Hashtbl.t;
  floors : (string, int) Hashtbl.t;
  deletes_since_purge : (string, int) Hashtbl.t;
  streams : (string, space_stream) Hashtbl.t;
  mutable listeners : (Json.t -> unit) list;
}

let make_space_state () =
  {
    db = ref None;
    epoch = random_uuid ();
    rows = Hashtbl.create 64;
    heads = Hashtbl.create 16;
    floors = Hashtbl.create 16;
    deletes_since_purge = Hashtbl.create 16;
    streams = Hashtbl.create 8;
    listeners = [];
  }

let space_head state space =
  Option.value (Hashtbl.find_opt state.heads space) ~default:0

let space_floor state space =
  Option.value (Hashtbl.find_opt state.floors space) ~default:0

(* --- persistence (core/src/space.ts SpaceRows) --- *)

let space_meta = ""

let space_floor_key space = "floor:" ^ space

let space_persist state script =
  match !(state.db) with
  | None -> ()
  | Some db -> ignore (Sqlite_store.exec db script)

let space_persist_epoch state =
  space_persist state
    ("INSERT INTO space (space, key, value, revision) VALUES ("
    ^ String.concat ", "
        [
          Sqlite_store.sql_text space_meta;
          Sqlite_store.sql_text "epoch";
          Sqlite_store.sql_text state.epoch;
          "0";
        ]
    ^ ") ON CONFLICT(space, key) DO UPDATE SET value = excluded.value;")

(* SpaceRows.epoch + row/floor reload: the stored epoch wins (created
   once, then kept); a database that cannot be read keeps this
   process's epoch, so cursors only fall back to snapshots. Attach
   before serving, as the original layer reads the epoch at startup. *)
let space_attach_db state db =
  state.db := Some db;
  (match
     Sqlite_store.exec db
       ("INSERT INTO space (space, key, value, revision) VALUES ("
       ^ String.concat ", "
           [
             Sqlite_store.sql_text space_meta;
             Sqlite_store.sql_text "epoch";
             Sqlite_store.sql_text state.epoch;
             "0";
           ]
       ^ ") ON CONFLICT(space, key) DO NOTHING;")
   with
   | Ok _ -> (
       match
         Sqlite_store.query_one db [ "value" ]
           ("FROM space WHERE space = " ^ Sqlite_store.sql_text space_meta
           ^ " AND key = " ^ Sqlite_store.sql_text "epoch")
       with
       | Ok (Some [ Some epoch ]) -> state.epoch <- epoch
       | _ -> ())
   | Error _ -> ());
  (match
     Sqlite_store.query db [ "key"; "value" ]
       ("FROM space WHERE space = " ^ Sqlite_store.sql_text space_meta)
   with
   | Ok rows ->
       List.iter
         (function
           | [ Some key; Some value ]
             when String.length key > 6 && String.sub key 0 6 = "floor:" -> (
               match int_of_string_opt value with
               | Some floor ->
                   Hashtbl.replace state.floors
                     (String.sub key 6 (String.length key - 6))
                     floor
               | None -> ())
           | _ -> ())
         rows
   | Error _ -> ());
  match
    Sqlite_store.query db [ "space"; "key"; "value"; "revision" ]
      ("FROM space WHERE space <> " ^ Sqlite_store.sql_text space_meta
      ^ " ORDER BY space, revision")
  with
  | Ok rows ->
      List.iter
        (function
          | [ Some space; Some key; value; Some revision ] -> (
              match int_of_string_opt revision with
              | Some revision ->
                  Hashtbl.replace state.rows (space, key)
                    { stored = value; revision };
                  if revision > space_head state space then
                    Hashtbl.replace state.heads space revision
              | None -> ())
          | _ -> ())
        rows
  | Error _ -> ()


let space_event ~type_ data =
  Json.Object
    [
      ("id", Json.String (create_event_id ()));
      ("created", Json.Number (string_of_int (now_ms ())));
      ("type", Json.String type_);
      ("data", data);
    ]

let space_change_event space key (row : space_row) =
  match row.stored with
  | Some value ->
      space_event ~type_:"experimental.space.updated"
        (Json.Object
           [
             ("space", Json.String space);
             ("key", Json.String key);
             ("value", Json.String value);
             ("revision", Json.Number (string_of_int row.revision));
           ])
  | None ->
      space_event ~type_:"experimental.space.deleted"
        (Json.Object
           [
             ("space", Json.String space);
             ("key", Json.String key);
             ("revision", Json.Number (string_of_int row.revision));
           ])

let space_resync_event space =
  space_event ~type_:"experimental.space.resync"
    (Json.Object [ ("space", Json.String space) ])

(* SpaceRows.purge: drop oldest tombstones past the limit, raise the
   floor to the highest purged revision. *)
let space_purge state space =
  let tombstones =
    Hashtbl.fold
      (fun (sp, key) row acc ->
        if sp = space && row.stored = None then (key, row.revision) :: acc
        else acc)
      state.rows []
    |> List.sort (fun (_, a) (_, b) -> compare a b)
  in
  let stored = List.length tombstones in
  if stored > space_tombstone_limit then begin
    let purged = List.filteri (fun i _ -> i < stored - space_tombstone_limit) tombstones in
    List.iter (fun (key, _) -> Hashtbl.remove state.rows (space, key)) purged;
    match List.rev purged with
    | (_, highest) :: _ ->
        Hashtbl.replace state.floors space highest;
        space_persist state
          ("DELETE FROM space WHERE space = " ^ Sqlite_store.sql_text space
          ^ " AND value IS NULL AND revision <= " ^ string_of_int highest
          ^ "; INSERT INTO space (space, key, value, revision) VALUES ("
          ^ String.concat ", "
              [
                Sqlite_store.sql_text space_meta;
                Sqlite_store.sql_text (space_floor_key space);
                Sqlite_store.sql_text (string_of_int highest);
                "0";
              ]
          ^ ") ON CONFLICT(space, key) DO UPDATE SET value = \
             excluded.value;")
    | [] -> ()
  end

type space_change = { space : string; key : string; value : string option }

(* SpaceRows.write + SpaceStore.write: apply in order, each change
   that changes a row takes the space's next revision; listeners and
   subscribed streams hear them in revision order before return. *)
let space_write state changes =
  let written = ref [] in
  List.iter
    (fun change ->
      let existing = Hashtbl.find_opt state.rows (change.space, change.key) in
      match (change.value, existing) with
      | None, (None | Some { stored = None; _ }) -> ()
      | _ ->
          let revision = space_head state change.space + 1 in
          Hashtbl.replace state.heads change.space revision;
          let row = { stored = change.value; revision } in
          Hashtbl.replace state.rows (change.space, change.key) row;
          written := (change.space, change.key, row) :: !written)
    changes;
  let written = List.rev !written in
  (* SpaceRows.write commits in one transaction before listeners and
     streams hear the changes. *)
  (match !(state.db) with
   | None -> ()
   | Some db ->
       let script =
         "BEGIN IMMEDIATE;\n"
         ^ String.concat "\n"
             (List.map
                (fun (space, key, row) ->
                  "INSERT INTO space (space, key, value, revision) VALUES ("
                  ^ String.concat ", "
                      [
                        Sqlite_store.sql_text space;
                        Sqlite_store.sql_text key;
                        Sqlite_store.sql_text_opt row.stored;
                        string_of_int row.revision;
                      ]
                  ^ ") ON CONFLICT(space, key) DO UPDATE SET value = "
                  ^ "excluded.value, revision = excluded.revision;")
                written)
         ^ "\nCOMMIT;"
       in
       ignore (Sqlite_store.exec db script));
  (* tombstone purge checks, PurgeInterval cadence per space *)
  let delete_counts =
    List.fold_left
      (fun acc (space, _, (row : space_row)) ->
        if row.stored = None then
          (space, Option.value (List.assoc_opt space acc) ~default:0 + 1)
          :: List.remove_assoc space acc
        else acc)
      [] written
  in
  List.iter
    (fun (space, count) ->
      let since =
        Option.value (Hashtbl.find_opt state.deletes_since_purge space)
          ~default:(space_purge_interval - 1)
        + count
      in
      if since < space_purge_interval then
        Hashtbl.replace state.deletes_since_purge space since
      else begin
        space_purge state space;
        Hashtbl.replace state.deletes_since_purge space 0
      end)
    delete_counts;
  List.iter
    (fun (space, key, row) ->
      let event = space_change_event space key row in
      List.iter (fun listener -> listener event) state.listeners;
      Hashtbl.iter
        (fun _ stream ->
          match Hashtbl.find_opt stream.covered space with
          | Some covered when row.revision > covered -> stream.send event
          | _ -> ())
        state.streams)
    written;
  let order =
    List.fold_left
      (fun acc change ->
        if List.mem change.space acc then acc else acc @ [ change.space ])
      [] changes
  in
  List.map
    (fun space ->
      let revision =
        match
          List.find_opt (fun (sp, _, _) -> sp = space) (List.rev written)
        with
        | Some (_, _, row) -> row.revision
        | None -> space_head state space
      in
      (space, revision, state.epoch ^ "." ^ string_of_int revision))
    order

let space_rows_of state space =
  Hashtbl.fold
    (fun (sp, key) row acc ->
      if sp = space then (key, row) :: acc else acc)
    state.rows []
  |> List.sort (fun (_, a) (_, b) -> compare a.revision b.revision)

(* Cursor: epoch.revision[.head]; another epoch or unparsable is
   unusable (space-store parse). *)
let space_parse_cursor state cursor =
  let prefix = state.epoch ^ "." in
  let lp = String.length prefix in
  if String.length cursor <= lp || String.sub cursor 0 lp <> prefix then None
  else
    let parts =
      String.split_on_char '.'
        (String.sub cursor lp (String.length cursor - lp))
    in
    let digits s =
      s <> ""
      && String.for_all (fun c -> c >= '0' && c <= '9') s
    in
    match parts with
    | [ since ] when digits since -> Some (int_of_string since, None)
    | [ since; head ] when digits since && digits head ->
        Some (int_of_string since, Some (int_of_string head))
    | _ -> None

(* SpaceStore.page: delta when the cursor is usable and every
   deletion after it is still held, else snapshot. *)
let space_page state space cursor limit =
  let head = space_head state space in
  let position =
    match cursor with
    | None -> None
    | Some cursor -> space_parse_cursor state cursor
  in
  let rows = space_rows_of state space in
  let entries kept =
    List.filter_map
      (fun (key, row) ->
        Option.map
          (fun value ->
            Json.Object
              [ ("key", Json.String key); ("value", Json.String value) ])
          row.stored)
      kept
  in
  let page_json ~type_ ~revision ~kept ~deleted ~next =
    Json.Object
      ([
         ("type", Json.String type_);
         ("space", Json.String space);
         ("epoch", Json.String state.epoch);
         ("revision", Json.Number (string_of_int revision));
         ("entries", Json.Array (entries kept));
       ]
      @ (match deleted with
         | Some deleted ->
             [
               ( "deleted",
                 Json.Array (List.map (fun k -> Json.String k) deleted) );
             ]
         | None -> [])
      @ [
          ( "cursor",
            Json.String (state.epoch ^ "." ^ string_of_int revision) );
        ]
      @
      match next with
      | Some next -> [ ("next", Json.String next) ]
      | None -> [])
  in
  let take limit rows =
    let rec go n acc = function
      | [] -> (List.rev acc, false)
      | row :: rest ->
          if n <= 0 then (List.rev acc, true) else go (n - 1) (row :: acc) rest
    in
    go limit [] rows
  in
  match position with
  | Some (since, None)
    when head >= since && space_floor state space <= since ->
      let delta =
        List.filter (fun (_, row) -> row.revision > since) rows
      in
      let kept, more = take limit delta in
      let revision =
        match List.rev kept with
        | (_, row) :: _ -> row.revision
        | [] -> since
      in
      let deleted =
        List.filter_map
          (fun (key, row) -> if row.stored = None then Some key else None)
          kept
      in
      ( page_json ~type_:"delta" ~revision ~kept ~deleted:(Some deleted)
          ~next:
            (if more then
               Some (state.epoch ^ "." ^ string_of_int revision)
             else None),
        List.length kept )
  | _ ->
      let since, until =
        match position with
        | Some (since, Some head_cursor)
          when since <= head_cursor && head >= head_cursor ->
            (since, head_cursor)
        | _ -> (0, head)
      in
      let live =
        List.filter
          (fun (_, row) ->
            row.stored <> None && row.revision > since
            && row.revision <= until)
          rows
      in
      let kept, more = take limit live in
      let revision =
        if more then
          match List.rev kept with
          | (_, row) :: _ -> row.revision
          | [] -> since
        else until
      in
      let next =
        if more then
          Some
            (Printf.sprintf "%s.%d.%d" state.epoch revision until)
        else if head > until then
          Some (state.epoch ^ "." ^ string_of_int until)
        else None
      in
      ( page_json ~type_:"snapshot" ~revision ~kept ~deleted:None ~next,
        List.length kept )

let space_sync state requests =
  let budget = ref space_batch_size in
  let pages = ref [] in
  List.iter
    (fun (space, cursor) ->
      if !budget > 0 then begin
        let page, used = space_page state space cursor !budget in
        budget := !budget - used;
        pages := page :: !pages
      end)
    requests;
  List.rev !pages

let space_attach state stream send =
  Hashtbl.replace state.streams stream
    { send; covered = Hashtbl.create 8 }

let space_detach state stream = Hashtbl.remove state.streams stream

(* SpaceStore.subscribe catch-up: budget across spaces, resync when
   the changes do not fit or the cursor is unusable. *)
let space_subscribe state stream requests =
  match Hashtbl.find_opt state.streams stream with
  | None -> false
  | Some attached ->
      let budget = ref space_batch_size in
      List.iter
        (fun (space, cursor) ->
          let position = space_parse_cursor state cursor in
          let head = space_head state space in
          let resync read =
            budget := max 0 (!budget - read);
            Hashtbl.replace attached.covered space 0;
            attached.send (space_resync_event space)
          in
          match position with
          | Some (since, None)
            when !budget > 0 && head >= since
                 && space_floor state space <= since ->
              let delta =
                List.filter
                  (fun (_, row) -> row.revision > since)
                  (space_rows_of state space)
              in
              if List.length delta > !budget then
                resync (List.length delta)
              else begin
                budget := !budget - List.length delta;
                let covered =
                  match List.rev delta with
                  | (_, row) :: _ -> row.revision
                  | [] -> since
                in
                Hashtbl.replace attached.covered space covered;
                List.iter
                  (fun (key, row) ->
                    attached.send (space_change_event space key row))
                  delta
              end
          | _ -> resync 0)
        requests;
      true

let space_unsubscribe state stream spaces =
  match Hashtbl.find_opt state.streams stream with
  | None -> false
  | Some attached ->
      List.iter (Hashtbl.remove attached.covered) spaces;
      true

let space_reset state =
  state.epoch <- random_uuid ();
  space_persist_epoch state

(* --- space handler validation (handlers/space.ts + schema) --- *)

let valid_space_name name =
  let len = String.length name in
  len >= 1 && len <= 128
  && String.for_all
       (fun c ->
         (c >= 'A' && c <= 'Z')
         || (c >= 'a' && c <= 'z')
         || (c >= '0' && c <= '9')
         || c = '.' || c = '_' || c = '-')
       name

let valid_space_key key =
  let len = String.length key in
  len >= 1 && len <= 1024

let repeated names =
  List.length (List.sort_uniq String.compare names) <> List.length names

let repeated_space () =
  invalid ~field:"spaces" "Each space may appear only once"

let stream_not_found () =
  invalid ~kind:"stream_not_found" ~field:"stream"
    "No open event stream has this ID"

let space_handler state operation request =
  match operation with
  | "space.write" -> (
      match parse_body request with
      | Error response -> Some response
      | Ok payload -> (
          match Json.find "changes" payload with
          | Some (Json.Array items)
            when items <> [] && List.length items <= space_max_changes ->
              let changes =
                List.filter_map
                  (fun item ->
                    match
                      ( string_field item "space",
                        string_field item "key",
                        Json.find "value" item )
                    with
                    | Some space, Some key, Some (Json.String value)
                      when valid_space_name space && valid_space_key key ->
                        Some { space; key; value = Some value }
                    | Some space, Some key, Some Json.Null
                      when valid_space_name space && valid_space_key key ->
                        Some { space; key; value = None }
                    | _ -> None)
                  items
              in
              if List.length changes <> List.length items then
                Some (invalid ~field:"changes" "Invalid space change")
              else
                let bytes =
                  List.fold_left
                    (fun total change ->
                      total
                      + match change.value with
                        | None -> 0
                        | Some value -> String.length value)
                    0 changes
                in
                if bytes > space_max_value_bytes then
                  Some
                    (invalid ~field:"changes"
                       "Values exceed 1 MiB of UTF-8 in total")
                else
                  let heads = space_write state changes in
                  Some
                    (json
                       (Json.Object
                          [
                            ( "spaces",
                              Json.Array
                                (List.map
                                   (fun (space, revision, cursor) ->
                                     Json.Object
                                       [
                                         ("space", Json.String space);
                                         ( "revision",
                                           Json.Number
                                             (string_of_int revision) );
                                         ("cursor", Json.String cursor);
                                       ])
                                   heads) );
                          ]))
          | _ ->
              Some
                (invalid ~field:"changes"
                   "changes must hold 1 to 1024 changes")))
  | "space.sync" -> (
      match parse_body request with
      | Error response -> Some response
      | Ok payload -> (
          match Json.find "spaces" payload with
          | Some (Json.Array items)
            when items <> [] && List.length items <= space_max_spaces ->
              let requests =
                List.filter_map
                  (fun item ->
                    match string_field item "space" with
                    | Some space when valid_space_name space ->
                        Some (space, string_field item "cursor")
                    | _ -> None)
                  items
              in
              if List.length requests <> List.length items then
                Some (invalid ~field:"spaces" "Invalid space")
              else if repeated (List.map fst requests) then
                Some (repeated_space ())
              else
                Some
                  (json
                     (Json.Object
                        [ ("pages", Json.Array (space_sync state requests)) ]))
          | _ ->
              Some
                (invalid ~field:"spaces" "spaces must hold 1 to 100 spaces")))
  | "space.subscribe" -> (
      match parse_body request with
      | Error response -> Some response
      | Ok payload -> (
          match (string_field payload "stream", Json.find "spaces" payload) with
          | Some stream, Some (Json.Array items)
            when items <> [] && List.length items <= space_max_spaces ->
              let requests =
                List.filter_map
                  (fun item ->
                    match
                      (string_field item "space", string_field item "cursor")
                    with
                    | Some space, Some cursor when valid_space_name space ->
                        Some (space, cursor)
                    | _ -> None)
                  items
              in
              if List.length requests <> List.length items then
                Some (invalid ~field:"spaces" "Invalid space")
              else if repeated (List.map fst requests) then
                Some (repeated_space ())
              else if space_subscribe state stream requests then
                Some no_content
              else Some (stream_not_found ())
          | _ -> Some (invalid ~field:"spaces" "Invalid subscribe request")))
  | "space.unsubscribe" -> (
      match parse_body request with
      | Error response -> Some response
      | Ok payload -> (
          match (string_field payload "stream", Json.find "spaces" payload) with
          | Some stream, Some (Json.Array items)
            when items <> [] && List.length items <= space_max_spaces ->
              let spaces =
                List.filter_map
                  (function
                    | Json.String space when valid_space_name space ->
                        Some space
                    | _ -> None)
                  items
              in
              if List.length spaces <> List.length items then
                Some (invalid ~field:"spaces" "Invalid space")
              else if repeated spaces then Some (repeated_space ())
              else if space_unsubscribe state stream spaces then
                Some no_content
              else Some (stream_not_found ())
          | _ -> Some (invalid ~field:"spaces" "Invalid unsubscribe request")))
  | "space.reset" ->
      space_reset state;
      Some no_content
  | _ -> None

(* ================= generate (handlers/generate.ts) ================= *)

type gen_error =
  | Model_not_found of { provider : string; model : string; message : string }
  | Unsupported_model of {
      provider : string;
      model : string;
      capability : string;
      message : string;
    }
  | Invalid_request of { message : string; field : string option }
  | Provider_request of {
      provider : string;
      reason : string;
      message : string;
      status : int option;
      retry_after_ms : int option;
    }
  | Unavailable of { message : string; service : string option }
  | Video_not_found of { id : string; message : string }

let gen_error_response = function
  | Model_not_found { provider; model; message } ->
      error "ModelNotFoundError"
        [
          ("providerID", Json.String provider);
          ("modelID", Json.String model);
        ]
        message
  | Unsupported_model { provider; model; capability; message } ->
      error "UnsupportedModelError"
        [
          ("providerID", Json.String provider);
          ("modelID", Json.String model);
          ("capability", Json.String capability);
        ]
        message
  | Invalid_request { message; field } -> invalid ?field message
  | Provider_request { provider; reason; message; status; retry_after_ms } ->
      error "ProviderRequestError"
        ([ ("providerID", Json.String provider); ("reason", Json.String reason) ]
        @ (match status with
           | Some status -> [ ("status", Json.Number (string_of_int status)) ]
           | None -> [])
        @
        match retry_after_ms with
        | Some ms -> [ ("retryAfterMs", Json.Number (string_of_int ms)) ]
        | None -> [])
        message
  | Unavailable { message; service } -> unavailable ?service message
  | Video_not_found { id; message } ->
      error "VideoNotFoundError" [ ("videoID", Json.String id) ] message

(* Model.Ref { id, providerID, variant? } *)
type model_ref = { provider : string; id : string; variant : string option }

let model_ref_of_json = function
  | Json.Object _ as value -> (
      match (string_field value "providerID", string_field value "id") with
      | Some provider, Some id when provider <> "" && id <> "" ->
          Some { provider; id; variant = string_field value "variant" }
      | _ -> None)
  | _ -> None

let model_ref payload =
  match Json.find "model" payload with
  | Some value -> model_ref_of_json value
  | None -> None

type generate_ops = {
  text : prompt:string -> model:model_ref option -> (string, gen_error) result;
  image : Json.t -> (Json.t, gen_error) result;
  decisions : Json.t -> (Json.t, gen_error) result;
  transcription : Json.t -> (Json.t, gen_error) result;
  speech : Json.t -> (string * string, gen_error) result;
  (* mime, audio bytes *)
  video_create : Json.t -> (Json.t, gen_error) result;
  video_get : string -> (Json.t, gen_error) result;
}

let unavailable_ops =
  let unavailable _ =
    Error
      (Unavailable
         { message = "Generation credentials are unavailable"; service = None })
  in
  {
    text =
      (fun ~prompt:_ ~model ->
        match model with
        | None ->
            Error
              (Unavailable
                 {
                   message =
                     "No model specified and no supported model is available";
                   service = None;
                 })
        | Some _ -> unavailable ());
    image = unavailable;
    decisions = unavailable;
    transcription = unavailable;
    speech = unavailable;
    video_create = unavailable;
    video_get =
      (fun id ->
        Error
          (Video_not_found
             { id; message = Printf.sprintf "Video not found: %s" id }));
  }

let valid_aspect aspect =
  match String.split_on_char ':' aspect with
  | [ w; h ] ->
      let number s =
        s <> ""
        && String.for_all (fun c -> (c >= '0' && c <= '9') || c = '.') s
      in
      number w && number h
  | _ -> false

let valid_file ?(image = false) value =
  match (string_field value "data", string_field value "mime") with
  | Some _, Some mime ->
      (not image)
      || (String.length mime >= 6
          && String.lowercase_ascii (String.sub mime 0 6) = "image/")
  | _ -> false

let generate_handler ops operation request params =
  let with_payload validate run =
    match parse_body request with
    | Error response -> Some response
    | Ok payload -> (
        match validate payload with
        | Some response -> Some response
        | None -> run payload)
  in
  let require_model payload =
    match model_ref payload with
    | Some _ -> None
    | None -> Some (invalid ~field:"model" "model is required")
  in
  match operation with
  | "generate.text" | "generate.textLegacy" ->
      with_payload
        (fun payload ->
          match string_field payload "prompt" with
          | Some _ -> None
          | None -> Some (invalid ~field:"prompt" "prompt is required"))
        (fun payload ->
          let prompt = Option.get (string_field payload "prompt") in
          Some
            (match ops.text ~prompt ~model:(model_ref payload) with
             | Ok text ->
                 data (Json.Object [ ("text", Json.String text) ])
             | Error e -> gen_error_response e))
  | "generate.image" ->
      with_payload
        (fun payload ->
          match require_model payload with
          | Some _ as response -> response
          | None -> (
              match string_field payload "prompt" with
              | None -> Some (invalid ~field:"prompt" "prompt is required")
              | Some _ -> (
                  match string_field payload "aspect" with
                  | Some aspect when not (valid_aspect aspect) ->
                      Some (invalid ~field:"aspect" "Invalid aspect ratio")
                  | _ -> (
                      match Json.find "images" payload with
                      | Some (Json.Array images)
                        when not (List.for_all valid_file images) ->
                          Some
                            (invalid ~field:"images" "Invalid image file")
                      | _ -> None))))
        (fun payload ->
          Some
            (match ops.image payload with
             | Ok result -> data result
             | Error e -> gen_error_response e))
  | "generate.decisions" ->
      with_payload
        (fun payload ->
          match require_model payload with
          | Some _ as response -> response
          | None -> (
              match Json.find "questions" payload with
              | Some (Json.Array questions) when questions <> [] ->
                  let names =
                    List.filter_map
                      (fun q -> string_field q "name")
                      questions
                  in
                  if List.length names <> List.length questions then
                    Some
                      (invalid ~field:"questions"
                         "Decision questions require a name")
                  else if repeated names then
                    (* handlers/generate.ts decisions guard *)
                    Some
                      (invalid ~field:"questions"
                         "Decision question names must be unique")
                  else None
              | _ ->
                  Some
                    (invalid ~field:"questions"
                       "questions must hold at least 1 question")))
        (fun payload ->
          Some
            (match ops.decisions payload with
             | Ok result -> data result
             | Error e -> gen_error_response e))
  | "generate.transcription" ->
      with_payload
        (fun payload ->
          match require_model payload with
          | Some _ as response -> response
          | None -> (
              match Json.find "audio" payload with
              | Some audio when valid_file audio -> None
              | _ -> Some (invalid ~field:"audio" "audio is required")))
        (fun payload ->
          Some
            (match ops.transcription payload with
             | Ok result -> data result
             | Error e -> gen_error_response e))
  | "generate.speech" ->
      with_payload
        (fun payload ->
          match require_model payload with
          | Some _ as response -> response
          | None -> (
              match string_field payload "text" with
              | Some text when text <> "" -> None
              | _ ->
                  Some (invalid ~field:"text" "text must not be empty")))
        (fun payload ->
          Some
            (match ops.speech payload with
             | Ok (mime, bytes) ->
                 {
                   Http_server.status = 200;
                   headers =
                     [
                       ("content-type", mime);
                       ("cache-control", "no-store");
                     ];
                   body = bytes;
                 }
             | Error e -> gen_error_response e))
  | "generate.video.create" ->
      with_payload
        (fun payload ->
          match require_model payload with
          | Some _ as response -> response
          | None -> (
              match string_field payload "prompt" with
              | None -> Some (invalid ~field:"prompt" "prompt is required")
              | Some _ -> (
                  match string_field payload "aspect" with
                  | Some aspect
                    when aspect <> "auto" && not (valid_aspect aspect) ->
                      Some (invalid ~field:"aspect" "Invalid aspect ratio")
                  | _ -> None)))
        (fun payload ->
          Some
            (match ops.video_create payload with
             | Ok result -> data result
             | Error e -> gen_error_response e))
  | "generate.video.get" ->
      let id = Option.value (List.assoc_opt "id" params) ~default:"" in
      Some
        (match ops.video_get id with
         | Ok result -> data result
         | Error e -> gen_error_response e)
  | _ -> None

(* speechTypes (core/generate.ts) *)
let speech_mime format =
  match format with
  | Some "wav" -> "audio/wav"
  | Some "pcm" -> "audio/pcm"
  | Some "opus" -> "audio/ogg"
  | Some "aac" -> "audio/aac"
  | Some "flac" -> "audio/flac"
  | Some "mp3" | None -> "audio/mpeg"
  | Some _ -> "application/octet-stream"

(* ================= voice (handlers/voice.ts + realtime.ts) ================= *)

type voice_engine = {
  engine_id : string;
  provider : string;
  api : string;
  transports : string list;
}

let voice_engines =
  [
    {
      engine_id = "openai-live";
      provider = "openai";
      api = "live";
      transports = [ "webrtc" ];
    };
    {
      engine_id = "openai-realtime";
      provider = "openai";
      api = "realtime";
      transports = [ "webrtc"; "websocket" ];
    };
    {
      engine_id = "xai-realtime";
      provider = "xai";
      api = "realtime";
      transports = [ "websocket" ];
    };
    {
      engine_id = "gemini-live";
      provider = "google";
      api = "bidi-generate-content";
      transports = [ "websocket" ];
    };
  ]

let missing_key_message = function
  | "openai" ->
      "Voice needs an OpenAI API key on the server (a stored key or \
       OPENAI_API_KEY). ChatGPT sign-in can't start voice sessions."
  | "xai" ->
      "Voice needs an xAI API key on the server (a stored key or \
       XAI_API_KEY)."
  | "google" ->
      "Voice needs a Google API key on the server (a stored key, \
       GEMINI_API_KEY, GOOGLE_GENERATIVE_AI_API_KEY, or GOOGLE_API_KEY)."
  | provider ->
      Printf.sprintf "Voice needs an API key on the server for provider %s."
        provider

let missing_live_key_message =
  "GPT-Live needs an OpenAI API key (a stored key or OPENAI_API_KEY) or \
   an OpenCode Console connection on the server. ChatGPT sign-in can't \
   start voice sessions."

type voice_model = {
  model : string;
  name : string;
  engine : voice_engine;
  provider : string;
  transports : string list;
  available : bool;
}

type voice_ops = {
  models : unit -> voice_model list;
  connect :
    voice_model ->
    session:Json.t option ->
    transport:Json.t ->
    (Json.t, gen_error) result;
}

let voice_model_json (model : voice_model) =
  Json.Object
    [
      ("model", Json.String model.model);
      ("name", Json.String model.name);
      ("engine", Json.String model.engine.engine_id);
      ("provider", Json.String model.provider);
      ( "transports",
        Json.Array (List.map (fun t -> Json.String t) model.transports) );
      ("available", Json.Bool model.available);
    ]

let voice_handler ops operation request =
  match operation with
  | "voice.models" ->
      let models = ops.models () in
      let default =
        List.find_opt (fun model -> model.available) models
        |> Option.map (fun model -> model.model)
      in
      Some
        (data
           (Json.Object
              ([ ("models", Json.Array (List.map voice_model_json models)) ]
              @
              match default with
              | Some default -> [ ("default", Json.String default) ]
              | None -> [])))
  | "voice.session" -> (
      match parse_body request with
      | Error response -> Some response
      | Ok payload -> (
          match (string_field payload "model", Json.find "transport" payload)
          with
          | Some model, Some transport -> (
              let models = ops.models () in
              match List.find_opt (fun m -> m.model = model) models with
              | None ->
                  Some
                    (invalid
                       (Printf.sprintf
                          "Unsupported voice model: %s. This server lists \
                           %s."
                          model
                          (match models with
                           | [] -> "none"
                           | _ ->
                               String.concat ", "
                                 (List.map (fun m -> m.model) models))))
              | Some offer -> (
                  let transport_type = string_field transport "type" in
                  match transport_type with
                  | Some type_
                    when not (List.mem type_ offer.transports) ->
                      Some
                        (invalid
                           (Printf.sprintf "%s only supports %s transport"
                              model
                              (String.concat ", " offer.transports)))
                  | Some ("webrtc" | "websocket") ->
                      if
                        transport_type = Some "webrtc"
                        && string_field transport "sdp" = None
                      then
                        Some
                          (invalid ~field:"transport.sdp"
                             "sdp is required for webrtc transport")
                      else
                        Some
                          (match
                             ops.connect offer
                               ~session:(Json.find "session" payload)
                               ~transport
                           with
                           | Ok transport ->
                               data
                                 (Json.Object
                                    [ ("transport", transport) ])
                           | Error e -> gen_error_response e)
                  | _ ->
                      Some
                        (invalid ~field:"transport.type"
                           "transport type must be webrtc or websocket")))
          | _ ->
              Some
                (invalid ~field:"model" "model and transport are required")))
  | _ -> None

(* Default voice ops: no catalog/credentials fed yet, so no models
   are offered (core/voice.ts offered() with an empty catalog). *)
let unavailable_voice_ops =
  {
    models = (fun () -> []);
    connect =
      (fun offer ~session:_ ~transport:_ ->
        Error
          (Unavailable
             {
               message =
                 (if offer.engine.engine_id = "openai-live" then
                    missing_live_key_message
                  else missing_key_message offer.engine.provider);
               service = Some offer.engine.provider;
             }));
  }

(* ================= dispatch ================= *)

type state = {
  space : space_state;
  mutable generate_ops : generate_ops;
  mutable voice_ops : voice_ops;
}

let make_state () =
  {
    space = make_space_state ();
    generate_ops = unavailable_ops;
    voice_ops = unavailable_voice_ops;
  }

let default_state = make_state ()

let attach_db state db = space_attach_db state.space db

let configure ?generate_ops ?voice_ops ?db () =
  (match db with Some db -> attach_db default_state db | None -> ());
  (match generate_ops with
   | Some ops -> default_state.generate_ops <- ops
   | None -> ());
  match voice_ops with
  | Some ops -> default_state.voice_ops <- ops
  | None -> ()

(* SSE extension seam: attach every event stream to the space
   store (Server_sse.extension shape, kept dependency-free). *)
let extension_open state stream send = space_attach state.space stream send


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
                | "PromptInput.FileAttachment" -> (
                    match Json.find "uri" item with
                    | None -> pv_missing (at @ [ pv_k "uri" ])
                    | Some (Json.String _) -> None
                    | Some _ -> pv_expected "string" (at @ [ pv_k "uri" ]))
                | "Form.Field" -> (
                    match (Json.find "key" item, Json.find "type" item) with
                    | Some (Json.String _), Some (Json.String type_)
                      when List.mem type_
                             [ "string"; "number"; "integer"; "boolean";
                               "multiselect"; "external" ] ->
                        None
                    | _ -> pv_expected elem at)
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

(* Payload decode table for generate / voice / space operations, in
   schema field order. Speech/transcription are not checked: the
   v2.5.1 binary answers those routes 404. *)
let pv_validate operation (request : Http_server.request) =
  let with_payload checks =
    match pv_payload request with
    | None, error -> error
    | Some payload, _ -> pv_first (checks payload)
  in
  match operation with
  | "generate.speech" | "generate.transcription" ->
      (* The v2.5.1 binary answers these routes 404 empty. *)
      Some { Http_server.status = 404; headers = []; body = "" }
  | "generate.text" | "generate.textLegacy" ->
      with_payload (fun p ->
          [ pv_req_string p "prompt"; pv_model ~null_ok:true p "model" ])
  | "generate.image" ->
      with_payload (fun p ->
          [ pv_model ~required:true p "model"; pv_req_string p "prompt";
            pv_opt_string p "aspect"; pv_array p "images";
            pv_opt_number p "n" ])
  | "generate.video.create" ->
      with_payload (fun p ->
          [ pv_model ~required:true p "model"; pv_req_string p "prompt";
            (match Json.find "aspect" p with
             | None -> None
             | Some (Json.String aspect)
               when aspect = "auto"
                    || (match String.split_on_char ':' aspect with
                        | [ w; h ] ->
                            w <> "" && h <> ""
                            && String.for_all
                                 (fun c -> c >= '0' && c <= '9')
                                 (w ^ h)
                        | _ -> false) ->
                 None
             | Some _ ->
                 pv_expected "Generate.VideoAspect" [ pv_k "aspect" ]) ])
  | "generate.decisions" ->
      with_payload (fun p ->
          [ pv_model ~required:true p "model";
            pv_array ~required:true p "input";
            pv_array ~required:true p "questions" ])
  | "voice.session" ->
      with_payload (fun p ->
          [ pv_req_string p "model";
            (match Json.find "transport" p with
             | None -> pv_missing [ pv_k "transport" ]
             | Some (Json.Object _ as transport) -> (
                 match Json.find "type" transport with
                 | Some (Json.String "websocket") -> None
                 | Some (Json.String "webrtc")
                   when (match Json.find "sdp" transport with
                         | Some (Json.String _) -> true
                         | _ -> false) ->
                     None
                 | _ ->
                     pv_expected "VoiceTransportInput" [ pv_k "transport" ])
             | Some _ ->
                 pv_expected "VoiceTransportInput" [ pv_k "transport" ]) ])
  | "space.write" ->
      with_payload (fun p ->
          [ pv_array ~required:true ~elem:"Space.Change" p "changes" ])
  | "space.sync" ->
      with_payload (fun p ->
          [ pv_array ~required:true ~elem:"object" p "spaces" ])
  | "space.subscribe" ->
      with_payload (fun p ->
          [ pv_req_string p "stream";
            pv_array ~required:true ~elem:"object" p "spaces" ])
  | "space.unsubscribe" ->
      with_payload (fun p ->
          [ pv_req_string p "stream";
            pv_array ~required:true ~elem_string:true p "spaces" ])
  | _ -> None

let handler state request (route : Protocol.route) params =
  let operation =
    let prefix = "experimental." in
    if
      String.length route.operation > String.length prefix
      && String.sub route.operation 0 (String.length prefix) = prefix
    then
      String.sub route.operation (String.length prefix)
        (String.length route.operation - String.length prefix)
    else route.operation
  in
  match pv_validate operation request with
  | Some response -> Some response
  | None ->
  if
    String.length operation >= 6
    && String.sub operation 0 6 = "space."
  then space_handler state.space operation request
  else if
    String.length operation >= 9
    && String.sub operation 0 9 = "generate."
  then generate_handler state.generate_ops operation request params
  else if
    String.length operation >= 6
    && String.sub operation 0 6 = "voice."
  then voice_handler state.voice_ops operation request
  else None

let default_handler request route params =
  handler default_state request route params
