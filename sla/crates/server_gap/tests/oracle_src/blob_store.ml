(* Face: Blob_store over Sqlite_store face tables (real shapes). *)
type error = Not_found of string | In_use of string | Invalid_cursor | Unavailable of string
let error_message = function
  | Not_found id -> "Blob not found: " ^ id
  | In_use id -> "Blob " ^ id ^ " is still referenced by a session"
  | Invalid_cursor -> "Invalid cursor"
  | Unavailable message -> message
let is_hash value = String.length value = 64 && String.for_all (fun c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) value
let is_id value =
  String.length value = 31 && String.sub value 0 5 = "blob_"
  && String.for_all (fun c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) (String.sub value 5 12)
  && String.for_all (fun c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')) (String.sub value 17 14)
type row = { id : string; session_id : string option; hash : string; mime : string; bytes : string; name : string option; width : string option; height : string option; duration_ms : string option; metadata : string option; created : string; updated : string }
let columns = [ "id"; "session_id"; "hash"; "mime"; "bytes"; "name"; "width"; "height"; "duration_ms"; "metadata"; "time_created"; "time_updated" ]
let row_of = function
  | [ Some id; session_id; Some hash; Some mime; Some bytes; name; width; height; duration_ms; metadata; Some created; Some updated ] ->
      Some { id; session_id; hash; mime; bytes; name; width; height; duration_ms; metadata; created; updated }
  | _ -> None
let kind_of_mime mime =
  let starts prefix = String.length mime >= String.length prefix && String.sub mime 0 (String.length prefix) = prefix in
  if starts "image/" then "image" else if starts "video/" then "video" else if starts "audio/" then "audio" else "file"
let info_of_row row =
  let base =
    [ ("id", Json.String row.id) ]
    @ (match row.session_id with Some session_id -> [ ("sessionID", Json.String session_id) ] | None -> [])
    @ [ ("mime", Json.String row.mime); ("bytes", Json.Number row.bytes) ]
    @ (match row.name with Some name -> [ ("name", Json.String name) ] | None -> [])
    @ (match row.metadata with Some raw -> (match Json.parse raw with Ok value -> [ ("metadata", value) ] | Error _ -> []) | None -> [])
    @ [ ("time", Json.Object [ ("created", Json.Number row.created); ("updated", Json.Number row.updated) ]) ] in
  let size = match (row.width, row.height) with Some width, Some height -> [ ("size", Json.Object [ ("width", Json.Number width); ("height", Json.Number height) ]) ] | _ -> [] in
  let duration = match row.duration_ms with Some duration -> [ ("durationMs", Json.Number duration) ] | None -> [] in
  let kind = kind_of_mime row.mime in
  let extra = match kind with "image" -> size | "video" -> size @ duration | "audio" -> duration | _ -> [] in
  Json.Object ((("type", Json.String kind) :: base) @ extra)
let find_row db id =
  match Sqlite_store.query_one db columns ("FROM blob_v2 WHERE id = " ^ Sqlite_store.sql_text id) with
  | Ok (Some fields) -> row_of fields
  | _ -> None
let get db id =
  match find_row db id with Some row -> Ok (info_of_row row) | None -> Error (Not_found id)
let bytes_by_hash : (string, string) Hashtbl.t = Hashtbl.create 16
let counter = ref 0
let hash_of bytes =
  let h = ref 5381 in
  String.iter (fun c -> h := (!h * 33 + Char.code c) land 0x3fffffff) bytes;
  Printf.sprintf "%064x" !h
let create_id () =
  incr counter;
  Printf.sprintf "blob_%012x%014d" !counter !counter
let write db _dir ?session_id ?name ?mime bytes =
  let id = create_id () in
  let hash = hash_of bytes in
  Hashtbl.replace bytes_by_hash hash bytes;
  let mime = Option.value mime ~default:"application/octet-stream" in
  let now = string_of_int (Sqlite_store.now_ms ()) in
  let script =
    "INSERT INTO blob_v2 (id, session_id, hash, mime, bytes, name, width, height, duration_ms, metadata, time_created, time_updated) VALUES ("
    ^ String.concat ", " [ Sqlite_store.sql_text id; Sqlite_store.sql_text_opt session_id; Sqlite_store.sql_text hash; Sqlite_store.sql_text mime; string_of_int (String.length bytes); Sqlite_store.sql_text_opt name; "NULL"; "NULL"; "NULL"; "NULL"; now; now ] ^ ");" in
  match Sqlite_store.exec db script with
  | Ok _ -> get db id
  | Error e -> Error (Unavailable (Sqlite_store.error_to_string e))
let b64url_encode s =
  let alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_" in
  let buf = Buffer.create ((String.length s + 2) / 3 * 4) in
  let rec go i =
    if i < String.length s then begin
      let a = Char.code s.[i] in
      let b = if i + 1 < String.length s then Char.code s.[i+1] else 0 in
      let c = if i + 2 < String.length s then Char.code s.[i+2] else 0 in
      Buffer.add_char buf alphabet.[a lsr 2];
      Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      if i + 1 < String.length s then Buffer.add_char buf alphabet.[((b land 15) lsl 2) lor (c lsr 6)];
      if i + 2 < String.length s then Buffer.add_char buf alphabet.[c land 63];
      go (i + 3) end in
  go 0; Buffer.contents buf
let b64url_decode s =
  let val_of c = match c with 'A'..'Z' -> Char.code c - Char.code 'A' | 'a'..'z' -> Char.code c - Char.code 'a' + 26 | '0'..'9' -> Char.code c - Char.code '0' + 52 | '-' -> 62 | '_' -> 63 | '=' -> 0 | _ -> -1 in
  let padded = s ^ String.make ((4 - String.length s mod 4) mod 4) '=' in
  let buf = Buffer.create (String.length padded) in
  let ok = ref true in
  let rec go i = if i + 3 < String.length padded then begin
    let a = val_of padded.[i] and b = val_of padded.[i+1] and c = val_of padded.[i+2] and d = val_of padded.[i+3] in
    if a < 0 || b < 0 || c < 0 || d < 0 then ok := false
    else begin
      Buffer.add_char buf (Char.chr (((a lsl 2) lor (b lsr 4)) land 0xff));
      if padded.[i+2] <> '=' then Buffer.add_char buf (Char.chr ((((b land 15) lsl 4) lor (c lsr 2)) land 0xff));
      if padded.[i+3] <> '=' then Buffer.add_char buf (Char.chr ((((c land 3) lsl 6) lor d) land 0xff))
    end;
    go (i+4) end in
  go 0;
  if !ok then Some (Buffer.contents buf) else None
type anchor = { session_id : string option; mime : string option; time : string; id : string; previous : bool }
let cursor_of_anchor anchor =
  b64url_encode (Json.to_string (Json.Object
    ([ ("time", Json.Number anchor.time); ("id", Json.String anchor.id); ("direction", Json.String (if anchor.previous then "previous" else "next")) ]
     @ (match anchor.session_id with Some s -> [ ("sessionID", Json.String s) ] | None -> [])
     @ (match anchor.mime with Some m -> [ ("mime", Json.String m) ] | None -> []))))
let anchor_of_cursor cursor =
  match b64url_decode cursor with
  | None -> Error Invalid_cursor
  | Some text -> (
      match Json.parse text with
      | Error _ -> Error Invalid_cursor
      | Ok json -> (
          let string_field name = match Json.find name json with Some (Json.String value) -> Some value | _ -> None in
          let time = match Json.find "time" json with Some (Json.Number value) -> Some value | _ -> None in
          match (time, string_field "id", string_field "direction") with
          | Some time, Some id, Some direction when is_id id && (direction = "previous" || direction = "next") && int_of_string_opt time <> None ->
              Ok { session_id = string_field "sessionID"; mime = string_field "mime"; time; id; previous = direction = "previous" }
          | _ -> Error Invalid_cursor))
let list db ?session_id ?mime ?limit ?cursor () =
  let limit = Option.value limit ~default:50 in
  let anchor_result =
    match cursor with
    | None -> Ok None
    | Some cursor -> (match anchor_of_cursor cursor with Ok anchor -> Ok (Some anchor) | Error _ as error -> error) in
  match anchor_result with
  | Error _ as error -> error
  | Ok anchor ->
      let session_id, mime = match anchor with Some anchor -> (anchor.session_id, anchor.mime) | None -> (session_id, mime) in
      let previous = match anchor with Some anchor -> anchor.previous | None -> false in
      let rows = Sqlite_store.select_rows db "FROM blob_v2" in
      let rows = List.filter_map (fun r -> row_of (List.map (Sqlite_store.col_value r) columns)) rows in
      let rows = List.filter (fun (row : row) ->
        (match session_id with None -> true | Some s -> row.session_id = Some s)
        && (match mime with None -> true | Some m -> String.length row.mime >= String.length m && String.sub row.mime 0 (String.length m) = m)
        && (match anchor with
            | None -> true
            | Some anchor ->
                let t = Option.value (int_of_string_opt row.created) ~default:0 in
                let at = Option.value (int_of_string_opt anchor.time) ~default:0 in
                if previous then t > at || (t = at && row.id < anchor.id)
                else t < at || (t = at && row.id > anchor.id))) rows in
      let rows = List.sort (fun a b ->
        let ta = Option.value (int_of_string_opt a.created) ~default:0 in
        let tb = Option.value (int_of_string_opt b.created) ~default:0 in
        if previous then (match compare ta tb with 0 -> String.compare b.id a.id | c -> c)
        else (match compare tb ta with 0 -> String.compare a.id b.id | c -> c)) rows in
      let rows = List.filteri (fun i _ -> i < limit) rows in
      let rows = if previous then List.rev rows else rows in
      let cursor_for direction row = cursor_of_anchor { session_id; mime; time = row.created; id = row.id; previous = direction } in
      let previous_cursor = match rows with first :: _ -> Some (cursor_for true first) | [] -> None in
      let next_cursor = match List.rev rows with last :: _ -> Some (cursor_for false last) | [] -> None in
      Ok (List.map info_of_row rows, previous_cursor, next_cursor)
let content db _dir id ?range () =
  match find_row db id with
  | None -> Error (Not_found id)
  | Some row ->
      if not (is_hash row.hash) then Error (Not_found id)
      else
        match Hashtbl.find_opt bytes_by_hash row.hash with
        | None -> Error (Not_found id)
        | Some bytes ->
            (match range with
             | None -> Ok (row, bytes)
             | Some (offset, length) ->
                 let n = String.length bytes in
                 let s = min (max 0 offset) n in
                 let e = min (s + max 0 length) n in
                 Ok (row, String.sub bytes s (e - s)))
let update db id ?name ?metadata () =
  if name = None && metadata = None then get db id
  else
    match find_row db id with
    | None -> Error (Not_found id)
    | Some _ ->
        let now = Sqlite_store.now_ms () in
        let assignments =
          (match name with Some name -> [ "name = " ^ Sqlite_store.sql_text name ] | None -> [])
          @ (match metadata with Some metadata -> [ "metadata = " ^ Sqlite_store.sql_text (Json.to_string metadata) ] | None -> [])
          @ [ "time_updated = " ^ string_of_int now ] in
        (match Sqlite_store.exec db ("UPDATE blob_v2 SET " ^ String.concat ", " assignments ^ " WHERE id = " ^ Sqlite_store.sql_text id ^ ";") with
         | Ok _ -> get db id
         | Error e -> Error (Unavailable (Sqlite_store.error_to_string e)))
let remove db _dir id =
  match Sqlite_store.query_one db [ "blob_id" ] ("FROM blob_ref_v2 WHERE blob_id = " ^ Sqlite_store.sql_text id ^ " LIMIT 1") with
  | Ok (Some _) -> Error (In_use id)
  | _ ->
      (match find_row db id with
       | None -> Error (Not_found id)
       | Some _ ->
           (match Sqlite_store.exec db ("DELETE FROM blob_v2 WHERE id = " ^ Sqlite_store.sql_text id ^ ";") with
            | Ok _ -> Ok ()
            | Error e -> Error (Unavailable (Sqlite_store.error_to_string e))))
