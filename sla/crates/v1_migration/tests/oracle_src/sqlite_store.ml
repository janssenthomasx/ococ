(* Face for Sqlite_store: error type + SQL literal/encoding helpers verbatim from lib/sqlite_store.ml; the store itself is a scripted in-memory face (tables/kv/pragma/rows + exec log + failure injection) whose semantics the SLA port mirrors exactly. *)
type error =
  | Sqlite_error of string
  | Not_found of string
  | Decode_error of string
  | Invalid of string

let error_to_string = function
  | Sqlite_error message -> message
  | Not_found id -> "not found: " ^ id
  | Decode_error message -> message
  | Invalid message -> message

let hex_encode s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    s;
  Buffer.contents buf

let hex_decode s =
  let digit c =
    match c with
    | '0' .. '9' -> Char.code c - Char.code '0'
    | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
    | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
    | _ -> invalid_arg "bad hex"
  in
  if String.length s mod 2 <> 0 then invalid_arg "bad hex";
  String.init (String.length s / 2) (fun i ->
      Char.chr ((digit s.[2 * i] * 16) + digit s.[(2 * i) + 1]))

let sql_text s = "CAST(x'" ^ hex_encode s ^ "' AS TEXT)"
let sql_text_opt = function None -> "NULL" | Some s -> sql_text s
let sql_int64 v = Int64.to_string v
let sql_int v = string_of_int v
let sql_bool v = if v then "1" else "0"

(* One encoded result column: 'N' for NULL, 'V' ^ hex(text) otherwise. *)
let encoded_column expr =
  "(CASE WHEN (" ^ expr ^ ") IS NULL THEN 'N' ELSE 'V' || hex(CAST((" ^ expr
  ^ ") AS TEXT)) END)"

let select_encoded columns rest =
  "SELECT "
  ^ String.concat " || '|' || " (List.map encoded_column columns)
  ^ " " ^ rest ^ ";"

let decode_row line =
  String.split_on_char '|' line
  |> List.map (fun field ->
         if field = "N" then None
         else if String.length field > 0 && field.[0] = 'V' then
           Some (hex_decode (String.sub field 1 (String.length field - 1)))
         else invalid_arg ("bad encoded field: " ^ field))

let is_encoded_row line =
  let rec fields = function
    | [] -> true
    | "N" :: rest -> fields rest
    | field :: rest ->
        String.length field > 0
        && field.[0] = 'V'
        && (let hex = String.sub field 1 (String.length field - 1) in
            String.length hex mod 2 = 0
            && String.for_all
                 (fun c ->
                   (c >= '0' && c <= '9')
                   || (c >= 'a' && c <= 'f')
                   || (c >= 'A' && c <= 'F'))
                 hex)
        && fields rest
  in
  line <> "" && fields (String.split_on_char '|' line)

(* --- child process -------------------------------------------------------- *)

(* --- scripted face store --- *)

type row = (string * string option) list

type t = {
  mutable tables : string list;
  mutable kv : (string * string) list;
  mutable pragma : (string * string list) list;
  mutable projects : row list;
  mutable sessions : row list;
  mutable session_v2 : row list;
  mutable messages : row list;
  mutable parts : row list;
  mutable api_messages : row list;
  mutable events : int;
  mutable changes : int;
  mutable exec_log : string list;
  mutable exec_count : int;
  mutable query_count : int;
  mutable fail_exec_at : int;
  mutable fail_query_at : int;
  mutable fail_copy_ids : string list;
  mutable closed : bool;
}

let face_new () =
  {
    tables = [];
    kv = [];
    pragma = [];
    projects = [];
    sessions = [];
    session_v2 = [];
    messages = [];
    parts = [];
    api_messages = [];
    events = 0;
    changes = 0;
    exec_log = [];
    exec_count = 0;
    query_count = 0;
    fail_exec_at = 0;
    fail_query_at = 0;
    fail_copy_ids = [];
    closed = false;
  }

let registry : (string * t) list ref = ref []

let face_register path db = registry := (path, db) :: !registry

let open_store ?(sqlite3 = "sqlite3") ?(schema = true) path =
  ignore sqlite3;
  ignore schema;
  match List.assoc_opt path !registry with
  | Some db -> Ok db
  | None -> Error (Sqlite_error "face: unregistered path")

let close db = db.closed <- true

let starts_with prefix value =
  String.length value >= String.length prefix
  && String.sub value 0 (String.length prefix) = prefix

let get col row = Option.join (List.assoc_opt col row)

let parse_cast_at s start =
  (* s.[start..] begins at CAST(x'...' AS TEXT); return decoded *)
  let marker = "CAST(x'" in
  let i = ref start in
  while
    !i + String.length marker <= String.length s
    && String.sub s !i (String.length marker) <> marker
  do
    incr i
  done;
  if !i + String.length marker > String.length s then None
  else begin
    let hex_start = !i + String.length marker in
    let j = ref hex_start in
    while !j < String.length s && s.[!j] <> '\'' do
      incr j
    done;
    Some (hex_decode (String.sub s hex_start (!j - hex_start)))
  end

let all_casts s =
  let marker = "CAST(x'" in
  let rec go i acc =
    if i + String.length marker > String.length s then List.rev acc
    else if String.sub s i (String.length marker) = marker then
      match parse_cast_at s i with
      | Some value -> go (i + String.length marker) (value :: acc)
      | None -> List.rev acc
    else go (i + 1) acc
  in
  go 0 []

let split_top s =
  let parts = ref [] in
  let depth = ref 0 in
  let in_quote = ref false in
  let start = ref 0 in
  String.iteri
    (fun i c ->
      if !in_quote then begin
        if c = '\'' then in_quote := false
      end
      else if c = '\'' then in_quote := true
      else if c = '(' then incr depth
      else if c = ')' then decr depth
      else if c = ',' && !depth = 0 then begin
        parts := String.sub s !start (i - !start) :: !parts;
        start := i + 1
      end)
    s;
  parts := String.sub s !start (String.length s - !start) :: !parts;
  List.rev !parts

let trim s =
  let n = String.length s in
  let i = ref 0 in
  while !i < n && s.[!i] = ' ' do
    incr i
  done;
  let j = ref (n - 1) in
  while !j >= !i && s.[!j] = ' ' do
    decr j
  done;
  if !j < !i then "" else String.sub s !i (!j - !i + 1)

let values_of script =
  (* VALUES ( ... ) at end: extract inside outermost parens after VALUES *)
  let marker = "VALUES (" in
  let rec find i =
    if i + String.length marker > String.length script then None
    else if String.sub script i (String.length marker) = marker then
      Some (i + String.length marker)
    else find (i + 1)
  in
  match find 0 with
  | None -> []
  | Some start ->
      let depth = ref 1 in
      let in_quote = ref false in
      let j = ref start in
      while !j < String.length script && !depth > 0 do
        let c = script.[!j] in
        if !in_quote then begin
          if c = '\'' then in_quote := false
        end
        else if c = '\'' then in_quote := true
        else if c = '(' then incr depth
        else if c = ')' then decr depth;
        incr j
      done;
      let inside = String.sub script start (!j - start - 1) in
      List.map
        (fun raw ->
          let v = trim raw in
          if v = "NULL" then None
          else if starts_with "CAST(x'" v then parse_cast_at v 0
          else if String.length v >= 2 && v.[0] = '\'' then
            Some (String.sub v 1 (String.length v - 2))
          else Some v)
        (split_top inside)

let cols_of script =
  (* first parenthesized list after the table name *)
  match String.index_opt script '(' with
  | None -> []
  | Some start ->
      let depth = ref 1 in
      let j = ref (start + 1) in
      while !j < String.length script && !depth > 0 do
        if script.[!j] = '(' then incr depth
        else if script.[!j] = ')' then decr depth;
        incr j
      done;
      List.map trim
        (split_top (String.sub script (start + 1) (!j - start - 2)))

let project_row columns row = List.map (fun col -> get col row) columns

let sort_id_desc rows =
  List.sort
    (fun a b ->
      String.compare
        (Option.value (get "id" b) ~default:"")
        (Option.value (get "id" a) ~default:""))
    rows

let pragma_cols db table =
  Option.value (List.assoc_opt table db.pragma) ~default:[]

let query db columns rest =
  db.query_count <- db.query_count + 1;
  if db.fail_query_at <> 0 && db.query_count = db.fail_query_at then
    Error (Sqlite_error "scripted query failure")
  else if
    starts_with "FROM sqlite_master WHERE type = 'table' AND name = " rest
  then
    match parse_cast_at rest 0 with
    | Some name ->
        Ok (if List.mem name db.tables then [ [ Some name ] ] else [])
    | None -> Error (Sqlite_error "face: bad table query")
  else if starts_with "FROM kv WHERE key = " rest then
    match parse_cast_at rest 0 with
    | Some key -> (
        match List.assoc_opt key db.kv with
        | Some value -> Ok [ [ Some value ] ]
        | None -> Ok [])
    | None -> Error (Sqlite_error "face: bad kv query")
  else if starts_with "FROM pragma_table_info(" rest then
    match parse_cast_at rest 0 with
    | Some table ->
        Ok (List.map (fun c -> [ Some c ]) (pragma_cols db table))
    | None -> Error (Sqlite_error "face: bad pragma query")
  else if columns = [ "COUNT(*)" ] then
    if rest = "FROM session" then
      Ok [ [ Some (string_of_int (List.length db.sessions)) ] ]
    else if starts_with "FROM session WHERE id >= " rest then
      match parse_cast_at rest 0 with
      | Some cursor ->
          let n =
            List.length
              (List.filter
                 (fun row ->
                   match get "id" row with
                   | Some id -> String.compare id cursor >= 0
                   | None -> false)
                 db.sessions)
          in
          Ok [ [ Some (string_of_int n) ] ]
      | None -> Error (Sqlite_error "face: bad count query")
    else Error (Sqlite_error ("face: unhandled count: " ^ rest))
  else if columns = [ "changes()" ] then
    Ok [ [ Some (string_of_int db.changes) ] ]
  else if rest = "FROM project" then
    Ok (List.map (project_row columns) db.projects)
  else if
    rest = "FROM session ORDER BY id DESC LIMIT 1"
    || (starts_with "FROM session WHERE id < " rest
       && String.length rest > 24
       && String.sub rest (String.length rest - 21) 21
          = " ORDER BY id DESC LIMIT 1"
          || starts_with "FROM session WHERE id < " rest)
  then
    let cursor =
      if starts_with "FROM session WHERE id < " rest then parse_cast_at rest 0
      else None
    in
    let candidates =
      List.filter
        (fun row ->
          match (get "id" row, cursor) with
          | Some id, Some cursor -> String.compare id cursor < 0
          | Some _, None -> true
          | None, _ -> false)
        db.sessions
    in
    match sort_id_desc candidates with
    | [] -> Ok []
    | row :: _ ->
        let id = Option.value (get "id" row) ~default:"" in
        let imported =
          if
            List.exists
              (fun r -> get "id" r = Some id)
              db.session_v2
          then "1"
          else "0"
        in
        Ok
          [
            [
              get "id" row;
              get "project_id" row;
              get "workspace_id" row;
              get "directory" row;
              get "path" row;
              get "time_updated" row;
              Some imported;
            ];
          ]
  else if starts_with "FROM session_v2 WHERE id = " rest then
    match parse_cast_at rest 0 with
    | Some id -> (
        match
          List.find_opt (fun r -> get "id" r = Some id) db.session_v2
        with
        | Some row -> Ok [ project_row columns row ]
        | None -> Ok [])
    | None -> Error (Sqlite_error "face: bad session_v2 query")
  else if starts_with "FROM message WHERE session_id = " rest then
    match parse_cast_at rest 0 with
    | Some sid ->
        Ok
          (List.map (project_row columns)
             (List.filter (fun r -> get "session_id" r = Some sid) db.messages))
    | None -> Error (Sqlite_error "face: bad message query")
  else if starts_with "FROM part WHERE session_id = " rest then
    match parse_cast_at rest 0 with
    | Some sid ->
        Ok
          (List.map (project_row columns)
             (List.filter (fun r -> get "session_id" r = Some sid) db.parts))
    | None -> Error (Sqlite_error "face: bad part query")
  else if
    starts_with "FROM migration_v1_api_message WHERE session_id = " rest
  then
    match parse_cast_at rest 0 with
    | Some sid ->
        let rows =
          List.filter (fun r -> get "session_id" r = Some sid) db.api_messages
        in
        let seqs =
          List.filter_map
            (fun r ->
              Option.bind (get "seq" r) int_of_string_opt)
            rows
        in
        Ok
          (match seqs with
           | [] -> []
           | first :: rest_seqs ->
               let best =
                 List.fold_left max first rest_seqs
               in
               [ [ Some (string_of_int best) ] ])
    | None -> Error (Sqlite_error "face: bad api query")
  else if starts_with "FROM session_message WHERE session_id = " rest then
    match parse_cast_at rest 0 with
    | Some sid ->
        let rows =
          List.filter (fun r -> get "session_id" r = Some sid) db.messages
        in
        let sorted =
          List.sort
            (fun a b ->
              compare
                (Option.value
                   (Option.bind (get "seq" a) int_of_string_opt)
                   ~default:0)
                (Option.value
                   (Option.bind (get "seq" b) int_of_string_opt)
                   ~default:0))
            rows
        in
        Ok (List.map (project_row columns) sorted)
    | None -> Error (Sqlite_error "face: bad session_message query")
  else if rest = "FROM \"project\"" then
    if List.exists (fun c -> not (List.mem c (pragma_cols db "project"))) columns
    then Error (Sqlite_error "no such column")
    else Ok (List.map (project_row columns) db.projects)
  else if rest = "FROM \"session\" ORDER BY \"id\" DESC" then
    if List.exists (fun c -> not (List.mem c (pragma_cols db "session"))) columns
    then Error (Sqlite_error "no such column")
    else Ok (List.map (project_row columns) (sort_id_desc db.sessions))
  else Error (Sqlite_error ("face: unhandled query: " ^ rest))

let query_one db columns rest =
  match query db columns rest with
  | Error _ as error -> error
  | Ok rows -> Ok (match rows with row :: _ -> Some row | [] -> None)

let expr_value row expr =
  let e = trim expr in
  if starts_with "NULL AS " e then None
  else if String.length e >= 2 && e.[0] = '"' then
    let close = String.index_from e 1 '"' in
    let col = String.sub e 1 (close - 1) in
    get col row
  else None

let encoded_lines db script =
  let is_session =
    let marker = " FROM \"session\"" in
    let rec find i =
      i + String.length marker <= String.length script
      && (String.sub script i (String.length marker) = marker
         || find (i + 1))
    in
    find 0
  in
  let rows = if is_session then sort_id_desc db.sessions else db.projects in
  let marker = "(CASE WHEN (" in
  let exprs = ref [] in
  let i = ref 0 in
  while !i + String.length marker <= String.length script do
    if String.sub script !i (String.length marker) = marker then begin
      let start = !i + String.length marker in
      let end_marker = ") IS NULL" in
      let j = ref start in
      while
        !j + String.length end_marker <= String.length script
        && String.sub script !j (String.length end_marker) <> end_marker
      do
        incr j
      done;
      exprs := String.sub script start (!j - start) :: !exprs;
      i := !j
    end
    else incr i
  done;
  let exprs = List.rev !exprs in
  List.map
    (fun row ->
      String.concat "|"
        (List.map
           (fun expr ->
             match expr_value row expr with
             | None -> "N"
             | Some value -> "V" ^ hex_encode value)
           exprs))
    rows

let add_project db row =
  match get "id" row with
  | Some id
    when not (List.exists (fun r -> get "id" r = Some id) db.projects) ->
      db.projects <- db.projects @ [ row ];
      db.changes <- 1
  | _ -> db.changes <- 0

let exec db script =
  db.exec_count <- db.exec_count + 1;
  db.exec_log <- script :: db.exec_log;
  if db.fail_exec_at <> 0 && db.exec_count = db.fail_exec_at then
    Error (Sqlite_error "scripted exec failure")
  else if script = "BEGIN;" || script = "COMMIT;" || script = "ROLLBACK;" then
    Ok []
  else if starts_with "INSERT INTO kv (key, value" script then
    match all_casts script with
    | key :: value :: _ ->
        db.kv <-
          (key, value)
          :: List.filter (fun (k, _) -> k <> key) db.kv;
        db.changes <- 1;
        Ok []
    | _ -> Error (Sqlite_error "face: bad kv insert")
  else if starts_with "DELETE FROM event WHERE rowid IN" script then
    let deleted = min db.events 1000 in
    db.events <- db.events - deleted;
    db.changes <- deleted;
    Ok []
  else if
    starts_with
      "INSERT OR IGNORE INTO project (id, worktree, time_created" script
  then
    match all_casts script with
    | id :: worktree :: _ ->
        add_project db [ ("id", Some id); ("worktree", Some worktree) ];
        Ok []
    | _ -> Error (Sqlite_error "face: bad global project insert")
  else if starts_with "INSERT INTO project (id, worktree, vcs" script then
    let cols = cols_of script in
    let vals = values_of script in
    add_project db (List.combine cols vals);
    Ok []
  else if starts_with "INSERT OR IGNORE INTO project (id, worktree, vcs" script
  then
    let cols = cols_of script in
    let vals = values_of script in
    add_project db (List.combine cols vals);
    Ok []
  else if starts_with "INSERT OR IGNORE INTO session_v2 (" script then
    match List.rev (all_casts script) with
    | id :: _ ->
        if List.mem id db.fail_copy_ids then begin
          db.changes <- 0;
          Ok []
        end
        else if List.exists (fun r -> get "id" r = Some id) db.session_v2 then begin
          db.changes <- 0;
          Ok []
        end
        else
          (match List.find_opt (fun r -> get "id" r = Some id) db.sessions with
           | Some source ->
               db.session_v2 <-
                 db.session_v2
                 @ [
                     [
                       ("id", Some id);
                       ("agent", get "agent" source);
                       ("model", get "model" source);
                       ("time_updated", get "time_updated" source);
                     ];
                   ];
               db.changes <- 1;
               Ok []
           | None ->
               db.changes <- 0;
               Ok [])
    | [] -> Error (Sqlite_error "face: bad session_v2 copy")
  else if starts_with "INSERT INTO session_v2 (" script then
    let cols = cols_of script in
    let vals = values_of script in
    db.session_v2 <- db.session_v2 @ [ List.combine cols vals ];
    db.changes <- 1;
    Ok []
  else if starts_with "INSERT INTO session_message (" script then begin
    db.changes <- 1;
    Ok []
  end
  else if starts_with "DELETE FROM session_message WHERE" script then begin
    db.changes <- 0;
    Ok []
  end
  else if starts_with "UPDATE session_v2 SET " script then begin
    db.changes <- 1;
    Ok []
  end
  else if starts_with "INSERT INTO event_sequence (" script then begin
    db.changes <- 1;
    Ok []
  end
  else if script = "DROP TABLE migration_v1_api_message;" then begin
    db.tables <-
      List.filter (fun t -> t <> "migration_v1_api_message") db.tables;
    db.changes <- 0;
    Ok []
  end
  else if starts_with "SELECT (CASE WHEN (" script then
    Ok (encoded_lines db script)
  else Error (Sqlite_error ("face: unhandled exec: " ^ script))
