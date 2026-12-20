(* Sqlite_store stub for the blob_store oracle: in-memory
   tables plus a parser for exactly the statement shapes
   lib/blob_store.ml generates. Column order is the blob_v2
   schema order; rows are string option lists. *)

type t = unit

type error = Db_error of string

let error_to_string = function Db_error message -> message

let clock = ref 1700000000000L
let now_ms () = !clock

let fail_next_exec = ref false

let columns =
  [
    "id"; "session_id"; "hash"; "mime"; "bytes"; "name"; "width"; "height";
    "duration_ms"; "metadata"; "time_created"; "time_updated";
  ]

let rows : string option list list ref = ref []
let kv_rows : (string * string) list ref = ref []

let kv_get key = List.assoc_opt key !kv_rows

let kv_put key value =
  kv_rows :=
    (key, value) :: List.filter (fun (k, _) -> k <> key) !kv_rows

let json_field raw name =
  match Json.parse raw with
  | Ok json -> (
      match Json.find name json with
      | Some (Json.String s) -> Some s
      | Some (Json.Number n) -> Some n
      | _ -> None)
  | Error _ -> None
let refs : string list ref = ref []

let reset () =
  rows := [];
  refs := [];
  fail_next_exec := false

let hex_encode s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    s;
  Buffer.contents buf

let sql_text s = "CAST(x'" ^ hex_encode s ^ "' AS TEXT)"

let sql_text_opt = function None -> "NULL" | Some s -> sql_text s

(* --- tiny SQL value/statement parsing --- *)

let starts_with s prefix =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let parse_quoted s i =
  (* s.[i] = '\''; returns (value, index after closing quote) *)
  let buf = Buffer.create 16 in
  let rec go j =
    if j >= String.length s then (Buffer.contents buf, j)
    else if s.[j] = '\'' then
      if j + 1 < String.length s && s.[j + 1] = '\'' then begin
        Buffer.add_char buf '\'';
        go (j + 2)
      end
      else (Buffer.contents buf, j + 1)
    else begin
      Buffer.add_char buf s.[j];
      go (j + 1)
    end
  in
  go (i + 1)

let hex_decode hex =
  let buf = Buffer.create (String.length hex / 2) in
  let rec go i =
    if i + 1 < String.length hex then begin
      Buffer.add_char buf (Char.chr (int_of_string ("0x" ^ String.sub hex i 2)));
      go (i + 2)
    end
  in
  go 0;
  Buffer.contents buf

let parse_value s i =
  let n = String.length s in
  let rec skip j = if j < n && s.[j] = ' ' then skip (j + 1) else j in
  let i = skip i in
  if i + 7 <= n && String.sub s i 7 = "CAST(x'" then
    let rec find_end j = if j < n && s.[j] <> '\'' then find_end (j + 1) else j in
    let j = find_end (i + 7) in
    let value = hex_decode (String.sub s (i + 7) (j - i - 7)) in
    (* skip the " AS TEXT)" suffix of the CAST form *)
    let k = j + 10 in
    (Some value, if k <= n then k else n)
  else if i < n && s.[i] = '\'' then
    let value, j = parse_quoted s i in
    (Some value, j)
  else
    let rec take j =
      if j < n && s.[j] <> ',' && s.[j] <> ')' && s.[j] <> ' ' then take (j + 1)
      else j
    in
    let j = take i in
    let token = String.sub s i (j - i) in
    if token = "NULL" then (None, j) else (Some token, j)

let parse_values s =
  (* s starts after "VALUES (" *)
  let rec go i acc =
    let value, j = parse_value s i in
    let rec skip k =
      if k < String.length s && (s.[k] = ' ' || s.[k] = ',') then skip (k + 1)
      else k
    in
    let j = skip j in
    if j >= String.length s || s.[j] = ')' then List.rev (value :: acc)
    else go j (value :: acc)
  in
  go 0 []

let find_sub s needle =
  let n = String.length s and m = String.length needle in
  let rec go i =
    if i + m > n then None
    else if String.sub s i m = needle then Some i
    else go (i + 1)
  in
  go 0

let quoted_after s marker =
  match find_sub s marker with
  | None -> None
  | Some i ->
      let j = i + String.length marker in
      let value, _ = parse_value s j in
      value

let col_index name =
  let rec go i = function
    | [] -> -1
    | c :: rest -> if c = name then i else go (i + 1) rest
  in
  go 0 columns

let field row name =
  let i = col_index name in
  if i < 0 then None else List.nth row i

let project cols row =
  List.map (fun name -> field row name) cols

let exec _db sql =
  if !fail_next_exec then begin
    fail_next_exec := false;
    Error (Db_error "injected exec failure")
  end
  else if starts_with sql "INSERT INTO kv" then
    match find_sub sql "VALUES (" with
    | Some i ->
        let values = parse_values (String.sub sql (i + 8) (String.length sql - i - 8)) in
        (match values with
         | Some key :: Some value :: _ ->
             if find_sub sql "json_extract(kv.value, '$.owner')" <> None then
               (* leader lease claim *)
               let owner = Option.value (quoted_after sql "json_extract(kv.value, '$.owner') = ") ~default:"" in
               let now =
                 match find_sub sql "'$.until') <= " with
                 | Some j ->
                     let rest = String.sub sql (j + 14) (String.length sql - j - 14) in
                     int_of_string (String.sub rest 0 (String.index rest ' '))
                 | None -> 0
               in
               let claimable =
                 match kv_get key with
                 | None -> true
                 | Some raw ->
                     json_field raw "owner" = Some owner
                     || (match json_field raw "until" with
                         | Some u -> int_of_string u <= now
                         | None -> false)
               in
               if claimable then begin
                 kv_put key value;
                 Ok [ key ]
               end
               else Ok []
             else begin
               kv_put key value;
               Ok []
             end
         | _ -> Error (Db_error "bad kv insert"))
    | None -> Error (Db_error "bad kv insert")
  else if starts_with sql "DELETE FROM kv WHERE key = " then
    match quoted_after sql "WHERE key = " with
    | Some key ->
        let owner_cond = quoted_after sql "json_extract(value, '$.owner') = " in
        let delete =
          match owner_cond with
          | None -> true
          | Some owner -> (
              match kv_get key with
              | Some raw -> json_field raw "owner" = Some owner
              | None -> false)
        in
        if delete then kv_rows := List.filter (fun (k, _) -> k <> key) !kv_rows;
        Ok []
    | None -> Error (Db_error "bad kv delete")
  else if starts_with sql "UPDATE kv SET value = " then
    match quoted_after sql "WHERE key = " with
    | Some key -> (
        match (parse_value sql 22, kv_get key) with
        | (Some value, _), Some raw
          when json_field raw "status" = Some "running" ->
            kv_put key value;
            Ok [ key ]
        | _ -> Ok [])
    | None -> Error (Db_error "bad kv update")
  else if starts_with sql "INSERT INTO blob_v2" then
    match find_sub sql "VALUES (" with
    | Some i ->
        let values = parse_values (String.sub sql (i + 8) (String.length sql - i - 8)) in
        rows := !rows @ [ values ];
        Ok []
    | None -> Error (Db_error "bad insert")
  else if starts_with sql "DELETE FROM blob_v2 WHERE id = " then
    match quoted_after sql "WHERE id = " with
    | Some id ->
        rows := List.filter (fun row -> field row "id" <> Some id) !rows;
        Ok []
    | None -> Error (Db_error "bad delete")
  else if starts_with sql "UPDATE blob_v2 SET " then
    match quoted_after sql "WHERE id = " with
    | None -> Error (Db_error "bad update")
    | Some id ->
        let set_part =
          match find_sub sql " WHERE id = " with
          | Some i -> String.sub sql 19 (i - 19)
          | None -> ""
        in
        let assignments =
          (* split on ", " outside quotes: blob_store only writes
             name/metadata/time_updated assignments *)
          let rec split i acc =
            if i >= String.length set_part then List.rev acc
            else
              match find_sub (String.sub set_part i (String.length set_part - i)) ", " with
              | None -> List.rev (String.sub set_part i (String.length set_part - i) :: acc)
              | Some k ->
                  split (i + k + 2) (String.sub set_part i k :: acc)
          in
          split 0 []
        in
        let apply row =
          if field row "id" <> Some id then row
          else
            List.map
              (fun (name, _) ->
                let rec find = function
                  | [] -> field row name
                  | a :: rest ->
                      let prefix = name ^ " = " in
                      if starts_with a prefix then
                        fst (parse_value a (String.length prefix))
                      else find rest
                in
                find assignments)
              (List.mapi (fun i name -> (name, i)) columns)
        in
        rows := List.map apply !rows;
        Ok []
  else Error (Db_error ("unsupported exec: " ^ sql))

let matches_where row sql =
  let ok = ref true in
  (match quoted_after sql "session_id = " with
   | Some sid -> if field row "session_id" <> Some sid then ok := false
   | None -> ());
  (match quoted_after sql "substr(mime, 1, length(" with
   | Some mime ->
       (match field row "mime" with
        | Some value ->
            if not (starts_with value mime) then ok := false
        | None -> ok := false)
   | None -> ());
  (match
     ( quoted_after sql "time_created < CAST(",
       quoted_after sql "time_created > CAST(" )
   with
   | Some time, _ ->
       let created = int_of_string (Option.value (field row "time_created") ~default:"0") in
       let t = int_of_string time in
       let id = Option.value (quoted_after sql "AND id > ") ~default:"" in
       let row_id = Option.value (field row "id") ~default:"" in
       if not (created < t || (created = t && row_id > id)) then ok := false
   | None, Some time ->
       let created = int_of_string (Option.value (field row "time_created") ~default:"0") in
       let t = int_of_string time in
       let id = Option.value (quoted_after sql "AND id < ") ~default:"" in
       let row_id = Option.value (field row "id") ~default:"" in
       if not (created > t || (created = t && row_id < id)) then ok := false
   | None, None -> ());
  !ok

let query _db cols sql =
  if starts_with sql "FROM kv" then
    let sorted = List.sort (fun (a, _) (b, _) -> compare a b) !kv_rows in
    let filtered =
      List.filter
        (fun (key, _) ->
          let ok = ref true in
          (match quoted_after sql "key >= " with
           | Some lo -> if key < lo then ok := false
           | None -> ());
          (match quoted_after sql "key < " with
           | Some hi -> if key >= hi then ok := false
           | None -> ());
          (match quoted_after sql "key > " with
           | Some after -> if key <= after then ok := false
           | None -> ());
          !ok)
        sorted
    in
    let limit =
      match find_sub sql " LIMIT " with
      | Some i -> int_of_string (String.sub sql (i + 7) (String.length sql - i - 7))
      | None -> List.length filtered
    in
    let rec take n = function
      | [] -> []
      | _ when n <= 0 -> []
      | x :: rest -> x :: take (n - 1) rest
    in
    Ok
      (List.map
         (fun (key, value) ->
           List.map
             (fun col -> if col = "key" then Some key else Some value)
             cols)
         (take limit filtered))
  else if starts_with sql "FROM blob_v2" then
    let filtered = List.filter (fun row -> matches_where row sql) !rows in
    let previous = starts_with sql "FROM blob_v2" && find_sub sql "ORDER BY time_created ASC" <> None in
    let sorted =
      List.sort
        (fun a b ->
          let ca = int_of_string (Option.value (field a "time_created") ~default:"0") in
          let cb = int_of_string (Option.value (field b "time_created") ~default:"0") in
          let ia = Option.value (field a "id") ~default:"" in
          let ib = Option.value (field b "id") ~default:"" in
          if previous then
            if ca <> cb then compare ca cb else compare ib ia
          else if ca <> cb then compare cb ca
          else compare ia ib)
        filtered
    in
    let limit =
      match find_sub sql " LIMIT " with
      | Some i ->
          int_of_string
            (String.sub sql (i + 7) (String.length sql - i - 7))
      | None -> List.length sorted
    in
    let rec take n = function
      | [] -> []
      | _ when n <= 0 -> []
      | x :: rest -> x :: take (n - 1) rest
    in
    Ok (List.map (project cols) (take limit sorted))
  else Error (Db_error ("unsupported query: " ^ sql))

let query_one _db cols sql =
  if starts_with sql "FROM kv WHERE key = " then
    match quoted_after sql "WHERE key = " with
    | Some key -> (
        match kv_get key with
        | Some value ->
            Ok
              (Some
                 (List.map
                    (fun col -> if col = "key" then Some key else Some value)
                    cols))
        | None -> Ok None)
    | None -> Ok None
  else if starts_with sql "FROM blob_ref_v2" then
    match quoted_after sql "blob_id = " with
    | Some id ->
        if List.mem id !refs then Ok (Some [ Some id ]) else Ok None
    | None -> Ok None
  else if starts_with sql "FROM blob_v2 WHERE id = " then
    match quoted_after sql "WHERE id = " with
    | Some id ->
        (match List.find_opt (fun row -> field row "id" = Some id) !rows with
         | Some row -> Ok (Some (project cols row))
         | None -> Ok None)
    | None -> Ok None
  else if starts_with sql "FROM blob_v2 WHERE hash = " then
    match quoted_after sql "WHERE hash = " with
    | Some hash ->
        (match List.find_opt (fun row -> field row "hash" = Some hash) !rows with
         | Some row -> Ok (Some (project cols row))
         | None -> Ok None)
    | None -> Ok None
  else Error (Db_error ("unsupported query_one: " ^ sql))

let transaction _db f = Ok (f ())
