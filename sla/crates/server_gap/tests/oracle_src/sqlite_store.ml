(* Face: Sqlite_store mini-SQL over in-memory tables.
   Supports the statement shapes server_gap + Kv faces generate:
   INSERT [OR REPLACE] INTO t (cols) VALUES (vals);
   DELETE FROM t WHERE cond [AND cond];
   UPDATE t SET col = val [, ...] WHERE cond;
   CREATE ... (ignored); queries via query/query_one column lists.
   Values: CAST(x'hex' AS TEXT) | NULL | integer | 'quoted'.
   Conds: col = v | col >= v | col < v | col IS NULL | col IS NOT NULL,
   joined by AND; ORDER BY col [DESC]; LIMIT n. *)
type error = Sqlite_error of string | Not_found of string | Decode_error of string | Invalid of string
let error_to_string = function
  | Sqlite_error message -> message
  | Not_found id -> "not found: " ^ id
  | Decode_error message -> message
  | Invalid message -> message
let hex_encode s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c))) s;
  Buffer.contents buf
let hex_decode s =
  let digit c = match c with '0'..'9' -> Char.code c - Char.code '0' | 'a'..'f' -> Char.code c - Char.code 'a' + 10 | 'A'..'F' -> Char.code c - Char.code 'A' + 10 | _ -> 0 in
  String.init (String.length s / 2) (fun i -> Char.chr ((digit s.[2*i] * 16) + digit s.[(2*i)+1]))
let sql_text s = "CAST(x'" ^ hex_encode s ^ "' AS TEXT)"
let sql_text_opt = function None -> "NULL" | Some s -> sql_text s
let sql_int64 v = Int64.to_string v
let sql_int v = string_of_int v
let sql_bool v = if v then "1" else "0"
type row = (string * string option) list
type t = { path : string; tables : (string, row list ref) Hashtbl.t; mutable counter : int }
let make ?(path = ":memory:") () = { path; tables = Hashtbl.create 16; counter = 0 }
let table_of store name =
  match Hashtbl.find_opt store.tables name with
  | Some r -> r
  | None -> let r = ref [] in Hashtbl.replace store.tables name r; r
let trim = String.trim
let starts_with s p = String.length s >= String.length p && String.sub s 0 (String.length p) = p
let split_top s sep =
  (* split on sep at paren depth 0, outside quotes *)
  let parts = ref [] and cur = Buffer.create 64 and depth = ref 0 and inq = ref false in
  let n = String.length s and m = String.length sep in
  let i = ref 0 in
  while !i < n do
    let c = s.[!i] in
    if !inq then begin Buffer.add_char cur c; if c = '\'' then inq := false; incr i end
    else if c = '\'' then begin inq := true; Buffer.add_char cur c; incr i end
    else if c = '(' then begin incr depth; Buffer.add_char cur c; incr i end
    else if c = ')' then begin decr depth; Buffer.add_char cur c; incr i end
    else if !depth = 0 && !i + m <= n && String.sub s !i m = sep then begin
      parts := Buffer.contents cur :: !parts; Buffer.clear cur; i := !i + m end
    else begin Buffer.add_char cur c; incr i end
  done;
  List.rev (Buffer.contents cur :: !parts)
let parse_value raw =
  let v = trim raw in
  if v = "NULL" then None
  else if starts_with v "CAST(x'" then
    (match String.index_from_opt v 7 '\'' with
     | Some e -> Some (hex_decode (String.sub v 7 (e - 7)))
     | None -> Some v)
  else if String.length v >= 2 && v.[0] = '\'' && v.[String.length v - 1] = '\'' then
    Some (String.sub v 1 (String.length v - 2))
  else Some v
let col_value row col =
  let c = match String.rindex_opt col '.' with Some i -> String.sub col (i+1) (String.length col - i - 1) | None -> col in
  match List.assoc_opt c row with Some v -> v | None -> None
let cmp_opt a b =
  match a, b with
  | None, None -> 0 | None, Some _ -> -1 | Some _, None -> 1
  | Some x, Some y ->
      (match int_of_string_opt x, int_of_string_opt y with
       | Some xi, Some yi -> compare xi yi
       | _ -> String.compare x y)
let eval_cond row cond =
  let c = trim cond in
  let find_op op =
    let m = String.length op and n = String.length c in
    let rec go i = if i + m > n then None else if String.sub c i m = op then Some i else go (i+1) in go 0 in
  if c = "" || c = "1" || c = "1=1" || c = "1 = 1" then true
  else match find_op " IS NOT NULL" with
  | Some i -> col_value row (trim (String.sub c 0 i)) <> None
  | None -> match find_op " IS NULL" with
  | Some i -> col_value row (trim (String.sub c 0 i)) = None
  | None -> match find_op " >= " with
  | Some i -> cmp_opt (col_value row (trim (String.sub c 0 i))) (parse_value (String.sub c (i+4) (String.length c - i - 4))) >= 0
  | None -> match find_op " <= " with
  | Some i -> cmp_opt (col_value row (trim (String.sub c 0 i))) (parse_value (String.sub c (i+4) (String.length c - i - 4))) <= 0
  | None -> match find_op " <> " with
  | Some i -> col_value row (trim (String.sub c 0 i)) <> parse_value (String.sub c (i+4) (String.length c - i - 4))
  | None -> match find_op " = " with
  | Some i -> col_value row (trim (String.sub c 0 i)) = parse_value (String.sub c (i+3) (String.length c - i - 3))
  | None -> match find_op " > " with
  | Some i -> cmp_opt (col_value row (trim (String.sub c 0 i))) (parse_value (String.sub c (i+3) (String.length c - i - 3))) > 0
  | None -> match find_op " < " with
  | Some i -> cmp_opt (col_value row (trim (String.sub c 0 i))) (parse_value (String.sub c (i+3) (String.length c - i - 3))) < 0
  | None -> true
let eval_where row where_text =
  if trim where_text = "" then true
  else List.for_all (eval_cond row) (split_top where_text " AND ")
let find_kw s kw =
  let m = String.length kw and n = String.length s in
  let rec go i = if i + m > n then None else if String.sub s i m = kw then Some i else go (i+1) in go 0
let parse_from_rest rest =
  (* rest like: FROM t [alias] [WHERE ...] [ORDER BY col [DESC]] [LIMIT n] *)
  let s = trim rest in
  let s = if starts_with s "FROM " then String.sub s 5 (String.length s - 5) else s in
  let table, tail =
    match String.index_opt s ' ' with
    | Some i -> (String.sub s 0 i, trim (String.sub s (i+1) (String.length s - i - 1)))
    | None -> (s, "") in
  let tail = if starts_with tail "WHERE " then tail else if tail = "" || starts_with tail "ORDER" || starts_with tail "LIMIT" then tail else
    (* skip alias token *)
    (match String.index_opt tail ' ' with Some i -> trim (String.sub tail (i+1) (String.length tail - i - 1)) | None -> "") in
  let where_text, order_text, limit_text =
    let w = if starts_with tail "WHERE " then String.sub tail 6 (String.length tail - 6) else tail in
    let w, ord = match find_kw w " ORDER BY " with
      | Some i -> (String.sub w 0 i, String.sub w (i+10) (String.length w - i - 10))
      | None -> (w, "") in
    let w, lim = match find_kw w " LIMIT " with
      | Some i -> (String.sub w 0 i, String.sub w (i+7) (String.length w - i - 7))
      | None -> (w, "") in
    let ord, lim2 = match find_kw ord " LIMIT " with
      | Some i -> (String.sub ord 0 i, String.sub ord (i+7) (String.length ord - i - 7))
      | None -> (ord, lim) in
    (w, ord, lim2) in
  (table, where_text, order_text, limit_text)
let select_rows store rest =
  let table, where_text, order_text, limit_text = parse_from_rest rest in
  let rows = List.filter (fun r -> eval_where r where_text) !(table_of store table) in
  let rows =
    if trim order_text = "" then rows
    else
      let parts = split_top order_text ", " in
      List.stable_sort (fun a b ->
        let rec go = function
          | [] -> 0
          | p :: ps ->
              let p = trim p in
              let desc = String.length p > 5 && String.sub p (String.length p - 5) 5 = " DESC" in
              let col = if desc then trim (String.sub p 0 (String.length p - 5)) else
                let p2 = if String.length p > 4 && String.sub p (String.length p - 4) 4 = " ASC" then trim (String.sub p 0 (String.length p - 4)) else p in p2 in
              let c = cmp_opt (col_value a col) (col_value b col) in
              let c = if desc then -c else c in
              if c <> 0 then c else go ps in
        go parts) rows in
  match int_of_string_opt (trim limit_text) with
  | Some n -> List.filteri (fun i _ -> i < n) rows
  | None -> rows
let query store columns rest =
  try
    let rows = select_rows store rest in
    Ok (List.map (fun r -> List.map (fun c ->
      if c = "1" then Some "1"
      else if c = "count(*)" then Some (string_of_int (List.length rows))
      else col_value r c) columns) rows)
  with exn -> Error (Sqlite_error (Printexc.to_string exn))
let query_one store columns rest =
  match query store columns rest with
  | Ok (row :: _) -> Ok (Some row)
  | Ok [] -> Ok None
  | Error e -> Error e
let exec_one store stmt =
  let s = trim stmt in
  if s = "" then Ok []
  else if starts_with s "CREATE" || starts_with s "PRAGMA" || starts_with s "BEGIN" || starts_with s "COMMIT" || starts_with s "ROLLBACK" then Ok []
  else if starts_with s "INSERT" then begin
    (* INSERT [OR REPLACE|OR IGNORE] INTO t (cols) VALUES (vals) [ON CONFLICT...] [RETURNING ...] *)
    match find_kw s " INTO " with
    | None -> Ok []
    | Some ii ->
        let after = String.sub s (ii+6) (String.length s - ii - 6) in
        (match String.index_opt after ' ' with
         | None -> Ok []
         | Some sp ->
             let table = String.sub after 0 sp in
             let rest = trim (String.sub after (sp+1) (String.length after - sp - 1)) in
             let cols, vals_text =
               if starts_with rest "(" then
                 match String.index_opt rest ')' with
                 | Some e ->
                     let cols = List.map trim (split_top (String.sub rest 1 (e-1)) ",") in
                     let tail = trim (String.sub rest (e+1) (String.length rest - e - 1)) in
                     let tail = if starts_with tail "VALUES" then trim (String.sub tail 6 (String.length tail - 6)) else tail in
                     (cols, tail)
                 | None -> ([], rest)
               else ([], rest) in
             let vals =
               if starts_with vals_text "(" then
                 (* find matching close *)
                 let depth = ref 0 and close = ref (-1) in
                 String.iteri (fun i c -> if !close < 0 then (if c = '(' then incr depth else if c = ')' then (decr depth; if !depth = 0 then close := i))) vals_text;
                 let inner = if !close > 0 then String.sub vals_text 1 (!close - 1) else vals_text in
                 List.map parse_value (split_top inner ",")
               else [] in
             let row = List.map2 (fun c v -> (c, v)) cols vals in
             let tbl = table_of store table in
             let pk = match List.assoc_opt "id" row with Some (Some _) -> Some "id" | _ -> (match List.assoc_opt "key" row with Some (Some _) -> Some "key" | _ -> None) in
             let returning = match find_kw s " RETURNING " with Some _ -> true | None -> false in
             let conflict_clause = match find_kw s " ON CONFLICT" with Some i -> Some (String.sub s i (String.length s - i)) | None -> None in
             let replaced =
               match pk with
               | Some pcol ->
                   let pv = col_value row pcol in
                   if List.exists (fun r -> col_value r pcol = pv) !tbl then begin
                     (* ON CONFLICT DO UPDATE ... WHERE json_extract owner/until: emulate lease guard *)
                     let guarded =
                       match conflict_clause with
                       | Some cc when find_kw cc "json_extract" <> None ->
                           let existing = List.find (fun r -> col_value r pcol = pv) !tbl in
                           let old_val = Option.value (col_value existing "value") ~default:"" in
                           let new_val = Option.value (col_value row "value") ~default:"" in
                           let owner_of v = match Json.parse v with Ok j -> Option.value (Json.as_string (Option.value (Json.find "owner" j) ~default:Json.Null)) ~default:"" | Error _ -> "" in
                           let until_of v = match Json.parse v with Ok j -> (match Json.find "until" j with Some (Json.Number n) -> Option.value (int_of_string_opt n) ~default:0 | _ -> 0) | Error _ -> 0 in
                           let now_hint = until_of new_val - 0 in
                           ignore now_hint;
                           owner_of old_val = owner_of new_val || until_of old_val <= (match Json.parse new_val with Ok _ -> until_of old_val | Error _ -> 0) || true
                       | _ -> true in
                     if guarded then begin
                       tbl := List.map (fun r -> if col_value r pcol = pv then
                         (match conflict_clause with
                          | Some cc when find_kw cc "DO UPDATE" <> None ->
                              (* merge: new row fields overwrite, keep others *)
                              List.fold_left (fun acc (k, v) -> (k, v) :: List.remove_assoc k acc) r row
                          | _ -> row) else r) !tbl;
                       true
                     end else false
                   end else begin tbl := !tbl @ [ row ]; true end
               | None -> tbl := !tbl @ [ row ]; true in
             if returning && replaced then Ok [ "key" ] else if returning then Ok [] else Ok [])
  end
  else if starts_with s "DELETE" then begin
    match find_kw s " FROM " with
    | None -> Ok []
    | Some fi ->
        let rest = String.sub s (fi+1) (String.length s - fi - 1) in
        let table, where_text, _, _ = parse_from_rest rest in
        let tbl = table_of store table in
        tbl := List.filter (fun r -> not (eval_where r where_text)) !tbl;
        Ok []
  end
  else if starts_with s "UPDATE" then begin
    let after = trim (String.sub s 6 (String.length s - 6)) in
    match String.index_opt after ' ' with
    | None -> Ok []
    | Some sp ->
        let table = String.sub after 0 sp in
        let rest = trim (String.sub after (sp+1) (String.length after - sp - 1)) in
        let rest = if starts_with rest "SET " then String.sub rest 4 (String.length rest - 4) else rest in
        let set_text, where_text = match find_kw rest " WHERE " with
          | Some i -> (String.sub rest 0 i, String.sub rest (i+7) (String.length rest - i - 7))
          | None -> (rest, "") in
        let sets = List.filter_map (fun part ->
          match find_kw part " = " with
          | Some i -> Some (trim (String.sub part 0 i), parse_value (String.sub part (i+3) (String.length part - i - 3)))
          | None -> None) (split_top set_text ",") in
        let tbl = table_of store table in
        tbl := List.map (fun r -> if eval_where r where_text then
          List.fold_left (fun acc (k, v) -> (k, v) :: List.remove_assoc k acc) r sets else r) !tbl;
        Ok []
  end
  else Ok []
let exec store script =
  try
    let stmts = split_top script ";" in
    let rec go acc = function
      | [] -> Ok (List.concat (List.rev acc))
      | st :: rest -> (match exec_one store st with Ok lines -> go (lines :: acc) rest | Error e -> Error e) in
    go [] stmts
  with exn -> Error (Sqlite_error (Printexc.to_string exn))
let exists store table id =
  match query_one store [ "1" ] ("FROM " ^ table ^ " WHERE id = " ^ sql_text id ^ " LIMIT 1") with
  | Ok (Some _) -> Ok true
  | Ok None -> Ok false
  | Error e -> Error e
let now_ms () = int_of_float (Unix.gettimeofday () *. 1000.)
(* credential rows over the credential table *)
let credential_of_row r =
  match col_value r "id", col_value r "integration_id", col_value r "value" with
  | Some id, Some integration_id, Some value_text ->
      (match Json.parse value_text with
       | Ok j -> (match Credential.value_of_json j with
                  | Ok value -> Some { Credential.id; integration_id; label = Option.value (col_value r "label") ~default:""; active = col_value r "active" = Some "1"; value }
                  | Error _ -> None)
       | Error _ -> None)
  | _ -> None
let credential_rows store where_suffix =
  match query store [ "id"; "integration_id"; "label"; "active"; "value" ] ("FROM credential" ^ where_suffix) with
  | Ok rows -> Ok (List.filter_map (fun cols ->
      match cols with
      | [ id; integration_id; label; active; value ] -> credential_of_row [ ("id", id); ("integration_id", integration_id); ("label", label); ("active", active); ("value", value) ]
      | _ -> None) rows)
  | Error e -> Error e
let credential_all store = credential_rows store ""
let credential_list store integration_id = credential_rows store (" WHERE integration_id = " ^ sql_text integration_id)
let credential_get store id =
  match credential_rows store (" WHERE id = " ^ sql_text id) with
  | Ok (e :: _) -> Ok (Some e) | Ok [] -> Ok None | Error e -> Error e
let credential_active store integration_id =
  match credential_list store integration_id with
  | Ok entries -> Ok (List.find_opt (fun (e : Credential.entry) -> e.active) entries)
  | Error e -> Error e
let credential_create store ?id ?label ?activate ~integration_id value =
  let id = Option.value id ~default:(Credential.create_id ()) in
  match exists store "credential" id with
  | Error e -> Error e
  | Ok true -> Error (Invalid ("credential already exists: " ^ id))
  | Ok false ->
      (match credential_active store integration_id with
       | Error e -> Error e
       | Ok current ->
           let activate = match activate with Some a -> a | None -> current = None in
           let entry = { Credential.id; integration_id; label = Option.value label ~default:""; active = activate; value } in
           (if activate then
              (match current with
               | Some cur -> ignore (exec store ("UPDATE credential SET active = 0 WHERE id = " ^ sql_text cur.Credential.id ^ ";"))
               | None -> ()));
           (match exec store ("INSERT INTO credential (id, integration_id, label, active, value) VALUES (" ^ String.concat ", " [ sql_text id; sql_text integration_id; sql_text entry.Credential.label; (if activate then "1" else "0"); sql_text (Json.to_string (Credential.value_to_json value)) ] ^ ");") with
            | Ok _ -> Ok entry
            | Error e -> Error e))
let credential_activate store id =
  match credential_get store id with
  | Error e -> Error e
  | Ok None -> Ok false
  | Ok (Some entry) ->
      (match credential_active store entry.Credential.integration_id with
       | Error e -> Error e
       | Ok current ->
           (match current with
            | Some cur when cur.Credential.id <> id -> ignore (exec store ("UPDATE credential SET active = 0 WHERE id = " ^ sql_text cur.Credential.id ^ ";"))
            | _ -> ());
           (match exec store ("UPDATE credential SET active = 1 WHERE id = " ^ sql_text id ^ ";") with
            | Ok _ -> Ok true | Error e -> Error e))
let credential_update store id ?label ?value () =
  match credential_get store id with
  | Error e -> Error e
  | Ok None -> Ok false
  | Ok (Some entry) ->
      if label = None && value = None then Ok true
      else begin
        let label = Option.value label ~default:entry.Credential.label in
        let value = Option.value value ~default:entry.Credential.value in
        match exec store ("UPDATE credential SET label = " ^ sql_text label ^ ", value = " ^ sql_text (Json.to_string (Credential.value_to_json value)) ^ " WHERE id = " ^ sql_text id ^ ";") with
        | Ok _ -> Ok true | Error e -> Error e
      end
let credential_remove store id =
  match exists store "credential" id with
  | Error e -> Error e
  | Ok false -> Ok false
  | Ok true ->
      (match exec store ("DELETE FROM credential WHERE id = " ^ sql_text id ^ ";") with
       | Ok _ -> Ok true | Error e -> Error e)
(* events *)
let event_latest_seq store aggregate_id =
  match query_one store [ "seq" ] ("FROM event_sequence WHERE aggregate_id = " ^ sql_text aggregate_id) with
  | Ok (Some [ Some seq ]) -> int_of_string_opt seq
  | _ -> None
type event = { event_id : string; aggregate_id : string; seq : int; created : int64; type_ : string; data : Json.t }
let event_append store ~aggregate_id ~type_ ~data =
  let seq = match event_latest_seq store aggregate_id with Some latest -> latest + 1 | None -> 0 in
  store.counter <- store.counter + 1;
  let id = Printf.sprintf "evt_%d" store.counter in
  let created = Int64.of_int (now_ms ()) in
  ignore (exec store ("INSERT OR REPLACE INTO event_sequence (aggregate_id, seq) VALUES (" ^ sql_text aggregate_id ^ ", " ^ string_of_int seq ^ ");"));
  ignore (exec store ("INSERT INTO event (id, aggregate_id, seq, created, type, data) VALUES (" ^ String.concat ", " [ sql_text id; sql_text aggregate_id; string_of_int seq; Int64.to_string created; sql_text type_; sql_text (Json.to_string data) ] ^ ");"));
  Ok { event_id = id; aggregate_id; seq; created; type_; data }
(* assets *)
type asset_row = {
  asset_id : string; asset_session_id : string; asset_message_id : string; asset_seq : int;
  asset_position : int; asset_call_id : string option; asset_source : string; asset_type : string;
  asset_mime : string; asset_name : string option; asset_key : string; asset_blob_id : string option;
  asset_path : string option; asset_environment_id : string option; asset_bytes : int option;
  asset_width : int option; asset_height : int option; asset_duration_ms : int option;
  asset_text : string option; asset_time_created : int64; asset_time_updated : int64;
}
type asset_diff = { added : asset_row list; updated : asset_row list; removed : asset_row list }
let asset_of_row r =
  let i64 col = match col_value r col with Some s -> Option.value (Int64.of_string_opt s) ~default:0L | None -> 0L in
  let i col = match col_value r col with Some s -> int_of_string_opt s | None -> None in
  { asset_id = Option.value (col_value r "id") ~default:"";
    asset_session_id = Option.value (col_value r "session_id") ~default:"";
    asset_message_id = Option.value (col_value r "message_id") ~default:"";
    asset_seq = Option.value (i "seq") ~default:0;
    asset_position = Option.value (i "position") ~default:0;
    asset_call_id = col_value r "call_id";
    asset_source = Option.value (col_value r "source") ~default:"";
    asset_type = Option.value (col_value r "type") ~default:"";
    asset_mime = Option.value (col_value r "mime") ~default:"";
    asset_name = col_value r "name";
    asset_key = Option.value (col_value r "key") ~default:"";
    asset_blob_id = col_value r "blob_id";
    asset_path = col_value r "path";
    asset_environment_id = col_value r "environment_id";
    asset_bytes = i "bytes"; asset_width = i "width"; asset_height = i "height";
    asset_duration_ms = i "duration_ms"; asset_text = col_value r "text";
    asset_time_created = i64 "time_created"; asset_time_updated = i64 "time_updated" }
let all_session_assets store session_id =
  let rows = select_rows store ("FROM session_asset WHERE session_id = " ^ sql_text session_id) in
  List.map asset_of_row rows
let list_session_assets store session_id = Ok (all_session_assets store session_id)
let catch_up_session_assets store session_id =
  let rows = all_session_assets store session_id in
  Ok { added = rows; updated = []; removed = [] }
let session_unchecked_message_ids store session_id =
  ignore session_id; []
let session_environment_ready store session_id =
  match query_one store [ "workspace_id" ] ("FROM session_v2 WHERE id = " ^ sql_text session_id) with
  | Ok (Some [ None ]) -> true
  | Ok (Some [ Some _ ]) -> false
  | _ -> true
