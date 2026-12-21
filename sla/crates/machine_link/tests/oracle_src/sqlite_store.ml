(* Oracle slice of lib/sqlite_store.ml: the surface
   machine_link.ml uses (t, sql_text, exec, query, open_store),
   backed by the real sqlite3 CLI against a file, with the
   same encoded-column query protocol and the kv/machine
   schema from the real bootstrap. *)

type error =
  | Sqlite_error of string
  | Decode_error of string

type t = { path : string; sqlite3 : string; mutex : Mutex.t }

let hex_encode s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter (fun c -> Printf.bprintf buf "%02x" (Char.code c)) s;
  Buffer.contents buf

let hex_decode s =
  let digit = function
    | '0' .. '9' as c -> Char.code c - Char.code '0'
    | 'a' .. 'f' as c -> Char.code c - Char.code 'a' + 10
    | 'A' .. 'F' as c -> Char.code c - Char.code 'A' + 10
    | _ -> invalid_arg "bad hex"
  in
  if String.length s mod 2 <> 0 then invalid_arg "bad hex";
  String.init (String.length s / 2) (fun i ->
      Char.chr ((digit s.[2 * i] * 16) + digit s.[(2 * i) + 1]))

let sql_text s = "CAST(x'" ^ hex_encode s ^ "' AS TEXT)"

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

let schema_sql =
  "CREATE TABLE IF NOT EXISTS `kv` (\n\
   `key` text PRIMARY KEY,\n\
   `value` text NOT NULL,\n\
   `time_created` integer NOT NULL,\n\
   `time_updated` integer NOT NULL\n\
   );\n\
   CREATE TABLE IF NOT EXISTS `machine` (\n\
   `id` text PRIMARY KEY,\n\
   `key` text,\n\
   `time_created` integer NOT NULL\n\
   );\n"

let run_cli store script =
  let out_file = Filename.temp_file "ml_sqlite_out" ".txt" in
  let err_file = Filename.temp_file "ml_sqlite_err" ".txt" in
  let in_file = Filename.temp_file "ml_sqlite_in" ".sql" in
  let oc = open_out_bin in_file in
  output_string oc ".bail on\n.mode list\n.headers off\n";
  output_string oc script;
  close_out oc;
  let cmd =
    Printf.sprintf "%s %s < %s > %s 2> %s" (Filename.quote store.sqlite3)
      (Filename.quote store.path) (Filename.quote in_file)
      (Filename.quote out_file) (Filename.quote err_file)
  in
  let rc = Sys.command cmd in
  let read_all file =
    let ic = open_in_bin file in
    let buf = Buffer.create 1024 in
    (try
       while true do
         Buffer.add_string buf (input_line ic);
         Buffer.add_char buf '\n'
       done
     with End_of_file -> ());
    close_in ic;
    Buffer.contents buf
  in
  let out = read_all out_file in
  let err = read_all err_file in
  List.iter (fun f -> try Sys.remove f with _ -> ()) [ out_file; err_file; in_file ];
  if rc <> 0 then Error (Sqlite_error err)
  else
    Ok
      (String.split_on_char '\n' out
       |> List.filter (fun line -> line <> ""))

let exec store script =
  Mutex.lock store.mutex;
  let result = run_cli store script in
  Mutex.unlock store.mutex;
  result

let query store columns rest =
  match exec store (select_encoded columns rest) with
  | Error _ as error -> error
  | Ok lines -> (
      try
        Ok
          (List.filter_map
             (fun line ->
               if is_encoded_row line then Some (decode_row line) else None)
             lines)
      with Invalid_argument message -> Error (Decode_error message))

let open_store ?(sqlite3 = "sqlite3") ?(schema = true) path =
  let store = { path; sqlite3; mutex = Mutex.create () } in
  if schema then
    match exec store schema_sql with
    | Ok _ -> Ok store
    | Error _ as error -> error
  else Ok store
