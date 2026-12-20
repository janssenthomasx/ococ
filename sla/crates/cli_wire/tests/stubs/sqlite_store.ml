(* Pattern-matching sqlite stub: decodes CAST(x'..' AS TEXT)
   literals and applies kv/project table semantics. *)

type error =
  | Sqlite_error of string
  | Not_found of string
  | Decode_error of string
  | Invalid of string

let error_to_string = function
  | Sqlite_error message -> message
  | Not_found message -> "not found: " ^ message
  | Decode_error message -> message
  | Invalid message -> message

type t = { token : int; path : string }

let token db = db.token
let path db = db.path
let make ~token ~path = { token; path }

let sql_text s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    s;
  "CAST(x'" ^ Buffer.contents buf ^ "' AS TEXT)"

(* kv table: key -> (value, created, updated) *)
let kv : (string, string * int * int) Hashtbl.t = Hashtbl.create 16

(* project table: id -> commands text option *)
let projects : (string, string option) Hashtbl.t = Hashtbl.create 4

let seed_kv key value =
  Hashtbl.replace kv key (value, 1, 1)

let seed_project id commands = Hashtbl.replace projects id commands

let reset_tables () =
  Hashtbl.clear kv;
  Hashtbl.clear projects

let open_script : (string * (int, string) result) list ref = ref []

let hex_value c =
  if c >= '0' && c <= '9' then Char.code c - Char.code '0'
  else if c >= 'a' && c <= 'f' then Char.code c - Char.code 'a' + 10
  else if c >= 'A' && c <= 'F' then Char.code c - Char.code 'A' + 10
  else -1

let decode_hex hex =
  let buf = Buffer.create (String.length hex / 2) in
  let rec go i =
    if i + 1 < String.length hex then begin
      let hi = hex_value hex.[i] and lo = hex_value hex.[i + 1] in
      if hi >= 0 && lo >= 0 then Buffer.add_char buf (Char.chr ((hi * 16) + lo));
      go (i + 2)
    end
  in
  go 0;
  Buffer.contents buf

let cast_literals sql =
  let marker = "CAST(x'" in
  let mlen = String.length marker in
  let n = String.length sql in
  let rec find i acc =
    if i + mlen > n then List.rev acc
    else if String.sub sql i mlen = marker then
      match String.index_from_opt sql (i + mlen) '\'' with
      | Some stop ->
          let hex = String.sub sql (i + mlen) (stop - i - mlen) in
          find (stop + 1) (decode_hex hex :: acc)
      | None -> List.rev acc
    else find (i + 1) acc
  in
  find 0 []

let starts_with s prefix =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let exec _db sql =
  Trace.add ("sql.exec|" ^ sql);
  if starts_with sql "INSERT INTO kv" then
    match cast_literals sql with
    | key :: value :: _ ->
        let now = int_of_float (Unix.gettimeofday () *. 1000.) in
        let created =
          match Hashtbl.find_opt kv key with
          | Some (_, created, _) -> created
          | None -> now
        in
        Hashtbl.replace kv key (value, created, now)
    | _ -> ()
  else if starts_with sql "DELETE FROM kv" then
    match cast_literals sql with
    | key :: _ -> Hashtbl.remove kv key
    | [] -> ()
  else if starts_with sql "UPDATE session_inbox" then ()
  else ();
  Ok ()

let query _db columns sql =
  Trace.add ("sql.query|" ^ String.concat "," columns ^ "|" ^ sql);
  match cast_literals sql with
  | lo :: hi :: _ ->
      let rows =
        Hashtbl.fold
          (fun key (value, _, _) acc ->
            if key >= lo && key < hi then (key, value) :: acc else acc)
          kv []
        |> List.sort (fun (a, _) (b, _) -> String.compare a b)
      in
      Ok (List.map (fun (k, v) -> [ Some k; Some v ]) rows)
  | _ -> Ok []

let query_one _db columns sql =
  Trace.add ("sql.query_one|" ^ String.concat "," columns ^ "|" ^ sql);
  if starts_with sql "FROM kv" then
    match cast_literals sql with
    | key :: _ -> (
        match Hashtbl.find_opt kv key with
        | Some (value, _, _) -> Ok (Some [ Some value ])
        | None -> Ok None)
    | [] -> Ok None
  else if starts_with sql "FROM project" then
    match cast_literals sql with
    | id :: _ -> (
        match Hashtbl.find_opt projects id with
        | Some (Some text) -> Ok (Some [ Some text ])
        | Some None -> Ok (Some [ None ])
        | None -> Ok None)
    | [] -> Ok None
  else Ok None

let open_store ?sqlite3:_ ?(schema = true) path =
  ignore schema;
  match List.assoc_opt path !open_script with
  | Some (Error message) ->
      Trace.add ("db.open|err|" ^ path ^ "|" ^ message);
      Error (Sqlite_error message)
  | Some (Ok token) ->
      Trace.add ("db.open|" ^ path);
      Ok { token; path }
  | None ->
      Trace.add ("db.open|" ^ path);
      Ok { token = 7; path }

let close _db = Trace.add "db.close"
