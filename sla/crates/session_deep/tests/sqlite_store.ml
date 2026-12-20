type t = {
  exec_log : string list ref;
  query_log : string list ref;
  seed_log : string list ref;
  inbox_rows : string option list list ref;
  v2_rows : string option list list ref;
  inbox_error : bool ref;
  v2_error : bool ref;
  seq_rows : (string * string * int) list ref;
  repl_rows : (string * int * string) list ref;
}

let create () =
  {
    exec_log = ref [];
    query_log = ref [];
    seed_log = ref [];
    inbox_rows = ref [];
    v2_rows = ref [];
    inbox_error = ref false;
    v2_error = ref false;
    seq_rows = ref [];
    repl_rows = ref [];
  }

let hex_encode s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    s;
  Buffer.contents buf

let sql_text s = "CAST(x'" ^ hex_encode s ^ "' AS TEXT)"
let sql_text_opt = function None -> "NULL" | Some s -> sql_text s

let exec db script =
  db.exec_log := !(db.exec_log) @ [ script ];
  Ok []

let contains hay needle =
  let n = String.length hay and m = String.length needle in
  let rec go i = i + m <= n && (String.sub hay i m = needle || go (i + 1)) in
  m = 0 || go 0

let query db _columns rest =
  if contains rest "FROM session_inbox" then begin
    db.query_log := !(db.query_log) @ [ "attach_inbox" ];
    if !(db.inbox_error) then Error "inbox query failed"
    else Ok !(db.inbox_rows)
  end
  else if contains rest "FROM session_v2" then begin
    db.query_log := !(db.query_log) @ [ "attach_v2" ];
    if !(db.v2_error) then Error "v2 query failed" else Ok !(db.v2_rows)
  end
  else Ok []

let hex_decode s =
  let n = String.length s in
  let buf = Buffer.create (n / 2) in
  let hexval c =
    if c >= '0' && c <= '9' then Char.code c - Char.code '0'
    else if c >= 'a' && c <= 'f' then Char.code c - Char.code 'a' + 10
    else if c >= 'A' && c <= 'F' then Char.code c - Char.code 'A' + 10
    else 0
  in
  let rec go i =
    if i + 1 < n then begin
      Buffer.add_char buf (Char.chr ((hexval s.[i] * 16) + hexval s.[i + 1]));
      go (i + 2)
    end
  in
  go 0;
  Buffer.contents buf

let session_id_of_rest rest =
  let marker = "CAST(x'" in
  let n = String.length rest and m = String.length marker in
  let rec find i =
    if i + m > n then None
    else if String.sub rest i m = marker then Some (i + m)
    else find (i + 1)
  in
  match find 0 with
  | None -> ""
  | Some start -> (
      match String.index_from_opt rest start '\'' with
      | None -> ""
      | Some stop -> hex_decode (String.sub rest start (stop - start)))

let query_one db _columns rest =
  let sid = session_id_of_rest rest in
  db.query_log := !(db.query_log) @ [ "repl_visible " ^ sid ];
  match List.find_opt (fun (id, _, _) -> id = sid) !(db.repl_rows) with
  | None -> Ok None
  | Some (_, mode, value) -> (
      match mode with
      | 0 -> Error "repl query failed"
      | 2 -> Ok (Some [ None ])
      | 3 -> Ok (Some [ Some value ])
      | _ -> Ok None)

let message_seq db session_id message_id =
  db.query_log :=
    !(db.query_log) @ [ "message_seq " ^ session_id ^ " " ^ message_id ];
  List.find_map
    (fun (sid, mid, seq) ->
      if sid = session_id && mid = message_id then Some seq else None)
    !(db.seq_rows)

let instruction_fork_seed db ~parent_id ~child_id ~copied_seq =
  db.seed_log :=
    !(db.seed_log)
    @ [
        Printf.sprintf "seed parent=%s child=%s copied_seq=%d" parent_id
          child_id copied_seq;
      ]
