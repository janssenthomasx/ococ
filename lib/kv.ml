(* KV service (core/src/kv.ts + kv/lease.ts): JSON values in the kv
   table, invalid JSON is a miss, prefix scans page in key order. *)

type entry = { key : string; value : Json.t }
type scan_result = { entries : entry list; next : string option }

let prefix_end prefix =
  (* code points of prefix *)
  let points = ref [] in
  let i = ref 0 in
  let n = String.length prefix in
  while !i < n do
    let b = Char.code prefix.[!i] in
    let len, cp =
      if b < 0x80 then (1, b)
      else if b < 0xe0 then
        (2, ((b land 0x1f) lsl 6) lor (Char.code prefix.[!i + 1] land 0x3f))
      else if b < 0xf0 then
        ( 3,
          ((b land 0x0f) lsl 12)
          lor ((Char.code prefix.[!i + 1] land 0x3f) lsl 6)
          lor (Char.code prefix.[!i + 2] land 0x3f) )
      else
        ( 4,
          ((b land 0x07) lsl 18)
          lor ((Char.code prefix.[!i + 1] land 0x3f) lsl 12)
          lor ((Char.code prefix.[!i + 2] land 0x3f) lsl 6)
          lor (Char.code prefix.[!i + 3] land 0x3f) )
    in
    points := (!i, len, cp) :: !points;
    i := !i + len
  done;
  let points = List.rev !points in
  let rec find_last = function
    | [] -> None
    | (pos, _len, cp) :: rest ->
        if cp < 0x10ffff then
          match find_last rest with Some _ as later -> later | None -> Some (pos, cp)
        else find_last rest
  in
  match find_last points with
  | None -> None
  | Some (pos, cp) ->
      let buf = Buffer.create 8 in
      Buffer.add_substring buf prefix 0 pos;
      let cp = cp + 1 in
      if cp < 0x80 then Buffer.add_char buf (Char.chr cp)
      else if cp < 0x800 then (
        Buffer.add_char buf (Char.chr (0xc0 lor (cp lsr 6)));
        Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f))))
      else if cp < 0x10000 then (
        Buffer.add_char buf (Char.chr (0xe0 lor (cp lsr 12)));
        Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3f)));
        Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f))))
      else (
        Buffer.add_char buf (Char.chr (0xf0 lor (cp lsr 18)));
        Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3f)));
        Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3f)));
        Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f))));
      Some (Buffer.contents buf)

let get db ?on_invalid key =
  match
    Sqlite_store.query_one db [ "value" ]
      ("FROM kv WHERE key = " ^ Sqlite_store.sql_text key)
  with
  | Ok (Some [ Some raw ]) -> (
      match Json.parse raw with
      | Ok value -> Some value
      | Error _ -> on_invalid)
  | _ -> None

let set db key value =
  let now = Sqlite_store.now_ms () in
  ignore
    (Sqlite_store.exec db
       ("INSERT INTO kv (key, value, time_created, time_updated) VALUES ("
       ^ String.concat ", "
           [
             Sqlite_store.sql_text key;
             Sqlite_store.sql_text (Json.to_string value);
             Int64.to_string now;
             Int64.to_string now;
           ]
       ^ ") ON CONFLICT(key) DO UPDATE SET value = excluded.value, \
          time_updated = excluded.time_updated;"))

let remove db key =
  ignore
    (Sqlite_store.exec db
       ("DELETE FROM kv WHERE key = " ^ Sqlite_store.sql_text key ^ ";"))

let scan db ~prefix ?after ?limit () =
  let limit =
    match limit with
    | Some f when Float.is_nan f -> 100
    | Some f -> min (max (int_of_float (Float.floor f)) 1) 1000
    | None -> 100
  in
  let conditions = ref [] in
  if prefix <> "" then
    conditions := ("key >= " ^ Sqlite_store.sql_text prefix) :: !conditions;
  (match prefix_end prefix with
  | Some end_ -> conditions := ("key < " ^ Sqlite_store.sql_text end_) :: !conditions
  | None -> ());
  (match after with
  | Some after -> conditions := ("key > " ^ Sqlite_store.sql_text after) :: !conditions
  | None -> ());
  let where =
    match !conditions with
    | [] -> ""
    | cs -> "WHERE " ^ String.concat " AND " (List.rev cs) ^ " "
  in
  let rows =
    match
      Sqlite_store.query db [ "key"; "value" ]
        ("FROM kv " ^ where ^ "ORDER BY key ASC LIMIT "
        ^ string_of_int (limit + 1))
    with
    | Ok rows -> rows
    | Error _ -> []
  in
  let page = List.filteri (fun i _ -> i < limit) rows in
  let entries =
    List.filter_map
      (function
        | [ Some key; Some raw ] -> (
            match Json.parse raw with
            | Ok value -> Some { key; value }
            | Error _ -> None)
        | _ -> None)
      page
  in
  if List.length rows <= limit then { entries; next = None }
  else
    let next =
      match (if limit < 1 then None else List.nth_opt page (limit - 1)) with
      | Some [ Some key; _ ] -> Some key
      | _ -> None
    in
    { entries; next }

let scan_all db ?limit prefix =
  let rec loop after acc =
    let page = scan db ~prefix ?after ?limit () in
    let acc = acc @ page.entries in
    match page.next with None -> acc | Some next -> loop (Some next) acc
  in
  loop None []

module Leader_lease = struct
  type t = { db : Sqlite_store.t; key : string; owner : string; ttl : int }

  let make db ~key ~owner ~ttl = { db; key; owner; ttl }

  let claim lease now =
    let value =
      Json.to_string
        (Json.Object
           [
             ("owner", Json.String lease.owner);
             ("until", Json.Number (string_of_int (now + lease.ttl)));
           ])
    in
    match
      Sqlite_store.exec lease.db
        ("INSERT INTO kv (key, value, time_created, time_updated) VALUES ("
        ^ String.concat ", "
            [
              Sqlite_store.sql_text lease.key;
              Sqlite_store.sql_text value;
              string_of_int now;
              string_of_int now;
            ]
        ^ ") ON CONFLICT(key) DO UPDATE SET value = excluded.value, \
           time_updated = excluded.time_updated WHERE \
           json_extract(kv.value, '$.owner') = "
        ^ Sqlite_store.sql_text lease.owner
        ^ " OR json_extract(kv.value, '$.until') <= " ^ string_of_int now
        ^ " RETURNING key;")
    with
    | Ok lines -> List.exists (fun line -> String.trim line <> "") lines
    | Error _ -> false

  let release lease =
    ignore
      (Sqlite_store.exec lease.db
         ("DELETE FROM kv WHERE key = " ^ Sqlite_store.sql_text lease.key
        ^ " AND json_extract(value, '$.owner') = "
        ^ Sqlite_store.sql_text lease.owner ^ ";"))
end
