(* Face: Kv over Sqlite_store face tables (real scan semantics). *)
type entry = { key : string; value : Json.t }
type page = { entries : entry list; next : string option }
let prefix_end prefix =
  let n = String.length prefix in
  let rec go i =
    if i < 0 then None
    else if prefix.[i] = '\xff' then go (i - 1)
    else Some (String.sub prefix 0 i ^ String.make 1 (Char.chr (Char.code prefix.[i] + 1))) in
  if n = 0 then None else go (n - 1)
let get db ?on_invalid key =
  match Sqlite_store.query_one db [ "value" ] ("FROM kv WHERE key = " ^ Sqlite_store.sql_text key) with
  | Ok (Some [ Some raw ]) -> (match Json.parse raw with Ok value -> Some value | Error _ -> on_invalid)
  | _ -> None
let set db key value =
  let now = Sqlite_store.now_ms () in
  ignore (Sqlite_store.exec db ("INSERT INTO kv (key, value, time_created, time_updated) VALUES (" ^ String.concat ", " [ Sqlite_store.sql_text key; Sqlite_store.sql_text (Json.to_string value); string_of_int now; string_of_int now ] ^ ") ON CONFLICT(key) DO UPDATE SET value = excluded.value, time_updated = excluded.time_updated;"))
let remove db key =
  ignore (Sqlite_store.exec db ("DELETE FROM kv WHERE key = " ^ Sqlite_store.sql_text key ^ ";"))
let scan db ~prefix ?after ?limit () =
  let limit =
    match limit with
    | Some f when Float.is_nan f -> 100
    | Some f -> min (max (int_of_float (Float.floor f)) 1) 1000
    | None -> 100 in
  let conditions = ref [] in
  if prefix <> "" then conditions := ("key >= " ^ Sqlite_store.sql_text prefix) :: !conditions;
  (match prefix_end prefix with Some end_ -> conditions := ("key < " ^ Sqlite_store.sql_text end_) :: !conditions | None -> ());
  (match after with Some after -> conditions := ("key > " ^ Sqlite_store.sql_text after) :: !conditions | None -> ());
  let where = match !conditions with [] -> "" | cs -> "WHERE " ^ String.concat " AND " (List.rev cs) ^ " " in
  let rows =
    match Sqlite_store.query db [ "key"; "value" ] ("FROM kv " ^ where ^ "ORDER BY key ASC LIMIT " ^ string_of_int (limit + 1)) with
    | Ok rows -> rows | Error _ -> [] in
  let page = List.filteri (fun i _ -> i < limit) rows in
  let entries =
    List.filter_map (function [ Some key; Some raw ] -> (match Json.parse raw with Ok value -> Some { key; value } | Error _ -> None) | _ -> None) page in
  if List.length rows <= limit then { entries; next = None }
  else
    let next = match (if limit < 1 then None else List.nth_opt page (limit - 1)) with Some [ Some key; _ ] -> Some key | _ -> None in
    { entries; next }
let scan_all db ?limit prefix =
  let rec loop after acc =
    let page = scan db ~prefix ?after ?limit () in
    let acc = acc @ page.entries in
    match page.next with None -> acc | Some next -> loop (Some next) acc in
  loop None []
module Leader_lease = struct
  type t = { db : Sqlite_store.t; key : string; owner : string; ttl : int }
  let make db ~key ~owner ~ttl = { db; key; owner; ttl }
  let claim lease now =
    let new_value = Json.Object [ ("owner", Json.String lease.owner); ("until", Json.Number (string_of_int (now + lease.ttl))) ] in
    match get lease.db lease.key with
    | Some j ->
        let owner = Option.value (Json.as_string (Option.value (Json.find "owner" j) ~default:Json.Null)) ~default:"" in
        let until = match Json.find "until" j with Some (Json.Number n) -> Option.value (int_of_string_opt n) ~default:0 | _ -> 0 in
        if owner = lease.owner || until <= now then begin set lease.db lease.key new_value; true end else false
    | None -> set lease.db lease.key new_value; true
  let release lease =
    match get lease.db lease.key with
    | Some j when Option.value (Json.as_string (Option.value (Json.find "owner" j) ~default:Json.Null)) ~default:"" = lease.owner -> remove lease.db lease.key
    | _ -> ()
end
