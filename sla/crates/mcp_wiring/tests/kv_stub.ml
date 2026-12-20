(* Kv stub: JSON values in a per-database table keyed by the
   store path, each row stamped with the scripted clock (the
   prune TTL reads it). prefix_end is the real lib/kv.ml logic. *)

type row = { value : Json.t; time_updated : int }

let tables : (string, (string, row) Hashtbl.t) Hashtbl.t = Hashtbl.create 4

let table db =
  match Hashtbl.find_opt tables db.Sqlite_store.path with
  | Some table -> table
  | None ->
      let table = Hashtbl.create 16 in
      Hashtbl.replace tables db.Sqlite_store.path table;
      table

let get db ?on_invalid:_ key =
  match Hashtbl.find_opt (table db) key with
  | Some row -> Some row.value
  | None -> None

let set db key value =
  Hashtbl.replace (table db) key
    { value; time_updated = Int64.to_int (Sqlite_store.now_ms ()) }

let remove db key = Hashtbl.remove (table db) key

(* Test-only seeding with an explicit stamp (prune scenarios). *)
let seed db key value ~time_updated =
  Hashtbl.replace (table db) key { value; time_updated }

let entries db =
  Hashtbl.fold (fun key row acc -> (key, row) :: acc) (table db) []
  |> List.sort (fun (a, _) (b, _) -> String.compare a b)

let prefix_end prefix =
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
          match find_last rest with
          | Some _ as later -> later
          | None -> Some (pos, cp)
        else find_last rest
  in
  match find_last points with
  | None -> None
  | Some (pos, cp) ->
      let buf = Buffer.create 8 in
      Buffer.add_substring buf prefix 0 pos;
      let cp = cp + 1 in
      if cp < 0x80 then Buffer.add_char buf (Char.chr cp)
      else if cp < 0x800 then begin
        Buffer.add_char buf (Char.chr (0xc0 lor (cp lsr 6)));
        Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f)))
      end
      else if cp < 0x10000 then begin
        Buffer.add_char buf (Char.chr (0xe0 lor (cp lsr 12)));
        Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3f)));
        Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f)))
      end
      else begin
        Buffer.add_char buf (Char.chr (0xf0 lor (cp lsr 18)));
        Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3f)));
        Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3f)));
        Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f)))
      end;
      Some (Buffer.contents buf)
