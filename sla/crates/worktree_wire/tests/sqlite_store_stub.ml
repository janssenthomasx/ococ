(* Sqlite_store stub: the worktree-table ops of lib/sqlite_store.ml
   over in-memory rows. Claim semantics, absolute-path validation,
   ordering, and error texts mirror the real ops; time_created comes
   from a scripted counter (the real one reads now_ms()). *)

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

let ( let* ) = Result.bind

type row = {
  project_id : string;
  directory : string;
  strategy : string option;
  time_created : int64;
}

type t = { mutable rows : row list; mutable clock : int64 }

let create () = { rows = []; clock = 1000L }

type worktree_entry = { directory : string; strategy : string option }

let worktree_absolute directory =
  let windows_drive =
    String.length directory >= 3
    && ((directory.[0] >= 'a' && directory.[0] <= 'z')
        || (directory.[0] >= 'A' && directory.[0] <= 'Z'))
    && directory.[1] = ':'
    && directory.[2] = '/'
  in
  if (String.length directory > 0 && directory.[0] = '/') || windows_drive
  then Ok directory
  else Error (Invalid ("Path is not absolute: " ^ directory))

(* ops.list: orderBy desc(time_created), asc(directory) *)
let worktree_list store ~project_id =
  let rows =
    store.rows
    |> List.filter (fun row -> row.project_id = project_id)
    |> List.sort (fun a b ->
           let by_time = Int64.compare b.time_created a.time_created in
           if by_time <> 0 then by_time
           else String.compare a.directory b.directory)
  in
  List.fold_right
    (fun (row : row) acc ->
      let* rest = acc in
      let* directory = worktree_absolute row.directory in
      Ok (({ directory; strategy = row.strategy } : worktree_entry) :: rest))
    rows (Ok [])

let worktree_find store ~project_id ~directory =
  let* directory = worktree_absolute directory in
  match
    List.find_opt
      (fun row -> row.project_id = project_id && row.directory = directory)
      store.rows
  with
  | None -> Ok None
  | Some row ->
      let* directory = worktree_absolute row.directory in
      Ok (Some { directory; strategy = row.strategy })

(* ops.create: insert, on conflict update strategy only (time_created
   kept). Without [replace], the update lands only when a strategy is
   supplied and the stored strategy IS NULL. Returns whether a row
   was returned (inserted or updated). *)
let worktree_create store ~project_id ~directory ?strategy ?(replace = false)
    () =
  let* directory = worktree_absolute directory in
  let now = store.clock in
  store.clock <- Int64.succ store.clock;
  match
    List.find_opt
      (fun row -> row.project_id = project_id && row.directory = directory)
      store.rows
  with
  | None ->
      store.rows <-
        { project_id; directory; strategy; time_created = now } :: store.rows;
      Ok true
  | Some existing ->
      let allowed =
        replace
        ||
        match strategy with
        | Some _ -> existing.strategy = None
        | None -> false
      in
      if not allowed then Ok false
      else (
        store.rows <-
          List.map
            (fun row ->
              if row.project_id = project_id && row.directory = directory
              then { row with strategy }
              else row)
            store.rows;
        Ok true)

let worktree_remove store ~project_id ~directory =
  let* directory = worktree_absolute directory in
  let before = List.length store.rows in
  store.rows <-
    List.filter
      (fun row ->
        not (row.project_id = project_id && row.directory = directory))
      store.rows;
  Ok (List.length store.rows <> before)

let transaction _store f = Ok (f ())
