(* Mirror stub for Sqlite_store's worktree surface, used by
   the worktree differential oracle. Implements the same
   observable semantics as lib/sqlite_store.ml's worktree
   ops (absolute-path validation, claim-on-conflict
   semantics, list ordering, transaction rollback) over an
   in-memory table with a logical clock standing in for
   now_ms(), plus scripted Sqlite_error failures with a
   skip count. The SLA port mirrors this stub exactly. *)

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

type row = {
  project_id : string;
  directory : string;
  strategy : string option;
  time_created : int64;
}

type t = {
  mutable rows : row list;
  mutable clock : int64;
  mutable in_transaction : bool;
  mutable snapshot : row list * int64;
  mutable fails : (string * string * int) list;
}

let create () =
  {
    rows = [];
    clock = 0L;
    in_transaction = false;
    snapshot = ([], 0L);
    fails = [];
  }

let inject_fail store ~op ~msg ~skip =
  store.fails <- store.fails @ [ (op, msg, skip) ]

let check_fail store op =
  let rec go acc = function
    | [] -> None
    | (o, msg, skip) :: rest when o = op ->
        if skip > 0 then (
          store.fails <- List.rev_append acc ((o, msg, skip - 1) :: rest);
          None)
        else (
          store.fails <- List.rev_append acc rest;
          Some msg)
    | entry :: rest -> go (entry :: acc) rest
  in
  go [] store.fails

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

type worktree_entry = { directory : string; strategy : string option }

let transaction store f =
  if store.in_transaction then Ok (f ())
  else
    match check_fail store "transaction" with
    | Some msg -> Error (Sqlite_error msg)
    | None ->
        store.snapshot <- (store.rows, store.clock);
        store.in_transaction <- true;
        match f () with
        | result ->
            store.in_transaction <- false;
            Ok result
        | exception exn ->
            let rows, clock = store.snapshot in
            store.rows <- rows;
            store.clock <- clock;
            store.in_transaction <- false;
            raise exn

let worktree_list store ~project_id =
  match check_fail store "list" with
  | Some msg -> Error (Sqlite_error msg)
  | None ->
      let mine =
        List.filter (fun row -> row.project_id = project_id) store.rows
      in
      let sorted =
        List.sort
          (fun a b ->
            let by_time = Int64.compare b.time_created a.time_created in
            if by_time <> 0 then by_time
            else String.compare a.directory b.directory)
          mine
      in
      Ok
        (List.map
           (fun (row : row) ->
             ({ directory = row.directory; strategy = row.strategy }
              : worktree_entry))
           sorted)

let worktree_find store ~project_id ~directory =
  match worktree_absolute directory with
  | Error _ as e -> e
  | Ok directory -> (
      match check_fail store "find" with
      | Some msg -> Error (Sqlite_error msg)
      | None ->
          Ok
            (List.find_opt
               (fun row ->
                 row.project_id = project_id && row.directory = directory)
               store.rows
            |> Option.map (fun (row : row) ->
                   ({ directory = row.directory; strategy = row.strategy }
                    : worktree_entry))))

let worktree_create store ~project_id ~directory ?strategy ?(replace = false)
    () =
  match worktree_absolute directory with
  | Error _ as e -> e
  | Ok directory -> (
      match check_fail store "create" with
      | Some msg -> Error (Sqlite_error msg)
      | None -> (
          match
            List.find_opt
              (fun row ->
                row.project_id = project_id && row.directory = directory)
              store.rows
          with
          | None ->
              store.clock <- Int64.succ store.clock;
              store.rows <-
                {
                  project_id;
                  directory;
                  strategy;
                  time_created = store.clock;
                }
                :: store.rows;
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
                      if
                        row.project_id = project_id
                        && row.directory = directory
                      then { row with strategy }
                      else row)
                    store.rows;
                Ok true)))

let worktree_remove store ~project_id ~directory =
  match worktree_absolute directory with
  | Error _ as e -> e
  | Ok directory -> (
      match check_fail store "remove" with
      | Some msg -> Error (Sqlite_error msg)
      | None ->
          let before = List.length store.rows in
          store.rows <-
            List.filter
              (fun row ->
                not
                  (row.project_id = project_id && row.directory = directory))
              store.rows;
          Ok (List.length store.rows <> before))
