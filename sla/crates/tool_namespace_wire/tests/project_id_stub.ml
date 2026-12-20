(* Stub: Project_id.resolve as an injected fact table (G351).
   The real resolve walks .git markers, parses the origin remote,
   reads the cached id and shells out to git for the root commit;
   that surface has its own crate differential. Here the oracle
   scripts the resolved id per directory; an unscripted directory
   resolves to "proj:" ^ directory so a missing fact is visible. *)

let facts : (string * string) list ref = ref []

let resolve directory =
  let id =
    match List.assoc_opt directory !facts with
    | Some id -> id
    | None -> "proj:" ^ directory
  in
  Log.add (Printf.sprintf "project_id %s -> %s" directory id);
  id
