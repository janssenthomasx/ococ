(* Worktree stub: scripted slug_create. *)
let slug_queue : string list ref = ref []
let script_slugs values = slug_queue := !slug_queue @ values

let slug_create () =
  let result =
    match !slug_queue with
    | value :: rest ->
        slug_queue := rest;
        value
    | [] -> "slug-unscripted"
  in
  Host_log.add (Printf.sprintf "worktree.slug_create -> %s" result);
  result
