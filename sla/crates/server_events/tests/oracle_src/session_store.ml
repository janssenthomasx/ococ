(* Session_store stub: scripted get queue (each call pops,
   so before/after handler states script separately). *)
type t = { store_id : string }

let make store_id = { store_id }

let get_queue : Session.t option list ref = ref []
let script_gets values = get_queue := !get_queue @ values

let get store id =
  let result =
    match !get_queue with
    | value :: rest ->
        get_queue := rest;
        value
    | [] -> None
  in
  Host_log.add
    (Printf.sprintf "store.get %s %s -> %s" store.store_id id
       (match result with None -> "none" | Some s -> s.Session.id));
  result
