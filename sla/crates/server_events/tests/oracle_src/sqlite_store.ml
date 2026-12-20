(* Sqlite_store stub: durable_event record + scripted
   event_log_read pages. *)
type t = { db_id : string }

type durable_event = {
  event_id : string;
  aggregate_id : string;
  seq : int;
  created : int64;
  type_ : string;
  data : Json.t;
}

let read_queue : durable_event list list ref = ref []
let script_reads values = read_queue := !read_queue @ values

let event_log_read store ~aggregate_id ~after ?(limit = 512) () =
  let page =
    match !read_queue with
    | value :: rest ->
        read_queue := rest;
        value
    | [] -> []
  in
  Host_log.add
    (Printf.sprintf "sqlite.event_log_read %s aggregate=%s after=%d limit=%d -> %d"
       store.db_id aggregate_id after limit (List.length page));
  page
