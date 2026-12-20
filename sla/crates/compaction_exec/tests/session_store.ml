(* Oracle stub for lib/session_store.ml: in-memory table only
   (no backend). get / children / find_message_owner keep the
   real semantics over cached sessions: children are the
   parent-filtered list in Desc order (time_updated, then id,
   both descending). put/remove are harness handles. *)

type t = { table : (string, Session.t) Hashtbl.t }

let create () = { table = Hashtbl.create 8 }

let put store session = Hashtbl.replace store.table session.Session.id session

let remove store session_id = Hashtbl.remove store.table session_id

let get store session_id = Hashtbl.find_opt store.table session_id

let compare_desc a b =
  let by_updated = Int64.compare a.Session.time_updated b.Session.time_updated in
  let by =
    if by_updated <> 0 then by_updated
    else String.compare a.Session.id b.Session.id
  in
  -by

let children store session_id =
  Hashtbl.fold (fun _ session acc -> session :: acc) store.table []
  |> List.filter (fun session -> session.Session.parentID = Some session_id)
  |> List.sort compare_desc

let find_message_owner store message_id =
  Hashtbl.fold (fun _ session acc -> session :: acc) store.table []
  |> List.find_map (fun session ->
         Session.history session
         |> List.find_opt (fun message -> Message.id message = message_id)
         |> Option.map (fun message -> (Session.id session, message)))
