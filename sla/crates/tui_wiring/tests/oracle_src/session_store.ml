type t = { mutable sessions:Session.t list }
type error = Not_found of string
let make sessions = { sessions }
let list store ~limit () =
  let result =
    let rec take n = function
      | [] -> [] | _ when n <= 0 -> [] | x :: rest -> x :: take (n-1) rest in
    take limit store.sessions in
  Twlog.logf "session_store.list limit=%d -> [%s]" limit
    (Twlog.list_s (List.map (fun s -> s.Session.id) result));
  result
let get store id =
  let result = List.find_opt (fun s -> s.Session.id = id) store.sessions in
  Twlog.logf "session_store.get id=%s -> %s" (Twlog.esc id)
    (match result with Some s -> Twlog.esc s.Session.id | None -> "-");
  result
let get_metadata store id =
  let result = List.find_opt (fun s -> s.Session.id = id) store.sessions in
  Twlog.logf "session_store.get_metadata id=%s -> %s" (Twlog.esc id)
    (match result with Some s -> Twlog.esc s.Session.id | None -> "-");
  result
let put store session =
  store.sessions <-
    session :: List.filter (fun s -> s.Session.id <> session.Session.id)
                 store.sessions;
  Twlog.logf "session_store.put id=%s -> ok" (Twlog.esc session.Session.id);
  Ok ()
let remove store id =
  if List.exists (fun s -> s.Session.id = id) store.sessions then begin
    store.sessions <-
      List.filter (fun s -> s.Session.id <> id) store.sessions;
    Twlog.logf "session_store.remove id=%s -> ok" (Twlog.esc id);
    Ok ()
  end else begin
    Twlog.logf "session_store.remove id=%s -> not_found" (Twlog.esc id);
    Error (Not_found id)
  end
