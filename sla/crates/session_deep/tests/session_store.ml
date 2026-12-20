type t = { table : (string, Session.t) Hashtbl.t }

let create_store () = { table = Hashtbl.create 64 }
let get store id = Hashtbl.find_opt store.table id

let put store session =
  Hashtbl.replace store.table session.Session.id session;
  session

let find_message_owner store message_id =
  let found = ref None in
  Hashtbl.iter
    (fun _ session ->
      if !found = None then
        match
          List.find_opt
            (fun message -> Message.id message = message_id)
            (Session.history session)
        with
        | Some message -> found := Some (session.Session.id, message)
        | None -> ())
    store.table;
  !found

let remove store id = Hashtbl.remove store.table id
