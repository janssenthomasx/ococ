(* Differential stub for lib/session_store.ml: create/get/
   append_message with the real parent-existence and
   existing-id semantics. *)

type error = Not_found of string

type store = { mutable sessions : (string * Session.t) list }

let create_store () = { sessions = [] }

let get store session_id = List.assoc_opt session_id store.sessions

let put store session =
  store.sessions <-
    (session.Session.id, session)
    :: List.filter (fun (id, _) -> id <> session.Session.id) store.sessions;
  session

let create store ?id ?parentID ?agent ?model ?title () =
  let session_id =
    match id with Some id -> id | None -> Message.create_session_id ()
  in
  match get store session_id with
  | Some recorded -> Ok recorded
  | None -> (
      match parentID with
      | Some parent_id when get store parent_id = None ->
          Error (Not_found parent_id)
      | _ ->
          let session =
            Session.create ?parentID ?agent ?model ?title session_id
          in
          Ok (put store session))

let append_message store session_id message =
  match get store session_id with
  | None -> Error (Not_found session_id)
  | Some session -> Ok (Session.add_message session message)
