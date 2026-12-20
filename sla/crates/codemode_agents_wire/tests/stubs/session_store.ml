(* Mirror stub for Session_store: get/create with deterministic
   ses_N ids (counter consumed on every create attempt, like a
   generated id), parent inheritance of metadata/permissions,
   Error (Not_found parent) when the parent is absent -- the
   lib/session_store.ml create semantics codemode_agents_wire
   observes. *)

type error = Not_found of string

type t = { table : (string, Session.t) Hashtbl.t; mutable next_id : int }

let create_store () = { table = Hashtbl.create 16; next_id = 1 }

let get store session_id = Hashtbl.find_opt store.table session_id

let get_metadata store session_id = get store session_id

let put store session =
  Hashtbl.replace store.table session.Session.id session;
  session

let create store ?parentID ?agent ?model ?title () =
  let session_id = Printf.sprintf "ses_%d" store.next_id in
  store.next_id <- store.next_id + 1;
  match get store session_id with
  | Some recorded -> Ok recorded
  | None -> (
      let parent =
        Option.bind parentID (fun parent_id -> get_metadata store parent_id)
      in
      match (parentID, parent) with
      | Some parent_id, None -> Error (Not_found parent_id)
      | _ ->
          let session =
            Session.create ?parentID ?agent ?model ?title
              ?metadata:
                (Option.bind parent (fun p -> p.Session.metadata))
              ?permissions:
                (Option.bind parent (fun p -> p.Session.permissions))
              session_id
          in
          Ok (put store session))

let children store session_id =
  Hashtbl.fold
    (fun _ (s : Session.t) acc ->
      if s.parentID = Some session_id then s :: acc else acc)
    store.table []
  |> List.sort (fun (a : Session.t) b ->
         let num (s : Session.t) =
           match String.split_on_char '_' s.id with
           | [ _; n ] -> int_of_string_opt n
           | _ -> None
         in
         match (num a, num b) with
         | Some x, Some y -> compare x y
         | _ -> compare a.id b.id)
