(* Oracle stub for lib/session_deep.ml: the inbox / active /
   compaction-admission surface compaction_exec drives.
   admit_compaction, commit_revert (minus sqlite/repl
   persistence), admit_locked idempotence and inbox ordering
   keep the real semantics; persistence is dropped (no db). *)

type inbox_item = {
  id : string;
  session_id : string;
  kind : string;
  payload : Message.json;
  mutable delivery : string;
  time_created : int64;
  admitted_after : int;
  enqueued_seq : int;
  mutable wake_on_restart : bool;
}

type revert = {
  message_id : string;
  snapshot : string option;
  files : Message.json list;
}

type state = {
  next_seq : int ref;
  inbox : inbox_item list ref;
  active : (string, bool) Hashtbl.t;
  reverts : (string, revert) Hashtbl.t;
}

let create () =
  {
    next_seq = ref 0;
    inbox = ref [];
    active = Hashtbl.create 8;
    reverts = Hashtbl.create 8;
  }

let mark_active state session_id value =
  if value then Hashtbl.replace state.active session_id true
  else Hashtbl.remove state.active session_id

let is_active state session_id = Hashtbl.mem state.active session_id

let inbox_list state session_id =
  List.filter (fun (item : inbox_item) -> item.session_id = session_id) !(state.inbox)

let find_inbox state id =
  List.find_opt (fun item -> item.id = id) !(state.inbox)

let remove_inbox state id =
  state.inbox := List.filter (fun item -> item.id <> id) !(state.inbox)

let admit_locked ?(wake_on_restart = false) state ~time_created ~session_id ~id
    ~kind ~payload ~delivery ~admitted_after =
  match List.find_opt (fun (item : inbox_item) -> item.id = id) !(state.inbox) with
  | Some existing -> existing
  | None ->
      let enqueued_seq = !(state.next_seq) in
      state.next_seq := enqueued_seq + 1;
      let item =
        {
          id;
          session_id;
          kind;
          payload;
          delivery;
          time_created;
          admitted_after;
          enqueued_seq;
          wake_on_restart;
        }
      in
      state.inbox := !(state.inbox) @ [ item ];
      item

let admit ?wake_on_restart state ~session_id ~id ~kind ~payload ~delivery
    ~admitted_after =
  admit_locked ?wake_on_restart state ~time_created:(Message.now_ms ())
    ~session_id ~id ~kind ~payload ~delivery ~admitted_after

(* Harness handle: stage a revert for commit_revert. *)
let stage_revert state ~session_id ~message_id =
  Hashtbl.replace state.reverts session_id
    { message_id; snapshot = None; files = [] }

let commit_revert state store ~session_id =
  if is_active state session_id then Error ()
  else
    let staged =
      match Hashtbl.find_opt state.reverts session_id with
      | Some _ as found -> found
      | None -> (
          match Session_store.get store session_id with
          | Some session -> (
              match session.Session.revert with
              | Some revert ->
                  Some
                    {
                      message_id = revert.Session.messageID;
                      snapshot = revert.Session.snapshot;
                      files = Option.value revert.Session.files ~default:[];
                    }
              | None -> None)
          | None -> None)
    in
    match staged with
    | None -> Ok ()
    | Some revert -> (
        match Session_store.get store session_id with
        | None ->
            Hashtbl.remove state.reverts session_id;
            Ok ()
        | Some session ->
            let history = Session.history session in
            let boundary_index =
              let rec find i = function
                | [] -> None
                | message :: rest ->
                    if Message.id message = revert.message_id then Some i
                    else find (i + 1) rest
              in
              find 0 history
            in
            (match boundary_index with
             | Some index ->
                 let kept = List.filteri (fun i _ -> i < index) history in
                 session.Session.messages_rev <- List.rev kept;
                 state.inbox :=
                   List.filter
                     (fun (item : inbox_item) ->
                       not
                         (item.session_id = session_id
                         && item.admitted_after > index))
                     !(state.inbox)
             | None -> ());
            Hashtbl.remove state.reverts session_id;
            session.Session.revert <- None;
            Session.touch session;
            Ok ())

type compaction_admission =
  | Compaction_admitted of inbox_item
  | Compaction_conflict of string
  | Compaction_session_not_found

let admit_compaction state store ~session_id ?id ?(delivery = "steer") () =
  match Session_store.get store session_id with
  | None -> Compaction_session_not_found
  | Some session ->
      ignore (commit_revert state store ~session_id);
      let input_id = Option.value id ~default:(Message.create_id ()) in
      (match find_inbox state input_id with
       | Some item
         when item.kind = "compaction" && item.session_id = session_id ->
           Compaction_admitted item
       | Some _ -> Compaction_conflict input_id
       | None ->
           let message_owner =
             Session_store.find_message_owner store input_id <> None
           in
           if message_owner then Compaction_conflict input_id
           else
             match
               inbox_list state session_id
               |> List.find_opt (fun (item : inbox_item) ->
                      item.kind = "compaction")
             with
             | Some pending -> Compaction_admitted pending
             | None ->
                 Compaction_admitted
                   (admit state ~session_id ~id:input_id ~kind:"compaction"
                      ~payload:(Message.Object []) ~delivery
                      ~admitted_after:(Session.count session)))
