(* Session_deep stub mirroring the SLA mirror semantics. *)

type inbox_item = {
  id : string;
  session_id : string;
  kind : string;
  payload : Json.t;
  mutable delivery : string;
  time_created : int64;
  admitted_after : int;
  enqueued_seq : int;
  mutable wake_on_restart : bool;
}

type t = {
  mutable inbox : inbox_item list;
  mutable db : Sqlite_store.t option;
  mutable staged : (string * string) list;
  mutable active : string list;
  mutable seq : int;
}

let create () = { inbox = []; db = None; staged = []; active = []; seq = 0 }

let db_of deep = deep.db

let attach_db deep db =
  Trace.add ("deep.attach_db|" ^ string_of_int (Sqlite_store.token db));
  deep.db <- Some db

let stage_revert deep session_id boundary =
  deep.staged <- (session_id, boundary) :: List.remove_assoc session_id deep.staged

let revert_of deep session_id =
  match List.assoc_opt session_id deep.staged with
  | Some _ as staged ->
      Trace.add ("synthetic|staged|" ^ session_id);
      staged
  | None -> None

let staged_boundary deep session_id = List.assoc_opt session_id deep.staged

let inbox_item_json item =
  Json.Object
    [
      ("id", Json.String item.id);
      ("sessionID", Json.String item.session_id);
      ( "time",
        Json.Object
          [ ("created", Json.Number (Int64.to_string item.time_created)) ] );
      ("type", Json.String item.kind);
      ("payload", item.payload);
      ("delivery", Json.String item.delivery);
    ]

let admit deep ~session_id ~id ~kind ~payload ~delivery ~admitted_after =
  match List.find_opt (fun item -> item.id = id) deep.inbox with
  | Some item ->
      Trace.add ("admit|existing|" ^ id);
      item
  | None ->
      deep.seq <- deep.seq + 1;
      let item =
        {
          id;
          session_id;
          kind;
          payload;
          delivery;
          time_created = Message.now_ms ();
          admitted_after;
          enqueued_seq = deep.seq;
          wake_on_restart = false;
        }
      in
      deep.inbox <- deep.inbox @ [ item ];
      Trace.add ("admit|new|" ^ id ^ "|" ^ kind ^ "|" ^ delivery);
      item

let set_wake_on_restart deep ~session_id ~id =
  match
    List.find_opt
      (fun item ->
        item.id = id && item.session_id = session_id && item.kind = "synthetic")
      deep.inbox
  with
  | Some item ->
      item.wake_on_restart <- true;
      (match deep.db with
       | Some db ->
           ignore
             (Sqlite_store.exec db
                ("UPDATE session_inbox SET wake_on_restart = 1 WHERE id = "
                ^ Sqlite_store.sql_text id
                ^ " AND session_id = "
                ^ Sqlite_store.sql_text session_id
                ^ " AND type = 'synthetic';"))
       | None -> ());
      Trace.add ("set_wake|" ^ id)
  | None -> Trace.add ("set_wake|noop|" ^ id)

type commit_result = Committed | Revert_busy

let commit_revert deep store ~session_id =
  if List.mem session_id deep.active then begin
    Trace.add ("commit_revert|busy|" ^ session_id);
    Error Revert_busy
  end
  else
    let session = Session_store.get store session_id in
    let staged =
      match staged_boundary deep session_id with
      | Some _ as boundary -> boundary
      | None -> (
          match session with
          | Some session -> session.Session.revert
          | None -> None)
    in
    match staged with
    | None ->
        Trace.add ("commit_revert|none|" ^ session_id);
        Ok ()
    | Some boundary -> (
        match session with
        | None ->
            deep.staged <- List.remove_assoc session_id deep.staged;
            Trace.add ("commit_revert|gone|" ^ session_id);
            Ok ()
        | Some session ->
            let history = Session.history session in
            let bidx =
              let rec find i = function
                | [] -> -1
                | m :: rest ->
                    if Message.id m = boundary then i else find (i + 1) rest
              in
              find 0 history
            in
            if bidx >= 0 then begin
              Session.truncate_to session bidx;
              deep.inbox <-
                List.filter
                  (fun item ->
                    not
                      (item.session_id = session_id
                      && item.admitted_after > bidx))
                  deep.inbox
            end;
            deep.staged <- List.remove_assoc session_id deep.staged;
            session.Session.revert <- None;
            Trace.add
              ("commit_revert|ok|" ^ session_id ^ "|" ^ string_of_int bidx);
            Ok ())

type compaction_result =
  | Compaction_admitted of inbox_item
  | Compaction_conflict of string
  | Compaction_session_not_found

let admit_compaction deep store ~session_id ?input_id () =
  match Session_store.get store session_id with
  | None ->
      Trace.add ("compact_admit|not_found|" ^ session_id);
      Compaction_session_not_found
  | Some session ->
      ignore (commit_revert deep store ~session_id);
      let input_id =
        match input_id with Some id -> id | None -> Message.create_id ()
      in
      match List.find_opt (fun item -> item.id = input_id) deep.inbox with
      | Some item when item.kind = "compaction" && item.session_id = session_id
        ->
          Trace.add ("compact_admit|admitted|" ^ item.id);
          Compaction_admitted item
      | Some _ ->
          Trace.add ("compact_admit|conflict|" ^ input_id);
          Compaction_conflict input_id
      | None -> (
          match Session_store.find_message_owner store input_id with
          | Some _ ->
              Trace.add ("compact_admit|conflict|" ^ input_id);
              Compaction_conflict input_id
          | None -> (
              match
                List.find_opt
                  (fun item ->
                    item.session_id = session_id && item.kind = "compaction")
                  deep.inbox
              with
              | Some pending ->
                  Trace.add ("compact_admit|admitted|" ^ pending.id);
                  Compaction_admitted pending
              | None ->
                  let item =
                    admit deep ~session_id ~id:input_id ~kind:"compaction"
                      ~payload:(Json.Object []) ~delivery:"steer"
                      ~admitted_after:(Session.count session)
                  in
                  Trace.add ("compact_admit|admitted|" ^ item.id);
                  Compaction_admitted item))
