(* Compaction execution: admission wake + inbox consumption +
   summary execution, aligned with opencode
   core/src/session/{session.ts compact, execution.ts wake,
   run-coordinator.ts, runner/llm.ts advanceToStep control
   boundary, compaction.ts compact/summarize/publish} and
   message-updater.ts compaction started/ended/failed.

   Admission itself is Session_deep.admit_compaction (one pending
   compaction per session, staged revert commits first). This
   layer is what the original execution.wake drives: a wake on an
   idle session starts a drain; a wake during a drain rings the
   doorbell so the drain re-checks the boundary before settling
   (run-coordinator pendingWake, widest scope wins). The drain
   boundary plans over the durable inbox (Session_runner.plan):
   a compaction control delivers before queued prompts and ahead
   of earlier steers up to the first move, publishes
   session.inbox.delivered + session.compaction.started (manual,
   inputID), consumes the inbox row, runs the summary, and
   settles the compaction message (running -> completed/failed,
   id = inputID) with session.compaction.ended/failed.

   The summary model call is injected ([summarize] receives the
   flattened transcript plus the summary prompt and returns the
   reply text), mirroring the compaction agent call; the cli
   feeds Runner_routing with the session history. A reply that
   ignores the template gets one nudge reminder before it counts
   as a failure (compaction.ts summarize send). *)

type outcome =
  | Completed of { summary : string }
  | Failed of Message.error
  | Skipped
  | Nothing_to_compact

type event =
  | Inbox_delivered of { session_id : string; inbox_id : string }
  | Compaction_started of {
      session_id : string;
      reason : string;
      input_id : string option;
    }
  | Compaction_ended of {
      session_id : string;
      reason : string;
      summary : string;
      model : Message.model_ref option;
    }
  | Compaction_failed of {
      session_id : string;
      reason : string;
      input_id : string option;
      error : Message.error;
    }

type ops = {
  (* Summary model call: transcript text + summary prompt in,
     reply text or a session error out. *)
  summarize :
    session_id:string ->
    transcript:string ->
    prompt:string ->
    (string, Message.error) result;
  publish : event -> unit;
  persist : Session.t -> unit;
  (* mediaLimits.clearSession on a completed compaction. *)
  clear_media : string -> unit;
  settings : Compaction.settings;
  limit : Compaction.limit;
  jobs : bool;
}

let default_ops ~summarize =
  {
    summarize;
    publish = (fun _ -> ());
    persist = (fun _ -> ());
    clear_media = (fun _ -> ());
    settings = Compaction.default_settings;
    limit = { Compaction.context = 0; input = 0; output = 0 };
    jobs = false;
  }

(* ---------- summary execution (compaction.ts summarize) ---------- *)

let entries_of session =
  Compaction.entries_of_history (Session.history session)

let replace_compaction session message =
  let id = Message.id message in
  session.Session.messages_rev <-
    List.map
      (fun existing ->
        if Message.id existing = id then message else existing)
      session.Session.messages_rev;
  Session.touch session

let append_compaction session ~id ~reason ~metadata status =
  let message =
    Message.Compaction
      {
        base =
          {
            Message.id;
            metadata;
            time_created = Message.now_ms ();
          };
        reason;
        status;
      }
  in
  ignore (Session.add_message session message);
  message

(* One compaction run over the current history. [input_id] is the
   delivered inbox item for a manual compaction (its id becomes
   the compaction message id); automatic runs mint a fresh id.
   Returns the outcome; the compaction message and events settle
   exactly as publish() does. *)
let execute ops store ~session_id ~reason ~input_id =
  match Session_store.get store session_id with
  | None -> Skipped
  | Some session ->
      let entries = entries_of session in
      let model = session.Session.model in
      let model_ref =
        Option.value model
          ~default:{ Message.id = ""; providerID = ""; variant = None }
      in
      let estimate = Compaction.estimate_prompt ~model:model_ref entries in
      let trigger =
        match reason with
        | "manual" -> Compaction.Manual_trigger
        | "overflow" -> Compaction.Overflow_trigger
        | _ -> Compaction.Auto_trigger
      in
      (match
         Compaction.plan ~jobs:ops.jobs ~settings:ops.settings
           ~limit:ops.limit ~model:model_ref ~reason:trigger ~estimate
           entries
       with
       | Compaction.Skipped -> Skipped
       | Compaction.Proceed { split; prompt; budget; _ } -> (
           let reason = if reason = "manual" then "manual" else "auto" in
           let message_id =
             Option.value input_id ~default:(Message.create_id ())
           in
           let settle_failed error =
             (match
                List.find_opt
                  (fun message -> Message.id message = message_id)
                  (Session.history session)
              with
              | Some (Message.Compaction running) ->
                  replace_compaction session
                    (Message.Compaction
                       {
                         running with
                         status =
                           Message.Compaction_failed
                             { error; cost = None; tokens = None };
                       })
              | _ ->
                  ignore
                    (append_compaction session ~id:message_id ~reason
                       ~metadata:None
                       (Message.Compaction_failed
                          { error; cost = None; tokens = None })));
             ops.publish
               (Compaction_failed
                  { session_id; reason; input_id; error });
             ops.persist session;
             Failed error
           in
           match split with
           | None -> settle_failed Compaction.nothing_to_compact
           | Some split ->
               (* Manual Started was published at delivery; an
                  automatic one opens here (compaction.ts compact). *)
               if reason <> "manual" then begin
                 ignore
                   (append_compaction session ~id:message_id ~reason
                      ~metadata:None
                      (Message.Compaction_running { summary = "" }));
                 ops.publish
                   (Compaction_started
                      { session_id; reason; input_id = None });
                 ops.persist session
               end;
               let previous = Compaction.previous_summary entries in
               let lead =
                 match previous with
                 | Some summary ->
                     Compaction.checkpoint_text ~summary
                       ~kept:
                         (match Compaction.previous_compaction entries with
                          | Some message -> Compaction.kept_text message
                          | None -> "")
                 | None -> ""
               in
               let overhead =
                 Compaction.estimate_text prompt
                 + Compaction.estimate_text Compaction.nudge
               in
               let transcript =
                 Compaction.flatten_and_drop_oldest ~lead
                   ~target:(max 0 (budget - overhead))
                   entries
               in
               (match transcript with
                | None -> settle_failed Compaction.cannot_reduce
                | Some (transcript, _omitted) ->
                    let send prompt =
                      ops.summarize ~session_id ~transcript ~prompt
                    in
                    let reply =
                      match send prompt with
                      | Ok text when Compaction.summary_filled text ->
                          Ok text
                      | Ok _ -> (
                          match send (prompt ^ "\n\n" ^ Compaction.nudge) with
                          | Ok text when Compaction.summary_filled text ->
                              Ok text
                          | Ok text ->
                              Error (Compaction.summary_rejected text)
                          | Error _ as error -> error)
                      | Error _ as error -> error
                    in
                    (match reply with
                     | Error error -> settle_failed error
                     | Ok summary ->
                         let metadata =
                           match split.keep_id with
                           | Some keep_id ->
                               Some
                                 [ ("keepID", Message.String keep_id) ]
                           | None -> None
                         in
                         let completed =
                           Message.Compaction_completed
                             {
                               model;
                               credentialID = None;
                               native_messages = None;
                               summary;
                               cost = None;
                               tokens = None;
                             }
                         in
                         (match
                            List.find_opt
                              (fun message ->
                                Message.id message = message_id)
                              (Session.history session)
                          with
                          | Some (Message.Compaction running) ->
                              replace_compaction session
                                (Message.Compaction
                                   {
                                     running with
                                     base =
                                       {
                                         running.base with
                                         metadata =
                                           (match
                                              (running.base.metadata, metadata)
                                            with
                                            | Some old, Some added ->
                                                Some (old @ added)
                                            | None, added -> added
                                            | old, None -> old);
                                       };
                                     status = completed;
                                   })
                          | _ ->
                              ignore
                                (append_compaction session ~id:message_id
                                   ~reason ~metadata completed));
                         ops.publish
                           (Compaction_ended
                              { session_id; reason; summary; model });
                         ops.clear_media session_id;
                         ops.persist session;
                         Completed { summary }))))

(* ---------- wake + drain (execution.ts + run-coordinator.ts) ---------- *)

type t = {
  deep : Session_deep.state;
  store : Session_store.t;
  ops : ops;
  active : (string, Session_runner.promotable option ref) Hashtbl.t;
}

let create ~deep ~store ~ops = { deep; store; ops; active = Hashtbl.create 8 }

let is_active t session_id = Hashtbl.mem t.active session_id

let plan_items t session_id =
  Session_deep.inbox_list t.deep session_id
  |> List.map (fun (item : Session_deep.inbox_item) ->
         {
           Session_runner.plan_id = item.id;
           kind =
             (match item.kind with
              | "compaction" -> Session_runner.Compaction
              | "move" -> Session_runner.Move
              | "synthetic" -> Session_runner.Synthetic
              | _ -> Session_runner.User);
           delivery =
             Option.value
               (Session_runner.delivery_of_string item.delivery)
               ~default:Session_runner.Steer;
         })

(* One boundary: consume a compaction control when the plan
   reaches it. Returns true when a control was consumed (the
   drain re-plans), false when the boundary is Empty/Parked or
   promotes prompts (prompt promotion belongs to the runner). *)
let consume_boundary t ~session_id ~reach =
  match Session_runner.plan (plan_items t session_id) reach with
  | Session_runner.Control item
    when item.kind = Session_runner.Compaction -> (
      match Session_deep.find_inbox t.deep item.plan_id with
      | None -> false
      | Some inbox_item ->
          (* Delivery consumes the row and opens the running
             compaction message in the same step
             (message-updater Compaction.Started). *)
          Session_deep.remove_inbox t.deep inbox_item.id;
          t.ops.publish
            (Inbox_delivered
               { session_id; inbox_id = inbox_item.id });
          (match Session_store.get t.store session_id with
           | Some session ->
               ignore
                 (append_compaction session ~id:inbox_item.id
                    ~reason:"manual" ~metadata:None
                    (Message.Compaction_running { summary = "" }));
               t.ops.persist session
           | None -> ());
          t.ops.publish
            (Compaction_started
               {
                 session_id;
                 reason = "manual";
                 input_id = Some inbox_item.id;
               });
          Session_deep.mark_active t.deep session_id true;
          let outcome =
            try
              execute t.ops t.store ~session_id ~reason:"manual"
                ~input_id:(Some inbox_item.id)
            with exn ->
              let error : Message.error =
                {
                  type_ = "compaction.failed";
                  message = Printexc.to_string exn;
                  status = None;
                  retryAfterMs = None;
                }
              in
              t.ops.publish
                (Compaction_failed
                   {
                     session_id;
                     reason = "manual";
                     input_id = Some inbox_item.id;
                     error;
                   });
              Failed error
          in
          Session_deep.mark_active t.deep session_id false;
          ignore outcome;
          true)
  | _ -> false

(* Drain eligible compaction controls until the boundary parks,
   empties, or promotes prompts. Queued compaction at the head
   is reachable at entry/idle boundaries (reach input/control);
   a steer-only boundary parks it. *)
let drain t ~session_id ?(promotable = Session_runner.Promotable_input) () =
  let reach =
    Session_runner.reach_of (Session_runner.Fresh false) true promotable
  in
  let rec loop () =
    if consume_boundary t ~session_id ~reach then loop ()
  in
  loop ()

(* execution.wake: an idle session starts a drain now; an active
   one rings the doorbell (pendingWake, widest scope wins) and
   the running drain re-checks before settling. Synchronous
   here, so a re-entrant wake from inside summarize coalesces
   into one extra boundary pass. *)
let wake t ~session_id ?(promotable = Session_runner.Promotable_input) () =
  match Hashtbl.find_opt t.active session_id with
  | Some pending ->
      pending :=
        Some
          (match !pending with
           | Some Session_runner.Promotable_input -> Session_runner.Promotable_input
           | _ -> promotable)
  | None ->
      let pending = ref None in
      Hashtbl.replace t.active session_id pending;
      let rec loop promotable =
        drain t ~session_id ~promotable ();
        match !pending with
        | Some next ->
            pending := None;
            loop next
        | None -> ()
      in
      (try loop promotable
       with exn ->
         Hashtbl.remove t.active session_id;
         raise exn);
      Hashtbl.remove t.active session_id

(* Session.compact: admit (staged revert commits first, one
   pending per session) then wake. Returns the admitted item. *)
let compact t ~session_id ?id ?delivery () =
  match
    Session_deep.admit_compaction t.deep t.store ~session_id ?id ?delivery ()
  with
  | Session_deep.Compaction_admitted _item as admitted ->
      wake t ~session_id ();
      admitted
  | other -> other
