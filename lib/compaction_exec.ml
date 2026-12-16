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
   full request messages and returns reply text + recorded
   usage), mirroring the compaction agent call; the cli feeds
   Runner_routing with the session's system prefix. deliver()
   sends the unchanged window when it fits (prompt-cache prefix
   reuse), the window without the kept tail next, and the
   flattened transcript as text otherwise, shrinking on
   too-long rejections. A reply that ignores the template gets
   one nudge reminder before it counts as a failure
   (compaction.ts summarize send). *)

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

(* One summary model call: the full request messages (unchanged
   conversation prefix, or the flattened transcript as one user
   message, with the summary prompt appended last) in, reply text
   plus recorded usage out. A failed call still carries the usage
   it was billed for (compaction.ts spend on finish). *)
type summary_call = { text : string; usage : Session_usage.recorded option }

type ops = {
  summarize :
    session_id:string ->
    messages:Message.t list ->
    (summary_call, Message.error * Session_usage.recorded option) result;
  publish : event -> unit;
  persist : Session.t -> unit;
  (* mediaLimits.clearSession on a completed compaction. *)
  clear_media : string -> unit;
  settings : Compaction.settings;
  (* selectModel: the compaction agent's model when configured,
     else the session model (None keeps the session model). *)
  model_of : string -> Message.model_ref option;
  (* context.model.limit for the selected model. *)
  limit_of : Message.model_ref -> Compaction.limit;
  jobs : bool;
}

let default_ops ~summarize =
  {
    summarize;
    publish = (fun _ -> ());
    persist = (fun _ -> ());
    clear_media = (fun _ -> ());
    settings = Compaction.default_settings;
    model_of = (fun _ -> None);
    limit_of =
      (fun _ -> { Compaction.context = 0; input = 0; output = 0 });
    jobs = false;
  }

(* ---------- summary execution (compaction.ts summarize) ---------- *)

let entries_of session =
  Compaction.window_entries (Session.history session)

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
      let model =
        match ops.model_of session_id with
        | Some _ as selected -> selected
        | None -> session.Session.model
      in
      let model_ref =
        Option.value model
          ~default:{ Message.id = ""; providerID = ""; variant = None }
      in
      let limit = ops.limit_of model_ref in
      let estimate = Compaction.estimate_prompt ~model:model_ref entries in
      let trigger =
        match reason with
        | "manual" -> Compaction.Manual_trigger
        | "overflow" -> Compaction.Overflow_trigger
        | _ -> Compaction.Auto_trigger
      in
      (match
         Compaction.plan ~jobs:ops.jobs ~settings:ops.settings ~limit
           ~model:model_ref ~reason:trigger ~estimate entries
       with
       | Compaction.Skipped -> Skipped
       | Compaction.Proceed { split; prompt; budget; _ } -> (
           let reason = if reason = "manual" then "manual" else "auto" in
           let message_id =
             Option.value input_id ~default:(Message.create_id ())
           in
           (* spend(): every finished call is billed as it lands;
              the compaction message shows the total across calls,
              failed ones included. *)
           let spent = ref None in
           let spend usage =
             Option.iter
               (fun usage ->
                 spent :=
                   Some
                     (match !spent with
                      | None -> usage
                      | Some total -> Session_usage.add total usage))
               usage
           in
           let spent_cost () =
             Option.map (fun (u : Session_usage.recorded) -> u.cost) !spent
           in
           let spent_tokens () =
             Option.map
               (fun (u : Session_usage.recorded) -> u.tokens)
               !spent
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
                             {
                               error;
                               cost = spent_cost ();
                               tokens = spent_tokens ();
                             };
                       })
              | _ ->
                  ignore
                    (append_compaction session ~id:message_id ~reason
                       ~metadata:None
                       (Message.Compaction_failed
                          {
                            error;
                            cost = spent_cost ();
                            tokens = spent_tokens ();
                          })));
             ops.publish
               (Compaction_failed
                  { session_id; reason; input_id; error });
             ops.persist session;
             Failed error
           in
           match split with
           | None -> settle_failed Compaction.nothing_to_compact
           | Some split ->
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
               (* deliver() inputs (summarize): the unchanged
                  conversation window, the same window without the
                  kept tail, and the flattened transcript of the
                  pre-tail history. Sending the prefix unchanged
                  reuses the prompt cache; text is the fallback. *)
               let window =
                 Compaction.window_history (Session.history session)
               in
               let without_tail =
                 match split.keep_id with
                 | None -> window
                 | Some keep_id -> (
                     let rec take acc = function
                       | [] -> None
                       | message :: _ when Message.id message = keep_id ->
                           Some (List.rev acc)
                       | message :: rest -> take (message :: acc) rest
                     in
                     Option.value (take [] window) ~default:window)
               in
               let tail_entries =
                 match split.keep_id with
                 | None -> entries
                 | Some keep_id -> (
                     let rec take acc = function
                       | [] -> None
                       | entry :: _
                         when Compaction.entry_id entry = keep_id ->
                           Some (List.rev acc)
                       | entry :: rest -> take (entry :: acc) rest
                     in
                     Option.value (take [] entries) ~default:entries)
               in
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
               let estimate_messages messages =
                 List.fold_left
                   (fun sum message ->
                     sum
                     + Compaction.estimate_text
                         (Compaction.message_to_text
                            (Compaction.entry_of_message message)))
                   0 messages
               in
               (* send(): prompt appended to the request; a reply
                  that skips the template gets one nudge reminder
                  appended after it, then counts as a failure. *)
               let send messages =
                 let call messages =
                   match ops.summarize ~session_id ~messages with
                   | Ok reply ->
                       spend reply.usage;
                       Ok reply.text
                   | Error (error, usage) ->
                       spend usage;
                       Error error
                 in
                 match call (messages @ [ Message.user prompt ]) with
                 | Ok text when Compaction.summary_filled text -> Ok text
                 | Ok _ -> (
                     match
                       call
                         (messages
                         @ [ Message.user prompt; Message.user Compaction.nudge ])
                     with
                     | Ok text when Compaction.summary_filled text -> Ok text
                     | Ok text -> Error (Compaction.summary_rejected text)
                     | Error _ as error -> error)
                 | Error _ as error -> error
               in
               (* deliver(): unchanged when it fits, withoutTail
                  when that fits, else text aimed at target. A
                  too-long rejection shrinks to 85/70/50/35% of the
                  first rejected estimate, re-flattening each time;
                  payload-too-large/media-limit on an unchanged
                  request resends as text without counting. *)
               let fit0 =
                 (if trigger = Compaction.Overflow_trigger then budget
                  else
                    max budget
                      (Compaction.summary_room
                         ~output:
                           (if limit.output > 0 then limit.output
                            else Compaction.reserve_min)
                         limit))
                 - overhead
               in
               let rec deliver ~target ~fit ~rejections ~rejected ~as_text =
                 let measured =
                   if rejections = 0
                      && trigger <> Compaction.Overflow_trigger
                   then Some (Compaction.total estimate)
                   else None
                 in
                 let unchanged =
                   if as_text then None
                   else if
                     Option.value measured
                       ~default:(estimate_messages window)
                     <= fit
                   then Some window
                   else if estimate_messages without_tail <= target then
                     Some without_tail
                   else None
                 in
                 let request =
                   match unchanged with
                   | Some _ as request -> request
                   | None -> (
                       match
                         Compaction.flatten_and_drop_oldest ~lead ~target
                           tail_entries
                       with
                       | Some (transcript, _) ->
                           Some
                             ((if lead = "" then []
                               else [ Message.user lead ])
                             @ [ Message.user transcript ])
                       | None ->
                           if rejections > 0 then None
                           else if as_text then
                             match
                               Compaction.flatten_and_drop_oldest ~lead
                                 ~target:max_int tail_entries
                             with
                             | Some (transcript, _) ->
                                 Some
                                   ((if lead = "" then []
                                     else [ Message.user lead ])
                                   @ [ Message.user transcript ])
                             | None -> None
                           else Some without_tail)
                 in
                 match request with
                 | None -> Error Compaction.cannot_reduce
                 | Some messages -> (
                     match send messages with
                     | Ok summary -> Ok summary
                     | Error error ->
                         let too_large =
                           error.Message.type_ = "payload-too-large"
                         in
                         let media_limit =
                           error.Message.type_ = "media-limit"
                         in
                         let overflow =
                           error.Message.type_ = "context-overflow"
                         in
                         let is_unchanged =
                           messages == window || messages == without_tail
                         in
                         if (too_large || media_limit) && is_unchanged then
                           deliver ~target ~fit ~rejections ~rejected
                             ~as_text:true
                         else if too_large || overflow then
                           match
                             Compaction.next_shrink_target ~rejections
                               ~rejected:
                                 (Option.value rejected
                                    ~default:
                                      (Option.value measured
                                         ~default:
                                           (estimate_messages messages)))
                           with
                           | None -> Error error
                           | Some next ->
                               let rejected =
                                 Option.value rejected
                                   ~default:
                                     (Option.value measured
                                        ~default:
                                          (estimate_messages messages))
                               in
                               deliver ~target:next ~fit:next
                                 ~rejections:(rejections + 1)
                                 ~rejected:(Some rejected)
                                 ~as_text:
                                   (as_text || measured <> None
                                   || messages == without_tail)
                         else Error error)
               in
               (match
                  deliver ~target:(budget - overhead) ~fit:fit0
                    ~rejections:0 ~rejected:None
                    ~as_text:(trigger = Compaction.Overflow_trigger)
                with
                | Error error -> settle_failed error
                | Ok summary ->
                    let metadata =
                      match split.keep_id with
                      | Some keep_id ->
                          Some [ ("keepID", Message.String keep_id) ]
                      | None -> None
                    in
                    let completed =
                      Message.Compaction_completed
                        {
                          model;
                          credentialID = None;
                          native_messages = None;
                          summary;
                          cost = spent_cost ();
                          tokens = spent_tokens ();
                        }
                    in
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
                           (append_compaction session ~id:message_id ~reason
                              ~metadata completed));
                    ops.publish
                      (Compaction_ended
                         { session_id; reason; summary; model });
                    ops.clear_media session_id;
                    ops.persist session;
                    Completed { summary })))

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

(* runner/llm.ts runStep: the auto check runs before every step
   (plan skips when not due / automatic off); a completed auto
   compaction makes the runner rebuild the request, a failed one
   fails the step. Overflow recovery compacts once after a
   context-overflow rejection and retries the step. Both register
   as active so a wake during the summary coalesces. *)
let run_trigger t ~session_id ~reason =
  if is_active t session_id then Skipped
  else begin
    let pending = ref None in
    Hashtbl.replace t.active session_id pending;
    let outcome =
      try execute t.ops t.store ~session_id ~reason ~input_id:None
      with exn ->
        Hashtbl.remove t.active session_id;
        raise exn
    in
    Hashtbl.remove t.active session_id;
    (match !pending with
     | Some promotable -> wake t ~session_id ~promotable ()
     | None -> ());
    outcome
  end

let auto t ~session_id = run_trigger t ~session_id ~reason:"auto"

let overflow t ~session_id = run_trigger t ~session_id ~reason:"overflow"
