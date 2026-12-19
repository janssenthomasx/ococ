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
   Native models compact through the provider (compactNatively:
   replacement window in native.messages, summary text empty);
   background precompute holds a summary written near the ceiling
   (or armed for idle) and compact() swaps it in when the tail
   still fits; foreground summary text streams as
   session.compaction.delta; under compaction_jobs the ended
   metadata lists subagents/background work read at publish time.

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
  | Compaction_delta of { session_id : string; text : string }
  | Compaction_ended of {
      session_id : string;
      reason : string;
      summary : string;
      model : Message.model_ref option;
      credential_id : string option;
      native_messages : Message.json list option;
      cost : float option;
      tokens : Message.tokens option;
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

(* compactNatively result: the replacement window as plain JSON
   LLM messages, billed like a summary call. *)
type native_call = {
  native_messages : Message.json list;
  usage : Session_usage.recorded option;
}

type idle_window = { id : string; start : int64; expires : int64 }

type held_result = {
  summary : string;
  metadata : (string * Message.json) list;
}

(* Precomputed: a background summary of everything before keep_id,
   held until automatic compaction is due. The fiber is a thread;
   interrupting marks it cancelled and its result is discarded. *)
type precomputed = {
  idle : idle_window option ref;
  first_id : string option;
  keep_id : string;
  (* Fingerprint of the summarized entries (ids + rendered text):
     a revert/edit that keeps ids but changes content must not
     reuse a summary of the old conversation. *)
  fingerprint : string;
  tail_limit : int;
  failures : int;
  usage : Session_usage.recorded list ref;
  result : (held_result, Message.error) result option ref;
  cancelled : bool ref;
  thread : Thread.t option ref;
}

(* Result of a compaction, however produced (publish outcome). *)
type acquired = {
  text : string;
  native_messages : Message.json list option;
  metadata : (string * Message.json) list;
}

(* Later fields win, as JS object spread. *)
let merge_metadata base overlay =
  List.filter (fun (key, _) -> not (List.mem_assoc key overlay)) base
  @ overlay

(* heldIndex: where the messages kept beside a held summary start,
   or -1 when it no longer describes this conversation. *)
let entries_fingerprint entries =
  entries
  |> List.map (fun entry ->
         Compaction.entry_id entry ^ "\x00"
         ^ Compaction.message_to_text entry)
  |> String.concat "\x01"
  |> Digest.string |> Digest.to_hex

let held_index held entries =
  let first_id =
    match entries with [] -> None | entry :: _ -> Some (Compaction.entry_id entry)
  in
  if held.first_id <> first_id then -1
  else
    let rec find index = function
      | [] -> -1
      | entry :: rest ->
          if Compaction.entry_id entry = held.keep_id then index
          else find (index + 1) rest
    in
    let index = find 0 entries in
    if index < 0 then -1
    else if
      entries_fingerprint (List.filteri (fun i _ -> i < index) entries)
      <> held.fingerprint
    then -1
    else index

type ops = {
  summarize :
    session_id:string ->
    messages:Message.t list ->
    (summary_call, Session_runner.provider_error * Session_usage.recorded option) result;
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
  summarize_stream :
    (session_id:string ->
    messages:Message.t list ->
    on_delta:(string -> unit) ->
    (summary_call, Session_runner.provider_error * Session_usage.recorded option) result)
    option;
  native_of : Message.model_ref -> bool;
  native_compact :
    session_id:string ->
    messages:Message.t list ->
    keep:int ->
    budget:int ->
    (native_call, Session_runner.provider_error * Session_usage.recorded option) result;
  cache_ttl_of : Message.model_ref -> string option;
  (* context.model.credentialID for the selected model. *)
  credential_id_of : Message.model_ref -> string option;
  idle_compaction : bool;
  now_ms : unit -> int64;
  running_background : unit -> Message.json list;
  (* estimatePrompt context: the shaped request's system parts and
     tool definitions (name+description+schema rendered), counted
     only with no measured anchor. *)
  system_of : string -> string list;
  tools_of : string -> string list;
  (* deliver() retry policy (runner/retry.ts): classify a summary
     call failure for ModelRetry, sleep between attempts, and the
     session.retry hook decision (None refuses, Some delay
     overrides; a negative delay keeps the policy delay). *)
  (* The full provider error travels explicitly from the summary
     call to the retry policy/hook (code/body/http/delivery), no
     side channel keyed by physical equality. *)
  classify_error :
    Session_runner.provider_error -> Session_runner.provider_error;
  retry_sleep : int -> unit;
  retry_hook :
    session_id:string ->
    agent:string ->
    model:Message.model_ref ->
    attempt:int ->
    error:Message.error ->
    body:string option ->
    delay_ms:int ->
    int option;
  (* fitOutput cap for the summary call in flight, keyed by
     session: concurrent summaries for other sessions (and the
     primary turn) must not observe this session's cap. *)
  output_cap : (string, int) Hashtbl.t;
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
    summarize_stream = None;
    native_of = (fun _ -> false);
    native_compact =
      (fun ~session_id:_ ~messages:_ ~keep:_ ~budget:_ ->
        Error
          ( Session_runner.provider_error
              {
                Message.type_ = "provider.unsupported-operation";
                message = "Native compaction is not supported";
                status = None;
                retryAfterMs = None;
              },
            None ));
    cache_ttl_of = (fun _ -> None);
    credential_id_of = (fun _ -> None);
    idle_compaction = false;
    now_ms = Message.now_ms;
    running_background = (fun () -> []);
    system_of = (fun _ -> []);
    tools_of = (fun _ -> []);
    classify_error =
      (fun error ->
        if error.Session_runner.retryable then error
        else
          {
            error with
            Session_runner.retryable =
              List.mem error.Session_runner.error.Message.type_
                [
                  "rate-limit";
                  "provider.rate-limit";
                  "internal";
                  "provider.internal";
                  "unknown";
                  "provider.unknown";
                  "incomplete-stream";
                  "timeout";
                  "network";
                  "provider.transport";
                ];
          });
    retry_sleep = (fun ms -> Unix.sleepf (float_of_int ms /. 1000.));
    retry_hook =
      (fun ~session_id:_ ~agent:_ ~model:_ ~attempt:_ ~error:_ ~body:_
           ~delay_ms -> Some delay_ms);
    output_cap = Hashtbl.create 8;
  }

(* deliver() retry decision (compaction.ts stream + runner/retry.ts
   decide): the policy schedule advances on every failure but a
   certificate failure, and the session.retry hook sees proposed
   and unproposed decisions alike and may flip either. The hook
   seam encodes an unproposed decision as a negative delay; a
   hook that leaves it negative (or refuses) settles, a
   non-negative answer retries after that delay. *)
let retry_with_hook ops ~session_id ~agent ~model ~retry_state
    ~retry_attempt error =
  match
    Session_runner.retry_policy_decision retry_state
      (ops.classify_error error)
  with
  | None -> None
  | Some decision ->
      let attempt = !retry_attempt + 1 in
      let delay = decision.Session_runner.delay_ms in
      (match
         ops.retry_hook ~session_id ~agent ~model ~attempt
           ~error:error.Session_runner.error ~body:error.Session_runner.body
           ~delay_ms:(if decision.Session_runner.retry then delay else -delay)
       with
       | None -> None
       | Some override when decision.Session_runner.retry ->
           retry_attempt := attempt;
           Some (if override >= 0 then override else delay)
       | Some override when override >= 0 ->
           retry_attempt := attempt;
           Some override
       | Some _ -> None)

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

(* summarize(): one summary over [entries]/[window], deliver()
   shrinking as needed. Foreground runs stream deltas through
   [on_delta]; a background summary passes None and streams none.
   [keep_id] is the tail kept beside the summary (undefined for a
   non-idle background summary, whose tail is whatever follows). *)
let run_summary ops ~session_id ~agent ~entries ~window ~keep_id ~prompt ~budget
    ~(limit : Compaction.limit) ~model ~estimate:_ ~trigger ~spend ~on_delta =
               (* deliver() inputs (summarize): the unchanged
                  conversation window, the same window without the
                  kept tail, and the flattened transcript of the
                  pre-tail history. Sending the prefix unchanged
                  reuses the prompt cache; text is the fallback. *)
               let without_tail =
                 match keep_id with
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
                 match keep_id with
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
                          | None -> "") ()
                 | None -> ""
               in
               let overhead =
                 Compaction.estimate_text prompt
                 + Compaction.estimate_text Compaction.nudge
               in
               let system = ops.system_of session_id in
               let tools = ops.tools_of session_id in
               (* estimateRequest over the shaped request: system +
                  tools + messages. *)
               let estimate_messages messages =
                 Compaction.estimate_request ~system ~tools
                   (List.map Compaction.entry_of_message messages)
               in
               let measured_estimate =
                 if trigger = Compaction.Overflow_trigger then None
                 else
                   Compaction.measured_prompt ~system ~tools ~model entries
               in
               (* send(): prompt appended to the request; a reply
                  that skips the template gets one nudge reminder
                  appended after it, then counts as a failure. *)
               let send messages size =
                 (* fitOutput: prepare sized the output limit for a
                    budget-sized request; lower it to the room this
                    request leaves, prompt/nudge included in size. *)
                 let current =
                   Compaction.output_limit
                     ~input_tokens:{ Compaction.measured = budget; estimated = 0 }
                     limit
                 in
                 let call extra messages =
                   let input =
                     match size with
                     | Some (size : Compaction.estimate) ->
                         {
                           size with
                           Compaction.estimated =
                             size.estimated + Compaction.estimate_text extra;
                         }
                     | None ->
                         {
                           Compaction.measured = 0;
                           estimated =
                             estimate_messages messages
                             + Compaction.estimate_text extra;
                         }
                   in
                   Hashtbl.replace ops.output_cap session_id
                     (Compaction.fit_output ~current limit (Some input));
                   Fun.protect
                     ~finally:(fun () ->
                       Hashtbl.remove ops.output_cap session_id)
                     (fun () ->
                       match
                         match (on_delta, ops.summarize_stream) with
                         | Some on_delta, Some stream ->
                             stream ~session_id ~messages ~on_delta
                         | _ -> ops.summarize ~session_id ~messages
                       with
                       | Ok reply ->
                           spend reply.usage;
                           Ok reply.text
                       | Error (error, usage) ->
                           spend usage;
                           Error error)
                 in
                 match call prompt (messages @ [ Message.user prompt ]) with
                 | Ok text when Compaction.summary_filled text -> Ok text
                 | Ok _ -> (
                     match
                       call
                         (prompt ^ Compaction.nudge)
                         (messages
                         @ [ Message.user prompt; Message.user Compaction.nudge ])
                     with
                     | Ok text when Compaction.summary_filled text -> Ok text
                     | Ok text -> Error (Session_runner.provider_error (Compaction.summary_rejected text))
                     | Error _ as error -> error)
                 | Error _ as error -> error
               in
               (* deliver() retry policy, one per deliver: other
                  provider errors resend the same request under the
                  session retry policy; a Failure (template) never
                  retries. *)
               let retry_state : Session_runner.retry_state =
                 Session_runner.fresh_retry_state ()
               in
               let retry_attempt = ref 1 in
               let retry_decision error =
                 retry_with_hook ops ~session_id ~agent ~model
                   ~retry_state ~retry_attempt error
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
                   if rejections = 0 then
                     Option.map Compaction.total measured_estimate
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
                 | None -> Error (Session_runner.provider_error Compaction.cannot_reduce)
                 | Some messages -> (
                     let size =
                       if messages == window && rejections = 0 then
                         measured_estimate
                       else None
                     in
                     match send messages size with
                     | Ok summary -> Ok summary
                     | Error error ->
                         let too_large =
                           error.Session_runner.error.Message.type_ = "payload-too-large"
                         in
                         let media_limit =
                           error.Session_runner.error.Message.type_ = "media-limit"
                         in
                         let overflow =
                           error.Session_runner.error.Message.type_ = "context-overflow"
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
                         else
                           match retry_decision error with
                           | None -> Error error
                           | Some delay ->
                               ops.retry_sleep delay;
                               deliver ~target ~fit ~rejections ~rejected
                                 ~as_text)
               in
               (match
                  deliver ~target:(budget - overhead) ~fit:fit0
                    ~rejections:0 ~rejected:None
                    ~as_text:(trigger = Compaction.Overflow_trigger)
                with
                | Error error -> Error error.Session_runner.error
                | Ok summary -> Ok summary)

(* compactNatively through deliver(): the unchanged window, then
   the flattened transcript aimed at each shrink step after a
   too-long rejection. The window replays only on its model, so
   the summary text stays empty. *)
let run_native ops ~session_id ~agent ~model ~entries ~window ~budget ~spend =
  let estimate_messages messages =
    Compaction.estimate_request ~system:(ops.system_of session_id)
      ~tools:(ops.tools_of session_id)
      (List.map Compaction.entry_of_message messages)
  in
  let retry_state : Session_runner.retry_state =
    Session_runner.fresh_retry_state ()
  in
  let retry_attempt = ref 1 in
  let rec attempt ~messages ~rejections ~rejected ~as_text =
    match
      ops.native_compact ~session_id ~messages ~keep:ops.settings.keep
        ~budget
    with
    | Ok call ->
        spend call.usage;
        Ok
          {
            text = "";
            native_messages = Some call.native_messages;
            metadata = [];
          }
    | Error (error, usage) -> (
        spend usage;
        let too_large = error.Session_runner.error.Message.type_ = "payload-too-large" in
        let media_limit = error.Session_runner.error.Message.type_ = "media-limit" in
        let overflow = error.Session_runner.error.Message.type_ = "context-overflow" in
        if (too_large || media_limit) && not as_text then
          (* Bytes/media rejection on the unchanged window: resend
             as text, without counting a shrink step. *)
          match
            Compaction.flatten_and_drop_oldest ~lead:"" ~target:budget
              entries
          with
          | None -> Error (Session_runner.provider_error Compaction.cannot_reduce)
          | Some (transcript, _) ->
              attempt
                ~messages:[ Message.user transcript ]
                ~rejections ~rejected ~as_text:true
        else if too_large || overflow then
          let rejected =
            Option.value rejected ~default:(estimate_messages messages)
          in
          match Compaction.next_shrink_target ~rejections ~rejected with
          | None -> Error error
          | Some target -> (
              match
                Compaction.flatten_and_drop_oldest ~lead:"" ~target entries
              with
              | None -> Error (Session_runner.provider_error Compaction.cannot_reduce)
              | Some (transcript, _) ->
                  attempt
                    ~messages:[ Message.user transcript ]
                    ~rejections:(rejections + 1) ~rejected:(Some rejected)
                    ~as_text:true)
        else
          match
            retry_with_hook ops ~session_id ~agent ~model ~retry_state
              ~retry_attempt error
          with
          | None -> Error error
          | Some delay ->
              ops.retry_sleep delay;
              attempt ~messages ~rejections ~rejected ~as_text)
  in
  match attempt ~messages:window ~rejections:0 ~rejected:None ~as_text:false with
  | Ok _ as ok -> ok
  | Error error -> Error error.Session_runner.error

(* One compaction run over the current history. [input_id] is the
   delivered inbox item for a manual compaction (its id becomes
   the compaction message id); automatic runs mint a fresh id.
   Returns the outcome; the compaction message and events settle
   exactly as publish() does. *)
let execute ops store ~session_id ~reason ~input_id ?held ?lists ?(force = false) () =
  match Session_store.get store session_id with
  | None -> Skipped
  | Some session ->
      let entries = entries_of session in
      (* native is the session model's compaction type; selectModel
         then skips the compaction agent. *)
      let native =
        match session.Session.model with
        | Some model -> ops.native_of model
        | None -> false
      in
      let model =
        if native then session.Session.model
        else
          match ops.model_of session_id with
          | Some _ as selected -> selected
          | None -> session.Session.model
      in
      let model_ref =
        Option.value model
          ~default:{ Message.id = ""; providerID = ""; variant = None }
      in
      let limit = ops.limit_of model_ref in
      let estimate =
        Compaction.estimate_prompt ~system:(ops.system_of session_id)
          ~tools:(ops.tools_of session_id) ~model:model_ref entries
      in
      let trigger =
        match reason with
        | "manual" -> Compaction.Manual_trigger
        | "overflow" -> Compaction.Overflow_trigger
        | _ -> Compaction.Auto_trigger
      in
      let plan =
        match
          Compaction.plan ~jobs:ops.jobs ~settings:ops.settings ~limit
            ~model:model_ref ~reason:trigger ~estimate entries
        with
        | Compaction.Skipped when force ->
            (* resume(): a ready idle summary is taken without the
               due check. *)
            Compaction.plan ~jobs:ops.jobs ~settings:ops.settings ~limit
              ~model:model_ref ~reason:Compaction.Manual_trigger ~estimate
              entries
        | plan -> plan
      in
      (match plan with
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
           (* The summary call is long: if the session was deleted
              or replaced in the store meanwhile, settling into the
              captured object would resurrect/overwrite it. *)
           let still_stored () =
             match Session_store.get store session_id with
             | Some stored -> stored == session
             | None -> false
           in
           let settle_failed error =
             if not (still_stored ()) then Skipped
             else
             let error = Message.normalize_error error in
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
               let window =
                 Compaction.window_history (Session.history session)
               in
               let acquired =
                 let from_held held =
                   let index = held_index held entries in
                   if
                     native || index < 0
                     || Compaction.tail_tokens entries index
                        > Compaction.tail_limit budget
                   then begin
                     held.cancelled := true;
                     None
                   end
                   else begin
                     Option.iter Thread.join !(held.thread);
                     match !(held.result) with
                     | Some (Ok result) ->
                         List.iter (fun recorded -> spend (Some recorded)) !(held.usage);
                         Some
                           {
                             text = result.summary;
                             native_messages = None;
                             metadata =
                               merge_metadata
                                 [ ("keepID", Message.String held.keep_id) ]
                                 result.metadata;
                           }
                     | _ -> None
                   end
                 in
                 match Option.bind held from_held with
                 | Some _ as acquired -> Ok acquired
                 | None ->
                     if native then
                       run_native ops ~session_id
                         ~agent:
                           (Option.value session.Session.agent
                              ~default:Session.default_agent)
                         ~model:model_ref ~entries ~window ~budget ~spend
                       |> Result.map Option.some
                     else
                       run_summary ops ~session_id
                         ~agent:
                           (Option.value session.Session.agent
                              ~default:Session.default_agent)
                         ~entries ~window
                         ~keep_id:split.keep_id ~prompt ~budget ~limit
                         ~model:model_ref ~estimate ~trigger ~spend
                         ~on_delta:
                           (Some
                              (fun text ->
                                ops.publish
                                  (Compaction_delta { session_id; text })))
                       |> Result.map (fun summary ->
                              Some
                                {
                                  text = summary;
                                  native_messages = None;
                                  metadata =
                                    (match split.keep_id with
                                     | Some keep_id ->
                                         [
                                           ( "keepID",
                                             Message.String keep_id );
                                         ]
                                     | None -> []);
                                })
               in
               (match acquired with
                | Error error -> settle_failed error
                | Ok None -> settle_failed Compaction.nothing_to_compact
                | Ok (Some _) when not (still_stored ()) -> Skipped
                | Ok (Some acquired) ->
                    let summary = acquired.text in
                    (* publish(): lists read when the compaction
                       lands, under the outcome's own metadata. *)
                    let metadata =
                      let listed =
                        if ops.jobs then
                          Option.value
                            (Option.map (fun collect -> collect ()) lists)
                            ~default:[]
                        else []
                      in
                      match merge_metadata listed acquired.metadata with
                      | [] -> None
                      | fields -> Some fields
                    in
                    let completed =
                      Message.Compaction_completed
                        {
                          model;
                          credentialID =
                            Option.bind model ops.credential_id_of;
                          native_messages = acquired.native_messages;
                          native_extra = [];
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
                         {
                           session_id;
                           reason;
                           summary;
                           model;
                           credential_id =
                             Option.bind model ops.credential_id_of;
                           native_messages = acquired.native_messages;
                           cost = spent_cost ();
                           tokens = spent_tokens ();
                         });
                    ops.clear_media session_id;
                    ops.persist session;
                    Completed { summary })))

(* ---------- wake + drain (execution.ts + run-coordinator.ts) ---------- *)

type t = {
  deep : Session_deep.state;
  store : Session_store.t;
  ops : ops;
  active : (string, Session_runner.promotable option ref) Hashtbl.t;
  precomputed : (string, precomputed) Hashtbl.t;
  timers : (string, bool ref) Hashtbl.t;
}

let create ~deep ~store ~ops =
  {
    deep;
    store;
    ops;
    active = Hashtbl.create 8;
    precomputed = Hashtbl.create 8;
    timers = Hashtbl.create 8;
  }

let take_held t session_id =
  let held = Hashtbl.find_opt t.precomputed session_id in
  Hashtbl.remove t.precomputed session_id;
  held

let cancel_timer t session_id =
  match Hashtbl.find_opt t.timers session_id with
  | Some cancelled ->
      cancelled := true;
      Hashtbl.remove t.timers session_id
  | None -> ()

(* ---------- compaction_jobs lists (publish) ---------- *)

let json_field fields key = List.assoc_opt key fields

let json_string_field fields key =
  match json_field fields key with
  | Some (Message.String value) -> Some value
  | _ -> None

let outstanding_items t =
  t.ops.running_background ()
  |> List.filter_map (function Message.Object fields -> Some fields | _ -> None)

(* compaction-background.ts collect: the session's own running
   jobs, subagents excluded, shell commands cut, at most 20. *)
let collect_background t session_id =
  outstanding_items t
  |> List.filter_map (fun fields ->
         match json_string_field fields "kind" with
         | Some "subagent" -> None
         | _ when json_string_field fields "sessionID" <> Some session_id ->
             None
         | Some "shell" ->
             Some
               (Message.Object
                  (List.map
                     (fun (key, value) ->
                       if key = "command" then
                         match value with
                         | Message.String command ->
                             ( key,
                               Message.String
                                 (Compaction.truncate_text
                                    (Compaction.clean_text command) 200) )
                         | value -> (key, value)
                       else (key, value))
                     fields))
         | Some "video" ->
             Some
               (Message.Object
                  [
                    ("kind", Message.String "video");
                    ("sessionID", Message.String session_id);
                    ( "path",
                      Message.String
                        (Option.value (json_string_field fields "path")
                           ~default:"") );
                  ])
         | Some _ -> Some (Message.Object fields)
         | None -> None)
  |> List.filteri (fun index _ -> index < 20)

let direct_child t ~from ~root =
  let seen = Hashtbl.create 8 in
  let rec loop current =
    if current = root || Hashtbl.mem seen current then None
    else begin
      Hashtbl.replace seen current ();
      match Session_store.get t.store current with
      | None -> None
      | Some session -> (
          match session.Session.parentID with
          | Some parent when parent = root -> Some current
          | Some parent -> loop parent
          | None -> None)
    end
  in
  loop from

(* compaction-subagents.ts collect: running direct children, then
   up to 10 most recently updated idle ones, 20 in all. Automation
   and Code Mode children list only while delegated as subagents. *)
let collect_subagents t session_id =
  let children =
    Session_store.children t.store session_id
    |> List.filter (fun child -> child.Session.time_archived = None)
  in
  if children = [] then []
  else
    let outstanding = outstanding_items t in
    let working =
      outstanding
      |> List.filter_map (fun fields ->
             let from =
               if json_string_field fields "kind" = Some "subagent" then
                 json_string_field fields "childSessionID"
               else json_string_field fields "sessionID"
             in
             Option.bind from (fun from ->
                 direct_child t ~from ~root:session_id))
    in
    let delegated =
      outstanding
      |> List.filter_map (fun fields ->
             if json_string_field fields "kind" = Some "subagent" then
               json_string_field fields "childSessionID"
             else None)
    in
    let is_busy (child : Session.t) =
      match child.time_busy with
      | Some busy ->
          child.time_idle = None
          || busy > Option.value child.time_idle ~default:0L
      | None -> false
    in
    let entries =
      children
      |> List.filter (fun child ->
             (not
                (String.length child.Session.id >= 8
                && String.sub child.Session.id 0 8 = "ses_aut_")
             && Codemode_agents_wire.marker_of child = None)
             || List.mem child.Session.id delegated)
      |> List.map (fun child ->
             let title =
               match child.Session.title with
               | Some title ->
                   Compaction.truncate_text (Compaction.clean_text title) 120
               | None -> ""
             in
             ( child,
               Message.Object
                 ([ ("id", Message.String child.Session.id) ]
                 @ (match child.Session.agent with
                    | Some agent -> [ ("agent", Message.String agent) ]
                    | None -> [])
                 @ (if title = "" then []
                    else [ ("title", Message.String title) ])
                 @ [
                     ( "status",
                       Message.String
                         (if
                            List.mem child.Session.id working
                            || is_busy child
                          then "running"
                          else "idle") );
                   ]) ))
    in
    let status_of (_, entry) =
      match entry with
      | Message.Object fields -> json_string_field fields "status"
      | _ -> None
    in
    let running =
      List.filter (fun entry -> status_of entry = Some "running") entries
    in
    let idle =
      List.filter (fun entry -> status_of entry = Some "idle") entries
      |> List.filteri (fun index _ -> index < 10)
    in
    (running @ idle)
    |> List.filteri (fun index _ -> index < 20)
    |> List.map snd

let collect_lists t session_id () =
  [
    ("subagents", collect_subagents t session_id);
    ("background", collect_background t session_id);
  ]
  |> List.filter_map (fun (key, items) ->
         if items = [] then None else Some (key, Message.Array items))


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
              cancel_timer t session_id;
              let held = take_held t session_id in
              let outcome =
                execute t.ops t.store ~session_id ~reason:"manual"
                  ~input_id:(Some inbox_item.id) ?held
                  ~lists:(collect_lists t session_id) ()
              in
              (match (outcome, held) with
               | Skipped, Some held ->
                   Hashtbl.replace t.precomputed session_id held
               | _ -> ());
              outcome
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
    cancel_timer t session_id;
    let held = take_held t session_id in
    let outcome =
      try
        execute t.ops t.store ~session_id ~reason ~input_id:None ?held
          ~lists:(collect_lists t session_id) ()
      with exn ->
        Hashtbl.remove t.active session_id;
        raise exn
    in
    (match (outcome, held) with
     | Skipped, Some held -> Hashtbl.replace t.precomputed session_id held
     | _ -> ());
    Hashtbl.remove t.active session_id;
    (match !pending with
     | Some promotable -> wake t ~session_id ~promotable ()
     | None -> ());
    outcome
  end

let auto t ~session_id = run_trigger t ~session_id ~reason:"auto"

let overflow t ~session_id = run_trigger t ~session_id ~reason:"overflow"

(* ---------- precompute / idle resume (compaction.ts) ---------- *)

let anchor_of entries model =
  let rec find index found = function
    | [] -> found
    | entry :: rest ->
        find (index + 1)
          (if Compaction.has_measured_prompt model entry then
             Some (index, entry)
           else found)
          rest
  in
  find 0 None entries

let anchor_tokens = function
  | Compaction.Message (Message.Assistant { tokens = Some tokens; _ }) ->
      Some tokens
  | _ -> None

let anchor_model = function
  | Compaction.Message (Message.Assistant { model; _ }) -> Some model
  | _ -> None

(* idleAnchor: a measured, large, same-model latest response in a
   root session with nothing outstanding, under idle_compaction. *)
let idle_anchor t session entries =
  let settings = t.ops.settings in
  if
    (not settings.auto) || (not settings.background)
    || session.Session.parentID <> None || not t.ops.idle_compaction
  then None
  else
    match session.Session.model with
    | None -> None
    | Some model ->
        if t.ops.native_of model then None
        else
          let last_assistant =
            List.fold_left
              (fun found entry ->
                match entry with
                | Compaction.Message (Message.Assistant _) -> Some entry
                | _ -> found)
              None entries
          in
          match last_assistant with
          | Some entry -> (
              match (anchor_tokens entry, anchor_model entry) with
              | Some tokens, Some anchor_model
                when Compaction.has_measured_prompt model entry
                     && anchor_model.id = model.id
                     && anchor_model.variant = model.variant
                     && Compaction.prompt_tokens tokens >= 200_000
                     && outstanding_items t
                        |> List.for_all (fun fields ->
                               (* SessionBackground.outstanding for
                                  this session: own jobs and
                                  descendant subagents. *)
                               let owner =
                                 json_string_field fields "sessionID"
                               in
                               owner <> Some session.Session.id
                               && Option.bind owner (fun owner ->
                                      direct_child t ~from:owner
                                        ~root:session.Session.id)
                                  = None) ->
                  Some (Compaction.entry_id entry)
              | _ -> None)
          | None -> None

(* startSummary: summarize everything before the latest measured
   response in the background and hold it. One per session; a
   held summary that still fits is kept, a failed/behind one is
   replaced (at most PRECOMPUTE_MAX_FAILURES failures). *)
let start_summary t session entries ?window ?(idle = false) () =
  let session_id = session.Session.id in
  match session.Session.model with
  | None -> ()
  | Some model -> (
      match anchor_of entries model with
      | Some (anchor_index, anchor) when anchor_index > 0 -> (
          let existing = Hashtbl.find_opt t.precomputed session_id in
          let failed =
            match existing with
            | Some held -> (
                match !(held.result) with Some (Error _) -> true | _ -> false)
            | None -> false
          in
          let failures =
            (match existing with Some held -> held.failures | None -> 0)
            + if failed then 1 else 0
          in
          let keep_existing =
            match existing with
            | None -> false
            | Some held ->
                let index = held_index held entries in
                if
                  index >= 0 && not failed
                  && Compaction.tail_tokens entries index <= held.tail_limit
                then begin
                  (match window with
                   | Some window -> held.idle := Some window
                   | None -> ());
                  true
                end
                else if
                  index >= 0
                  && (held.keep_id = Compaction.entry_id anchor
                     || failures >= Compaction.precompute_max_failures)
                then true
                else begin
                  held.cancelled := true;
                  Hashtbl.remove t.precomputed session_id;
                  false
                end
          in
          if keep_existing then ()
          else
            match anchor_model anchor with
            | Some anchor_model
              when anchor_model.id = model.id
                   && anchor_model.variant = model.variant ->
                let expires =
                  match window with
                  | Some window -> window.expires
                  | None ->
                      Int64.add
                        (match anchor with
                         | Compaction.Message message ->
                             Message.time_created message
                         | Compaction.Compaction message ->
                             message.base.time_created)
                        (Int64.of_int
                           (Compaction.cache_lifetime
                              (t.ops.cache_ttl_of model)))
                in
                if
                  t.ops.now_ms ()
                  > Int64.sub expires
                      (Int64.of_int Compaction.cache_margin_ms)
                then ()
                else
                  (* selectModel for the summary; cap is its ceiling. *)
                  let summary_model =
                    match t.ops.model_of session_id with
                    | Some _ as selected -> selected
                    | None -> Some model
                  in
                  let limit =
                    t.ops.limit_of
                      (Option.value summary_model ~default:model)
                  in
                  let cap =
                    Compaction.cap limit t.ops.settings.buffer
                  in
                  let background_entries =
                    List.filteri (fun index _ -> index < anchor_index) entries
                  in
                  let usage = ref [] in
                  let result = ref None in
                  let cancelled = ref false in
                  let held =
                    {
                      idle = ref window;
                      first_id =
                        (match entries with
                         | [] -> None
                         | entry :: _ -> Some (Compaction.entry_id entry));
                      keep_id = Compaction.entry_id anchor;
                      fingerprint = entries_fingerprint background_entries;
                      tail_limit = Compaction.tail_limit cap;
                      failures;
                      usage;
                      result;
                      cancelled;
                      thread = ref None;
                    }
                  in
                  let run () =
                    let outcome =
                      try
                        let split =
                          Compaction.split_conversation background_entries
                            t.ops.settings.keep
                        in
                        match split with
                        | None -> Error Compaction.nothing_to_compact
                        | Some split ->
                            let prompt =
                              Compaction.build_prompt
                                ~update:
                                  (Compaction.previous_summary
                                     background_entries
                                  <> None)
                                ~jobs:t.ops.jobs ()
                            in
                            let window_messages =
                              background_entries
                              |> List.filter_map (function
                                   | Compaction.Message message ->
                                       Some message
                                   | Compaction.Compaction _ -> None)
                            in
                            let keep_id =
                              if idle then split.keep_id else None
                            in
                            run_summary t.ops ~session_id
                              ~agent:
                                (Option.value session.Session.agent
                                   ~default:Session.default_agent)
                              ~entries:background_entries
                              ~window:window_messages ~keep_id ~prompt
                              ~budget:cap ~limit ~model
                              ~estimate:
                                (Compaction.estimate_prompt
                                   ~system:(t.ops.system_of session_id)
                                   ~tools:(t.ops.tools_of session_id) ~model
                                   background_entries)
                              ~trigger:Compaction.Auto_trigger
                              ~spend:(fun recorded ->
                                Option.iter
                                  (fun recorded ->
                                    usage := recorded :: !usage)
                                  recorded)
                              ~on_delta:None
                            |> Result.map (fun summary ->
                                   {
                                     summary;
                                     metadata =
                                       (match keep_id with
                                        | Some keep_id ->
                                            [
                                              ( "keepID",
                                                Message.String keep_id );
                                            ]
                                        | None -> []);
                                   })
                      with exn ->
                        Error
                          {
                            Message.type_ = "compaction.failed";
                            message = Printexc.to_string exn;
                            status = None;
                            retryAfterMs = None;
                          }
                    in
                    if not !cancelled then result := Some outcome
                  in
                  held.thread := Some (Thread.create run ());
                  Hashtbl.replace t.precomputed session_id held
            | _ -> ())
      | _ -> ())

let idle_window_of t session entries ~started ~ttl =
  let lifetime =
    match ttl with
    | Some _ as ttl -> ttl
    | None ->
        Option.bind session.Session.model t.ops.cache_ttl_of
  in
  let ttl_ms =
    Compaction.cache_lifetime (Option.value lifetime ~default:"1h" |> Option.some)
  in
  if ttl_ms < 30 * 60_000 then None
  else
    match idle_anchor t session entries with
    | None -> None
    | Some id ->
        let start =
          if lifetime <> None then started else t.ops.now_ms ()
        in
        Some
          {
            id;
            start =
              Int64.add start
                (Int64.of_float (float_of_int ttl_ms *. 0.9));
            expires = Int64.add start (Int64.of_int ttl_ms);
          }

(* precompute: near the ceiling, start now; with an idle window,
   arm a timer that reloads and re-checks the anchor when it
   fires. Never waits. *)
let precompute t ~session_id ?estimate_total ?idle () =
  let settings = t.ops.settings in
  if (not settings.background) || not settings.auto then ()
  else
    match Session_store.get t.store session_id with
    | None -> ()
    | Some session -> (
        match session.Session.model with
        | None -> ()
        | Some model ->
            if t.ops.native_of model then ()
            else
              let entries = entries_of session in
              let limit = t.ops.limit_of model in
              let ceiling =
                Compaction.calculate_ceiling limit settings.buffer
              in
              let estimate_total =
                Option.value estimate_total
                  ~default:
                    (Compaction.total
                       (Compaction.estimate_prompt
                          ~system:(t.ops.system_of session_id)
                          ~tools:(t.ops.tools_of session_id) ~model entries))
              in
              let cycle_start =
                match
                  List.find_opt
                    (Compaction.has_measured_prompt model)
                    entries
                with
                | Some entry -> (
                    match anchor_tokens entry with
                    | Some tokens -> Compaction.prompt_tokens tokens
                    | None -> 0)
                | None -> 0
              in
              let window =
                Option.bind idle (fun (started, ttl) ->
                    idle_window_of t session entries ~started ~ttl)
              in
              if
                Compaction.precompute_due ~ceiling ~cycle_start
                  ~estimate_total
              then start_summary t session entries ?window ()
              else
                match window with
                | None -> ()
                | Some window ->
                    cancel_timer t session_id;
                    let cancelled = ref false in
                    Hashtbl.replace t.timers session_id cancelled;
                    ignore
                      (Thread.create
                         (fun () ->
                           let delay_ms =
                             Int64.to_float
                               (Int64.sub window.start (t.ops.now_ms ()))
                           in
                           if delay_ms > 0. then
                             Thread.delay (delay_ms /. 1000.);
                           if not !cancelled then
                             match Session_store.get t.store session_id with
                             | Some current
                               when current.Session.time_archived = None
                                    && current.Session.model
                                       = session.Session.model
                                    && current.Session.location
                                       = session.Session.location ->
                                 let entries = entries_of current in
                                 if
                                   idle_anchor t current entries
                                   = Some window.id
                                 then
                                   start_summary t current entries
                                     ~window ~idle:true ()
                             | _ -> ())
                         ()))

(* resume: take a ready idle summary before promoting the next
   prompt. Opportunistic: never waits, never pays for a fallback. *)
let resume t ~session_id =
  cancel_timer t session_id;
  match Hashtbl.find_opt t.precomputed session_id with
  | Some held -> (
      match !(held.idle) with
      | Some window when t.ops.now_ms () >= window.expires -> (
          match !(held.result) with
          | Some (Ok _) -> (
              match Session_store.get t.store session_id with
              | None -> false
              | Some session ->
                  let entries = entries_of session in
                  if idle_anchor t session entries <> Some window.id then
                    false
                  else
                    let cap =
                      match session.Session.model with
                      | Some model ->
                          Compaction.cap
                            (t.ops.limit_of model)
                            t.ops.settings.buffer
                      | None -> 0
                    in
                    let index = held_index held entries in
                    ignore (take_held t session_id);
                    if
                      index < 0
                      || Compaction.tail_tokens entries index
                         > Compaction.tail_limit cap
                    then false
                    else
                      match
                        execute t.ops t.store ~session_id ~reason:"auto"
                          ~input_id:None ~held ~force:true
                          ~lists:(collect_lists t session_id) ()
                      with
                      | Completed _ -> true
                      | _ -> false)
          | _ -> false)
      | _ -> false)
  | None -> false

let held t session_id = Hashtbl.find_opt t.precomputed session_id
