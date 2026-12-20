(* Server event producers, 1:1 semantic replica of opencode.
   Publishes session/permission/message events onto the Server_sse
   bus with the data shapes of packages/schema/src/session-event.ts,
   session-status-event.ts and permission.ts (every session event
   carries sessionID first; optional fields are omitted, never null).

   Producers:
   - direct publishers for each event family (session lifecycle,
     inbox, execution, step/text/reasoning/tool streaming, retry,
     compaction, usage, status/idle, permission asked/replied);
   - [publish_runner_event] / [publish_multistep_event] adapters so
     Session_runner / Runner_multistep on_event callbacks feed the
     bus (prompt admission -> session.inbox.enqueued, promotion ->
     session.inbox.delivered, title -> session.renamed, idle ->
     execution succeeded/failed/interrupted + session.status idle +
     deprecated session.idle, permission ask -> permission.asked);
   - [handler] wraps Server_handlers.handler and publishes the
     lifecycle event for each successful mutating operation
     (create/remove/update/switchAgent/switchModel/prompt), the way
     the original handlers emit through the bus while answering;
   - [serve]/[serve_fd] mount that wrapped handler plus the
     event.subscribe stream (Server_sse subscription machinery:
     server.connected first frame, types filter, heartbeat), so a
     mutation over HTTP is observed on the stream. *)

type t = {
  bus : Server_sse.bus;
  directory : string;
  project_id : string;
  version : string;
  (* inbox.enqueued already published by the admission hook, so
     the handler wrapper does not publish it again after the
     response (admission publishes before the wake, as in
     session.ts prompt -> execution.wake). *)
  enqueued_seen : (string * string, unit) Hashtbl.t;
}

(* Permission/form bus wiring is installed by [install_bus_hooks]
   below (defined after the publishers); create calls through
   this seam so the newest producer owns the hooks. *)
let bus_hook_installer : (t -> unit) ref = ref (fun _ -> ())

let create ?(directory = Sys.getcwd ()) ?(project_id = "")
    ?(version = "unknown") bus =
  let producer =
    { bus; directory; project_id; version; enqueued_seen = Hashtbl.create 16 }
  in
  !bus_hook_installer producer;
  producer

let of_context (ctx : Server_handlers.context) bus =
  create ~directory:ctx.directory ~project_id:ctx.project_id
    ~version:ctx.version bus

let bus producer = producer.bus

(* Fallback durable seq when no database is attached (tests,
   in-memory serve): per-aggregate counters so the envelope still
   carries durable:{aggregateID,seq,version}. *)
let fallback_seq : (string, int) Hashtbl.t = Hashtbl.create 16
let fallback_seq_mutex = Mutex.create ()

let publish_id producer ~metadata ~location:id_location ~id ~type_ ~data =
  let durable_event =
    Server_gap.record_durable_event Server_gap.default_state ~type_ ~data
  in
  let durable =
    if not (Protocol.is_durable_event_type type_) then None
    else
      let aggregate_id =
        match Json.find "sessionID" data with
        | Some (Json.String session_id) -> session_id
        | _ -> producer.project_id
      in
      let seq =
        match durable_event with
        | Some event -> event.Sqlite_store.seq
        | None ->
            Mutex.lock fallback_seq_mutex;
            let seq =
              Option.value (Hashtbl.find_opt fallback_seq aggregate_id)
                ~default:0
            in
            Hashtbl.replace fallback_seq aggregate_id (seq + 1);
            Mutex.unlock fallback_seq_mutex;
            seq
      in
      Some
        (Json.Object
           [
             ("aggregateID", Json.String aggregate_id);
             ("seq", Json.Number (string_of_int seq));
             ( "version",
               Json.Number (string_of_int (Protocol.durable_version type_)) );
           ])
  in
  (* Envelope location presence (dual-serve v2.5.1, par108): the
     original stamps location only on events published inside a
     location context. Session lifecycle mutations published
     globally (renamed/agent/model selected/forked/moved/archived/
     deleted/execution) carry none; creation, inbox admission/
     delivery, instructions, step/text/reasoning/tool/compaction/
     shell streaming, catalog updated and shell/pty events do. *)
  let has_prefix prefix =
    String.length type_ >= String.length prefix
    && String.sub type_ 0 (String.length prefix) = prefix
  in
  let with_location =
    List.mem type_
      [
        "session.created";
        "session.instructions.updated";
        "session.inbox.enqueued";
        "session.inbox.delivered";
        "session.synthetic";
        "session.skill.activated";
        "session.revert.staged";
        "session.revert.cleared";
        "project.updated";
        "integration.updated";
        "provider.updated";
        "model.updated";
        "agent.updated";
        "command.updated";
        "skill.updated";
        "artifact.updated";
        "websearch.updated";
        "reference.updated";
        "plugin.updated";
        "config.updated";
        "worktree.updated";
        "permission.asked";
        "permission.replied";
        "form.created";
        "form.replied";
        "form.cancelled";
      ]
    || List.exists has_prefix
         [
           "session.step.";
           "session.text.";
           "session.reasoning.";
           "session.tool.";
           "session.compaction.";
           "session.shell.";
           "session.retry.";
           "session.message.";
           "shell.";
           "pty.";
         ]
  in
  let with_location =
    match id_location with Some value -> value | None -> with_location
  in
  let location =
    if not with_location then None
    else
      (* session.created stamps the session's own location. *)
      let directory =
        match Json.find "location" data with
        | Some loc -> (
            match Json.find "directory" loc with
            | Some (Json.String directory) -> directory
            | _ -> producer.directory)
        | None -> producer.directory
      in
      Some (Json.Object [ ("directory", Json.String directory) ])
  in
  Server_sse.publish producer.bus
    (Server_sse.make_event ~id ~type_ ~data ?metadata ?durable ?location ());
  (* push/watcher.ts observes the same bus. *)
  let field name =
    match Json.find name data with
    | Some (Json.String value) -> Some value
    | _ -> None
  in
  let session_id = Option.value (field "sessionID") ~default:"" in
  let event =
    match type_ with
    | "session.step.started" ->
        Some (Push_sender.Step_started { session_id })
    | "session.execution.succeeded" ->
        Some
          (Push_sender.Execution_succeeded
             { session_id; idle_message_id = field "idleMessageID" })
    | "session.execution.failed" ->
        Some
          (Push_sender.Execution_failed
             {
               session_id;
               idle_message_id = field "idleMessageID";
               error = Json.find "error" data;
             })
    | "session.execution.interrupted" ->
        Some (Push_sender.Execution_interrupted { session_id })
    | "permission.asked" ->
        Some
          (Push_sender.Permission_asked
             {
               request_id = Option.value (field "id") ~default:"";
               session_id;
               action = Option.value (field "action") ~default:"";
               resources =
                 (match Json.find "resources" data with
                  | Some (Json.Array items) -> items
                  | _ -> []);
               save =
                 (match Json.find "save" data with
                  | Some (Json.Array items) ->
                      List.filter_map Json.as_string items
                  | _ -> []);
               message = field "message";
               source = Json.find "source" data;
             })
    | "permission.replied" ->
        Some
          (Push_sender.Permission_replied
             {
               request_id = Option.value (field "requestID") ~default:"";
               session_id;
             })
    | "form.created" ->
        Some
          (Push_sender.Form_created
             {
               form_id = Option.value (field "id") ~default:"";
               session_id;
               title = Option.value (field "title") ~default:"";
               fields =
                 (match Json.find "fields" data with
                  | Some (Json.Array items) -> items
                  | _ -> []);
               metadata = Json.find "metadata" data;
             })
    | "form.replied" ->
        Some
          (Push_sender.Form_replied
             { form_id = Option.value (field "formID") ~default:"" })
    | "form.cancelled" ->
        Some
          (Push_sender.Form_cancelled
             { form_id = Option.value (field "formID") ~default:"" })
    | "session.inbox.enqueued" ->
        if field "kind" = Some "user" then
          Some (Push_sender.Inbox_user_enqueued { session_id })
        else None
    | "session.deleted" ->
        Some (Push_sender.Session_deleted { session_id })
    | "session.archived" ->
        Some (Push_sender.Session_archived { session_id })
    | "session.viewed" ->
        Some
          (Push_sender.Session_viewed
             {
               session_id;
               created =
                 Option.value
                   (Option.bind (Json.find "time" data) Json.as_int)
                   ~default:0;
             })
    | _ -> None
  in
  match event with
  | Some event -> Server_gap.push_watch Server_gap.default_state event
  | None -> ()

let publish producer ~type_ ~data =
  publish_id producer ~metadata:None ~location:None
    ~id:(Server_sse.create_event_id ()) ~type_ ~data

let publish_with producer ?metadata ?location ~type_ ~data () =
  publish_id producer ~metadata ~location
    ~id:(Server_sse.create_event_id ()) ~type_ ~data

(* JSON numbers: string_of_float 0. is "0.", invalid JSON. *)
(* JS JSON.stringify number rendering: shortest round-trip. *)
let json_number_float value =
  Json.Number
    (if not (Float.is_finite value) then "0"
     else
       let rec go precision =
         let text = Printf.sprintf "%.*g" precision value in
         if precision >= 17 || float_of_string_opt text = Some value then text
         else go (precision + 1)
       in
       go 15)

let opt name value fields =
  match value with Some value -> fields @ [ (name, value) ] | None -> fields

let opt_string name value =
  opt name (Option.map (fun v -> Json.String v) value)

let model_json (ref : Message.model_ref) =
  Json.Object
    ([ ("id", Json.String ref.id); ("providerID", Json.String ref.providerID) ]
    |> opt_string "variant" ref.variant)

let base session_id = [ ("sessionID", Json.String session_id) ]

(* --- session lifecycle --- *)

let session_created producer ?slug ?metadata ?permissions (session : Session.t) =
  (* Publish-site key order (dual-serve v2.5.1, par113):
     sessionID, slug, version, projectID, location, subpath,
     parentID?, title?, agent?, model?, metadata?, permissions?.
     subpath is present as "" at the project root. *)
  let fields =
    base session.Session.id
    @ [
        ( "slug",
          Json.String
            (Option.value slug ~default:(Worktree.slug_create ())) );
        ("version", Json.String producer.version);
        ("projectID", Json.String producer.project_id);
        ( "location",
          Json.Object
            [ ("directory", Json.String session.location.directory) ] );
        ("subpath", Json.String (Option.value session.subpath ~default:""));
      ]
    |> opt_string "parentID" session.parentID
    |> opt_string "title" session.title
    |> opt_string "agent" session.agent
    |> opt "model" (Option.map model_json session.model)
    |> opt "metadata" metadata
    |> opt "permissions" permissions
  in
  publish producer ~type_:"session.created" ~data:(Json.Object fields)

let session_agent_selected producer ~session_id ~agent ?previous () =
  publish producer ~type_:"session.agent.selected"
    ~data:
      (Json.Object
         (base session_id @ [ ("agent", Json.String agent) ]
         |> opt_string "previous" previous))

let session_model_selected producer ~session_id ~model ?previous () =
  publish producer ~type_:"session.model.selected"
    ~data:
      (Json.Object
         (base session_id @ [ ("model", model_json model) ]
         |> opt "previous" (Option.map model_json previous)))

let session_renamed producer ~session_id ~title =
  publish producer ~type_:"session.renamed"
    ~data:
      (Json.Object (base session_id @ [ ("title", Json.String title) ]))

let session_deleted producer ~session_id =
  publish producer ~type_:"session.deleted" ~data:(Json.Object (base session_id))

(* session.instructions.updated (instruction-state.ts commit):
   initial baseline carries envelope metadata
   {instructions:{initial:true}} and no text; later deltas carry
   the rendered text when non-empty. Durable version 2 and the
   location stamp come from publish. *)
let instructions_updated producer ~session_id ~delta ~text ~initial =
  let data =
    Json.Object
      (base session_id @ [ ("delta", delta) ]
      |> opt_string "text"
           (if (not initial) && text <> "" then Some text else None))
  in
  let metadata =
    if initial then
      Some
        (Json.Object
           [
             ( "instructions",
               Json.Object [ ("initial", Json.Bool true) ] );
           ])
    else None
  in
  publish_with producer ?metadata ~type_:"session.instructions.updated" ~data ()


(* session/revert.ts: staged/cleared publish inside the location
   context (envelope location), committed publishes globally. *)
let revert_staged producer ~session_id ~revert =
  publish producer ~type_:"session.revert.staged"
    ~data:(Json.Object (base session_id @ [ ("revert", revert) ]))

let revert_cleared producer ~session_id =
  publish producer ~type_:"session.revert.cleared"
    ~data:(Json.Object (base session_id))

let revert_committed producer ~session_id ~to_ =
  publish producer ~type_:"session.revert.committed"
    ~data:(Json.Object (base session_id @ [ ("to", Json.String to_) ]))

let session_archived producer ~session_id =
  publish producer ~type_:"session.archived"
    ~data:(Json.Object (base session_id))

let session_unarchived producer ~session_id =
  publish producer ~type_:"session.unarchived"
    ~data:(Json.Object (base session_id))

let session_metadata_updated producer ~session_id ~metadata =
  publish producer ~type_:"session.metadata.updated"
    ~data:(Json.Object (base session_id @ [ ("metadata", metadata) ]))

let session_permissions producer ~session_id ~permissions =
  publish producer ~type_:"session.permissions"
    ~data:(Json.Object (base session_id @ [ ("permissions", permissions) ]))

(* --- inbox --- *)

(* session.inbox.enqueued data (dual-serve differential vs
   v2.5.1): {inboxID, sessionID, item} where item is only
   {type, payload, delivery} for user/compaction admissions and
   {type, delivery, payload} for synthetic admissions -- never
   the full inbox row {id, sessionID, time, ...} that the
   admission responses return. Callers hand over the full row;
   normalize here so every source (prompt, synthetic, compact,
   runner, handler-wrapper fallback) publishes the same shape.
   Already-shaped items pass through the same projection, and
   partial items without type/delivery/payload are left alone. *)
let enqueued_item_json item =
  match
    (Json.find "type" item, Json.find "delivery" item, Json.find "payload" item)
  with
  | Some (Json.String "synthetic" as type_), Some delivery, Some payload ->
      Json.Object
        [ ("type", type_); ("delivery", delivery); ("payload", payload) ]
  | Some type_, Some delivery, Some payload ->
      Json.Object
        [ ("type", type_); ("payload", payload); ("delivery", delivery) ]
  | _ -> item

let inbox_enqueued producer ~location ~session_id ~inbox_id ~item =
  if Hashtbl.length producer.enqueued_seen > 1024 then
    Hashtbl.clear producer.enqueued_seen;
  Hashtbl.replace producer.enqueued_seen (session_id, inbox_id) ();
  publish_with producer ~location ~type_:"session.inbox.enqueued"
    ~data:
      (Json.Object
         [
           ("inboxID", Json.String inbox_id);
           ("sessionID", Json.String session_id);
           ("item", enqueued_item_json item);
         ])
    ()

let inbox_delivered producer ~session_id ~inbox_id =
  publish producer ~type_:"session.inbox.delivered"
    ~data:
      (Json.Object (base session_id @ [ ("inboxID", Json.String inbox_id) ]))

let inbox_cancelled producer ~session_id ~inbox_id =
  publish producer ~type_:"session.inbox.cancelled"
    ~data:
      (Json.Object (base session_id @ [ ("inboxID", Json.String inbox_id) ]))

let inbox_delivery_changed producer ~session_id ~inbox_id ~delivery =
  publish producer ~type_:"session.inbox.delivery.changed"
    ~data:
      (Json.Object
         (base session_id
         @ [
             ("inboxID", Json.String inbox_id);
             ("delivery", Json.String delivery);
           ]))

(* --- execution / status --- *)

let execution_started producer ~session_id =
  publish producer ~type_:"session.execution.started"
    ~data:(Json.Object (base session_id))

let execution_succeeded producer ~session_id =
  publish producer ~type_:"session.execution.succeeded"
    ~data:(Json.Object (base session_id))

let execution_failed producer ~session_id ~error =
  publish producer ~type_:"session.execution.failed"
    ~data:
      (Json.Object
         (base session_id
         @ [ ("error", Session_cmd.json_of_message_json (Message_json.error_to_json error)) ]))

let execution_interrupted producer ~session_id ?(reason = "user") () =
  publish producer ~type_:"session.execution.interrupted"
    ~data:
      (Json.Object (base session_id @ [ ("reason", Json.String reason) ]))

let session_status producer ~session_id ~status =
  publish producer ~type_:"session.status"
    ~data:(Json.Object (base session_id @ [ ("status", status) ]))

let status_idle producer ~session_id =
  session_status producer ~session_id
    ~status:(Json.Object [ ("type", Json.String "idle") ]);
  (* session.idle is the deprecated twin of the idle status. *)
  publish producer ~type_:"session.idle" ~data:(Json.Object (base session_id))

let status_busy producer ~session_id =
  session_status producer ~session_id
    ~status:(Json.Object [ ("type", Json.String "busy") ])

(* --- message / streaming --- *)

let message_content_updated producer ~session_id ~message_id ~content =
  publish producer ~type_:"session.message.content.updated"
    ~data:
      (Json.Object
         (base session_id
         @ [
             ("messageID", Json.String message_id);
             ("content", Json.Array content);
           ]))

let step_started producer ~session_id ~assistant_message_id ~agent ~model
    ?credential_id ?snapshot ~started () =
  publish producer ~type_:"session.step.started"
    ~data:
      (Json.Object
         (base session_id
         @ [
             ("assistantMessageID", Json.String assistant_message_id);
             ("agent", Json.String agent);
             ("model", model_json model);
           ]
         |> opt_string "credentialID" credential_id
         |> opt_string "snapshot" snapshot
         |> fun fields ->
         fields
         @ [ ("started", Json.Number (Int64.to_string started)) ]))

let step_first_token producer ~session_id ~assistant_message_id =
  publish producer ~type_:"session.step.first-token"
    ~data:
      (Json.Object
         (base session_id
         @ [ ("assistantMessageID", Json.String assistant_message_id) ]))

let step_streamed producer ~session_id ~assistant_message_id =
  publish producer ~type_:"session.step.streamed"
    ~data:
      (Json.Object
         (base session_id
         @ [ ("assistantMessageID", Json.String assistant_message_id) ]))

let step_ended producer ~session_id ~assistant_message_id ~finish ?raw_finish
    ?native ~cost ~tokens ?snapshot ?files () =
  publish producer ~type_:"session.step.ended"
    ~data:
      (Json.Object
         (base session_id
         @ [
             ("assistantMessageID", Json.String assistant_message_id);
             ("finish", Json.String finish);
           ]
         |> opt_string "rawFinish" raw_finish
         |> opt "native" native
         |> fun fields ->
         fields
         @ [ ("cost", json_number_float cost); ("tokens", tokens) ]
         |> opt_string "snapshot" snapshot
         |> opt "files"
              (Option.map
                 (fun files ->
                   Json.Array (List.map (fun f -> Json.String f) files))
                 files)))

let step_failed producer ~session_id ~assistant_message_id ~error ?finish
    ?raw_finish ?native ?cost ?tokens ?snapshot ?files () =
  publish producer ~type_:"session.step.failed"
    ~data:
      (Json.Object
         (base session_id
         @ [
             ("assistantMessageID", Json.String assistant_message_id);
             ("error", Session_cmd.json_of_message_json (Message_json.error_to_json error));
           ]
         |> opt_string "finish" finish
         |> opt_string "rawFinish" raw_finish
         |> opt "native" native
         |> opt "cost"
              (Option.map (fun c -> json_number_float c) cost)
         |> opt "tokens" tokens
         |> opt_string "snapshot" snapshot
         |> opt "files"
              (Option.map
                 (fun files ->
                   Json.Array (List.map (fun f -> Json.String f) files))
                 files)))

let text_started producer ~session_id ~assistant_message_id ~ordinal =
  publish producer ~type_:"session.text.started"
    ~data:
      (Json.Object
         (base session_id
         @ [
             ("assistantMessageID", Json.String assistant_message_id);
             ("ordinal", Json.Number (string_of_int ordinal));
           ]))

let text_delta producer ~session_id ~assistant_message_id ~ordinal ~delta =
  publish producer ~type_:"session.text.delta"
    ~data:
      (Json.Object
         (base session_id
         @ [
             ("assistantMessageID", Json.String assistant_message_id);
             ("ordinal", Json.Number (string_of_int ordinal));
             ("delta", Json.String delta);
           ]))

let text_ended producer ~session_id ~assistant_message_id ~ordinal ~text
    ?native () =
  publish producer ~type_:"session.text.ended"
    ~data:
      (Json.Object
         (base session_id
         @ [
             ("assistantMessageID", Json.String assistant_message_id);
             ("ordinal", Json.Number (string_of_int ordinal));
             ("text", Json.String text);
           ]
         |> opt "native" native))

let reasoning_started producer ~session_id ~assistant_message_id ~ordinal
    ?native () =
  publish producer ~type_:"session.reasoning.started"
    ~data:
      (Json.Object
         (base session_id
         @ [
             ("assistantMessageID", Json.String assistant_message_id);
             ("ordinal", Json.Number (string_of_int ordinal));
           ]
         |> opt "native" native))

let reasoning_delta producer ~session_id ~assistant_message_id ~ordinal ~delta
    =
  publish producer ~type_:"session.reasoning.delta"
    ~data:
      (Json.Object
         (base session_id
         @ [
             ("assistantMessageID", Json.String assistant_message_id);
             ("ordinal", Json.Number (string_of_int ordinal));
             ("delta", Json.String delta);
           ]))

let reasoning_ended producer ~session_id ~assistant_message_id ~ordinal ~text
    ?native () =
  publish producer ~type_:"session.reasoning.ended"
    ~data:
      (Json.Object
         (base session_id
         @ [
             ("assistantMessageID", Json.String assistant_message_id);
             ("ordinal", Json.Number (string_of_int ordinal));
             ("text", Json.String text);
           ]
         |> opt "native" native))

let tool_base session_id assistant_message_id id =
  base session_id
  @ [
      ("assistantMessageID", Json.String assistant_message_id);
      ("id", Json.String id);
    ]

let tool_input_started producer ~session_id ~assistant_message_id ~id ~name =
  publish producer ~type_:"session.tool.input.started"
    ~data:
      (Json.Object
         (tool_base session_id assistant_message_id id
         @ [ ("name", Json.String name) ]))

let tool_input_delta producer ~session_id ~assistant_message_id ~id ~delta =
  publish producer ~type_:"session.tool.input.delta"
    ~data:
      (Json.Object
         (tool_base session_id assistant_message_id id
         @ [ ("delta", Json.String delta) ]))

let tool_input_ended producer ~session_id ~assistant_message_id ~id ~text =
  publish producer ~type_:"session.tool.input.ended"
    ~data:
      (Json.Object
         (tool_base session_id assistant_message_id id
         @ [ ("text", Json.String text) ]))

let tool_called producer ~session_id ~assistant_message_id ~id ~input
    ~executed ?native () =
  publish producer ~type_:"session.tool.called"
    ~data:
      (Json.Object
         (tool_base session_id assistant_message_id id
         @ [ ("input", input); ("executed", Json.Bool executed) ]
         |> opt "native" native))

let tool_progress producer ~session_id ~assistant_message_id ~id ~metadata =
  publish producer ~type_:"session.tool.progress"
    ~data:
      (Json.Object
         (tool_base session_id assistant_message_id id
         @ [ ("metadata", metadata) ]))

let tool_success producer ~session_id ~assistant_message_id ~id ~content
    ?metadata ~executed ?native () =
  publish producer ~type_:"session.tool.success"
    ~data:
      (Json.Object
         (tool_base session_id assistant_message_id id
         @ [ ("content", Json.Array content) ]
         |> opt "metadata" metadata
         |> fun fields ->
         fields @ [ ("executed", Json.Bool executed) ]
         |> opt "native" native))

let tool_failed producer ~session_id ~assistant_message_id ~id ~error ?content
    ?metadata ~executed ?native () =
  publish producer ~type_:"session.tool.failed"
    ~data:
      (Json.Object
         (tool_base session_id assistant_message_id id
         @ [ ("error", Session_cmd.json_of_message_json (Message_json.error_to_json error)) ]
         |> opt "content"
              (Option.map (fun c -> Json.Array c) content)
         |> opt "metadata" metadata
         |> fun fields ->
         fields @ [ ("executed", Json.Bool executed) ]
         |> opt "native" native))

let retry_scheduled producer ~session_id ~assistant_message_id ~attempt ~at
    ~error =
  publish producer ~type_:"session.retry.scheduled"
    ~data:
      (Json.Object
         (base session_id
         @ [
             ("assistantMessageID", Json.String assistant_message_id);
             ("attempt", Json.Number (string_of_int attempt));
             ("at", Json.Number (Int64.to_string at));
             ("error", Session_cmd.json_of_message_json (Message_json.error_to_json error));
           ]))

let compaction_started producer ~session_id ~reason ?input_id () =
  publish producer ~type_:"session.compaction.started"
    ~data:
      (Json.Object
         (base session_id @ [ ("reason", Json.String reason) ]
         |> opt_string "inputID" input_id))

let compaction_failed producer ~session_id ~reason ?input_id ~error () =
  publish producer ~type_:"session.compaction.failed"
    ~data:
      (Json.Object
         (base session_id
          @ [ ("reason", Json.String reason) ]
          |> opt_string "inputID" input_id
          |> fun fields ->
          fields
          @ [
              ( "error",
                Session_cmd.json_of_message_json
                  (Message_json.error_to_json error) );
            ]))

(* session-event.ts Compaction.Delta (ephemeral) / Ended (durable:
   reason, model, credentialID, native, text, cost, tokens). *)
let compaction_delta producer ~session_id ~text =
  publish producer ~type_:"session.compaction.delta"
    ~data:(Json.Object (base session_id @ [ ("text", Json.String text) ]))

let compaction_ended producer ~session_id ~summary ?reason ?model
    ?credential_id ?native_messages ?cost ?tokens () =
  let fields =
    base session_id
    @ [ ("text", Json.String summary) ]
    |> opt_string "reason" reason
    |> opt "model"
         (Option.map
            (fun model ->
              Session_cmd.json_of_message_json
                (Message_json.model_ref_to_json model))
            model)
    |> opt_string "credentialID" credential_id
    |> opt "native"
         (Option.map
            (fun messages ->
              Json.Object
                [
                  ( "messages",
                    Json.Array
                      (List.map Session_cmd.json_of_message_json messages) );
                ])
            native_messages)
    |> opt "cost"
         (Option.map (fun cost -> json_number_float cost) cost)
    |> opt "tokens"
         (Option.map
            (fun tokens ->
              Session_cmd.json_of_message_json
                (Message_json.tokens_to_json tokens))
            tokens)
  in
  publish producer ~type_:"session.compaction.ended"
    ~data:(Json.Object fields)

let publish_compaction_event producer (event : Compaction_exec.event) =
  match event with
  | Compaction_exec.Inbox_delivered { session_id; inbox_id } ->
      inbox_delivered producer ~session_id ~inbox_id
  | Compaction_exec.Compaction_started { session_id; reason; input_id } ->
      compaction_started producer ~session_id ~reason ?input_id ()
  | Compaction_exec.Compaction_delta { session_id; text } ->
      compaction_delta producer ~session_id ~text
  | Compaction_exec.Compaction_ended
      { session_id; reason; summary; model; credential_id; native_messages;
        cost; tokens } ->
      compaction_ended producer ~session_id ~summary ~reason ?model
        ?credential_id ?native_messages ?cost ?tokens ()
  | Compaction_exec.Compaction_failed { session_id; reason; input_id; error } ->
      compaction_failed producer ~session_id ~reason ?input_id ~error ()

let usage_updated producer ~session_id ~cost ~tokens =
  publish producer ~type_:"session.usage.updated"
    ~data:
      (Json.Object
         (base session_id
         @ [ ("cost", json_number_float cost); ("tokens", tokens) ]))

(* --- permission --- *)

let permission_request_json (request : Permission.request) =
  Json.Object
    ([
       ("id", Json.String request.id);
       ("sessionID", Json.String request.session_id);
       ("action", Json.String request.action);
       ( "resources",
         Json.Array (List.map (fun r -> Json.String r) request.resources) );
     ]
    |> opt "save"
         (Option.map
            (fun save -> Json.Array (List.map (fun s -> Json.String s) save))
            request.save)
    |> opt "source"
         (Option.map
            (fun (source : Permission.source) ->
              Json.Object
                [
                  ("type", Json.String "tool");
                  ("messageID", Json.String source.message_id);
                  ("id", Json.String source.id);
                ])
            request.source)
    |> opt_string "message" request.message
    |> opt "metadata"
         (match Permission.metadata_json_of_request request with
         | [] -> None
         | metadata -> Some (Json.Object metadata)))

let permission_asked producer request =
  publish producer ~type_:"permission.asked"
    ~data:(permission_request_json request)

let permission_replied producer ~session_id ~request_id ~reply =
  publish producer ~type_:"permission.replied"
    ~data:
      (Json.Object
         [
           ("sessionID", Json.String session_id);
           ("requestID", Json.String request_id);
           ("reply", Json.String (Permission.reply_to_string reply));
         ])

let form_created producer entry =
  publish producer ~type_:"form.created"
    ~data:
      (Json.Object
         [ ("form", Session_deep.form_info_json entry) ])

let form_replied producer entry answer =
  publish producer ~type_:"form.replied"
    ~data:
      (Json.Object
         [
           ("id", Json.String entry.Session_deep.form_id);
           ("sessionID", Json.String entry.Session_deep.session_id);
           ("answer", Json.Object answer);
         ])

let form_cancelled producer entry =
  publish producer ~type_:"form.cancelled"
    ~data:
      (Json.Object
         [
           ("id", Json.String entry.Session_deep.form_id);
           ("sessionID", Json.String entry.Session_deep.session_id);
         ])

let () =
  bus_hook_installer :=
    fun producer ->
      Permission.set_event_hook (function
        | Permission.Asked request -> permission_asked producer request
        | Permission.Replied { session_id; request_id; reply } ->
            permission_replied producer ~session_id ~request_id ~reply);
      Session_deep.set_form_event_hook (function
        | Session_deep.Form_created entry -> form_created producer entry
        | Session_deep.Form_replied (entry, answer) ->
            form_replied producer entry answer
        | Session_deep.Form_cancelled entry ->
            form_cancelled producer entry)

(* --- runner / multistep adapters --- *)

let inbox_item_json (item : Session_runner.inbox_item) =
  Json.Object
    [
      ("id", Json.String item.id);
      ("sessionID", Json.String item.session_id);
      ( "time",
        Json.Object
          [ ("created", Json.Number (Int64.to_string item.time_created)) ] );
      ("type", Json.String "user");
      ("payload", Json.Object [ ("text", Json.String item.text) ]);
      ( "delivery",
        Json.String (Session_runner.delivery_to_string item.delivery) );
    ]

let publish_runner_event producer ?(assistant_message_id = "")
    (event : Session_runner.event) =
  match event with
  | Session_runner.Prompt_admitted item ->
      inbox_enqueued producer ~location:true
        ~session_id:item.session_id ~inbox_id:item.id
        ~item:(inbox_item_json item)
  | Session_runner.Prompt_promoted item ->
      inbox_delivered producer ~session_id:item.session_id ~inbox_id:item.id;
      execution_started producer ~session_id:item.session_id;
      status_busy producer ~session_id:item.session_id
  | Session_runner.Step_started _ -> ()
  | Session_runner.Retry_scheduled { session_id; attempt; delay_ms; error } ->
      retry_scheduled producer ~session_id ~assistant_message_id ~attempt
        ~at:(Int64.add (Message.now_ms ()) (Int64.of_int delay_ms))
        ~error
  | Session_runner.Assistant_message { session_id; message } ->
      let content =
        match
          Json.find "content"
            (Session_cmd.json_of_message_json (Message_json.to_json message))
        with
        | Some (Json.Array items) -> items
        | _ -> []
      in
      message_content_updated producer ~session_id
        ~message_id:(Message.id message) ~content
  | Session_runner.Title_generated { session_id; title } ->
      session_renamed producer ~session_id ~title
  | Session_runner.Idle { session_id; outcome; error } -> (
      (match (outcome, error) with
       | "succeeded", _ -> execution_succeeded producer ~session_id
       | "failed", Some error -> execution_failed producer ~session_id ~error
       | "interrupted", _ -> execution_interrupted producer ~session_id ()
       | _ -> ());
      status_idle producer ~session_id)

let publish_multistep_event producer ?assistant_message_id
    (event : Runner_multistep.event) =
  match event with
  | Runner_multistep.Runner runner_event ->
      publish_runner_event producer ?assistant_message_id runner_event
  | Runner_multistep.Permission_asked request ->
      permission_asked producer request
  | Runner_multistep.Compaction_started { session_id; reason } ->
      compaction_started producer ~session_id ~reason ()
  | Runner_multistep.Compaction_completed { session_id; summary } ->
      compaction_ended producer ~session_id ~summary ()
  | Runner_multistep.Compaction_skipped _ -> ()


(* --- turn publisher (session/runner/publish-stream-event.ts) ---

   One publisher per serve turn: provider Turn events fold into the
   session.* stream on the SSE bus. Text/reasoning deltas batch for
   100ms (a timer flushes held deltas; block starts/ends flush
   first so published order matches the model's). Step.Ended is
   deferred until local tools settle (the next step start or the
   turn end), as step.ts publishes it after the tool fibers join.
   Invariant violations in provider data (duplicate starts, delta
   before start) drop the offending event instead of dying: the
   fold in Turn already tolerates them for the settled message. *)

type turn_fragment = {
  ordinal : int;
  mutable values : string list;
  mutable pending : string;
  mutable native : Turn.native;
}

type turn_tool = {
  name : string;
  mutable called : bool;
  mutable settled : bool;
  mutable provider_executed : bool;
  mutable progress : (string * Message.json) list option;
  mutable input_text : string list;
  mutable input_open : bool;
  mutable received : bool;
  mutable malformed_raw : string option;
}

type turn_publisher = {
  producer : t;
  session_id : string;
  agent : string;
  model : Message.model_ref;
  mutex : Mutex.t;
  mutable assistant_message_id : string;
  mutable step_started : bool;
  mutable first_token : bool;
  mutable streamed : bool;
  mutable started_at : int64;
  text_fragments : (string, turn_fragment) Hashtbl.t;
  reasoning_fragments : (string, turn_fragment) Hashtbl.t;
  mutable next_text_ordinal : int;
  mutable next_reasoning_ordinal : int;
  tools : (string, turn_tool) Hashtbl.t;
  mutable pending_finish :
    (Turn.finish_details * Turn.usage option * Turn.native) option;
  mutable failure : Message.error option;
  mutable closed : bool;
  (* step.ts Input: the resolved credential and catalog pricing
     (SessionUsage.record), and the snapshot service capture/files
     (pendingSnapshot awaited before Step.Started; the end capture
     and its file diff ride Step.Ended/Failed). *)
  credential_id : string option;
  costs : Session_usage.cost list;
  capture_snapshot : (unit -> string option) option;
  snapshot_files :
    (from:string -> to_:string -> string list option) option;
  mutable start_snapshot : string option;
  mutable start_snapshot_thread : Thread.t option;
  start_snapshot_result : string option ref;
}

let turn_publisher producer ~session_id ~agent ~model
    ~assistant_message_id ?credential_id ?(costs = [])
    ?capture_snapshot ?snapshot_files () =
  {
    producer;
    session_id;
    agent;
    model;
    mutex = Mutex.create ();
    assistant_message_id;
    step_started = false;
    first_token = false;
    streamed = false;
    started_at = Message.now_ms ();
    text_fragments = Hashtbl.create 4;
    reasoning_fragments = Hashtbl.create 4;
    next_text_ordinal = 0;
    next_reasoning_ordinal = 0;
    tools = Hashtbl.create 8;
    pending_finish = None;
    failure = None;
    closed = false;
    credential_id;
    costs;
    capture_snapshot;
    snapshot_files;
    start_snapshot = None;
    start_snapshot_thread = None;
    start_snapshot_result = ref None;
  }

let turn_assistant_message_id publisher = publisher.assistant_message_id

let json_of_native = function
  | None -> None
  | Some fields ->
      Some
        (Session_cmd.json_of_message_json (Message.Object fields))

let merge_native old fresh =
  match (old, fresh) with
  | None, fresh -> fresh
  | old, None -> old
  | Some old, Some fresh ->
      Some
        (List.filter (fun (key, _) -> not (List.mem_assoc key fresh)) old
        @ fresh)

(* step.ts pendingStartSnapshot: capture forks at the attempt
   start so it overlaps the provider request; Step.Started awaits
   it. Caller holds publisher.mutex for the join. *)
let turn_fork_start_snapshot publisher =
  publisher.start_snapshot <- None;
  publisher.start_snapshot_result := None;
  publisher.start_snapshot_thread <-
    Option.map
      (fun capture ->
        Thread.create
          (fun () ->
            publisher.start_snapshot_result :=
              (try capture () with _ -> None))
          ())
      publisher.capture_snapshot

let turn_join_start_snapshot publisher =
  (match publisher.start_snapshot_thread with
   | Some thread ->
       Thread.join thread;
       publisher.start_snapshot_thread <- None;
       publisher.start_snapshot <- !(publisher.start_snapshot_result)
   | None -> ());
  publisher.start_snapshot

(* Caller holds publisher.mutex. *)
let turn_start_assistant publisher =
  if not publisher.step_started then begin
    let snapshot = turn_join_start_snapshot publisher in
    publisher.step_started <- true;
    step_started publisher.producer ~session_id:publisher.session_id
      ~assistant_message_id:publisher.assistant_message_id
      ~agent:publisher.agent ~model:publisher.model
      ?credential_id:publisher.credential_id ?snapshot
      ~started:publisher.started_at ()
  end

let turn_first_token publisher =
  if not publisher.first_token then begin
    publisher.first_token <- true;
    turn_start_assistant publisher;
    step_first_token publisher.producer ~session_id:publisher.session_id
      ~assistant_message_id:publisher.assistant_message_id
  end

let turn_flush_pending publisher =
  let flush fragments publish_delta =
    Hashtbl.iter
      (fun _ fragment ->
        if fragment.pending <> "" then begin
          let delta = fragment.pending in
          fragment.pending <- "";
          publish_delta fragment.ordinal delta
        end)
      fragments
  in
  flush publisher.text_fragments (fun ordinal delta ->
      text_delta publisher.producer ~session_id:publisher.session_id
        ~assistant_message_id:publisher.assistant_message_id ~ordinal
        ~delta);
  flush publisher.reasoning_fragments (fun ordinal delta ->
      reasoning_delta publisher.producer ~session_id:publisher.session_id
        ~assistant_message_id:publisher.assistant_message_id ~ordinal
        ~delta)

let turn_flush_fragments publisher =
  turn_flush_pending publisher;
  let end_all fragments publish_ended =
    let ids = Hashtbl.fold (fun id _ acc -> id :: acc) fragments [] in
    List.iter
      (fun id ->
        match Hashtbl.find_opt fragments id with
        | None -> ()
        | Some fragment ->
            Hashtbl.remove fragments id;
            publish_ended fragment
              (String.concat "" (List.rev fragment.values)))
      ids
  in
  end_all publisher.text_fragments (fun fragment text ->
      text_ended publisher.producer ~session_id:publisher.session_id
        ~assistant_message_id:publisher.assistant_message_id
        ~ordinal:fragment.ordinal ~text
        ?native:(json_of_native fragment.native) ());
  end_all publisher.reasoning_fragments (fun fragment text ->
      reasoning_ended publisher.producer ~session_id:publisher.session_id
        ~assistant_message_id:publisher.assistant_message_id
        ~ordinal:fragment.ordinal ~text
        ?native:(json_of_native fragment.native) ());
  Hashtbl.iter
    (fun id tool ->
      if tool.input_open then begin
        tool.input_open <- false;
        tool_input_ended publisher.producer
          ~session_id:publisher.session_id
          ~assistant_message_id:publisher.assistant_message_id ~id
          ~text:(String.concat "" (List.rev tool.input_text))
      end)
    publisher.tools

(* SessionUsage.record(usage, model.cost): provider-reported cost
   wins, catalog pricing is the fallback, tokens are context-sized.
   A finish without usage records zero cost/tokens (step.ts). *)
let turn_recorded publisher (usage : Turn.usage option) =
  let usage = Option.value usage ~default:Turn.empty_usage in
  Session_usage.record
    {
      Session_usage.non_cached_input_tokens = usage.nonCachedInputTokens;
      cache_read_input_tokens = usage.cacheReadInputTokens;
      cache_write_input_tokens = usage.cacheWriteInputTokens;
      output_tokens = usage.outputTokens;
      reasoning_tokens = usage.reasoningTokens;
      context_tokens = usage.contextTokens;
      cost_usd = usage.cost_usd;
      cost_source = usage.cost_source;
      native = [];
    }
    publisher.costs

let turn_tokens_json_of recorded =
  Session_cmd.json_of_message_json
    (Message_json.tokens_to_json recorded.Session_usage.tokens)

(* step.ts terminal snapshot: capture at settlement; files is the
   start->end diff, [] when unchanged, omitted when either capture
   is missing or the diff fails. Caller holds the mutex. *)
let turn_end_snapshot publisher =
  let start = turn_join_start_snapshot publisher in
  let snapshot =
    match publisher.capture_snapshot with
    | Some capture -> (try capture () with _ -> None)
    | None -> None
  in
  let files =
    match (start, snapshot, publisher.snapshot_files) with
    | Some from, Some to_, Some files ->
        if from = to_ then Some []
        else (try files ~from ~to_ with _ -> None)
    | _ -> None
  in
  (snapshot, files)

(* Step.Ended / Step.Failed for the recorded finish/failure, once
   tools have settled. Caller holds the mutex. *)
let turn_publish_step_terminal publisher =
  match (publisher.failure, publisher.pending_finish) with
  | Some error, finish ->
      publisher.failure <- None;
      publisher.pending_finish <- None;
      turn_start_assistant publisher;
      let snapshot, files = turn_end_snapshot publisher in
      let finish, raw_finish, native, cost, tokens =
        match finish with
        | Some (details, usage, native) ->
            let recorded = turn_recorded publisher usage in
            ( (if details.Turn.reason = Turn.Content_filter then
                 Some "content-filter"
               else None),
              details.raw,
              json_of_native native,
              Some recorded.cost,
              Some (turn_tokens_json_of recorded) )
        | None -> (None, None, None, None, None)
      in
      step_failed publisher.producer ~session_id:publisher.session_id
        ~assistant_message_id:publisher.assistant_message_id ~error
        ?finish ?raw_finish ?native ?cost ?tokens ?snapshot ?files ()
  | None, Some (details, usage, native) ->
      publisher.pending_finish <- None;
      turn_start_assistant publisher;
      let snapshot, files = turn_end_snapshot publisher in
      let recorded = turn_recorded publisher usage in
      step_ended publisher.producer ~session_id:publisher.session_id
        ~assistant_message_id:publisher.assistant_message_id
        ~finish:(Turn.finish_reason_to_string details.reason)
        ?raw_finish:details.raw ?native:(json_of_native native)
        ~cost:recorded.cost ~tokens:(turn_tokens_json_of recorded)
        ?snapshot ?files ()
  | None, None -> ()

let turn_fail_tool publisher id error ?metadata () =
  match Hashtbl.find_opt publisher.tools id with
  | Some tool when not tool.settled ->
      tool.settled <- true;
      let metadata =
        match (tool.progress, metadata) with
        | None, metadata -> metadata
        | Some progress, None -> Some progress
        | Some progress, Some own ->
            Some
              (List.filter
                 (fun (key, _) -> not (List.mem_assoc key own))
                 progress
              @ own)
      in
      tool_failed publisher.producer ~session_id:publisher.session_id
        ~assistant_message_id:publisher.assistant_message_id ~id ~error
        ?metadata:
          (Option.map
             (fun fields ->
               Session_cmd.json_of_message_json (Message.Object fields))
             metadata)
        ~executed:tool.provider_executed ()
  | _ -> ()

(* publish-stream-event INPUT_FAILURES wording. *)
let turn_input_failure raw reason =
  let type_, message =
    match reason with
    | `Malformed ->
        ( "tool.input-json",
          "The tool input could not be parsed as JSON, so the call \
           was not executed. Reissue the call with valid JSON \
           arguments." )
    | `Length ->
        ( "tool.input-incomplete",
          "The tool call was not executed because the output token \
           limit (stop reason: length) was reached before you could \
           complete the arguments. Break large payloads into smaller \
           tool calls and reissue the call with complete arguments." )
    | `Incomplete ->
        ( "tool.input-incomplete",
          "Tool call arguments were not completed and were not \
           executed. Reissue the call with complete arguments." )
  in
  let message =
    if raw = "" then message
    else
      let excerpt =
        if String.length raw > 2048 then String.sub raw 0 2048 else raw
      in
      Printf.sprintf
        "%s\n\nInput excerpt (first %d of %d characters):\n%s%s" message
        (String.length excerpt) (String.length raw) excerpt
        (if String.length raw > String.length excerpt then "\n[truncated]"
         else "")
  in
  { Message.type_; message; status = None; retryAfterMs = None }

let turn_start_tool_input publisher ~id ~name ~provider_executed =
  match Hashtbl.find_opt publisher.tools id with
  | Some tool -> if tool.name = name then Some tool else None
  | None ->
      turn_start_assistant publisher;
      let tool =
        {
          name;
          called = false;
          settled = false;
          provider_executed;
          progress = None;
          input_text = [];
          input_open = true;
          received = false;
          malformed_raw = None;
        }
      in
      Hashtbl.replace publisher.tools id tool;
      turn_flush_pending publisher;
      tool_input_started publisher.producer
        ~session_id:publisher.session_id
        ~assistant_message_id:publisher.assistant_message_id ~id ~name;
      Some tool

let turn_end_tool_input publisher ~id ~value =
  match Hashtbl.find_opt publisher.tools id with
  | Some tool when tool.input_open ->
      tool.input_open <- false;
      let text =
        Option.value value
          ~default:(String.concat "" (List.rev tool.input_text))
      in
      tool_input_ended publisher.producer ~session_id:publisher.session_id
        ~assistant_message_id:publisher.assistant_message_id ~id ~text
  | _ -> ()

(* Held deltas flush on a 100ms timer while the step runs, as the
   original fragment timers do. One thread per publisher, ending
   when the turn closes. *)
let turn_arm_delta_timer publisher =
  ignore
    (Thread.create
       (fun () ->
         let rec loop () =
           Thread.delay 0.1;
           Mutex.lock publisher.mutex;
           let closed = publisher.closed in
           if not closed then turn_flush_pending publisher;
           Mutex.unlock publisher.mutex;
           if not closed then loop ()
         in
         loop ())
       ())

(* execution.ts started, then the drain promotes the admitted
   inbox items (session.inbox.delivered, inbox.ts publish) before
   the first step. *)
let turn_begin publisher ?(inbox_ids = []) () =
  Mutex.lock publisher.mutex;
  execution_started publisher.producer ~session_id:publisher.session_id;
  status_busy publisher.producer ~session_id:publisher.session_id;
  List.iter
    (fun inbox_id ->
      inbox_delivered publisher.producer ~session_id:publisher.session_id
        ~inbox_id)
    inbox_ids;
  turn_fork_start_snapshot publisher;
  Mutex.unlock publisher.mutex;
  turn_arm_delta_timer publisher

(* Steers promoted at a step boundary while the turn runs. *)
let turn_inbox_delivered publisher inbox_ids =
  Mutex.lock publisher.mutex;
  List.iter
    (fun inbox_id ->
      inbox_delivered publisher.producer ~session_id:publisher.session_id
        ~inbox_id)
    inbox_ids;
  Mutex.unlock publisher.mutex

let turn_rotate_assistant publisher =
  publisher.assistant_message_id <- Message.create_id ();
  publisher.step_started <- false;
  publisher.first_token <- false;
  publisher.streamed <- false;
  publisher.started_at <- Message.now_ms ();
  publisher.next_text_ordinal <- 0;
  publisher.next_reasoning_ordinal <- 0;
  Hashtbl.clear publisher.tools;
  turn_fork_start_snapshot publisher

(* runner/retry.ts wait: RetryScheduled at now+delay for the
   attempt about to run. Before output the same assistant message
   carries the retry (Step.Started first, step.ts); after output
   the step terminal settles and a fresh assistant message takes
   over, the schedule still naming the settled one. *)
let turn_retry_scheduled publisher ~attempt ~delay_ms ~error
    ~fresh_assistant =
  Mutex.lock publisher.mutex;
  let assistant_message_id = publisher.assistant_message_id in
  if fresh_assistant then begin
    turn_flush_fragments publisher;
    if publisher.failure = None then publisher.failure <- Some error;
    turn_publish_step_terminal publisher
  end
  else turn_start_assistant publisher;
  retry_scheduled publisher.producer ~session_id:publisher.session_id
    ~assistant_message_id ~attempt
    ~at:(Int64.add (Message.now_ms ()) (Int64.of_int delay_ms))
    ~error;
  if fresh_assistant then turn_rotate_assistant publisher;
  Mutex.unlock publisher.mutex

(* A new provider step: settle the previous step's terminal event,
   then rotate the assistant message id (each step is its own
   assistant message in the original). The first step keeps the
   caller's id so the settled final message matches. *)
let turn_step_start publisher ~index =
  Mutex.lock publisher.mutex;
  (* A fresh-assistant retry already rotated the assistant in
     turn_retry_scheduled; its Step_start must not rotate again. *)
  if index > 1 && publisher.step_started then begin
    turn_flush_fragments publisher;
    (* Malformed calls settle at the step boundary (flush). *)
    let malformed =
      Hashtbl.fold
        (fun id tool acc ->
          match tool.malformed_raw with
          | Some raw when not tool.settled -> (id, raw) :: acc
          | _ -> acc)
        publisher.tools []
    in
    List.iter
      (fun (id, raw) ->
        turn_fail_tool publisher id (turn_input_failure raw `Malformed) ())
      malformed;
    turn_publish_step_terminal publisher;
    turn_rotate_assistant publisher
  end;
  Mutex.unlock publisher.mutex

let turn_publish_event publisher (event : Turn.event) =
  Mutex.lock publisher.mutex;
  (match event with
   | Turn.Step_start { index } ->
       (* Handled by turn_step_start from the caller, which knows
          the step boundary before provider events arrive. *)
       ignore index
   | Turn.Text_start { id; native } ->
       turn_first_token publisher;
       if not (Hashtbl.mem publisher.text_fragments id) then begin
         let ordinal = publisher.next_text_ordinal in
         publisher.next_text_ordinal <- ordinal + 1;
         Hashtbl.replace publisher.text_fragments id
           { ordinal; values = []; pending = ""; native };
         turn_flush_pending publisher;
         turn_start_assistant publisher;
         text_started publisher.producer ~session_id:publisher.session_id
           ~assistant_message_id:publisher.assistant_message_id ~ordinal
       end
   | Turn.Text_delta { id; text; native } -> (
       match Hashtbl.find_opt publisher.text_fragments id with
       | Some fragment ->
           fragment.values <- text :: fragment.values;
           fragment.pending <- fragment.pending ^ text;
           fragment.native <- merge_native fragment.native native
       | None -> ())
   | Turn.Text_end { id; text; native } -> (
       match Hashtbl.find_opt publisher.text_fragments id with
       | Some fragment ->
           turn_flush_pending publisher;
           Hashtbl.remove publisher.text_fragments id;
           text_ended publisher.producer ~session_id:publisher.session_id
             ~assistant_message_id:publisher.assistant_message_id
             ~ordinal:fragment.ordinal
             ~text:
               (Option.value text
                  ~default:(String.concat "" (List.rev fragment.values)))
             ?native:
               (json_of_native (merge_native fragment.native native))
             ()
       | None -> ())
   | Turn.Reasoning_start { id; native } ->
       turn_first_token publisher;
       if not (Hashtbl.mem publisher.reasoning_fragments id) then begin
         let ordinal = publisher.next_reasoning_ordinal in
         publisher.next_reasoning_ordinal <- ordinal + 1;
         Hashtbl.replace publisher.reasoning_fragments id
           { ordinal; values = []; pending = ""; native };
         turn_flush_pending publisher;
         turn_start_assistant publisher;
         reasoning_started publisher.producer
           ~session_id:publisher.session_id
           ~assistant_message_id:publisher.assistant_message_id ~ordinal
           ?native:(json_of_native native) ()
       end
   | Turn.Reasoning_delta { id; text; native } -> (
       match Hashtbl.find_opt publisher.reasoning_fragments id with
       | Some fragment ->
           fragment.values <- text :: fragment.values;
           fragment.pending <- fragment.pending ^ text;
           fragment.native <- merge_native fragment.native native
       | None -> ())
   | Turn.Reasoning_end { id; text; native } -> (
       match Hashtbl.find_opt publisher.reasoning_fragments id with
       | Some fragment ->
           turn_flush_pending publisher;
           Hashtbl.remove publisher.reasoning_fragments id;
           reasoning_ended publisher.producer
             ~session_id:publisher.session_id
             ~assistant_message_id:publisher.assistant_message_id
             ~ordinal:fragment.ordinal
             ~text:
               (Option.value text
                  ~default:(String.concat "" (List.rev fragment.values)))
             ?native:
               (json_of_native (merge_native fragment.native native))
             ()
       | None -> ())
   | Turn.Tool_input_start { id; name; providerExecuted; _ } ->
       turn_first_token publisher;
       ignore
         (turn_start_tool_input publisher ~id ~name
            ~provider_executed:(providerExecuted = Some true))
   | Turn.Tool_input_delta { id; name; text; _ } -> (
       match Hashtbl.find_opt publisher.tools id with
       | Some tool when tool.name = name && tool.input_open ->
           tool.received <- true;
           tool.input_text <- text :: tool.input_text;
           tool_input_delta publisher.producer
             ~session_id:publisher.session_id
             ~assistant_message_id:publisher.assistant_message_id ~id
             ~delta:text
       | _ -> ())
   | Turn.Tool_input_end { id; _ } ->
       turn_end_tool_input publisher ~id ~value:None
   | Turn.Tool_input_error { id; name; raw; _ } ->
       turn_first_token publisher;
       (match
          turn_start_tool_input publisher ~id ~name
            ~provider_executed:false
        with
        | Some tool when not tool.called && not tool.settled ->
            if tool.input_open then
              turn_end_tool_input publisher ~id ~value:(Some raw);
            tool.malformed_raw <- Some raw
        | _ -> ())
   | Turn.Tool_call { id; name; input; providerExecuted; native; _ } ->
       turn_first_token publisher;
       (match
          turn_start_tool_input publisher ~id ~name
            ~provider_executed:(providerExecuted = Some true)
        with
        | Some tool when tool.name = name && not tool.called ->
            if tool.input_open then
              turn_end_tool_input publisher ~id ~value:None;
            tool.called <- true;
            tool.provider_executed <- providerExecuted = Some true;
            let input =
              match input with
              | Message.Object _ ->
                  Session_cmd.json_of_message_json input
              | other ->
                  Json.Object
                    [ ("value", Session_cmd.json_of_message_json other) ]
            in
            tool_called publisher.producer
              ~session_id:publisher.session_id
              ~assistant_message_id:publisher.assistant_message_id ~id
              ~input ~executed:tool.provider_executed
              ?native:(json_of_native native) ()
        | _ -> ())
   | Turn.Tool_progress { id; metadata } -> (
       match Hashtbl.find_opt publisher.tools id with
       | Some tool when tool.called && not tool.settled ->
           tool.progress <- Some metadata;
           tool_progress publisher.producer
             ~session_id:publisher.session_id
             ~assistant_message_id:publisher.assistant_message_id ~id
             ~metadata:
               (Session_cmd.json_of_message_json
                  (Message.Object metadata))
       | _ -> ())
   | Turn.Tool_result { id; name; result; providerExecuted; native; metadata; _ } -> (
       match Hashtbl.find_opt publisher.tools id with
       | Some tool when tool.called && tool.name = name -> (
           let executed =
             providerExecuted = Some true || tool.provider_executed
           in
           let field key =
             match result with
             | Message.Object fields -> List.assoc_opt key fields
             | _ -> None
           in
           match field "type" with
           | Some (Message.String "error") ->
               if not tool.settled then begin
                 let message =
                   match field "value" with
                   | Some (Message.Object fields) -> (
                       match List.assoc_opt "error" fields with
                       | Some (Message.Object error_fields) -> (
                           match
                             ( List.assoc_opt "type" error_fields,
                               List.assoc_opt "message" error_fields )
                           with
                           | Some (Message.String type_),
                             Some (Message.String message) ->
                               { Message.type_; message; status = None; retryAfterMs = None }
                           | _ ->
                               {
                                 Message.type_ = "tool.execution";
                                 message =
                                   Json.to_string
                                     (Session_cmd.json_of_message_json
                                        result);
                                 status = None;
                                 retryAfterMs = None;
                               })
                       | _ ->
                           {
                             Message.type_ = "tool.execution";
                             message =
                               (match field "value" with
                                | Some (Message.String text) -> text
                                | Some value ->
                                    Json.to_string
                                      (Session_cmd.json_of_message_json
                                         value)
                                | None -> "");
                             status = None;
                             retryAfterMs = None;
                           })
                   | Some (Message.String text) ->
                       {
                         Message.type_ = "tool.execution";
                         message = text;
                         status = None;
                         retryAfterMs = None;
                       }
                   | _ ->
                       {
                         Message.type_ = "tool.execution";
                         message = "";
                         status = None;
                         retryAfterMs = None;
                       }
                 in
                 tool.provider_executed <- executed;
                 turn_fail_tool publisher id message ?metadata ()
               end
           | _ ->
               if not tool.settled then begin
                 tool.settled <- true;
                 let content =
                   match (field "type", field "value") with
                   | Some (Message.String "content"), Some (Message.Array items) ->
                       List.map Session_cmd.json_of_message_json items
                   | Some (Message.String "text"), Some (Message.String text) ->
                       [
                         Json.Object
                           [
                             ("type", Json.String "text");
                             ("text", Json.String text);
                           ];
                       ]
                   | _, Some value ->
                       [
                         Json.Object
                           [
                             ("type", Json.String "text");
                             ( "text",
                               Json.String
                                 (Json.to_string
                                    (Session_cmd.json_of_message_json
                                       value)) );
                           ];
                       ]
                   | _ -> []
                 in
                 tool_success publisher.producer
                   ~session_id:publisher.session_id
                   ~assistant_message_id:publisher.assistant_message_id
                   ~id ~content
                   ?metadata:
                     (Option.map
                        (fun fields ->
                          Session_cmd.json_of_message_json
                            (Message.Object fields))
                        metadata)
                   ~executed ?native:(json_of_native native) ()
               end)
       | _ -> ())
   | Turn.Step_finish { finish; usage; native; _ }
   | Turn.Finish { finish; usage; native } ->
       turn_start_assistant publisher;
       turn_flush_fragments publisher;
       if publisher.pending_finish = None then
         publisher.pending_finish <- Some (finish, usage, native);
       if finish.reason = Turn.Content_filter then
         publisher.failure <-
           Some
             {
               Message.type_ = "provider.content-filter";
               message =
                 (match finish.detail with
                  | Some detail ->
                      "Provider blocked the response: " ^ detail
                  | None -> "Provider blocked the response");
               status = None;
               retryAfterMs = None;
             }
   | Turn.Compaction _ | Turn.Raw _ -> ());
  Mutex.unlock publisher.mutex

(* Turn end (step.ts settlement + llm.ts idle): streamed marker,
   malformed/incomplete tool settlement, step terminal, then
   execution succeeded/failed and idle status. *)
let turn_finish publisher ~outcome =
  Mutex.lock publisher.mutex;
  if not publisher.closed then begin
    publisher.closed <- true;
    if publisher.step_started && not publisher.streamed then begin
      publisher.streamed <- true;
      step_streamed publisher.producer ~session_id:publisher.session_id
        ~assistant_message_id:publisher.assistant_message_id
    end;
    turn_flush_fragments publisher;
    (match outcome with
     | Ok () ->
         let pending =
           Hashtbl.fold
             (fun id tool acc ->
               if tool.settled then acc
               else
                 match tool.malformed_raw with
                 | Some raw -> (id, turn_input_failure raw `Malformed) :: acc
                 | None ->
                     if tool.called then acc
                     else
                       let raw =
                         String.concat "" (List.rev tool.input_text)
                       in
                       let reason =
                         match publisher.pending_finish with
                         | Some (details, _, _)
                           when details.Turn.reason = Turn.Length ->
                             `Length
                         | _ -> `Incomplete
                       in
                       (id, turn_input_failure raw reason) :: acc)
             publisher.tools []
         in
         List.iter
           (fun (id, error) -> turn_fail_tool publisher id error ())
           pending
     | Error error ->
         if publisher.failure = None then publisher.failure <- Some error;
         let uncalled =
           Hashtbl.fold
             (fun id tool acc ->
               if (not tool.settled) && not tool.called then id :: acc
               else acc)
             publisher.tools []
         in
         List.iter
           (fun id -> turn_fail_tool publisher id error ())
           uncalled);
    turn_publish_step_terminal publisher;
    (match outcome with
     | Ok () ->
         execution_succeeded publisher.producer
           ~session_id:publisher.session_id
     | Error error ->
         if error.Message.type_ = "aborted" then
           execution_interrupted publisher.producer
             ~session_id:publisher.session_id ()
         else
           execution_failed publisher.producer
             ~session_id:publisher.session_id ~error);
    status_idle publisher.producer ~session_id:publisher.session_id
  end;
  Mutex.unlock publisher.mutex

(* --- handler wrapper --- *)

let response_data response =
  match Json.parse response.Http_server.body with
  | Ok json -> Json.find "data" json
  | Error _ -> None

let handler ctx producer (request : Http_server.request)
    (route : Protocol.route) params =
  let session_id = List.assoc_opt "sessionID" params in
  let before =
    match session_id with
    | Some id -> Session_store.get ctx.Server_handlers.store id
    | None -> None
  in
  let previous_agent = Option.bind before (fun s -> s.Session.agent) in
  let previous_model = Option.bind before (fun s -> s.Session.model) in
  let previous_title = Option.bind before (fun s -> s.Session.title) in
  let previous_archived =
    Option.bind before (fun s -> s.Session.time_archived)
  in
  let previous_revert_to =
    Option.bind before (fun s ->
        Option.map (fun r -> r.Session.messageID) s.Session.revert)
  in
  (* Idempotent retries return the existing resource without
     publishing again (session.ts: existing -> return, no event). *)
  let body_id =
    match Json.parse request.Http_server.body with
    | Ok json -> (
        match Json.find "id" json with
        | Some (Json.String id) -> Some id
        | _ -> None)
    | Error _ -> None
  in
  let already_existed =
    match (route.operation, body_id, session_id) with
    | "session.create", Some id, _ ->
        Session_store.get ctx.Server_handlers.store id <> None
    | ("session.prompt" | "session.synthetic" | "session.compact"), Some id, Some sid
      -> (
        match Session_store.get ctx.store sid with
        | Some session ->
            List.exists
              (fun message -> Message.id message = id)
              (session.Session.messages_rev)
            || (match Session_deep.find_inbox ctx.deep id with
                | Some item -> item.Session_deep.session_id = sid
                | None -> false)
        | None -> false)
    | "session.compact", None, Some sid ->
        (* One pending compaction per session: a repeat compact
           returns the pending item without a second admission. *)
        List.exists
          (fun (item : Session_deep.inbox_item) -> item.kind = "compaction")
          (Session_deep.inbox_list ctx.deep sid)
    | _ -> false
  in
  let response = Server_handlers.handler ctx request route params in
  (match response with
   | Some response when response.Http_server.status < 300 && not already_existed -> (
       match (route.operation, session_id) with
       | "session.create", _ -> (
           match response_data response with
           | Some data -> (
               match Json.find "id" data with
               | Some (Json.String id) -> (
                   match Session_store.get ctx.store id with
                   | Some session -> session_created producer session
                   | None -> ())
               | _ -> ())
           | None -> ())
       | "session.remove", Some id -> session_deleted producer ~session_id:id
       | "session.update", Some id -> (
           (* Session.rename publishes unconditionally: a PATCH
              carrying a non-empty title emits session.renamed
              even when the title is unchanged; metadata-only
              updates do not. *)
           let requested_title =
             match Json.parse request.Http_server.body with
             | Ok json -> (
                 match Json.find "title" json with
                 | Some (Json.String title) when title <> "" -> Some title
                 | _ -> None)
             | Error _ -> None
           in
           ignore previous_title;
           (match requested_title with
            | Some title -> session_renamed producer ~session_id:id ~title
            | None -> ());
           (* handlers/session.ts order after rename: setMetadata,
              setPermissions, archive/unarchive. Metadata and
              permissions publish on every present payload field,
              even unchanged (dual-serve v2.5.1, par113: repeats
              each consume a durable seq); archive/unarchive
              publish only on a real transition. *)
           let payload =
             match Json.parse request.Http_server.body with
             | Ok json -> json
             | Error _ -> Json.Object []
           in
           (match Json.find "metadata" payload with
            | Some (Json.Object _ as metadata) ->
                session_metadata_updated producer ~session_id:id ~metadata
            | _ -> ());
           (match Json.find "permissions" payload with
            | Some (Json.Array _ as permissions) ->
                session_permissions producer ~session_id:id ~permissions
            | _ -> ());
           match Session_store.get ctx.store id with
           | Some session -> (
               match (previous_archived, session.Session.time_archived) with
               | None, Some _ -> session_archived producer ~session_id:id
               | Some _, None -> session_unarchived producer ~session_id:id
               | _ -> ())
           | None -> ())
       | "session.switchAgent", Some id -> (
           match Session_store.get ctx.store id with
           | Some { Session.agent = Some agent; _ }
             when previous_agent <> Some agent ->
               session_agent_selected producer ~session_id:id ~agent
                 ?previous:previous_agent ()
           | _ -> ())
       | "session.switchModel", Some id -> (
           match Session_store.get ctx.store id with
           | Some { Session.model = Some model; _ } ->
               session_model_selected producer ~session_id:id ~model
                 ?previous:previous_model ()
           | _ -> ())
       | "session.revert.stage", Some id -> (
           match response_data response with
           | Some revert -> revert_staged producer ~session_id:id ~revert
           | None -> ())
       | "session.revert.clear", Some id ->
           (* revert.ts clear: no event when nothing was staged. *)
           if previous_revert_to <> None then
             revert_cleared producer ~session_id:id
       | "session.revert.commit", Some id ->
           Option.iter
             (fun to_ -> revert_committed producer ~session_id:id ~to_)
             previous_revert_to
       | (("session.prompt" | "session.synthetic" | "session.compact") as op), Some id -> (
           (* Admission commits a staged revert first; its
              committed event precedes inbox.enqueued. *)
           (match previous_revert_to with
            | Some to_
              when (match Session_store.get ctx.store id with
                    | Some s -> s.Session.revert = None
                    | None -> false) ->
                revert_committed producer ~session_id:id ~to_
            | _ -> ());
           match response_data response with
           | Some item -> (
               match Json.find "id" item with
               | Some (Json.String inbox_id) ->
                   (* Admission already published it before the wake
                      when the hook is wired; publish here otherwise. *)
                   if Hashtbl.mem producer.enqueued_seen (id, inbox_id)
                   then
                     Hashtbl.remove producer.enqueued_seen (id, inbox_id)
                   else
                     inbox_enqueued producer
                       ~location:(op = "session.prompt")
                       ~session_id:id ~inbox_id ~item
               | _ -> ())
           | None -> ())
       | _ -> ())
   | _ -> ());
  response

(* --- serve --- *)

type connection = {
  fd : Unix.file_descr;
  sub : Server_sse.subscription;
  mutable out : string;
  mutable out_offset : int;
  mutable next_heartbeat : float;
  mutable done_ : bool;
}

let queue_out conn text =
  if conn.out_offset > 0 then begin
    conn.out <-
      String.sub conn.out conn.out_offset
        (String.length conn.out - conn.out_offset)
      ^ text;
    conn.out_offset <- 0
  end
  else conn.out <- conn.out ^ text

let flush conn =
  let remaining = String.length conn.out - conn.out_offset in
  if remaining > 0 then
    match
      Unix.write conn.fd (Bytes.of_string conn.out) conn.out_offset remaining
    with
    | n -> conn.out_offset <- conn.out_offset + n
    | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> ()
    | exception Unix.Unix_error (Unix.EWOULDBLOCK, _, _) -> ()
    | exception _ -> conn.done_ <- true

let pump conn =
  let rec go () =
    match Server_sse.poll conn.sub with
    | Some (Ok text) ->
        queue_out conn (Server_sse.chunk_frame text);
        go ()
    | Some (Error _) -> conn.done_ <- true
    | None -> ()
  in
  go ()

let client_gone_fd fd =
  let chunk = Bytes.create 1 in
  match Unix.recv fd chunk 0 1 [ Unix.MSG_PEEK ] with
  | 0 -> true
  | _ -> false
  | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> false
  | exception Unix.Unix_error (Unix.EWOULDBLOCK, _, _) -> false
  | exception _ -> true

(* Accept loop mounting the event-producing handlers plus the
   event.subscribe stream on one bus: ordinary requests are answered
   inline through [handler] (publishing their lifecycle events),
   subscriptions stay registered and are pumped between accepts, so
   a long-lived stream never blocks the handlers and a mutation is
   observed on already-open streams. Same single-threaded select
   discipline as Server_sse.serve_fd. *)
(* session.log follow=true live tail: replay through the watermark,
   one log.synced marker, then durable rows as they land (bus.ts
   log follow; subscribing before the replay in the original is
   the same observable order here because the loop is
   single-threaded and rows are read by seq). *)
type log_connection = {
  fd : Unix.file_descr;
  session_id : string;
  mutable cursor : int;
  mutable out : string;
  mutable out_offset : int;
  mutable done_ : bool;
}

let log_queue conn text =
  if conn.out_offset > 0 then begin
    conn.out <-
      String.sub conn.out conn.out_offset
        (String.length conn.out - conn.out_offset)
      ^ text;
    conn.out_offset <- 0
  end
  else conn.out <- conn.out ^ text

let log_flush conn =
  let remaining = String.length conn.out - conn.out_offset in
  if remaining > 0 then
    match
      Unix.write conn.fd (Bytes.of_string conn.out) conn.out_offset
        remaining
    with
    | n -> conn.out_offset <- conn.out_offset + n
    | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> ()
    | exception Unix.Unix_error (Unix.EWOULDBLOCK, _, _) -> ()
    | exception _ -> conn.done_ <- true

let log_poll conn =
  (match Server_gap.db_of Server_gap.default_state with
   | None -> ()
   | Some db ->
       let rec read () =
         let page =
           Sqlite_store.event_log_read db ~aggregate_id:conn.session_id
             ~after:conn.cursor ~limit:512 ()
         in
         match page with
         | [] -> ()
         | _ ->
             List.iter
               (fun event ->
                 log_queue conn
                   (Server_sse.chunk_frame
                      (Server_handlers.session_log_frame conn.session_id
                         event));
                 conn.cursor <- event.Sqlite_store.seq)
               page;
             if List.length page = 512 then read ()
       in
       read ());
  log_flush conn

let serve_fd ?password ?(heartbeat = Server_sse.heartbeat_interval)
    ?should_stop ~ctx producer fd =
  let stopped () = match should_stop with Some f -> f () | None -> false in
  let connections = ref [] in
  let sockets = ref [] in
  let log_connections = ref [] in
  let list_mutex = Mutex.create () in
  let handler_mutex = Mutex.create () in
  let with_list f =
    Mutex.lock list_mutex;
    Fun.protect ~finally:(fun () -> Mutex.unlock list_mutex) f
  in
  Server_gap.automation_start_scheduler Server_gap.default_state
    ~should_stop:stopped;
  let drop conn =
    Server_sse.close producer.bus conn.sub;
    (try Unix.close conn.fd with _ -> ());
    with_list (fun () ->
        connections :=
          List.filter (fun other -> other != conn) !connections)
  in
  let drop_socket conn =
    Pty_socket.close conn;
    with_list (fun () ->
        sockets := List.filter (fun other -> other != conn) !sockets)
  in
  let drop_log conn =
    (try Unix.close conn.fd with _ -> ());
    with_list (fun () ->
        log_connections :=
          List.filter (fun other -> other != conn) !log_connections)
  in
  let publish_registry_events () =
    Server_gap.poll_registries Server_gap.default_state;
    List.iter
      (fun (type_, data, id) ->
        match id with
        | Some id ->
            publish_id producer ~metadata:None ~location:None ~id ~type_ ~data
        | None -> publish producer ~type_ ~data)
      (Server_gap.drain_events_with_id Server_gap.default_state)
  in
  (* One thread per accepted connection: a trickling client blocks
     only itself (Node async semantics). Handler execution stays
     serialized on handler_mutex, preserving the single-threaded
     handler discipline; SSE/WS/log connections register with the
     select loop below. Keep-alive loops on the connection thread.
     Long-blocking operations (session.shell waits for the command,
     experimental.session.wait waits for idle, session.generate
     waits for the model) run outside handler_mutex like the
     original async handlers: a running shell stays visible in
     the message/shell lists while it runs. Their mutations take
     Server_handlers.mutation_mutex, which every serialized
     handler also takes inside handler_mutex. *)
  let handle_accept client =
    let owned = ref false in
    (try
       let rec loop () =
         let raw = Http_server.read_request client in
         match Http_server.parse_request raw with
         | Error _ ->
             Http_server.write_all client
               (Http_server.render_response
                  { Http_server.status = 400; headers = []; body = "" })
         | Ok request -> (
             let matched =
               Protocol.match_route ~method_:request.method_
                 ~path:request.path
             in
             let is_event =
               match matched with
               | Some (route, _) -> route.operation = "event.subscribe"
               | None -> false
             in
             let socket_result =
               match matched with
               | Some (route, params)
                 when route.operation = "pty.connect"
                      || route.operation
                         = "experimental.persistentPty.connect"
                      || route.operation = "experimental.browser.tunnel"
                      || route.operation = "experimental.mcp.client" ->
                   Mutex.lock handler_mutex;
                   Fun.protect
                     ~finally:(fun () -> Mutex.unlock handler_mutex)
                     (fun () ->
                       Server_gap.socket_connect
                         Server_gap.default_state ~password request route
                         (List.map
                            (fun (k, v) ->
                              (k, Http_server.percent_decode v))
                            params)
                         client)
               | _ -> None
             in
             match socket_result with
             | Some (Ok conn) ->
                 owned := true;
                 with_list (fun () -> sockets := conn :: !sockets)
             | Some (Error response) ->
                 let keep_alive =
                   Http_server.keep_alive_of_request request
                 in
                 Http_server.write_all client
                   (Http_server.render_response ~keep_alive response);
                 if keep_alive then loop ()
             | None ->
                 let log_follow =
                   match matched with
                   | Some (route, params)
                     when route.operation = "experimental.session.log"
                          && Http_server.query_param request "follow"
                             = Some "true"
                          && Http_server.authorized ?password request
                          && not (Http_server.request_site_rejected request)
                     ->
                       let session_id =
                         Option.value
                           (List.assoc_opt "sessionID" params)
                           ~default:""
                         |> Http_server.percent_decode
                       in
                       if
                         Session_store.get ctx.Server_handlers.store
                           session_id
                         = None
                       then None
                       else
                         let after =
                           Option.value
                             (Option.bind
                                (Http_server.query_param request "after")
                                int_of_string_opt)
                             ~default:(-1)
                         in
                         let events, watermark =
                           Server_handlers.session_log_replay session_id
                             after
                         in
                         Unix.set_nonblock client;
                         let conn =
                           {
                             fd = client;
                             session_id;
                             cursor =
                               (match watermark with
                                | Some seq -> seq
                                | None -> after);
                             out = "";
                             out_offset = 0;
                             done_ = false;
                           }
                         in
                         log_queue conn
                           ("HTTP/1.1 200 OK\r\n"
                            ^ "content-type: text/event-stream\r\n"
                            ^ "cache-control: no-cache, no-transform\r\n"
                            ^ "date: " ^ Http_server.http_date_now ()
                            ^ "\r\n"
                            ^ "connection: keep-alive\r\n"
                            ^ "transfer-encoding: chunked\r\n\r\n");
                         List.iter
                           (fun event ->
                             log_queue conn
                               (Server_sse.chunk_frame
                                  (Server_handlers.session_log_frame
                                     session_id event)))
                           events;
                         log_queue conn
                           (Server_sse.chunk_frame
                              (Server_handlers.session_log_synced_frame
                                 session_id watermark));
                         log_flush conn;
                         with_list (fun () ->
                             log_connections := conn :: !log_connections);
                         Some ()
                   | _ -> None
                 in
                 if log_follow <> None then owned := true
                 else if
                   is_event
                   && Http_server.authorized ?password request
                   && not (Http_server.request_site_rejected request)
                 then
                   match Server_sse.types_of_request request with
                   | Some types
                     when Server_sse.invalid_types types <> [] ->
                       let keep_alive =
                         Http_server.keep_alive_of_request request
                       in
                       Http_server.write_all client
                         (Http_server.render_response ~keep_alive
                            (Server_sse.invalid_types_response request));
                       if keep_alive then loop ()
                   | types ->
                       owned := true;
                       let sub =
                         Server_sse.subscribe producer.bus ?types ()
                       in
                       Unix.set_nonblock client;
                       let conn =
                         {
                           fd = client;
                           sub;
                           out = "";
                           out_offset = 0;
                           next_heartbeat =
                             Unix.gettimeofday () +. heartbeat;
                           done_ = false;
                         }
                       in
                       queue_out conn
                         (Server_sse.response_head_for request);
                       queue_out conn
                         (Server_sse.chunk_frame
                            (Server_sse.connected_frame sub));
                       queue_out conn
                         (Server_sse.chunk_frame
                            Server_sse.heartbeat_frame);
                       with_list (fun () ->
                           connections := conn :: !connections)
                 else begin
                   let keep_alive =
                     Http_server.keep_alive_of_request request
                   in
                   let long_blocking =
                     match matched with
                     | Some (route, _) ->
                         List.mem route.operation
                           [ "session.shell"; "experimental.session.wait";
                             "session.generate" ]
                     | None -> false
                   in
                   let response =
                     if long_blocking then
                       Http_server.handle ?password
                         ~handler:(handler ctx producer) request
                     else begin
                       Mutex.lock handler_mutex;
                       Fun.protect
                         ~finally:(fun () -> Mutex.unlock handler_mutex)
                         (fun () ->
                           Server_handlers.with_mutation_lock (fun () ->
                               Http_server.handle ?password
                                 ~handler:(handler ctx producer) request))
                     end
                   in
                   Http_server.write_all client
                     (Http_server.render_response ~keep_alive response);
                   if keep_alive then loop ()
                 end)
       in
       loop ()
     with
     | Http_server.Header_too_large ->
         (try
            Http_server.write_all client
              (Http_server.render_response
                 { Http_server.status = 431; headers = []; body = "" })
          with _ -> ())
     | End_of_file -> ()
     | _ -> ());
    Http_server.stash_leftover client "";
    if not !owned then try Unix.close client with _ -> ()
  in
  while not (stopped ()) do
    let current_connections, current_sockets, current_logs =
      with_list (fun () -> (!connections, !sockets, !log_connections))
    in
    let fds =
      fd :: List.map (fun (conn : connection) -> conn.fd) current_connections
      @ List.map Pty_socket.fd current_sockets
      @ List.map (fun (conn : log_connection) -> conn.fd) current_logs
    in
    let readable, _, _ =
      try Unix.select fds [] [] 0.02
      with Unix.Unix_error (Unix.EINTR, _, _) -> ([], [], [])
    in
    if List.mem fd readable then begin
      let client, _ = Unix.accept ~cloexec:true fd in
      ignore (Thread.create handle_accept client)
    end;
    publish_registry_events ();
    List.iter
      (fun conn ->
        if List.mem (Pty_socket.fd conn) readable then
          Pty_socket.readable conn;
        Pty_socket.tick conn;
        if Pty_socket.is_closed conn && not (Pty_socket.wants_write conn)
        then drop_socket conn)
      current_sockets;
    publish_registry_events ();
    let now = Unix.gettimeofday () in
    List.iter
      (fun conn ->
        log_poll conn;
        if
          (conn.done_
           && conn.out_offset >= String.length conn.out)
          || (List.mem conn.fd readable && client_gone_fd conn.fd)
        then drop_log conn)
      current_logs;
    List.iter
      (fun conn ->
        if now >= conn.next_heartbeat && not conn.done_ then begin
          queue_out conn (Server_sse.chunk_frame Server_sse.heartbeat_frame);
          conn.next_heartbeat <- now +. heartbeat
        end;
        pump conn;
        flush conn;
        if
          (conn.done_ && conn.out_offset >= String.length conn.out)
          || (List.mem conn.fd readable && client_gone_fd conn.fd)
        then drop conn)
      current_connections
  done;
  List.iter drop_socket !sockets;
  List.iter drop_log !log_connections;
  List.iter drop !connections

let serve ?password ?heartbeat ?should_stop ~ctx producer ?host ~port () =
  let fd = Http_server.listen ?host ~port () in
  serve_fd ?password ?heartbeat ?should_stop ~ctx producer fd
