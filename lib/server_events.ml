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
}

let create ?(directory = Sys.getcwd ()) ?(project_id = "")
    ?(version = "unknown") bus =
  { bus; directory; project_id; version }

let of_context (ctx : Server_handlers.context) bus =
  create ~directory:ctx.directory ~project_id:ctx.project_id
    ~version:ctx.version bus

let bus producer = producer.bus

let publish producer ~type_ ~data =
  Server_gap.record_durable Server_gap.default_state ~type_ ~data;
  Server_sse.publish producer.bus (Server_sse.make_event ~type_ ~data ());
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
  let fields =
    base session.Session.id
    @ [
        ("projectID", Json.String producer.project_id);
        ( "location",
          Json.Object [ ("directory", Json.String producer.directory) ] );
      ]
    |> opt_string "parentID" session.parentID
    |> opt_string "slug" slug
    |> opt_string "title" session.title
    |> opt_string "agent" session.agent
    |> opt "model" (Option.map model_json session.model)
    |> opt "metadata" metadata
    |> opt "permissions" permissions
  in
  publish producer ~type_:"session.created"
    ~data:(Json.Object (fields @ [ ("version", Json.String producer.version) ]))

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

let inbox_enqueued producer ~session_id ~inbox_id ~item =
  publish producer ~type_:"session.inbox.enqueued"
    ~data:
      (Json.Object
         (base session_id
         @ [ ("inboxID", Json.String inbox_id); ("item", item) ]))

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
         @ [ ("cost", Json.Number (string_of_float cost)); ("tokens", tokens) ]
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
              (Option.map (fun c -> Json.Number (string_of_float c)) cost)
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
    ?native_messages ?cost ?tokens () =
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
         (Option.map (fun cost -> Json.Number (string_of_float cost)) cost)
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
      { session_id; reason; summary; model; native_messages; cost; tokens } ->
      compaction_ended producer ~session_id ~summary ~reason ?model
        ?native_messages ?cost ?tokens ()
  | Compaction_exec.Compaction_failed { session_id; reason; input_id; error } ->
      compaction_failed producer ~session_id ~reason ?input_id ~error ()

let usage_updated producer ~session_id ~cost ~tokens =
  publish producer ~type_:"session.usage.updated"
    ~data:
      (Json.Object
         (base session_id
         @ [ ("cost", Json.Number (string_of_float cost)); ("tokens", tokens) ]))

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
         (match request.metadata with
         | [] -> None
         | metadata ->
             Some
               (Json.Object
                  (List.map
                     (fun (key, value) -> (key, Json.String value))
                     metadata))))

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

let publish_runner_event producer (event : Session_runner.event) =
  match event with
  | Session_runner.Prompt_admitted item ->
      inbox_enqueued producer ~session_id:item.session_id ~inbox_id:item.id
        ~item:(inbox_item_json item)
  | Session_runner.Prompt_promoted item ->
      inbox_delivered producer ~session_id:item.session_id ~inbox_id:item.id;
      execution_started producer ~session_id:item.session_id;
      status_busy producer ~session_id:item.session_id
  | Session_runner.Step_started _ -> ()
  | Session_runner.Retry_scheduled { session_id; attempt; delay_ms; error } ->
      retry_scheduled producer ~session_id ~assistant_message_id:"" ~attempt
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

let publish_multistep_event producer (event : Runner_multistep.event) =
  match event with
  | Runner_multistep.Runner runner_event ->
      publish_runner_event producer runner_event
  | Runner_multistep.Permission_asked request ->
      permission_asked producer request
  | Runner_multistep.Compaction_started { session_id; reason } ->
      compaction_started producer ~session_id ~reason ()
  | Runner_multistep.Compaction_completed { session_id; summary } ->
      compaction_ended producer ~session_id ~summary ()
  | Runner_multistep.Compaction_skipped _ -> ()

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
  let response = Server_handlers.handler ctx request route params in
  (match response with
   | Some response when response.Http_server.status < 300 -> (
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
           match Session_store.get ctx.store id with
           | Some session -> (
               match session.title with
               | Some title when Some title <> previous_title ->
                   session_renamed producer ~session_id:id ~title
               | _ -> ())
           | None -> ())
       | "session.switchAgent", Some id -> (
           match Session_store.get ctx.store id with
           | Some { Session.agent = Some agent; _ } ->
               session_agent_selected producer ~session_id:id ~agent
                 ?previous:previous_agent ()
           | _ -> ())
       | "session.switchModel", Some id -> (
           match Session_store.get ctx.store id with
           | Some { Session.model = Some model; _ } ->
               session_model_selected producer ~session_id:id ~model
                 ?previous:previous_model ()
           | _ -> ())
       | "session.prompt", Some id -> (
           match response_data response with
           | Some item -> (
               match Json.find "id" item with
               | Some (Json.String inbox_id) ->
                   inbox_enqueued producer ~session_id:id ~inbox_id ~item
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
        queue_out conn text;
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
                   (Server_handlers.session_log_frame conn.session_id
                      event);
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
  let last_automation_tick = ref 0. in
  let drop conn =
    Server_sse.close producer.bus conn.sub;
    (try Unix.close conn.fd with _ -> ());
    connections := List.filter (fun other -> other != conn) !connections
  in
  let drop_socket conn =
    Pty_socket.close conn;
    sockets := List.filter (fun other -> other != conn) !sockets
  in
  let drop_log conn =
    (try Unix.close conn.fd with _ -> ());
    log_connections :=
      List.filter (fun other -> other != conn) !log_connections
  in
  let publish_registry_events () =
    Server_gap.poll_registries Server_gap.default_state;
    List.iter
      (fun (type_, data) -> publish producer ~type_ ~data)
      (Server_gap.drain_events Server_gap.default_state)
  in
  while not (stopped ()) do
    let fds =
      fd :: List.map (fun (conn : connection) -> conn.fd) !connections
      @ List.map Pty_socket.fd !sockets
      @ List.map (fun (conn : log_connection) -> conn.fd) !log_connections
    in
    let readable, _, _ = Unix.select fds [] [] 0.02 in
    if List.mem fd readable then begin
      let client, _ = Unix.accept fd in
      try
        let raw = Http_server.read_request client in
        match Http_server.parse_request raw with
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
                  Server_gap.socket_connect Server_gap.default_state
                    ~password request route
                    (List.map
                       (fun (k, v) -> (k, Http_server.percent_decode v))
                       params)
                    client
              | _ -> None
            in
            match socket_result with
            | Some (Ok conn) -> sockets := conn :: !sockets
            | Some (Error response) ->
                Http_server.write_all client
                  (Http_server.render_response response);
                Unix.close client
            | None ->
            let log_follow =
              match matched with
              | Some (route, params)
                when route.operation = "experimental.session.log"
                     && Http_server.query_param request "follow"
                        = Some "true"
                     && Http_server.authorized ?password request ->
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
                       ^ "cache-control: no-cache\r\n"
                       ^ "connection: close\r\n\r\n");
                    List.iter
                      (fun event ->
                        log_queue conn
                          (Server_handlers.session_log_frame
                             session_id event))
                      events;
                    log_queue conn
                      (Server_handlers.session_log_synced_frame
                         session_id watermark);
                    log_flush conn;
                    log_connections := conn :: !log_connections;
                    Some ()
              | _ -> None
            in
            if log_follow <> None then ()
            else if is_event && Http_server.authorized ?password request then
              match Server_sse.types_of_request request with
              | Some types when Server_sse.invalid_types types <> [] ->
                  Http_server.write_all client
                    (Http_server.render_response
                       (Http_server.error_response "InvalidRequestError"
                          ("Unknown event type: "
                          ^ String.concat ", "
                              (Server_sse.invalid_types types))));
                  Unix.close client
              | types ->
                  let sub = Server_sse.subscribe producer.bus ?types () in
                  Unix.set_nonblock client;
                  let conn =
                    {
                      fd = client;
                      sub;
                      out = "";
                      out_offset = 0;
                      next_heartbeat = Unix.gettimeofday () +. heartbeat;
                      done_ = false;
                    }
                  in
                  queue_out conn Server_sse.response_head;
                  queue_out conn (Server_sse.connected_frame sub);
                  connections := conn :: !connections
            else begin
              let response =
                Http_server.handle ?password ~handler:(handler ctx producer)
                  request
              in
              Http_server.write_all client
                (Http_server.render_response response);
              Unix.close client
            end)
        | Error message ->
            Http_server.write_all client
              (Http_server.render_response
                 (Http_server.error_response "InvalidRequestError" message));
            Unix.close client
      with _ -> (try Unix.close client with _ -> ())
    end;
    publish_registry_events ();
    List.iter
      (fun conn ->
        if List.mem (Pty_socket.fd conn) readable then
          Pty_socket.readable conn;
        Pty_socket.tick conn;
        if Pty_socket.is_closed conn && not (Pty_socket.wants_write conn)
        then drop_socket conn)
      !sockets;
    publish_registry_events ();
    let now = Unix.gettimeofday () in
    (* Automation scheduler tick (automation.ts loop): due timers
       run in nextDueAt order; checked once a second. *)
    if now -. !last_automation_tick >= 1. then begin
      last_automation_tick := now;
      ignore
        (Server_gap.automation_tick Server_gap.default_state
           ~now:(int_of_float (now *. 1000.)));
      publish_registry_events ()
    end;
    List.iter
      (fun conn ->
        log_poll conn;
        if
          (conn.done_
           && conn.out_offset >= String.length conn.out)
          || (List.mem conn.fd readable && client_gone_fd conn.fd)
        then drop_log conn)
      !log_connections;
    List.iter
      (fun conn ->
        if now >= conn.next_heartbeat && not conn.done_ then begin
          queue_out conn Server_sse.heartbeat_frame;
          conn.next_heartbeat <- now +. heartbeat
        end;
        pump conn;
        flush conn;
        if
          (conn.done_ && conn.out_offset >= String.length conn.out)
          || (List.mem conn.fd readable && client_gone_fd conn.fd)
        then drop conn)
      !connections
  done;
  List.iter drop_socket !sockets;
  List.iter drop_log !log_connections;
  List.iter drop !connections

let serve ?password ?heartbeat ?should_stop ~ctx producer ?host ~port () =
  let fd = Http_server.listen ?host ~port () in
  serve_fd ?password ?heartbeat ?should_stop ~ctx producer fd
