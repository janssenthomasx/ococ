(* JSON encoding/decoding for Session.Message.Info, mirroring
   opencode packages/schema/src/session-message.ts plus model.ts
   (Model.Ref), tool.ts (Tool.Content), token-usage.ts and
   session-error.ts.

   Encoded shape follows the original schema exactly: a tagged
   [type], Base fields [id], optional [metadata] (omitted when
   absent, per the schema [optional] helper), and [time] as a nested
   object of DateTimeUtcFromMillis numbers (milliseconds). Assistant
   [content] items are tagged by [type] (text/reasoning/tool) and
   tool [state] by [status] (streaming/running/completed/error).
   All Session.Message.Info variants decode, including
   location-switched, skill and shell. *)

type json = Message.json

let ( let* ) = Result.bind

let opt_field name value fields =
  match value with None -> fields | Some v -> (name, v) :: fields

let record_to_json fields = Message.Object fields

let record_of_json = function
  | Message.Object fields -> Ok fields
  | _ -> Error "expected object"

let field name fields = List.assoc_opt name fields

let required name fields =
  match field name fields with
  | Some value -> Ok value
  | None -> Error ("missing field: " ^ name)

let as_string = function
  | Message.String s -> Ok s
  | _ -> Error "expected string"

let as_bool = function
  | Message.Bool b -> Ok b
  | _ -> Error "expected boolean"

let as_array = function
  | Message.Array items -> Ok items
  | _ -> Error "expected array"

let as_float = function
  | Message.Int i -> Ok (float_of_int i)
  | Message.Float f -> Ok f
  | _ -> Error "expected number"

let as_int = function
  | Message.Int i -> Ok i
  | Message.Float f when Float.is_integer f -> Ok (int_of_float f)
  | _ -> Error "expected integer"

let as_int64 = function
  | Message.Int i -> Ok (Int64.of_int i)
  | Message.Float f when Float.is_integer f -> Ok (Int64.of_float f)
  | _ -> Error "expected integer"

let opt_string fields name =
  match field name fields with
  | None -> Ok None
  | Some value ->
      let* s = as_string value in
      Ok (Some s)

let opt_int fields name =
  match field name fields with
  | None -> Ok None
  | Some value ->
      let* i = as_int value in
      Ok (Some i)

let opt_float fields name =
  match field name fields with
  | None -> Ok None
  | Some value ->
      let* f = as_float value in
      Ok (Some f)

let opt_record fields name =
  match field name fields with
  | None -> Ok None
  | Some value ->
      let* record = record_of_json value in
      Ok (Some record)

let int64_to_json value =
  if
    Int64.compare value (Int64.of_int min_int) >= 0
    && Int64.compare value (Int64.of_int max_int) <= 0
  then Message.Int (Int64.to_int value)
  else Message.Float (Int64.to_float value)

let time_to_json fields =
  Message.Object
    (List.filter_map
       (fun (name, value) ->
         Option.map (fun v -> (name, int64_to_json v)) value)
       fields)

let time_field fields name =
  match field "time" fields with
  | None -> Error "missing field: time"
  | Some value ->
      let* time = record_of_json value in
      (match field name time with
       | None -> Error ("missing field: time." ^ name)
       | Some v -> as_int64 v)

let opt_time_field fields name =
  match field "time" fields with
  | None -> Ok None
  | Some value ->
      let* time = record_of_json value in
      (match field name time with
       | None -> Ok None
       | Some v ->
           let* t = as_int64 v in
           Ok (Some t))

(* Model.Ref: { id, providerID, variant? } *)
let model_ref_to_json (ref : Message.model_ref) =
  Message.Object
    (("id", Message.String ref.id)
     :: ("providerID", Message.String ref.providerID)
     :: opt_field "variant" (Option.map (fun v -> Message.String v) ref.variant) [])

let model_ref_of_json value =
  let* fields = record_of_json value in
  let* id = Result.bind (required "id" fields) as_string in
  let* providerID = Result.bind (required "providerID" fields) as_string in
  let* variant = opt_string fields "variant" in
  Ok { Message.id; providerID; variant }

(* SessionError.Error: { type, message, status?, retryAfterMs? }
   The original also has optional response.body, which Message.error
   does not carry yet. *)
let error_to_json (error : Message.error) =
  Message.Object
    (("type", Message.String error.type_)
     :: ("message", Message.String error.message)
     :: opt_field "status" (Option.map (fun v -> Message.Int v) error.status)
          (opt_field "retryAfterMs"
             (Option.map (fun v -> Message.Int v) error.retryAfterMs)
             []))

let error_of_json value =
  let* fields = record_of_json value in
  let* type_ = Result.bind (required "type" fields) as_string in
  let* message = Result.bind (required "message" fields) as_string in
  let* status = opt_int fields "status" in
  let* retryAfterMs = opt_int fields "retryAfterMs" in
  Ok { Message.type_; message; status; retryAfterMs }

let opt_error fields name =
  match field name fields with
  | None -> Ok None
  | Some value ->
      let* error = error_of_json value in
      Ok (Some error)

(* Assistant snapshot { start?, end?, files? } / retry
   { attempt, at, error } (session-message.ts) *)
let snapshot_to_json (snap : Message.assistant_snapshot) =
  Message.Object
    (opt_field "start" (Option.map (fun v -> Message.String v) snap.start)
       (opt_field "end" (Option.map (fun v -> Message.String v) snap.end_)
          (opt_field "files"
             (Option.map
                (fun files ->
                  Message.Array (List.map (fun f -> Message.String f) files))
                snap.files)
             [])))

let snapshot_of_json value =
  let* fields = record_of_json value in
  let* start = opt_string fields "start" in
  let* end_ = opt_string fields "end" in
  let* files =
    match field "files" fields with
    | None -> Ok None
    | Some (Message.Array items) ->
        List.fold_right
          (fun item acc ->
            let* rest = acc in
            let* file = as_string item in
            Ok (file :: rest))
          items (Ok [])
        |> Result.map Option.some
    | Some _ -> Error "expected snapshot.files array"
  in
  Ok { Message.start; end_; files }

let retry_to_json (retry : Message.assistant_retry) =
  Message.Object
    [
      ("attempt", Message.Int retry.attempt);
      ("at", Message.Float (Int64.to_float retry.at));
      ("error", error_to_json retry.error);
    ]

let retry_of_json value =
  let* fields = record_of_json value in
  let* attempt = Result.bind (required "attempt" fields) as_int in
  if attempt <= 0 then Error "expected positive retry.attempt"
  else
    let* at = Result.bind (required "at" fields) as_int64 in
    let* error =
      match field "error" fields with
      | Some value -> error_of_json value
      | None -> Error "missing field: error"
    in
    Ok { Message.attempt; at; error }

(* TokenUsage.Info: { input, output, reasoning, cache: { read, write } } *)
let tokens_to_json (tokens : Message.tokens) =
  Message.Object
    [
      ("input", Message.Float tokens.input);
      ("output", Message.Float tokens.output);
      ("reasoning", Message.Float tokens.reasoning);
      ( "cache",
        Message.Object
          [
            ("read", Message.Float tokens.cache_read);
            ("write", Message.Float tokens.cache_write);
          ] );
    ]

let tokens_of_json value =
  let* fields = record_of_json value in
  let* input = Result.bind (required "input" fields) as_float in
  let* output = Result.bind (required "output" fields) as_float in
  let* reasoning = Result.bind (required "reasoning" fields) as_float in
  let* cache = Result.bind (required "cache" fields) record_of_json in
  let* cache_read = Result.bind (required "read" cache) as_float in
  let* cache_write = Result.bind (required "write" cache) as_float in
  Ok { Message.input; output; reasoning; cache_read; cache_write }

(* Tool.Content: { type: "text", text } | { type: "file", uri, mime, name? } *)
let tool_content_to_json = function
  | Message.ToolText { text } ->
      Message.Object
        [ ("type", Message.String "text"); ("text", Message.String text) ]
  | Message.ToolFile { uri; mime; name } ->
      Message.Object
        (("type", Message.String "file")
         :: ("uri", Message.String uri)
         :: ("mime", Message.String mime)
         :: opt_field "name" (Option.map (fun v -> Message.String v) name) [])

let tool_content_of_json value =
  let* fields = record_of_json value in
  let* type_ = Result.bind (required "type" fields) as_string in
  match type_ with
  | "text" ->
      let* text = Result.bind (required "text" fields) as_string in
      Ok (Message.ToolText { text })
  | "file" ->
      let* uri = Result.bind (required "uri" fields) as_string in
      let* mime = Result.bind (required "mime" fields) as_string in
      let* name = opt_string fields "name" in
      Ok (Message.ToolFile { uri; mime; name })
  | other -> Error ("unknown tool content type: " ^ other)

let tool_contents_to_json items =
  Message.Array (List.map tool_content_to_json items)

let tool_contents_of_json value =
  let* items = as_array value in
  List.fold_right
    (fun item acc ->
      let* rest = acc in
      let* content = tool_content_of_json item in
      Ok (content :: rest))
    items (Ok [])

(* Session.Message.ToolState, tagged by status. *)
let tool_state_to_json = function
  | Message.Streaming { input } ->
      Message.Object
        [
          ("status", Message.String "streaming");
          ("input", Message.String input);
        ]
  | Message.Running { input; metadata; data } ->
      Message.Object
        (("status", Message.String "running")
         :: ("input", record_to_json input)
         :: ("metadata", record_to_json metadata)
         :: opt_field "data" data [])
  | Message.Completed { input; content; metadata } ->
      Message.Object
        (("status", Message.String "completed")
         :: ("input", record_to_json input)
         :: ("content", tool_contents_to_json content)
         :: opt_field "metadata"
              (Option.map record_to_json metadata)
              [])
  | Message.Error { input; error; content; metadata } ->
      Message.Object
        (("status", Message.String "error")
         :: ("input", record_to_json input)
         :: ("error", error_to_json error)
         :: opt_field "content"
              (Option.map tool_contents_to_json content)
              (opt_field "metadata"
                 (Option.map record_to_json metadata)
                 []))

let tool_state_of_json value =
  let* fields = record_of_json value in
  let* status = Result.bind (required "status" fields) as_string in
  match status with
  | "streaming" ->
      let* input = Result.bind (required "input" fields) as_string in
      Ok (Message.Streaming { input })
  | "running" ->
      let* input = Result.bind (required "input" fields) record_of_json in
      let* metadata =
        Result.bind (required "metadata" fields) record_of_json
      in
      Ok (Message.Running { input; metadata; data = field "data" fields })
  | "completed" ->
      let* input = Result.bind (required "input" fields) record_of_json in
      let* content =
        Result.bind (required "content" fields) tool_contents_of_json
      in
      let* metadata = opt_record fields "metadata" in
      Ok (Message.Completed { input; content; metadata })
  | "error" ->
      let* input = Result.bind (required "input" fields) record_of_json in
      let* error = Result.bind (required "error" fields) error_of_json in
      let* content =
        match field "content" fields with
        | None -> Ok None
        | Some value ->
            let* items = tool_contents_of_json value in
            Ok (Some items)
      in
      let* metadata = opt_record fields "metadata" in
      Ok (Message.Error { input; error; content; metadata })
  | other -> Error ("unknown tool state status: " ^ other)

(* Session.Message.AssistantContent, tagged by type. *)
let assistant_content_to_json = function
  | Message.Text { text; native } ->
      Message.Object
        (("type", Message.String "text")
         :: ("text", Message.String text)
         :: opt_field "native" (Option.map record_to_json native) [])
  | Message.Reasoning { text; native; time_created; time_completed } ->
      let time =
        match (time_created, time_completed) with
        | None, None -> []
        | _ ->
            [
              ( "time",
                time_to_json
                  [ ("created", time_created); ("completed", time_completed) ]
              );
            ]
      in
      Message.Object
        (("type", Message.String "reasoning")
         :: ("text", Message.String text)
         :: opt_field "native" (Option.map record_to_json native) time)
  | Message.Compaction_part { provider; id; encrypted; text } ->
      Message.Object
        ((("type", Message.String "compaction")
          :: ("provider", Message.String provider)
          :: opt_field "id" (Option.map (fun v -> Message.String v) id) [])
         @ (match (encrypted, text) with
            | Some encrypted, _ -> [ ("encrypted", Message.String encrypted) ]
            | None, Some text -> [ ("text", Message.String text) ]
            | None, None -> [ ("text", Message.Null) ]))
  | Message.Tool
      { id; name; executed; native; state; time_created; time_ran; time_completed }
    ->
      Message.Object
        (("type", Message.String "tool")
         :: ("id", Message.String id)
         :: ("name", Message.String name)
         :: opt_field "executed"
              (Option.map (fun v -> Message.Bool v) executed)
              (opt_field "native" (Option.map record_to_json native)
                 [
                   ("state", tool_state_to_json state);
                   ( "time",
                     time_to_json
                       [
                         ("created", Some time_created);
                         ("ran", time_ran);
                         ("completed", time_completed);
                       ] );
                 ]))

let assistant_content_of_json value =
  let* fields = record_of_json value in
  let* type_ = Result.bind (required "type" fields) as_string in
  match type_ with
  | "text" ->
      let* text = Result.bind (required "text" fields) as_string in
      let* native = opt_record fields "native" in
      Ok (Message.Text { text; native })
  | "reasoning" ->
      let* text = Result.bind (required "text" fields) as_string in
      let* native = opt_record fields "native" in
      let* time_created = opt_time_field fields "created" in
      let* time_completed = opt_time_field fields "completed" in
      Ok (Message.Reasoning { text; native; time_created; time_completed })
  | "compaction" ->
      let* provider = Result.bind (required "provider" fields) as_string in
      let id =
        match field "id" fields with
        | Some (Message.String id) -> Some id
        | _ -> None
      in
      let encrypted =
        match field "encrypted" fields with
        | Some (Message.String encrypted) -> Some encrypted
        | _ -> None
      in
      let text =
        match field "text" fields with
        | Some (Message.String text) -> Some text
        | _ -> None
      in
      Ok (Message.Compaction_part { provider; id; encrypted; text })
  | "tool" ->
      let* id = Result.bind (required "id" fields) as_string in
      let* name = Result.bind (required "name" fields) as_string in
      let* executed =
        match field "executed" fields with
        | None -> Ok None
        | Some value ->
            let* b = as_bool value in
            Ok (Some b)
      in
      let* native = opt_record fields "native" in
      let* state = Result.bind (required "state" fields) tool_state_of_json in
      let* time_created = time_field fields "created" in
      let* time_ran = opt_time_field fields "ran" in
      let* time_completed = opt_time_field fields "completed" in
      Ok
        (Message.Tool
           {
             id;
             name;
             executed;
             native;
             state;
             time_created;
             time_ran;
             time_completed;
           })
  | other -> Error ("unknown assistant content type: " ^ other)

let base_fields (base : Message.base) =
  ("id", Message.String base.id)
  :: opt_field "metadata"
       (Option.map record_to_json base.metadata)
       [ ("time", time_to_json [ ("created", Some base.time_created) ]) ]

let base_of_json fields =
  let* id = Result.bind (required "id" fields) as_string in
  if not (String.length id >= 4 && String.sub id 0 4 = "msg_") then
    Error ("invalid message id: " ^ id)
  else
    let* metadata = opt_record fields "metadata" in
    let* time_created = time_field fields "created" in
    Ok { Message.id; metadata; time_created }

let opt_json_array fields name =
  match field name fields with
  | None -> Ok None
  | Some value ->
      let* items = as_array value in
      Ok (Some items)

let location_ref_to_json (loc : Message.location_ref) =
  Message.Object
    (("directory", Message.String loc.directory)
     :: opt_field "workspaceID"
          (Option.map (fun v -> Message.String v) loc.workspaceID)
          [])

let location_ref_of_json value =
  let* fields = record_of_json value in
  let* directory = Result.bind (required "directory" fields) as_string in
  let* workspaceID = opt_string fields "workspaceID" in
  Ok { Message.directory; workspaceID }

let shell_output_to_json (o : Message.shell_output) =
  Message.Object
    [
      ("output", Message.String o.output);
      ("cursor", Message.Int o.cursor);
      ("size", Message.Int o.size);
      ("truncated", Message.Bool o.truncated);
    ]

let shell_output_of_json value =
  let* fields = record_of_json value in
  let* output = Result.bind (required "output" fields) as_string in
  let* cursor = Result.bind (required "cursor" fields) as_int in
  let* size = Result.bind (required "size" fields) as_int in
  let* truncated = Result.bind (required "truncated" fields) as_bool in
  Ok { Message.output; cursor; size; truncated }

let to_json message =
  let base = base_fields (Message.base_of message) in
  let fields =
    match message with
    | Message.User m ->
        base
        @ (("text", Message.String m.text)
           :: opt_field "files"
                (Option.map (fun items -> Message.Array items) m.files)
                (opt_field "agents"
                   (Option.map (fun items -> Message.Array items) m.agents)
                   (opt_field "skills"
                      (Option.map (fun items -> Message.Array items) m.skills)
                      [ ("type", Message.String "user") ])))
    | Message.Assistant m ->
        let time =
          time_to_json
            [
              ("created", Some m.base.time_created);
              ("firstToken", m.time_first_token);
              ("streamed", m.time_streamed);
              ("completed", m.time_completed);
            ]
        in
        (* Assistant time replaces the Base time object. *)
        let base =
          List.map
            (fun (name, value) -> if name = "time" then (name, time) else (name, value))
            base
        in
        base
        @ (("type", Message.String "assistant")
           :: ("agent", Message.String m.agent)
           :: ("model", model_ref_to_json m.model)
           :: opt_field "credentialID"
                (Option.map (fun v -> Message.String v) m.credentialID)
                (("content",
                  Message.Array (List.map assistant_content_to_json m.content))
                 :: opt_field "snapshot"
                      (Option.map snapshot_to_json m.snapshot)
                      (opt_field "finish"
                         (Option.map (fun v -> Message.String v) m.finish)
                         (opt_field "rawFinish"
                            (Option.map (fun v -> Message.String v) m.rawFinish)
                            (opt_field "native"
                               (Option.map record_to_json m.native)
                               (opt_field "cost"
                                  (Option.map (fun v -> Message.Float v) m.cost)
                                  (opt_field "tokens"
                                     (Option.map tokens_to_json m.tokens)
                                     (opt_field "error"
                                        (Option.map error_to_json m.error)
                                        (opt_field "retry"
                                           (Option.map retry_to_json m.retry)
                                           [])))))))))
    | Message.System m ->
        base
        @ (("type", Message.String "system")
           :: ("text", Message.String m.text)
           :: opt_field "description"
                (Option.map (fun v -> Message.String v) m.description)
                [])
    | Message.Synthetic m ->
        base
        @ (("text", Message.String m.text)
           :: opt_field "description"
                (Option.map (fun v -> Message.String v) m.description)
                [ ("type", Message.String "synthetic") ])
    | Message.AgentSelected m ->
        base
        @ (("type", Message.String "agent-switched")
           :: ("agent", Message.String m.agent)
           :: opt_field "previous"
                (Option.map (fun v -> Message.String v) m.previous)
                [])
    | Message.ModelSelected m ->
        base
        @ (("type", Message.String "model-switched")
           :: ("model", model_ref_to_json m.model)
           :: opt_field "previous"
                (Option.map model_ref_to_json m.previous)
                [])
    | Message.Idle m ->
        base
        @ (("type", Message.String "idle")
           :: ("outcome", Message.String m.outcome)
           :: opt_field "error" (Option.map error_to_json m.error) [])
    | Message.Compaction m ->
        let status, extra =
          match m.status with
          | Message.Compaction_running { summary } ->
              ("running", [ ("summary", Message.String summary) ])
          | Message.Compaction_completed c ->
              (* Schema order: model, credentialID, native, summary,
                 cost, tokens. *)
              let native =
                match (c.native_messages, c.native_extra) with
                | None, [] -> None
                | messages, extra ->
                    Some
                      (Message.Object
                         (opt_field "messages"
                            (Option.map
                               (fun items -> Message.Array items)
                               messages)
                            extra))
              in
              let fields =
                opt_field "model" (Option.map model_ref_to_json c.model)
                  (opt_field "credentialID"
                     (Option.map (fun v -> Message.String v) c.credentialID)
                     (opt_field "native" native
                        (("summary", Message.String c.summary)
                         :: opt_field "cost"
                              (Option.map (fun v -> Message.Float v) c.cost)
                              (opt_field "tokens"
                                 (Option.map tokens_to_json c.tokens)
                                 []))))
              in
              ("completed", fields)
          | Message.Compaction_failed f ->
              let fields = [ ("error", error_to_json f.error) ] in
              let fields =
                opt_field "cost" (Option.map (fun v -> Message.Float v) f.cost)
                  fields
              in
              let fields =
                opt_field "tokens" (Option.map tokens_to_json f.tokens) fields
              in
              ("failed", fields)
        in
        base
        @ (("type", Message.String "compaction")
           :: ("status", Message.String status)
           :: ("reason", Message.String m.reason) :: extra)
    | Message.LocationSwitched m ->
        let previous =
          Option.map
            (fun (loc, projectID, subpath) ->
              Message.Object
                (("location", location_ref_to_json loc)
                 :: opt_field "projectID"
                      (Option.map (fun v -> Message.String v) projectID)
                      (opt_field "subpath"
                         (Option.map (fun v -> Message.String v) subpath)
                         [])))
            m.previous
        in
        base
        @ (("type", Message.String "location-switched")
           :: ("location", location_ref_to_json m.location)
           :: opt_field "projectID"
                (Option.map (fun v -> Message.String v) m.projectID)
                (opt_field "subpath"
                   (Option.map (fun v -> Message.String v) m.subpath)
                   (opt_field "previous" previous [])))
    | Message.Skill m ->
        base
        @ [
            ("type", Message.String "skill");
            ("skill", Message.String m.skill);
            ("name", Message.String m.name);
            ("text", Message.String m.text);
          ]
    | Message.Shell m ->
        (* Shell time replaces the Base time object (created +
           optional completed), as with Assistant. *)
        let time =
          time_to_json
            [
              ("created", Some m.base.time_created);
              ("completed", m.time_completed);
            ]
        in
        let base =
          List.map
            (fun (name, value) ->
              if name = "time" then (name, time) else (name, value))
            base
        in
        base
        @ (("type", Message.String "shell")
           :: ("shellID", Message.String m.shellID)
           :: ("command", Message.String m.command)
           :: ("status", Message.String m.status)
           :: opt_field "exit"
                (Option.map (fun v -> Message.Float v) m.exit)
                (opt_field "output"
                   (Option.map shell_output_to_json m.output)
                   []))
  in
  Message.Object fields

let of_json value =
  let* fields = record_of_json value in
  let* type_ = Result.bind (required "type" fields) as_string in
  let* base = base_of_json fields in
  match type_ with
  | "user" ->
      let* text = Result.bind (required "text" fields) as_string in
      let* files = opt_json_array fields "files" in
      let* agents = opt_json_array fields "agents" in
      let* skills = opt_json_array fields "skills" in
      Ok (Message.User { base; text; files; agents; skills })
  | "assistant" ->
      let* agent = Result.bind (required "agent" fields) as_string in
      let* model = Result.bind (required "model" fields) model_ref_of_json in
      let* credentialID = opt_string fields "credentialID" in
      let* content_items =
        Result.bind (required "content" fields) as_array
      in
      let* content =
        List.fold_right
          (fun item acc ->
            let* rest = acc in
            let* parsed = assistant_content_of_json item in
            Ok (parsed :: rest))
          content_items (Ok [])
      in
      let* snapshot =
        match field "snapshot" fields with
        | None -> Ok None
        | Some value ->
            let* parsed = snapshot_of_json value in
            Ok (Some parsed)
      in
      let* finish = opt_string fields "finish" in
      let* rawFinish = opt_string fields "rawFinish" in
      let* native = opt_record fields "native" in
      let* cost = opt_float fields "cost" in
      let* tokens =
        match field "tokens" fields with
        | None -> Ok None
        | Some value ->
            let* parsed = tokens_of_json value in
            Ok (Some parsed)
      in
      let* error = opt_error fields "error" in
      let* retry =
        match field "retry" fields with
        | None -> Ok None
        | Some value ->
            let* parsed = retry_of_json value in
            Ok (Some parsed)
      in
      let* time_first_token = opt_time_field fields "firstToken" in
      let* time_streamed = opt_time_field fields "streamed" in
      let* time_completed = opt_time_field fields "completed" in
      Ok
        (Message.Assistant
           {
             base;
             agent;
             model;
             credentialID;
             content;
             snapshot;
             finish;
             rawFinish;
             native;
             cost;
             tokens;
             error;
             retry;
             time_first_token;
             time_streamed;
             time_completed;
           })
  | "system" ->
      let* text = Result.bind (required "text" fields) as_string in
      let* description = opt_string fields "description" in
      Ok (Message.System { base; text; description })
  | "synthetic" ->
      let* text = Result.bind (required "text" fields) as_string in
      let* description = opt_string fields "description" in
      Ok (Message.Synthetic { base; text; description })
  | "agent-switched" ->
      let* agent = Result.bind (required "agent" fields) as_string in
      let* previous = opt_string fields "previous" in
      Ok (Message.AgentSelected { base; agent; previous })
  | "model-switched" ->
      let* model = Result.bind (required "model" fields) model_ref_of_json in
      let* previous =
        match field "previous" fields with
        | None -> Ok None
        | Some value ->
            let* parsed = model_ref_of_json value in
            Ok (Some parsed)
      in
      Ok (Message.ModelSelected { base; model; previous })
  | "idle" ->
      let* outcome = Result.bind (required "outcome" fields) as_string in
      if not (List.mem outcome [ "succeeded"; "failed"; "interrupted" ]) then
        Error ("invalid idle outcome: " ^ outcome)
      else
        let* error = opt_error fields "error" in
        Ok (Message.Idle { base; outcome; error })
  | "compaction" ->
      let* status = Result.bind (required "status" fields) as_string in
      let* reason = Result.bind (required "reason" fields) as_string in
      if not (List.mem reason [ "auto"; "manual" ]) then
        Error ("invalid compaction reason: " ^ reason)
      else
        let opt_tokens =
          match field "tokens" fields with
          | None -> Ok None
          | Some value ->
              let* parsed = tokens_of_json value in
              Ok (Some parsed)
        in
        let* status =
          match status with
          | "running" ->
              let* summary =
                Result.bind (required "summary" fields) as_string
              in
              Ok (Message.Compaction_running { summary })
          | "completed" ->
              let* model =
                match field "model" fields with
                | None -> Ok None
                | Some value ->
                    let* parsed = model_ref_of_json value in
                    Ok (Some parsed)
              in
              let* credentialID = opt_string fields "credentialID" in
              let* native_messages, native_extra =
                match field "native" fields with
                | None -> Ok (None, [])
                | Some (Message.Object native) -> (
                    let extra =
                      List.filter (fun (name, _) -> name <> "messages") native
                    in
                    match List.assoc_opt "messages" native with
                    | None -> Ok (None, extra)
                    | Some (Message.Array messages) ->
                        Ok (Some messages, extra)
                    | Some _ -> Error "expected native.messages array")
                | Some _ -> Error "expected native object"
              in
              let* summary =
                Result.bind (required "summary" fields) as_string
              in
              let* cost = opt_float fields "cost" in
              let* tokens = opt_tokens in
              Ok
                (Message.Compaction_completed
                   {
                     model;
                     credentialID;
                     native_messages;
                     native_extra;
                     summary;
                     cost;
                     tokens;
                   })
          | "failed" ->
              let* error =
                match field "error" fields with
                | Some value -> error_of_json value
                | None -> Error "missing field: error"
              in
              let* cost = opt_float fields "cost" in
              let* tokens = opt_tokens in
              Ok (Message.Compaction_failed { error; cost; tokens })
          | other -> Error ("invalid compaction status: " ^ other)
        in
        Ok (Message.Compaction { base; reason; status })
  | "location-switched" ->
      let* location =
        Result.bind (required "location" fields) location_ref_of_json
      in
      let* projectID = opt_string fields "projectID" in
      let* subpath = opt_string fields "subpath" in
      let* previous =
        match field "previous" fields with
        | None -> Ok None
        | Some value ->
            let* prev = record_of_json value in
            let* loc =
              Result.bind (required "location" prev) location_ref_of_json
            in
            let* prev_project = opt_string prev "projectID" in
            let* prev_subpath = opt_string prev "subpath" in
            Ok (Some (loc, prev_project, prev_subpath))
      in
      Ok
        (Message.LocationSwitched
           { base; location; projectID; subpath; previous })
  | "skill" ->
      let* skill = Result.bind (required "skill" fields) as_string in
      let* name = Result.bind (required "name" fields) as_string in
      let* text = Result.bind (required "text" fields) as_string in
      Ok (Message.Skill { base; skill; name; text })
  | "shell" ->
      let* shellID = Result.bind (required "shellID" fields) as_string in
      let* command = Result.bind (required "command" fields) as_string in
      let* status = Result.bind (required "status" fields) as_string in
      if
        not
          (List.mem status [ "running"; "exited"; "timeout"; "killed" ])
      then Error ("invalid shell status: " ^ status)
      else
        let* exit = opt_float fields "exit" in
        let* output =
          match field "output" fields with
          | None -> Ok None
          | Some value ->
              let* parsed = shell_output_of_json value in
              Ok (Some parsed)
        in
        let* time_completed = opt_time_field fields "completed" in
        Ok
          (Message.Shell
             {
               base;
               shellID;
               command;
               status;
               exit;
               output;
               time_completed;
             })
  | other -> Error ("unknown message type: " ^ other)

(* --- JSON text --- *)

let escape_string buffer s =
  Buffer.add_char buffer '"';
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buffer "\\\""
      | '\\' -> Buffer.add_string buffer "\\\\"
      | '\n' -> Buffer.add_string buffer "\\n"
      | '\r' -> Buffer.add_string buffer "\\r"
      | '\t' -> Buffer.add_string buffer "\\t"
      | '\b' -> Buffer.add_string buffer "\\b"
      | '\012' -> Buffer.add_string buffer "\\f"
      | c when Char.code c < 0x20 ->
          Buffer.add_string buffer (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char buffer c)
    s;
  Buffer.add_char buffer '"'

let rec write_json buffer = function
  | Message.Null -> Buffer.add_string buffer "null"
  | Message.Bool b -> Buffer.add_string buffer (if b then "true" else "false")
  | Message.Int i -> Buffer.add_string buffer (string_of_int i)
  | Message.Float f ->
      if Float.is_integer f && Float.abs f < 1e15 then
        Buffer.add_string buffer (Printf.sprintf "%.1f" f)
      else Buffer.add_string buffer (Printf.sprintf "%.17g" f)
  | Message.String s -> escape_string buffer s
  | Message.Array items ->
      Buffer.add_char buffer '[';
      List.iteri
        (fun i item ->
          if i > 0 then Buffer.add_char buffer ',';
          write_json buffer item)
        items;
      Buffer.add_char buffer ']'
  | Message.Object fields ->
      Buffer.add_char buffer '{';
      List.iteri
        (fun i (name, value) ->
          if i > 0 then Buffer.add_char buffer ',';
          escape_string buffer name;
          Buffer.add_char buffer ':';
          write_json buffer value)
        fields;
      Buffer.add_char buffer '}'

let json_to_string value =
  let buffer = Buffer.create 256 in
  write_json buffer value;
  Buffer.contents buffer

let to_string message = json_to_string (to_json message)

let json_of_string input =
  let length = String.length input in
  let pos = ref 0 in
  let fail message = raise (Failure (message ^ " at " ^ string_of_int !pos)) in
  let peek () = if !pos < length then Some input.[!pos] else None in
  let skip_ws () =
    while
      !pos < length
      && (input.[!pos] = ' ' || input.[!pos] = '\n' || input.[!pos] = '\r'
        || input.[!pos] = '\t')
    do
      incr pos
    done
  in
  let expect char =
    skip_ws ();
    match peek () with
    | Some c when c = char -> incr pos
    | _ -> fail ("expected " ^ String.make 1 char)
  in
  let parse_string () =
    expect '"';
    let buffer = Buffer.create 32 in
    let rec loop () =
      match peek () with
      | None -> fail "unterminated string"
      | Some '"' ->
          incr pos;
          Buffer.contents buffer
      | Some '\\' -> (
          incr pos;
          match peek () with
          | None -> fail "unterminated escape"
          | Some c ->
              incr pos;
              (match c with
               | '"' -> Buffer.add_char buffer '"'
               | '\\' -> Buffer.add_char buffer '\\'
               | '/' -> Buffer.add_char buffer '/'
               | 'n' -> Buffer.add_char buffer '\n'
               | 'r' -> Buffer.add_char buffer '\r'
               | 't' -> Buffer.add_char buffer '\t'
               | 'b' -> Buffer.add_char buffer '\b'
               | 'f' -> Buffer.add_char buffer '\012'
               | 'u' ->
                   if !pos + 4 > length then fail "short unicode escape";
                   let hex = String.sub input !pos 4 in
                   pos := !pos + 4;
                   let code =
                     try int_of_string ("0x" ^ hex)
                     with Failure _ -> fail "bad unicode escape"
                   in
                   if code < 0x80 then Buffer.add_char buffer (Char.chr code)
                   else if code < 0x800 then begin
                     Buffer.add_char buffer (Char.chr (0xc0 lor (code lsr 6)));
                     Buffer.add_char buffer
                       (Char.chr (0x80 lor (code land 0x3f)))
                   end
                   else begin
                     Buffer.add_char buffer
                       (Char.chr (0xe0 lor (code lsr 12)));
                     Buffer.add_char buffer
                       (Char.chr (0x80 lor ((code lsr 6) land 0x3f)));
                     Buffer.add_char buffer
                       (Char.chr (0x80 lor (code land 0x3f)))
                   end
               | _ -> fail "bad escape");
              loop ())
      | Some c ->
          Buffer.add_char buffer c;
          incr pos;
          loop ()
    in
    loop ()
  in
  let parse_number () =
    let start = !pos in
    while
      !pos < length
      &&
      (let c = input.[!pos] in
       (c >= '0' && c <= '9') || c = '-' || c = '+' || c = '.' || c = 'e'
       || c = 'E')
    do
      incr pos
    done;
    let text = String.sub input start (!pos - start) in
    if String.contains text '.' || String.contains text 'e'
       || String.contains text 'E'
    then
      try Message.Float (float_of_string text)
      with Failure _ -> fail "bad number"
    else
      try Message.Int (int_of_string text)
      with Failure _ -> (
        try Message.Float (float_of_string text)
        with Failure _ -> fail "bad number")
  in
  let literal word value =
    if !pos + String.length word <= length
       && String.sub input !pos (String.length word) = word
    then begin
      pos := !pos + String.length word;
      value
    end
    else fail ("expected " ^ word)
  in
  let rec parse_value () =
    skip_ws ();
    match peek () with
    | None -> fail "unexpected end"
    | Some '{' ->
        incr pos;
        skip_ws ();
        if peek () = Some '}' then begin
          incr pos;
          Message.Object []
        end
        else
          let rec fields acc =
            let name = parse_string () in
            expect ':';
            let value = parse_value () in
            skip_ws ();
            match peek () with
            | Some ',' ->
                incr pos;
                fields ((name, value) :: acc)
            | Some '}' ->
                incr pos;
                Message.Object (List.rev ((name, value) :: acc))
            | _ -> fail "expected , or }"
          in
          fields []
    | Some '[' ->
        incr pos;
        skip_ws ();
        if peek () = Some ']' then begin
          incr pos;
          Message.Array []
        end
        else
          let rec items acc =
            let value = parse_value () in
            skip_ws ();
            match peek () with
            | Some ',' ->
                incr pos;
                items (value :: acc)
            | Some ']' ->
                incr pos;
                Message.Array (List.rev (value :: acc))
            | _ -> fail "expected , or ]"
          in
          items []
    | Some '"' -> Message.String (parse_string ())
    | Some 't' -> literal "true" (Message.Bool true)
    | Some 'f' -> literal "false" (Message.Bool false)
    | Some 'n' -> literal "null" Message.Null
    | Some _ -> parse_number ()
  in
  try
    let value = parse_value () in
    skip_ws ();
    if !pos <> length then Error "trailing characters after JSON value"
    else Ok value
  with Failure message -> Error message

let of_string input =
  let* value = json_of_string input in
  of_json value
