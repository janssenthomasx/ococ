(* Real agent()/agent.start()/llm() implementation
   (core/src/tool/plugin/codemode-agents.ts + codemode-worker.ts):
   children are real child sessions in the store with the
   codemodeAgent marker, turns run through the caller's runner,
   structured results come back through the structured_output tool
   part recorded in the child's history, llm() is one generate call
   at the model's low variant. Job notices (codemode/job.ts deliver)
   admit the synthetic background-result message and resume the
   session unless it is a worker or torn down. *)

module CE = Codemode_exec

let rec json_of_message = function
  | Message.Null -> Json.Null
  | Message.Bool b -> Json.Bool b
  | Message.Int n -> Json.Number (string_of_int n)
  | Message.Float f -> Json.Number (Printf.sprintf "%g" f)
  | Message.String s -> Json.String s
  | Message.Array items -> Json.Array (List.map json_of_message items)
  | Message.Object fields ->
      Json.Object (List.map (fun (k, v) -> (k, json_of_message v)) fields)

let metadata_key = "codemodeAgent"
let output_tool = "structured_output"
let default_agent = "general"
let llm_attempts = 3
let reminder_prompt =
  "You ended without calling structured_output. Call it now with your \
   result, and do nothing else."

let is_limit type_ =
  let contains needle =
    let n = String.length needle and h = String.length type_ in
    let rec go i = i + n <= h && (String.sub type_ i n = needle || go (i + 1)) in
    go 0
  in
  contains "rate-limit" || contains "quota"
  || (String.length type_ >= 6
      && String.sub type_ (String.length type_ - 6) 6 = "-limit")

let title_of prompt =
  let line =
    match String.split_on_char '\n' (String.trim prompt) with
    | first :: _ -> first
    | [] -> ""
  in
  if Tui_util.utf8_length line > 60 then Tui_util.utf8_prefix line 59 ^ "…" else line

let frame prompt structured =
  String.concat "\n"
    ([
       "You are a subagent started by a Code Mode script. The script \
        reads your response as data as soon as you stop; no person \
        reads it.";
       "- Do the task below, and only that task.";
       "- If a background script or shell command is running and your \
        answer depends on it, wait for it before finishing instead of \
        ending your turn early. Anything still running when the worker \
        closes is stopped.";
       (if structured then
          "- When you are done, call the `structured_output` tool once \
           with your result. Its input schema is the shape the script \
           needs; your turn ends as soon as it is accepted. Do not put \
           the result in a text reply."
        else
          "- End with the result itself as your final message: no \
           greetings, confirmations or summary of what you did. If \
           asked for JSON, reply with only the JSON, with no code fence.");
       "";
       "Task:";
       prompt;
     ])

let follow_up_structured message =
  message
  ^ "\n\nWhen you are done, call the `structured_output` tool once with \
     your result. Its input schema is the shape the script needs; your \
     turn ends as soon as it is accepted. Do not put the result in a \
     text reply."

type env = {
  store : Session_store.t;
  agents : Agent.registry;
  catalog : Models_catalog.catalog;
  parent_id : string;
  depth_limit : int;
  authorize : string -> bool;
  (* Run one model turn for the session, appending its assistant
     message(s) to history. *)
  run_turn : Session.t -> (unit, CE.call_error) result;
  (* One generate call, no history/tools; [output] asks for a value
     matching the schema (the structured output tool). *)
  generate :
    model:Message.model_ref option ->
    system:string option ->
    prompt:string ->
    output:CE.output_schema option ->
    (Message.json, CE.call_error) result;
  persist : Session.t -> unit;
  stop : string -> unit;
}

let fail message = Error (CE.call_error message)

let marker_json ~child_id ~kind ?output ?closed () =
  Json.Object
    ([
       ("childID", Json.String child_id);
       ("structured", Json.Bool (output <> None));
       ("kind", Json.String kind);
     ]
    @ (match output with
       | Some (output : CE.output_schema) ->
           [
             ("schema", json_of_message output.json);
             ("wrapped", Json.Bool output.wrapped);
           ]
       | None -> [])
    @ if closed = Some true then [ ("closed", Json.Bool true) ] else [])

let set_marker env (child : Session.t) ~kind ?output ?closed () =
  let rest =
    Option.value child.metadata ~default:[]
    |> List.filter (fun (key, _) -> key <> metadata_key)
  in
  child.metadata <-
    Some
      (rest
      @ [
          ( metadata_key,
            marker_json ~child_id:child.id ~kind ?output ?closed () );
        ]);
  env.persist child

(* sessionMarker: only the child's own marker counts, and only
   with a boolean [structured] (codemode/agents.ts sessionMarker);
   an inherited or malformed marker is no marker. *)
let marker_of (session : Session.t) =
  match Option.bind session.metadata (List.assoc_opt metadata_key) with
  | Some (Json.Object fields)
    when List.assoc_opt "childID" fields = Some (Json.String session.id)
         && (match List.assoc_opt "structured" fields with
             | Some (Json.Bool _) -> true
             | _ -> false) ->
      Some fields
  | _ -> None

let rec message_of_json = function
  | Json.Null -> Message.Null
  | Json.Bool b -> Message.Bool b
  | Json.Number raw -> (
      match int_of_string_opt raw with
      | Some n -> Message.Int n
      | None -> Message.Float (float_of_string raw))
  | Json.String s -> Message.String s
  | Json.Array items -> Message.Array (List.map message_of_json items)
  | Json.Object fields ->
      Message.Object (List.map (fun (k, v) -> (k, message_of_json v)) fields)

(* expectedOutput: the child's own marker schema, unless closed. *)
let expected_output (session : Session.t) : CE.output_schema option =
  match marker_of session with
  | Some fields
    when List.assoc_opt "structured" fields = Some (Json.Bool true)
         && List.assoc_opt "closed" fields <> Some (Json.Bool true) -> (
      match List.assoc_opt "schema" fields with
      | Some schema ->
          Some
            {
              CE.json = message_of_json schema;
              wrapped =
                List.assoc_opt "wrapped" fields = Some (Json.Bool true);
            }
      | None -> None)
  | _ -> None

(* structured_output execute: check against the marker schema, with
   the original failure wording; success records the result. *)
let structured_output_handler (session : Session.t) input =
  match expected_output session with
  | None ->
      Error
        "structured_output only works in an agent started by a Code Mode script with a schema."
  | Some output -> (
      match CE.check_output output input with
      | Ok _ -> Ok "Result recorded and returned to the script."
      | Error issues ->
          Error
            ("The result does not match the required schema:\n" ^ issues
           ^ "\n\nCall structured_output again with a corrected result."))

let is_worker_session (session : Session.t) =
  session.parentID <> None
  &&
  match marker_of session with
  | Some fields -> List.assoc_opt "kind" fields <> Some (Json.String "agent")
  | None -> false

let is_closed_worker (session : Session.t) =
  match marker_of session with
  | Some fields -> List.assoc_opt "closed" fields = Some (Json.Bool true)
  | None -> false

let open_workers : (string, unit) Hashtbl.t = Hashtbl.create 8
let is_open_worker id = Hashtbl.mem open_workers id

(* Process-local stopping registry (codemode/agents.ts
   stoppingCounts): a session being torn down by stopTree rejects
   new work through requireOpen until the count drains. Counts,
   not a set: nested stopTree frames each mark/unmark. *)
let stopping_counts : (string, int) Hashtbl.t = Hashtbl.create 8
let stopping_mutex = Mutex.create ()

let mark_stopping id =
  Mutex.lock stopping_mutex;
  Hashtbl.replace stopping_counts id
    (Option.value (Hashtbl.find_opt stopping_counts id) ~default:0 + 1);
  Mutex.unlock stopping_mutex

let unmark_stopping id =
  Mutex.lock stopping_mutex;
  (match Hashtbl.find_opt stopping_counts id with
   | Some count when count > 1 -> Hashtbl.replace stopping_counts id (count - 1)
   | _ -> Hashtbl.remove stopping_counts id);
  Mutex.unlock stopping_mutex

let is_stopping id =
  Mutex.lock stopping_mutex;
  let stopping =
    Option.value (Hashtbl.find_opt stopping_counts id) ~default:0 > 0
  in
  Mutex.unlock stopping_mutex;
  stopping

(* Session.requireOpen (session/session.ts): only a durably closed
   worker or a session currently stopping is read-only; archived
   sessions stay open. *)
let require_open (session : Session.t) =
  not (is_closed_worker session) && not (is_stopping session.id)

(* stopTree entry: mark stopping for the whole teardown. *)
let stop_marked stop id =
  mark_stopping id;
  Fun.protect ~finally:(fun () -> unmark_stopping id) (fun () -> stop id)

let prepare env ~agent ~model =
  match Session_store.get env.store env.parent_id with
  | None -> fail ("Session not found: " ^ env.parent_id)
  | Some parent -> (
      match
        Tool_task.Subagent.depth_reached ~store:env.store
          ~limit:env.depth_limit parent
      with
      | Some limit ->
          fail
            (Printf.sprintf
               "agent() cannot start agents this deep (limit %d). \
                Increase \"experimental.subagent_depth\" to allow nested \
                agents."
               limit)
      | None -> (
          let agent_id = Option.value agent ~default:default_agent in
          match Agent.get env.agents agent_id with
          | None -> fail ("Unknown agent: " ^ agent_id)
          | Some info when info.mode = Agent.Primary ->
              fail (Printf.sprintf "Agent %s cannot run as a subagent" info.id)
          | Some info ->
              if not (env.authorize info.id) then
                fail ("Subagent denied: " ^ info.id)
              else
                let model =
                  match model with
                  | Some model -> (
                      match Model_ref.parse model with
                      | Ok ref ->
                          Ok
                            (Some
                               (Tool_task.Subagent.model_ref_of_agent ref))
                      | Error message -> fail message)
                  | None ->
                      Ok
                        (match info.model with
                         | Some ref ->
                             Some (Tool_task.Subagent.model_ref_of_agent ref)
                         | None -> Tool_task.Subagent.inherited_model parent)
                in
                Result.map (fun model -> (parent, info, model)) model))

let create_child env (parent : Session.t) (info : Agent.info) model ~title
    ~kind ?output () =
  match
    Session_store.create env.store ~parentID:parent.id ~agent:info.id ?model
      ~title ()
  with
  | Error _ -> fail ("Parent session not found: " ^ parent.id)
  | Ok child ->
      child.metadata <- parent.metadata;
      child.permissions <- parent.permissions;
      set_marker env child ~kind ?output ();
      env.persist child;
      Ok child

let last_assistant (child : Session.t) =
  Session.history child |> List.rev
  |> List.find_map (function
       | Message.Assistant _ as message -> Some message
       | _ -> None)

let assistant_error (child : Session.t) =
  match last_assistant child with
  | Some (Message.Assistant { error = Some error; _ }) ->
      Some
        (CE.call_error ~limit:(is_limit error.type_)
           (Printf.sprintf "%s (session %s)" error.message child.id))
  | _ -> None

(* recordedOutput: latest completed structured_output call whose input
   checks against the schema. *)
let recorded_output (child : Session.t) (output : CE.output_schema) =
  Session.history child |> List.rev
  |> List.find_map (function
       | Message.Assistant { content; _ } ->
           List.rev content
           |> List.find_map (function
                | Message.Tool
                    {
                      name;
                      state = Message.Completed { input; _ };
                      _;
                    }
                  when name = output_tool -> (
                    match CE.check_output output (Message.Object input) with
                    | Ok value -> Some value
                    | Error _ -> None)
                | _ -> None)
       | _ -> None)

let schema_miss (child : Session.t) =
  CE.call_error
    (Printf.sprintf
       "The agent finished without returning a result that matches the \
        schema (session %s)."
       child.id)

(* One child turn + result read, with the single structured reminder. *)
let drain env (child : Session.t) ~text ~output =
  ignore (Session.add_message child (Message.user text));
  env.persist child;
  match env.run_turn child with
  | Error error -> Error error
  | Ok () -> (
      env.persist child;
      match assistant_error child with
      | Some error -> Error error
      | None -> (
          match output with
          | None ->
              let text =
                match last_assistant child with
                | Some message -> Message.text_of message
                | None -> ""
              in
              Ok (Message.String text)
          | Some output -> (
              match recorded_output child output with
              | Some value -> Ok value
              | None ->
                  ignore
                    (Session.add_message child (Message.user reminder_prompt));
                  (match env.run_turn child with
                   | Error error -> Error error
                   | Ok () -> (
                       env.persist child;
                       match assistant_error child with
                       | Some error -> Error error
                       | None -> (
                           match recorded_output child output with
                           | Some value -> Ok value
                           | None -> Error (schema_miss child)))))))

let close_child env (child : Session.t) ~kind =
  (* codemode-agents.ts close: repl.forget(childID) only; the
     persisted snapshot stays for a later resume. *)
  Session_deep.repl_forget child.id;
  Hashtbl.remove open_workers child.id;
  set_marker env child ~kind ~closed:true ();
  stop_marked env.stop child.id

(* agent(): retries (handled by the agents handler) reuse the same
   child, as the original retries the task in the same session. *)
let agent_children : (string, string) Hashtbl.t = Hashtbl.create 8

let agent_turn env (input : CE.agent_input) =
  match prepare env ~agent:input.agent ~model:input.model with
  | Error _ as error -> error
  | Ok (parent, info, model) ->
      let key =
        env.parent_id ^ "\n" ^ Option.value input.label ~default:"" ^ "\n"
        ^ input.prompt
      in
      let existing =
        Option.bind (Hashtbl.find_opt agent_children key) (fun id ->
            match Session_store.get env.store id with
            | Some child when not (is_closed_worker child) -> Some child
            | _ -> None)
      in
      let child =
        match existing with
        | Some child -> Ok child
        | None ->
            create_child env parent info model
              ~title:(Option.value input.label ~default:(title_of input.prompt))
              ~kind:"agent" ?output:input.output ()
      in
      (match child with
       | Error _ as error -> error
       | Ok child ->
           Hashtbl.replace agent_children key child.id;
           let result =
             drain env child
               ~text:(frame input.prompt (input.output <> None))
               ~output:input.output
           in
           (match result with
            | Ok _ ->
                Hashtbl.remove agent_children key;
                close_child env child ~kind:"agent"
            | Error error when error.limit ->
                Hashtbl.remove agent_children key;
                close_child env child ~kind:"agent"
            | Error _ -> ());
           result)

let start_worker env (input : CE.start_input) =
  match prepare env ~agent:input.agent ~model:input.model with
  | Error _ as error -> error
  | Ok (parent, info, model) -> (
      match
        create_child env parent info model
          ~title:(Option.value input.label ~default:info.id)
          ~kind:"worker" ()
      with
      | Error _ as error -> error
      | Ok child ->
          Hashtbl.replace open_workers child.id ();
          let closed = ref false in
          let first = ref true in
          let worker : CE.worker_ops =
            {
              ask =
                (fun (ask : CE.ask_input) ->
                  if !closed then
                    fail (Printf.sprintf "Worker %s is closed." child.id)
                  else
                    let text =
                      if !first then frame ask.message (ask.output <> None)
                      else
                        match ask.output with
                        | None -> ask.message
                        | Some _ -> follow_up_structured ask.message
                    in
                    first := false;
                    (match ask.output with
                     | Some output ->
                         set_marker env child ~kind:"worker" ~output ()
                     | None -> ());
                    let result = drain env child ~text ~output:ask.output in
                    if ask.output <> None && not !closed then
                      set_marker env child ~kind:"worker" ();
                    result);
              jobs =
                (fun () ->
                  Ok
                    (Message.Array
                       (CE.running_jobs child.id
                       |> List.map (fun (job : CE.job_info) ->
                              Message.Object
                                [
                                  ("id", Message.String job.id);
                                  ("kind", Message.String "codemode");
                                  ("title", Message.String "Code Mode script");
                                  ("status", Message.String "running");
                                  ( "startedAt",
                                    Message.Int
                                      (int_of_float (job.started_at *. 1000.))
                                  );
                                ]))));
              stop =
                (fun () ->
                  stop_marked env.stop child.id;
                  Ok Message.Null);
              close =
                (fun () ->
                  if not !closed then (
                    closed := true;
                    close_child env child ~kind:"worker"));
            }
          in
          Ok (child.id, worker))

(* lowVariant: low, else minimal, else none, unless already varianted. *)
let low_variant env (model : Message.model_ref option) =
  match model with
  | None -> None
  | Some ({ variant = Some _; _ } as ref) -> Some ref
  | Some ref -> (
      match Models_catalog.find_model env.catalog ref.providerID ref.id with
      | None -> Some ref
      | Some info ->
          let pick =
            List.find_opt
              (fun id ->
                List.exists
                  (fun (variant : Models_catalog.variant) -> variant.id = id)
                  info.variants)
              [ "low"; "minimal"; "none" ]
          in
          Some
            (match pick with
             | Some variant -> { ref with variant = Some variant }
             | None -> ref))

let llm_turn env (input : CE.llm_input) =
  let parent = Session_store.get env.store env.parent_id in
  let model =
    match input.model with
    | Some model -> (
        match Model_ref.parse model with
        | Ok ref -> Ok (Some (Tool_task.Subagent.model_ref_of_agent ref))
        | Error message -> fail message)
    | None -> Ok (Option.bind parent (fun session -> session.Session.model))
  in
  match model with
  | Error _ as error -> error
  | Ok model ->
      let model = low_variant env model in
      (match input.output with
       | None ->
           env.generate ~model ~system:input.system ~prompt:input.prompt
             ~output:None
       | Some output ->
           let rec attempt issues remaining =
             let prompt =
               match issues with
               | None -> input.prompt
               | Some issues ->
                   Printf.sprintf
                     "%s\n\nYour previous answer did not match the \
                      required schema:\n%s\nAnswer again, fixing these."
                     input.prompt issues
             in
             match
               env.generate ~model ~system:input.system ~prompt
                 ~output:(Some output)
             with
             | Error _ as error -> error
             | Ok value -> (
                 match CE.check_output output value with
                 | Ok value -> Ok value
                 | Error issues ->
                     if remaining > 1 then attempt (Some issues) (remaining - 1)
                     else
                       fail
                         (Printf.sprintf
                            "llm() did not return a value that matches the \
                             schema after %d attempts:\n%s"
                            llm_attempts issues))
           in
           attempt None llm_attempts)

let ops env : CE.agents_ops =
  {
    agent_turn = agent_turn env;
    llm_turn = llm_turn env;
    start_worker = start_worker env;
  }

(* agent() as a durable call (agents.ts Host.durableFn): start
   creates the child session and returns its AgentData
   ({childSessionID}); wait reconnects to that child for the result
   (again after a resume, without re-adding the framed prompt);
   cancel only runs when the run is aborted for real. *)
let agent_durable env : CE.agent_durable =
  let diagnostic_of (error : CE.call_error) =
    CE.diagnostic "ToolFailure" error.message
  in
  let parse args =
    match CE.agent_input_of_args args with
    | Ok input -> Ok input
    | Error message -> Error (CE.diagnostic "ToolFailure" message)
  in
  let result_of child (input : CE.agent_input) =
    match assistant_error child with
    | Some error -> Some (Error error)
    | None -> (
        match input.output with
        | None ->
            let text =
              match last_assistant child with
              | Some message -> Message.text_of message
              | None -> ""
            in
            if text = "" then None else Some (Ok (Message.String text))
        | Some output -> (
            match recorded_output child output with
            | Some value -> Some (Ok value)
            | None -> None))
  in
  {
    agent_start =
      (fun args ->
        match parse args with
        | Error _ as error -> error
        | Ok input -> (
            match prepare env ~agent:input.agent ~model:input.model with
            | Error error -> Error (diagnostic_of error)
            | Ok (parent, info, model) -> (
                match
                  create_child env parent info model
                    ~title:
                      (Option.value input.label
                         ~default:(title_of input.prompt))
                    ~kind:"agent" ?output:input.output ()
                with
                | Error error -> Error (diagnostic_of error)
                | Ok child ->
                    Ok
                      (Message.Object
                         [ ("childSessionID", Message.String child.id) ]))));
    agent_wait =
      (fun data args ->
        match parse args with
        | Error _ as error -> error
        | Ok input -> (
            let child_id =
              match data with
              | Message.Object fields -> (
                  match List.assoc_opt "childSessionID" fields with
                  | Some (Message.String id) -> Some id
                  | _ -> None)
              | _ -> None
            in
            match
              Option.bind child_id (Session_store.get env.store)
            with
            | None ->
                Error
                  (CE.diagnostic "ToolFailure"
                     ("Session not found: "
                     ^ Option.value child_id ~default:""))
            | Some child ->
                let framed = frame input.prompt (input.output <> None) in
                let already_prompted =
                  Session.history child
                  |> List.exists (fun message ->
                         Message.text_of message = framed)
                in
                let rec attempt remaining =
                  let result =
                    if already_prompted then
                      match result_of child input with
                      | Some result -> result
                      | None ->
                          (* Resume the child's turn without re-adding
                             the framed prompt. *)
                          (match env.run_turn child with
                          | Error error -> Error error
                          | Ok () -> (
                              env.persist child;
                              match result_of child input with
                              | Some result -> result
                              | None -> (
                                  match input.output with
                                  | Some _output ->
                                      ignore
                                        (Session.add_message child
                                           (Message.user reminder_prompt));
                                      (match env.run_turn child with
                                      | Error error -> Error error
                                      | Ok () -> (
                                          env.persist child;
                                          match result_of child input with
                                          | Some result -> result
                                          | None ->
                                              Error (schema_miss child)))
                                  | None -> Ok (Message.String ""))))
                    else
                      drain env child ~text:framed ~output:input.output
                  in
                  match result with
                  | Ok _ ->
                      close_child env child ~kind:"agent";
                      result
                  | Error error when error.limit ->
                      close_child env child ~kind:"agent";
                      result
                  | Error _ when remaining > 0 -> attempt (remaining - 1)
                  | Error _ -> result
                in
                (match attempt input.retries with
                | Ok value -> Ok value
                | Error error -> Error (diagnostic_of error))));
    agent_cancel =
      (fun data ->
        match data with
        | Message.Object fields -> (
            match List.assoc_opt "childSessionID" fields with
            | Some (Message.String id) -> (
                match Session_store.get env.store id with
                | Some child -> close_child env child ~kind:"agent"
                | None -> stop_marked env.stop id)
            | _ -> ())
        | _ -> ());
  }

let handler env = CE.agents_handler_of_ops (ops env)

(* ---------- job notice delivery (codemode/job.ts deliver) ---------- *)

(* Admit the synthetic notice (idempotent on the notice ID) and resume
   the session, unless it is a worker (resume: false) or torn down.
   Returns true when a notice was admitted. *)
let deliver_notice ~store ~persist ~resume ~session_id ~job_id ~status
    ?output ?error () =
  match Session_store.get store session_id with
  | None -> false
  | Some session ->
      if is_closed_worker session || is_stopping session_id then false
      else
        let id = CE.notice_id job_id in
        let already =
          Session.history session
          |> List.exists (fun message -> Message.id message = id)
        in
        if already then false
        else
          let description, text, metadata =
            CE.notice ~id:job_id ~status ?output ?error ()
          in
          let metadata =
            match metadata with
            | Message.Object fields -> Some fields
            | _ -> None
          in
          let message =
            Message.Synthetic
              {
                base = { Message.id; metadata; time_created = Message.now_ms () };
                text;
                description = Some description;
              }
          in
          ignore (Session.add_message session message);
          persist session;
          if not (is_worker_session session || is_open_worker session_id)
          then resume session;
          true
