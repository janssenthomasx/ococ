open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let allow _ = true
let deny _ = false

let () =
  (* Identities: codemode false for all three. *)
  assert (Tool_task.Subagent.name = "subagent");
  assert (Tool_task.Subagent.id = "opencode.tool.subagent");
  assert (not Tool_task.Subagent.codemode);
  assert (Tool_task.Question.name = "question");
  assert (Tool_task.Question.id = "opencode.tool.question");
  assert (not Tool_task.Question.codemode);
  assert (Tool_task.Todo.name = "todowrite");
  assert (Tool_task.Todo.id = "opencode.tool.todo");
  assert (not Tool_task.Todo.codemode);
  assert (Tool_task.Subagent.default_depth_limit = 2);

  (* Descriptions switch on wait/join exactly as the original. *)
  let desc = Tool_task.Subagent.description () in
  assert (contains desc "each time the child goes idle");
  assert (contains desc "briefly tell the user what you launched");
  let desc_wait = Tool_task.Subagent.description ~wait:true ~join:true () in
  assert (contains desc_wait "when the child goes idle.");
  assert (contains desc_wait "call `wait`");
  let bg = Tool_task.Subagent.background_result "ses_x" in
  assert (bg.status = "running" && bg.session_id = "ses_x");
  assert (contains bg.output "again after each later round of work");
  assert (contains bg.output "DO NOT sleep, poll");
  let bg_join =
    Tool_task.Subagent.background_result ~wait:true ~join:true "ses_x"
  in
  assert (contains bg_join.output "when it goes idle.");
  assert (contains bg_join.output "call `wait`");

  (* Registry: builtins plus a denied and a hidden subagent. *)
  let home = "/home/test" in
  let builtins = Agent.builtins ~home () in
  let extra =
    [
      {
        (Agent.default_info "zeta") with
        mode = Agent.Subagent;
        description = Some "Zeta agent";
      };
      { (Agent.default_info "secret") with mode = Agent.Subagent; hidden = true };
      { (Agent.default_info "blocked") with mode = Agent.Subagent };
    ]
  in
  let registry = Agent.registry_of (builtins @ extra) in
  let build = Option.get (Agent.get registry "build") in
  let selected =
    {
      build with
      permissions =
        build.permissions
        @ [ { Permission.action = "subagent"; resource = "blocked"; effect = Permission.Deny } ];
    }
  in
  let with_available =
    Tool_task.Subagent.available_description ~registry ~selected desc
  in
  assert (contains with_available "Available subagents:");
  assert (contains with_available "- explore:");
  assert (contains with_available "- general:");
  assert (contains with_available "- zeta: Zeta agent");
  assert (not (contains with_available "secret"));
  assert (not (contains with_available "blocked"));
  assert (not (contains with_available "- build:"));
  (* Sorted by id: explore before general before zeta. *)
  let index_of needle =
    let rec go i =
      if i + String.length needle > String.length with_available then -1
      else if String.sub with_available i (String.length needle) = needle
      then i
      else go (i + 1)
    in
    go 0
  in
  assert (index_of "- explore:" < index_of "- general:");
  assert (index_of "- general:" < index_of "- zeta:");

  (* Child creation semantics. *)
  let store = Session_store.create_store () in
  let parent_model : Message.model_ref =
    { id = "gpt-x"; providerID = "openai"; variant = Some "persistent" }
  in
  let parent =
    match
      Session_store.create store ~agent:"build" ~model:parent_model
        ~title:"parent" ()
    with
    | Ok session -> session
    | Error _ -> assert false
  in
  let admissions = ref [] in
  let jobs = ref [] in
  let progress = ref [] in
  let run ?authorize:(auth = allow) ?is_running input =
    Tool_task.Subagent.execute ~store ~agents:registry ~authorize:auth
      ~parent_session_id:parent.id
      ~admit:(fun admission ->
        admissions := admission :: !admissions;
        Ok ())
      ~start_job:(fun recovery -> jobs := recovery :: !jobs)
      ~on_progress:(fun id -> progress := id :: !progress)
      ?is_running input
  in
  let input : Tool_task.Subagent.input =
    {
      agent = "explore";
      description = "find the thing";
      prompt = "search the codebase";
      model = None;
      session_id = None;
    }
  in
  let child_id =
    match run input with
    | Ok result ->
        assert (result.output.status = "running");
        assert (result.content = result.output.output);
        result.output.session_id
    | Error message -> failwith message
  in
  let child = Option.get (Session_store.get store child_id) in
  assert (child.parentID = Some parent.id);
  assert (child.title = Some "find the thing");
  assert (child.agent = Some "explore");
  (* Persistent reasoning is not inherited. *)
  assert (
    child.model
    = Some { Message.id = "gpt-x"; providerID = "openai"; variant = None });
  (match !admissions with
  | [ admission ] ->
      assert (admission.session_id = child_id);
      assert (
        admission.text
        = "You are a subagent spawned by another session.\nsearch the codebase");
      assert (admission.resume = Some false)
  | _ -> assert false);
  (match !jobs with
  | [ recovery ] ->
      assert (recovery.parent_session_id = parent.id);
      assert (recovery.child_session_id = child_id);
      assert (recovery.agent = "Explore");
      assert (recovery.description = "find the thing")
  | _ -> assert false);
  assert (!progress = [ child_id ]);
  (* The admitted prompt lands as the child's user message. *)
  (match Session.history child with
  | [ Message.User { text; _ } ] ->
      assert (contains text "You are a subagent spawned by another session.")
  | _ -> assert false);

  (* Errors: unknown agent, primary agent, denied, missing parent. *)
  (match run { input with agent = "nope" } with
  | Error message -> assert (message = "Unknown agent: nope")
  | Ok _ -> assert false);
  (match run { input with agent = "build" } with
  | Error message ->
      assert (message = "Agent build cannot run as a subagent")
  | Ok _ -> assert false);
  (match run ~authorize:deny input with
  | Error message -> assert (message = "Subagent denied: explore")
  | Ok _ -> assert false);
  (match
     Tool_task.Subagent.execute ~store ~agents:registry ~authorize:allow
       ~parent_session_id:"ses_missing" input
   with
  | Error message ->
      assert (message = "Parent session not found: ses_missing")
  | Ok _ -> assert false);

  (* Depth limit: parent -> child -> grandchild hits the default 2. *)
  let grandchild_input = { input with agent = "general" } in
  let grandchild_id =
    match
      Tool_task.Subagent.execute ~store ~agents:registry ~authorize:allow
        ~parent_session_id:child_id grandchild_input
    with
    | Ok result -> result.output.session_id
    | Error message -> failwith message
  in
  (match
     Tool_task.Subagent.execute ~store ~agents:registry ~authorize:allow
       ~parent_session_id:grandchild_id grandchild_input
   with
  | Error message ->
      assert (
        message
        = "Subagent depth limit reached (2). Increase \
           \"experimental.subagent_depth\" to allow nested subagents.")
  | Ok _ -> assert false);

  (* Follow-up: same child, agent switch, explicit model wins. *)
  admissions := [];
  (match
     run
       {
         agent = "general";
         description = "follow up";
         prompt = "more work";
         model = Some "anthropic/claude-x#high";
         session_id = Some child_id;
       }
   with
  | Ok result -> assert (result.output.session_id = child_id)
  | Error message -> failwith message);
  assert (child.agent = Some "general");
  assert (
    child.model
    = Some
        { Message.id = "claude-x"; providerID = "anthropic"; variant = Some "high" });
  (match !admissions with
  | [ admission ] ->
      assert (admission.text = "more work");
      assert (admission.resume = Some false)
  | _ -> assert false);
  (* Running child: follow-up joins, no resume:false. *)
  admissions := [];
  (match
     run ~is_running:(fun id -> id = child_id)
       { input with agent = "general"; session_id = Some child_id }
   with
  | Ok _ -> ()
  | Error message -> failwith message);
  (match !admissions with
  | [ admission ] -> assert (admission.resume = None)
  | _ -> assert false);
  (* Not a child / not found. *)
  (match run { input with session_id = Some parent.id } with
  | Error message ->
      assert (
        message
        = Printf.sprintf "Session %s is not a child of the current session"
            parent.id)
  | Ok _ -> assert false);
  (match run { input with session_id = Some "ses_nope" } with
  | Error message ->
      assert (message = "Subagent session not found: ses_nope")
  | Ok _ -> assert false);
  (* Empty model/sessionID are normalized away. *)
  (match
     Tool_task.Subagent.input_of_json
       (Json.Object
          [
            ("agent", Json.String "explore");
            ("description", Json.String "d");
            ("prompt", Json.String "p");
            ("model", Json.String "");
            ("sessionID", Json.String "");
          ])
   with
  | Ok decoded -> assert (decoded.model = None && decoded.session_id = None)
  | Error message -> failwith message);

  (* Question: permission, form shape, answers, cancellation. *)
  let qinput : Tool_task.Question.input =
    {
      questions =
        [
          {
            question = "Which color?";
            header = "Color";
            options =
              [
                { label = "Red (Recommended)"; description = "warm" };
                { label = "Blue"; description = "cool" };
              ];
            multiple = None;
          };
          {
            question = "Which toppings?";
            header = "Toppings";
            options = [ { label = "Cheese"; description = "classic" } ];
            multiple = Some true;
          };
        ];
    }
  in
  assert (Tool_task.Question.permission_request.action = "question");
  assert (Tool_task.Question.permission_request.resources = [ "*" ]);
  assert (Tool_task.Question.permission_request.save = None);
  let seen_request = ref None in
  let ask state request =
    seen_request := Some request;
    state
  in
  (match
     Tool_task.Question.execute ~authorize:deny
       ~ask:(ask (Tool_task.Question.Answered []))
       ~session_id:parent.id ~call_id:"call_1" qinput
   with
  | Error message -> assert (message = "Permission denied: question")
  | Ok _ -> assert false);
  (match
     Tool_task.Question.execute ~authorize:allow
       ~ask:
         (ask
            (Tool_task.Question.Answered
               [
                 ("q0", Tool_task.Question.Single "Red (Recommended)");
                 ("q1", Tool_task.Question.Multiple [ "Cheese"; "Basil" ]);
               ]))
       ~session_id:parent.id ~message_id:"msg_1" ~call_id:"call_1" qinput
   with
  | Ok result ->
      assert (result.output.answers = [ [ "Red (Recommended)" ]; [ "Cheese"; "Basil" ] ]);
      assert (
        result.content
        = "User has answered your questions: \"Which color?\"=\"Red \
           (Recommended)\", \"Which toppings?\"=\"Cheese, Basil\". You can \
           now continue with the user's answers in mind.")
  | Error message -> failwith message);
  (match !seen_request with
  | Some request ->
      assert (request.title = "Questions");
      assert (request.session_id = parent.id);
      (match request.fields with
      | [ first; second ] ->
          assert (first.key = "q0" && first.type_ = "string" && first.custom);
          assert (first.title = "Color");
          assert (second.key = "q1" && second.type_ = "multiselect")
      | _ -> assert false)
  | None -> assert false);
  (* Unanswered questions render as Unanswered. *)
  assert (
    contains
      (Tool_task.Question.to_model_content qinput.questions [ []; [] ])
      "\"Unanswered\"");
  (* Cancelled with a message is model-facing; without, a defect. *)
  (match
     Tool_task.Question.execute ~authorize:allow
       ~ask:(ask (Tool_task.Question.Cancelled (Some "not now")))
       ~session_id:parent.id ~call_id:"call_1" qinput
   with
  | Error message -> assert (message = "not now")
  | Ok _ -> assert false);
  (match
     Tool_task.Question.execute ~authorize:allow
       ~ask:(ask (Tool_task.Question.Cancelled None))
       ~session_id:parent.id ~call_id:"call_1" qinput
   with
  | exception Tool_task.Question.Cancelled -> ()
  | _ -> assert false);
  assert (
    Tool_task.Question.cancelled_message = "The user dismissed this question");
  (match
     Tool_task.Question.input_of_json
       (Json.Object [ ("questions", Json.Array []) ])
   with
  | Error _ -> ()
  | Ok _ -> assert false);

  (* Todowrite: flag gate, permission, summary, state replacement. *)
  assert (Tool_task.Todo.available ~enabled:true);
  assert (not (Tool_task.Todo.available ~enabled:false));
  assert (Tool_task.Todo.permission_request.action = "todowrite");
  assert (Tool_task.Todo.permission_request.save = Some [ "*" ]);
  assert (Tool_task.Todo.summarize [] = "Todos cleared");
  let todos : Tool_task.Todo.info list =
    [
      { content = "first"; status = Completed };
      { content = "second \"quoted\""; status = In_progress };
      { content = "third"; status = Pending };
      { content = "fourth"; status = Cancelled };
    ]
  in
  assert (
    Tool_task.Todo.summarize todos
    = "Todos updated: 1/4 completed, 1 in progress, 1 pending, 1 cancelled. \
       In progress: \"second \\\"quoted\\\"\"");
  let state = Tool_task.Todo.create_state () in
  (match Tool_task.Todo.execute ~authorize:deny ~state { todos } with
  | Error message -> assert (message = "Unable to update todos")
  | Ok _ -> assert false);
  assert (state.current = []);
  (match Tool_task.Todo.execute ~authorize:allow ~state { todos } with
  | Ok result ->
      assert (result.output.todos = todos);
      assert (result.content = Tool_task.Todo.summarize todos)
  | Error message -> failwith message);
  assert (state.current = todos);
  (match
     Tool_task.Todo.input_of_json
       (Json.Object
          [
            ( "todos",
              Json.Array
                [
                  Json.Object
                    [
                      ("content", Json.String "x");
                      ("status", Json.String "in_progress");
                    ];
                ] );
          ])
   with
  | Ok decoded ->
      assert (
        decoded.todos
        = [ { Tool_task.Todo.content = "x"; status = In_progress } ])
  | Error message -> failwith message);
  (match
     Tool_task.Todo.input_of_json
       (Json.Object
          [
            ( "todos",
              Json.Array
                [
                  Json.Object
                    [
                      ("content", Json.String "x");
                      ("status", Json.String "doing");
                    ];
                ] );
          ])
   with
  | Error _ -> ()
  | Ok _ -> assert false);

  print_endline "test_tool_task ok"
