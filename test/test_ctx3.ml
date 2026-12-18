open Ocaml_opencode_lib

(* Context-assembly matrix: internal requests and history windows
   must not cross sessions, drop the newest prompt, or duplicate
   it. Each block simulates one scenario from the audit. *)

let contains haystack needle =
  let n = String.length needle and h = String.length haystack in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let count_occurrences haystack needle =
  let n = String.length needle and h = String.length haystack in
  let rec go i acc =
    if i + n > h then acc
    else if String.sub haystack i n = needle then go (i + n) (acc + 1)
    else go (i + 1) acc
  in
  go 0 0

let texts history = List.map Message.text_of history

let joined history = String.concat "\n" (texts history)

let model : Message.model_ref =
  { id = "m1"; providerID = "prov"; variant = None }

let completed_compaction ?metadata summary =
  Message.Compaction
    {
      base = Message.base ();
      reason = "auto";
      status =
        Message.Compaction_completed
          {
            model = Some model;
            credentialID = None;
            native_messages = None;
            native_extra = [];
            summary;
            cost = None;
            tokens = None;
          };
    }
  |> fun message ->
  match (message, metadata) with
  | Message.Compaction c, Some metadata ->
      Message.Compaction
        { c with base = { c.base with metadata = Some metadata } }
  | message, _ -> message

let request ?(system = []) ?(model = model) history :
    Session_runner.request =
  {
    session_id = "ses_ctx3";
    agent = Agent.default_info "build";
    model;
    step = 1;
    attempt = 1;
    last_step = false;
    system;
    history;
  }

let () =
  (* --- compaction window: summary + kept tail + new prompt,
     old conversation gone, new prompt exactly once --- *)
  let old_user = Message.user "OLD-TASK evaluate the codebase" in
  let recent = Message.user "recent question" in
  let history =
    [
      old_user;
      Message.assistant_text ~agent:"build" ~model "OLD-ANSWER assessment";
      recent;
      completed_compaction
        ~metadata:[ ("keepID", Message.String (Message.id recent)) ]
        "SUMMARY-TEXT";
      Message.user "NEW-QUESTION what model are you";
    ]
  in
  let window = Compaction.window_history history in
  let window_text = joined window in
  assert (contains window_text "SUMMARY-TEXT");
  assert (contains window_text "recent question");
  assert (count_occurrences window_text "NEW-QUESTION" = 1);
  assert (not (contains window_text "OLD-TASK"));
  assert (not (contains window_text "OLD-ANSWER"));
  (* running/failed compaction carries no window: history intact *)
  let running =
    Message.Compaction
      {
        base = Message.base ();
        reason = "manual";
        status = Message.Compaction_running { summary = "" };
      }
  in
  let window =
    Compaction.window_history
      [ Message.user "q1"; running; Message.user "q2" ]
  in
  assert (texts window = [ "q1"; "q2" ]);

  (* --- split keeps the latest prompt verbatim even over budget --- *)
  let giant = Message.user (String.make 40000 'g') in
  let entries =
    Compaction.entries_of_history
      [
        Message.user "old task";
        Message.assistant_text ~agent:"build" ~model "old answer";
        giant;
      ]
  in
  (match Compaction.split_conversation entries 100 with
   | Some split ->
       assert (split.keep_id = Some (Message.id giant));
       assert (contains split.kept_text "gggg")
   | None -> assert false);
  let retained = Compaction.recent_user_messages entries 100 in
  assert (
    List.exists
      (fun entry -> Compaction.entry_id entry = Message.id giant)
      retained);

  (* --- goal reminder: after the checkpoint, objective once;
     kickoff synthetic counts as visible --- *)
  let store = Hashtbl.create 8 in
  let ops : Goal_wire.ops =
    {
      storage =
        {
          get = (fun k -> Hashtbl.find_opt store k);
          set = (fun k v -> Hashtbl.replace store k v);
          remove = (fun k -> Hashtbl.remove store k);
          scan = (fun _ -> []);
        };
      emit_changed = (fun ~session_id:_ _ -> ());
      synthetic =
        (fun ~session_id:_ ~text:_ ~description:_ ~metadata:_ ~delivery:_ ->
          ());
      prompt =
        (fun ~session_id:_ ~input:_ ~text:_ ~metadata:_ -> ());
      generate = (fun ~session_id:_ ~prompt:_ -> Ok "{}");
      compact = (fun ~session_id:_ -> ());
      get_session = (fun _ -> None);
      update_title = (fun ~session_id:_ ~title:_ -> ());
      history = (fun ~session_id:_ -> []);
      now_ms = (fun () -> 1000.);
      new_id = (fun () -> "goal-ctx3");
      boot = "boot-ctx3";
      arm_timer = (fun ~session_id:_ ~delay_ms:_ _ -> ());
      disarm_timer = (fun ~session_id:_ -> ());
      has_timer = (fun ~session_id:_ -> false);
      log_warning = (fun _ -> ());
    }
  in
  let goal = Goal_wire.create ops in
  let input : Goal_wire.prompt_input =
    {
      text = "Ship the widget";
      files = [];
      agents = [];
      skills = [];
      delivery = Steer;
    }
  in
  assert (Goal_wire.execute goal ~session_id:"ses_g" input = Ok ());
  (* kickoff synthetic visible: no duplicate reminder *)
  let kickoff_history =
    [
      Message.synthetic (Goal.kickoff "Ship the widget");
      Message.assistant_text ~agent:"build" ~model "working";
      Message.user "status?";
    ]
  in
  assert (
    Goal_wire.context goal ~session_id:"ses_g" kickoff_history
    = kickoff_history);
  (* after compaction the objective is gone from the window, so
     exactly one reminder is inserted after the checkpoint *)
  let compacted_history =
    [
      Message.synthetic (Goal.kickoff "Ship the widget");
      Message.assistant_text ~agent:"build" ~model "working";
      completed_compaction "checkpoint summary";
      Message.user "continue please";
    ]
  in
  let windowed = Compaction.window_history compacted_history in
  let with_reminder =
    Goal_wire.context goal ~session_id:"ses_g" windowed
  in
  let reminder_text = joined with_reminder in
  assert (count_occurrences reminder_text "Ship the widget" = 1);
  assert (contains reminder_text "checkpoint summary");
  assert (count_occurrences reminder_text "continue please" = 1);
  (* another session's goal does not leak *)
  let other =
    Goal_wire.context goal ~session_id:"ses_other" windowed
  in
  assert (other = windowed);
  (* deleted session drops its goal *)
  Goal_wire.notify_deleted "ses_g";
  assert (Goal_wire.rpc_get goal "ses_g" = None);

  (* --- child session: inherits project/location, history is
     its own; parent history does not leak in --- *)
  let sessions = Session_store.create_store () in
  let parent =
    Session.create_new ~projectID:"proj-a"
      ~location:
        { Session.directory = "/tmp/proj-a"; workspaceID = None }
      ()
  in
  ignore (Session_store.put sessions parent);
  Session.add_user parent "parent secret task";
  let child =
    match
      Session_store.create sessions ~parentID:parent.Session.id
        ~agent:"general" ()
    with
    | Ok child -> child
    | Error _ -> assert false
  in
  assert (child.Session.projectID = "proj-a");
  assert (child.Session.location.directory = "/tmp/proj-a");
  assert (Session.history child = []);
  Session.add_user child "child prompt";
  assert (texts (Session.history parent) = [ "parent secret task" ]);
  assert (texts (Session.history child) = [ "child prompt" ]);

  (* --- background notice: admitted once, to its own session --- *)
  let resumed = ref [] in
  let notice () =
    Codemode_agents_wire.deliver_notice ~store:sessions
      ~persist:(fun _ -> ())
      ~resume:(fun session -> resumed := session.Session.id :: !resumed)
      ~session_id:parent.Session.id ~job_id:"job-ctx3"
      ~status:"completed" ~output:"child result text" ()
  in
  assert (notice ());
  assert (not (notice ()));
  assert (!resumed = [ parent.Session.id ]);
  assert (
    count_occurrences (joined (Session.history parent)) "child result text"
    = 1);
  assert (
    not
      (contains (joined (Session.history child)) "child result text"));

  (* --- drain coalescing: second turn for a busy session does
     not start a parallel drain --- *)
  assert (Session_execution.begin_drain "ses_busy");
  assert (not (Session_execution.begin_drain "ses_busy"));
  (* wake-registered drain is adopted by the turn thread *)
  assert (Session_execution.claim_drain "ses_busy" = Adopted);
  (* same thread re-entry, other thread busy *)
  assert (Session_execution.claim_drain "ses_busy" = Reentry);
  let busy = ref None in
  let thread =
    Thread.create
      (fun () -> busy := Some (Session_execution.claim_drain "ses_busy"))
      ()
  in
  Thread.join thread;
  assert (!busy = Some Session_execution.Busy);
  Session_execution.finish_drain "ses_busy";
  assert (not (Session_execution.is_active "ses_busy"));
  assert (Session_execution.claim_drain "ses_busy" = Owned);
  Session_execution.finish_drain "ses_busy";

  (* --- fork keeps project/location and its own history spine --- *)
  let forked =
    match
      Run_cmd.resolve_target sessions
        {
          Run_cmd.default_options with
          session = Some parent.Session.id;
          fork = true;
        }
        ~directory:"/tmp/proj-a" ~explicit_model:None
    with
    | Ok target -> target.Run_cmd.session
    | Error _ -> assert false
  in
  assert (forked.Session.id <> parent.Session.id);
  assert (forked.Session.projectID = "proj-a");
  assert (forked.Session.location.directory = "/tmp/proj-a");
  Session.add_user forked "fork-only prompt";
  assert (
    not (contains (joined (Session.history parent)) "fork-only prompt"));
  assert (contains (joined (Session.history forked)) "parent secret task");

  (* --- tool call/result order and attribution in lowering --- *)
  let tool_assistant =
    Message.assistant ~agent:"build" ~model
      [
        Message.Text { text = "checking"; native = None };
        Message.Tool
          {
            id = "call-1";
            name = "read";
            executed = None;
            native = None;
            state =
              Message.Completed
                {
                  input = [ ("path", Message.String "a.txt") ];
                  content = [ Message.ToolText { text = "FILE-CONTENT" } ];
                  metadata = None;
                };
            time_created = 1L;
            time_ran = Some 2L;
            time_completed = Some 3L;
          };
      ]
  in
  let messages =
    Runner_provider.openai_messages
      (request
         [
           Message.user "read a.txt";
           tool_assistant;
           Message.user "now summarize";
         ])
  in
  let body =
    Provider_openai.body
      (Provider_openai.default_request ~provider:"prov" ~model:"m1"
         messages)
    |> Provider_openai.json_to_string
  in
  assert (contains body "call-1");
  assert (contains body "FILE-CONTENT");
  assert (count_occurrences body "FILE-CONTENT" = 1);
  (* async fold: running + final same id -> one call, one result *)
  let running_assistant =
    Message.assistant ~agent:"build" ~model
      [
        Message.Tool
          {
            id = "call-1";
            name = "read";
            executed = None;
            native = None;
            state =
              Message.Running
                { input = []; metadata = []; data = None };
            time_created = 1L;
            time_ran = Some 2L;
            time_completed = None;
          };
      ]
  in
  let messages =
    Runner_provider.openai_messages
      (request [ Message.user "go"; running_assistant; tool_assistant ])
  in
  let body =
    Provider_openai.body
      (Provider_openai.default_request ~provider:"prov" ~model:"m1"
         messages)
    |> Provider_openai.json_to_string
  in
  assert (count_occurrences body "\"tool_call_id\":\"call-1\"" = 1);

  (* --- model switch: foreign/unsigned reasoning is not replayed
     as Anthropic thinking; same-provider signed is --- *)
  let reasoning_assistant ~provider ~signature =
    Message.assistant ~agent:"build"
      ~model:{ id = "x"; providerID = provider; variant = None }
      [
        Message.Reasoning
          {
            text = "SECRET-CHAIN";
            native =
              Option.map
                (fun signature ->
                  [ ("signature", Message.String signature) ])
                signature;
            time_created = None;
            time_completed = None;
          };
        Message.Text { text = "visible answer"; native = None };
      ]
  in
  let anthropic_model : Message.model_ref =
    { id = "claude-x"; providerID = "anthropic"; variant = None }
  in
  let body_of history =
    Runner_provider.anthropic_messages
      (request ~model:anthropic_model history)
    |> Provider_anthropic.default_request ~provider:"anthropic"
         ~model:"claude-x"
    |> Provider_anthropic.body
    |> Provider_openai.json_to_string
  in
  let foreign =
    body_of
      [
        Message.user "q";
        reasoning_assistant ~provider:"openai" ~signature:(Some "sig-o");
        Message.user "next";
      ]
  in
  assert (not (contains foreign "SECRET-CHAIN"));
  assert (contains foreign "visible answer");
  let unsigned =
    body_of
      [
        Message.user "q";
        reasoning_assistant ~provider:"anthropic" ~signature:None;
        Message.user "next";
      ]
  in
  assert (not (contains unsigned "SECRET-CHAIN"));
  let signed =
    body_of
      [
        Message.user "q";
        reasoning_assistant ~provider:"anthropic"
          ~signature:(Some "sig-a");
        Message.user "next";
      ]
  in
  assert (contains signed "SECRET-CHAIN");
  assert (contains signed "sig-a");

  (* --- empty history / system only: first question intact --- *)
  let messages =
    Runner_provider.openai_messages
      (request ~system:[ "SYS-PROMPT" ] [ Message.user "first?" ])
  in
  let body =
    Provider_openai.body
      (Provider_openai.default_request ~provider:"prov" ~model:"m1"
         messages)
    |> Provider_openai.json_to_string
  in
  assert (contains body "SYS-PROMPT");
  assert (count_occurrences body "first?" = 1);

  (* --- output cap is per-request, not a global --- *)
  assert (
    Runner_provider.apply_output_cap ~cap:(Some 100) (Some 5000)
    = Some 100);
  assert (
    Runner_provider.apply_output_cap ~cap:None (Some 5000) = Some 5000);

  (* --- over-long tool output truncates with marker, head kept --- *)
  let dir = Filename.temp_file "ctx3" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let tool_output = Tool_output.create ~data:dir () in
  let big_text =
    "HEAD-LINE\n" ^ String.make 200_000 'x' ^ "\nTAIL-LINE"
  in
  let truncated =
    Tool_output.truncate tool_output
      { Tool_output.content = [ Tool_output.Text big_text ]; metadata = [] }
  in
  let shown =
    truncated.Tool_output.content
    |> List.filter_map (function
         | Tool_output.Text text -> Some text
         | Tool_output.File _ -> None)
    |> String.concat "\n"
  in
  assert (contains shown "HEAD-LINE");
  assert (contains shown "full output saved to");
  assert (not (contains shown "TAIL-LINE"));
  assert (String.length shown < String.length big_text);

  (* --- compaction settle identity: session replaced during the
     summary -> checkpoint is not written into either object --- *)
  let store2 = Session_store.create_store () in
  let deep = Session_deep.make_state () in
  let victim =
    Session.create_new ~agent:"build" ~model ()
  in
  ignore (Session_store.put store2 victim);
  Session.add_user victim "first task";
  Session.add_assistant victim "working";
  Session.add_user victim "second task";
  let replacement = Session.create victim.Session.id in
  Session.add_user replacement "replacement history";
  let ops =
    Compaction_exec.default_ops
      ~summarize:(fun ~session_id:_ ~messages:_ ->
        ignore (Session_store.put store2 replacement);
        Ok
          {
            Compaction_exec.text = "## Objective\n- x";
            usage = None;
          })
  in
  let exec = Compaction_exec.create ~deep ~store:store2 ~ops in
  ignore
    (Compaction_exec.compact exec ~session_id:victim.Session.id
       ~id:"msg_ctx3_compact" ());
  assert (texts (Session.history replacement) = [ "replacement history" ]);
  assert (
    not
      (List.exists
         (function
           | Message.Compaction
               { status = Message.Compaction_completed _; _ } ->
               true
           | _ -> false)
         (Session.history victim)));

  (* --- /goal submits through the transport (kickoff drives a
     turn), it is not a bare command --- *)
  let tui =
    Tui.create ~agent:"build" ~model:"m1" ~provider:"prov"
      ~directory:"/tmp" ~color_enabled:false
      (Session.create_new ())
  in
  let state = Tui_app.create ~width:120 ~height:40 tui in
  let _state, action = Tui_app.submit_prompt state "/goal ship it" in
  assert (action = Tui_app.Submit "/goal ship it");

  (* --- inbox promote: background notice lands in history
     exactly once, inbox drains, other session untouched --- *)
  let deep3 = Session_deep.make_state () in
  let parent3 = Session.create_new () in
  ignore (Session.add_message parent3 (Message.user "parent question"));
  ignore
    (Session_deep.admit deep3 ~session_id:parent3.Session.id
       ~id:"msg_ctx3_notice" ~kind:"synthetic"
       ~payload:
         (Json.Object
            [
              ( "text",
                Json.String
                  "<background-result>child answer</background-result>"
              );
            ])
       ~delivery:"steer" ~admitted_after:1);
  assert (Session_deep.promote_inbox deep3 parent3 = 1);
  assert (Session_deep.inbox_list deep3 parent3.Session.id = []);
  assert (Session_deep.promote_inbox deep3 parent3 = 0);
  assert (
    count_occurrences (joined (Session.history parent3)) "child answer"
    = 1);
  (* compaction control stays queued for its boundary *)
  ignore
    (Session_deep.admit deep3 ~session_id:parent3.Session.id
       ~id:"msg_ctx3_compact_ctl" ~kind:"compaction"
       ~payload:(Json.Object []) ~delivery:"steer" ~admitted_after:2);
  assert (Session_deep.promote_inbox deep3 parent3 = 0);
  assert (List.length (Session_deep.inbox_list deep3 parent3.Session.id) = 1);

  (* --- truncated:false does not bypass the output bound --- *)
  let out = Tool_output.create ~data:"/tmp" () in
  Tool_output.transform out
    (Tool_output.configure ~max_lines:1 ~max_bytes:10);
  let bounded =
    Tool_output.truncate out
      {
        Tool_output.content = [ Tool_output.Text (String.make 100 'x') ];
        metadata = [ ("truncated", Json.Bool false) ];
      }
  in
  assert (
    List.assoc_opt "truncated" bounded.Tool_output.metadata
    = Some (Json.Bool true));

  (* --- foreign reasoning signature does not replay to Gemini --- *)
  let foreign =
    Message.assistant ~agent:"build"
      ~model:
        { Message.id = "claude"; providerID = "anthropic"; variant = None }
      [
        Message.Reasoning
          {
            text = "secret chain";
            native =
              Some [ ("signature", Message.String "foreign-sig") ];
            time_created = None;
            time_completed = None;
          };
        Message.Text { text = "hi"; native = None };
      ]
  in
  let gemini_req : Session_runner.request =
    {
      session_id = "s";
      agent = Agent.default_info "build";
      model =
        { Message.id = "g"; providerID = "google"; variant = None };
      step = 1;
      attempt = 1;
      last_step = false;
      system = [];
      history = [ foreign ];
    }
  in
  let gemini_dump =
    Runner_routing.gemini_messages gemini_req
    |> List.map (fun message ->
           match message with
           | Provider_gemini.Assistant
               { reasoning; reasoning_signature; text; _ } ->
               text ^ "|"
               ^ Option.value reasoning ~default:""
               ^ "|"
               ^ Option.value reasoning_signature ~default:""
           | _ -> "")
    |> String.concat "\n"
  in
  assert (not (contains gemini_dump "foreign-sig"));
  assert (not (contains gemini_dump "secret chain"));
  assert (contains gemini_dump "hi");

  print_endline "test_ctx3 ok"
