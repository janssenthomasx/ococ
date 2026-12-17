open Ocaml_opencode_lib

let contains needle haystack =
  let n = String.length needle and len = String.length haystack in
  let rec go i =
    i + n <= len && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let parse_ok args =
  match Run_cmd.parse args with
  | Ok options -> options
  | Error message -> failwith ("parse failed: " ^ message)

let capture () =
  let out = Buffer.create 256 in
  let err = Buffer.create 256 in
  let sink =
    {
      Run_cmd.stdout = Buffer.add_string out;
      stderr = Buffer.add_string err;
      is_tty = false;
    }
  in
  (sink, out, err)

let finish_event =
  Turn.Finish
    {
      finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
      usage = None;
      native = None;
    }

let text_events text =
  [
    Turn.Step_start { index = 0 };
    Turn.Reasoning_start { id = "r1"; native = None };
    Turn.Reasoning_delta { id = "r1"; text = "think"; native = None };
    Turn.Reasoning_end { id = "r1"; text = None; native = None };
    Turn.Text_start { id = "t1"; native = None };
    Turn.Text_delta { id = "t1"; text; native = None };
    Turn.Text_end { id = "t1"; text = None; native = None };
    Turn.Step_finish
      {
        index = 0;
        finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
        usage =
          Some
            {
              Turn.empty_usage with
              nonCachedInputTokens = Some 100.;
              outputTokens = Some 30.;
              reasoningTokens = Some 10.;
              cacheReadInputTokens = Some 20.;
              cost_usd = Some 0.5;
            };
        native = None;
      };
    finish_event;
  ]

let mock events captured request emit =
  captured := Some request;
  List.iter emit events;
  Ok ()

let now () = 1700000000000L

let () =
  (* --- parsing semantics --- *)
  let options = parse_ok [ "hello"; "world" ] in
  assert (options.message = [ "hello"; "world" ]);
  assert (options.format = Run_cmd.Default);
  assert (not options.continue_ && not options.thinking && not options.auto);
  let options =
    parse_ok
      [
        "-c";
        "-s";
        "ses_1";
        "--fork";
        "-m";
        "openai/gpt-5#high";
        "--agent=plan";
        "--format";
        "json";
        "-f";
        "a.txt";
        "--file=b.png";
        "--title";
        "T";
        "--archived";
        "--thinking";
        "--auto";
        "hi";
      ]
  in
  assert (options.continue_ && options.fork && options.archived);
  assert (options.session = Some "ses_1");
  assert (options.model = Some "openai/gpt-5#high");
  assert (options.agent = Some "plan");
  assert (options.format = Run_cmd.Json);
  assert (options.files = [ "a.txt"; "b.png" ]);
  assert (options.title = Some "T" && options.thinking && options.auto);
  assert (options.message = [ "hi" ]);
  (* worktree optional value: bare is unnamed, =name names it, the
     next argument stays part of the message *)
  let options = parse_ok [ "--worktree"; "fix"; "it" ] in
  assert (options.worktree = Some Run_cmd.Unnamed);
  assert (options.message = [ "fix"; "it" ]);
  let options = parse_ok [ "--worktree=feature-x"; "hi" ] in
  assert (options.worktree = Some (Run_cmd.Named "feature-x"));
  let options = parse_ok [ "-w"; "hi" ] in
  assert (options.worktree = Some Run_cmd.Unnamed);
  let options = parse_ok [ "--worktree="; "hi" ] in
  assert (options.worktree = Some Run_cmd.Unnamed);
  (* hidden permission aliases feed auto *)
  assert (parse_ok [ "--yolo"; "hi" ]).auto;
  assert (parse_ok [ "--dangerously-skip-permissions"; "hi" ]).auto;
  (* short inline values and -- terminator *)
  let options = parse_ok [ "-s=ses_2"; "-m=openai/gpt-5"; "--"; "-not-a-flag" ] in
  assert (options.session = Some "ses_2");
  assert (options.message = [ "-not-a-flag" ]);
  (match Run_cmd.parse [ "--format"; "yaml"; "hi" ] with
   | Error message -> assert (contains "\"default\" | \"json\"" message)
   | Ok _ -> failwith "invalid format accepted");
  (match Run_cmd.parse [ "--nope"; "hi" ] with
   | Error message -> assert (message = "\n  Unrecognized flag: --nope in command opencode run")
   | Ok _ -> failwith "unknown flag accepted");
  (* --- validation wording and order (run.ts) --- *)
  (match Run_cmd.validate (parse_ok [ "--fork"; "hi" ]) with
   | Error message ->
       assert (message = "--fork requires --continue or --session")
   | Ok () -> failwith "fork without continue accepted");
  (match Run_cmd.validate (parse_ok [ "--worktree"; "-c"; "hi" ]) with
   | Error message ->
       assert
         (message
          = "--worktree starts a new session and cannot be combined with \
             --continue or --session")
   | Ok () -> failwith "worktree+continue accepted");
  assert (Run_cmd.merge_input (Some "a") (Some "b") = Some "a\nb");
  assert (Run_cmd.merge_input None (Some "b") = Some "b");
  assert (Run_cmd.merge_input (Some "a") None = Some "a");
  (match Run_cmd.prepare_message (parse_ok []) (Some "piped") with
   | Ok message -> assert (message = "piped")
   | Error message -> failwith message);
  (match Run_cmd.prepare_message (parse_ok [ "  " ]) None with
   | Error message -> assert (message = "You must provide a message")
   | Ok _ -> failwith "blank message accepted");
  (* --- title / archived rules --- *)
  let titled = parse_ok [ "--title"; "My title"; "hi" ] in
  assert (Run_cmd.title_update titled ~resume:false ~message:"hi" = Some "My title");
  assert (Run_cmd.title_update titled ~resume:true ~message:"hi" = None);
  let empty_title = parse_ok [ "--title="; "hi" ] in
  let long = String.make 60 'x' in
  assert
    (Run_cmd.title_update empty_title ~resume:false ~message:long
     = Some (String.make 50 'x' ^ "..."));
  assert
    (Run_cmd.title_update empty_title ~resume:false ~message:"short"
     = Some "short");
  let archived = parse_ok [ "--archived"; "hi" ] in
  assert (Run_cmd.archived_update archived ~resume:false);
  assert (not (Run_cmd.archived_update archived ~resume:true));
  let archived_fork = parse_ok [ "--archived"; "--fork"; "-c"; "hi" ] in
  assert (Run_cmd.archived_update archived_fork ~resume:true);
  (* --- file preparation --- *)
  let dir = Filename.temp_file "run-cmd" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let write name content =
    let channel = open_out_bin (Filename.concat dir name) in
    output_string channel content;
    close_out channel
  in
  write "note.txt" "hello file";
  write "img.png" "\137PNG\r\n\026\n";
  (match Run_cmd.prepare_file ~directory:dir "note.txt" with
   | Ok (Run_cmd.Text_file text) ->
       assert (text = "<file name=\"note.txt\">\nhello file\n</file>")
   | _ -> failwith "text file not wrapped");
  (match Run_cmd.prepare_file ~directory:dir "img.png" with
   | Ok (Run_cmd.Attachment { uri; name }) ->
       assert (name = "img.png");
       assert (contains "data:image/png;base64," uri)
   | _ -> failwith "png not attached");
  (match Run_cmd.prepare_file ~directory:dir "missing.txt" with
   | Error message -> assert (message = "File not found: missing.txt")
   | Ok _ -> failwith "missing file accepted");
  (match Run_cmd.prepare_file ~directory:dir "." with
   | Error message -> assert (contains "10 MiB" message)
   | Ok _ -> failwith "directory attached");
  (* --- default format, one mock streaming turn --- *)
  let store = Session_store.create_store () in
  let sink, out, err = capture () in
  let captured = ref None in
  let outcome =
    Run_cmd.execute ~store
      ~transport:(mock (text_events "  Hello there  ") captured)
      ~sink ~directory:dir ~now
      (parse_ok
         [
           "-m";
           "openai/gpt-5";
           "--title";
           "Greeting";
           "--archived";
           "-f";
           "note.txt";
           "-f";
           "img.png";
           "say";
           "hi";
         ])
  in
  assert (outcome.exit_code = 0);
  assert (outcome.title = Some "Greeting" && outcome.archived);
  assert (not outcome.resume);
  assert (Buffer.contents out = "Hello there\n");
  assert (contains "> build · gpt-5" (Buffer.contents err));
  assert (not (contains "Thinking:" (Buffer.contents out)));
  (match !captured with
   | Some request ->
       assert (contains "say hi" request.Run_cmd.message);
       assert (contains "<file name=\"note.txt\">" request.Run_cmd.message);
       assert (List.length request.Run_cmd.files = 1);
       assert (request.Run_cmd.agent = "build")
   | None -> failwith "transport not called");
  let session_id = Option.get outcome.session_id in
  (match Session_store.get store session_id with
   | Some session ->
       assert (session.Session.title = Some "Greeting");
       let history = Session.history session in
       assert (List.length history = 3);
       assert (Message.type_name (List.nth history 2) = "idle")
   | None -> failwith "session not stored");
  (* thinking shown only with --thinking *)
  let store = Session_store.create_store () in
  let sink, out, _err = capture () in
  let outcome =
    Run_cmd.execute ~store
      ~transport:(mock (text_events "answer") (ref None))
      ~sink ~directory:dir ~now (parse_ok [ "--thinking"; "hi" ])
  in
  assert (outcome.exit_code = 0);
  assert (Buffer.contents out = "Thinking: think\nanswer\n");
  (* --- json format event lines --- *)
  let store = Session_store.create_store () in
  let sink, out, err = capture () in
  let events =
    text_events "Hello"
    @ [
        Turn.Tool_call
          {
            id = "call1";
            name = "read";
            namespace = None;
            input = Message.Object [ ("path", Message.String "README.md") ];
            providerExecuted = None;
            native = None;
          };
        Turn.Tool_result
          {
            id = "call1";
            name = "read";
            namespace = None;
            result = Message.String "file body";
            providerExecuted = None;
            native = None;
            metadata = None;
          };
      ]
  in
  (* tool events must precede finish for a realistic turn; rebuild *)
  let events =
    [
      Turn.Step_start { index = 0 };
      Turn.Reasoning_start { id = "r1"; native = None };
      Turn.Reasoning_delta { id = "r1"; text = "think"; native = None };
      Turn.Reasoning_end { id = "r1"; text = None; native = None };
      Turn.Text_start { id = "t1"; native = None };
      Turn.Text_delta { id = "t1"; text = "Hello"; native = None };
      Turn.Text_end { id = "t1"; text = None; native = None };
    ]
    @ List.filter
        (function Turn.Tool_call _ | Turn.Tool_result _ -> true | _ -> false)
        events
    @ [
        Turn.Step_finish
          {
            index = 0;
            finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
            usage =
              Some
                {
                  Turn.empty_usage with
                  nonCachedInputTokens = Some 100.;
                  outputTokens = Some 30.;
                  reasoningTokens = Some 10.;
                  cacheReadInputTokens = Some 20.;
                  cost_usd = Some 0.5;
                };
            native = None;
          };
        finish_event;
      ]
  in
  let outcome =
    Run_cmd.execute ~store ~transport:(mock events (ref None)) ~sink
      ~directory:dir ~now
      (parse_ok [ "--format"; "json"; "--thinking"; "hi" ])
  in
  assert (outcome.exit_code = 0);
  assert (Buffer.contents err = "");
  let lines =
    String.split_on_char '\n' (Buffer.contents out)
    |> List.filter (fun line -> line <> "")
  in
  let types =
    List.map
      (fun line ->
        match Json.parse line with
        | Ok json -> (
            match Json.find "type" json with
            | Some (Json.String type_) -> type_
            | _ -> failwith "json line without type")
        | Error _ -> failwith ("bad json line: " ^ line))
      lines
  in
  assert
    (types
     = [ "step_start"; "reasoning"; "text"; "tool_use"; "step_finish" ]);
  let text_line = List.nth lines 2 in
  assert (contains "\"timestamp\":1700000000000" text_line);
  assert (contains "\"type\":\"text\"" text_line);
  assert (contains "\"text\":\"Hello\"" text_line);
  let tool_line = List.nth lines 3 in
  assert (contains "\"tool\":\"read\"" tool_line);
  assert (contains "\"status\":\"completed\"" tool_line);
  assert (contains "\"output\":\"file body\"" tool_line);
  let step_line = List.nth lines 4 in
  assert (contains "\"reason\":\"stop\"" step_line);
  assert (contains "\"cost\":0.5" step_line);
  assert (contains "\"input\":100" step_line);
  (* reasoning hidden in json too without --thinking *)
  let store = Session_store.create_store () in
  let sink, out, _err = capture () in
  let outcome =
    Run_cmd.execute ~store
      ~transport:(mock (text_events "Hello") (ref None))
      ~sink ~directory:dir ~now (parse_ok [ "--format"; "json"; "hi" ])
  in
  assert (outcome.exit_code = 0);
  assert (not (contains "\"type\":\"reasoning\"" (Buffer.contents out)));
  (* --- continue / session / fork resolution --- *)
  let store = Session_store.create_store () in
  let older =
    Session.create ~title:"older"
      ~location:{ Session.directory = dir; workspaceID = None }
      "ses_old"
  in
  older.Session.time_updated <- 1000L;
  ignore (Session_store.put store older);
  let newer =
    Session.create ~title:"newer"
      ~location:{ Session.directory = dir; workspaceID = None }
      "ses_new"
  in
  newer.Session.time_updated <- 2000L;
  Session.add_user newer "earlier";
  ignore (Session_store.put store newer);
  let sink, _out, _err = capture () in
  let outcome =
    Run_cmd.execute ~store
      ~transport:(mock (text_events "again") (ref None))
      ~sink ~directory:dir ~now
      (parse_ok [ "-c"; "--title"; "Ignored"; "--archived"; "more" ])
  in
  assert (outcome.exit_code = 0 && outcome.resume);
  assert (outcome.session_id = Some "ses_new");
  assert (outcome.title = None && not outcome.archived);
  assert (newer.Session.title = Some "newer");
  (* explicit missing session id is created with that id *)
  let sink, _out, _err = capture () in
  let outcome =
    Run_cmd.execute ~store
      ~transport:(mock (text_events "fresh") (ref None))
      ~sink ~directory:dir ~now (parse_ok [ "-s"; "ses_made"; "hi" ])
  in
  assert (outcome.exit_code = 0 && not outcome.resume);
  assert (outcome.session_id = Some "ses_made");
  assert (Session_store.get store "ses_made" <> None);
  (* fork of a missing session errors, json shape with empty sessionID *)
  let sink, out, _err = capture () in
  let outcome =
    Run_cmd.execute ~store
      ~transport:(mock (text_events "x") (ref None))
      ~sink ~directory:dir ~now
      (parse_ok [ "--format"; "json"; "-s"; "ses_ghost"; "--fork"; "hi" ])
  in
  assert (outcome.exit_code = 1);
  assert (contains "\"type\":\"error\"" (Buffer.contents out));
  assert (contains "\"sessionID\":\"\"" (Buffer.contents out));
  assert (contains "Session not found" (Buffer.contents out));
  (* fork copies history into a new session; archived applies *)
  let sink, _out, _err = capture () in
  let before = Session.count newer in
  let outcome =
    Run_cmd.execute ~store
      ~transport:(mock (text_events "forked") (ref None))
      ~sink ~directory:dir ~now
      (parse_ok [ "-s"; "ses_new"; "--fork"; "--archived"; "branch" ])
  in
  assert (outcome.exit_code = 0 && outcome.resume && outcome.archived);
  assert (outcome.forked_from = Some "ses_new");
  let fork_id = Option.get outcome.session_id in
  assert (fork_id <> "ses_new");
  (match Session_store.get store fork_id with
   | Some forked -> assert (Session.count forked = before + 3)
   | None -> failwith "fork not stored");
  assert (Session.count newer = before);
  (* --- failures: transport error, missing finish, finish error --- *)
  let store = Session_store.create_store () in
  let sink, _out, err = capture () in
  let outcome =
    Run_cmd.execute ~store
      ~transport:(fun _ _ -> Error "provider down")
      ~sink ~directory:dir ~now (parse_ok [ "hi" ])
  in
  assert (outcome.exit_code = 1);
  assert (contains "Error: " (Buffer.contents err));
  assert (contains "provider down" (Buffer.contents err));
  let sink, out, _err = capture () in
  let outcome =
    Run_cmd.execute ~store
      ~transport:(mock [ Turn.Step_start { index = 0 } ] (ref None))
      ~sink ~directory:dir ~now (parse_ok [ "--format"; "json"; "hi" ])
  in
  assert (outcome.exit_code = 1);
  assert
    (contains "The stream ended without a finish event." (Buffer.contents out));
  let sink, _out, err = capture () in
  let outcome =
    Run_cmd.execute ~store
      ~transport:
        (mock
           [
             Turn.Step_start { index = 0 };
             Turn.Finish
               {
                 finish =
                   {
                     Turn.reason = Turn.Error;
                     detail = Some "rate limited";
                     raw = None;
                   };
                 usage = None;
                 native = None;
               };
           ]
           (ref None))
      ~sink ~directory:dir ~now (parse_ok [ "hi" ])
  in
  assert (outcome.exit_code = 1);
  assert (contains "rate limited" (Buffer.contents err));
  (* invalid model reference wording from Model.Ref *)
  let sink, _out, err = capture () in
  let outcome =
    Run_cmd.execute ~store
      ~transport:(mock (text_events "x") (ref None))
      ~sink ~directory:dir ~now (parse_ok [ "-m"; "noslash"; "hi" ])
  in
  assert (outcome.exit_code = 1);
  assert (contains "Invalid model reference: noslash" (Buffer.contents err));
  print_endline "test_run_cmd ok"
