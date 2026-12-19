open Ocaml_opencode_lib

let summary_text = "## Objective\n- ship it\n\n## Next Move\n1. continue"
let model = { Message.id = "m1"; providerID = "prov"; variant = None }

let image_file =
  Message.Object
    [
      ("data", Message.String "aGVsbG8=");
      ("mime", Message.String "image/png");
      ("name", Message.String "shot.png");
      ("source", Message.Object [ ("type", Message.String "inline") ]);
    ]

let user_with_image text =
  Message.User
    {
      base = Message.base ();
      text;
      files = Some [ image_file ];
      agents = None;
      skills =
        Some
          [
            Message.Object
              [
                ("name", Message.String "s");
                ("text", Message.String "skill body");
              ];
          ];
    }

let make_session store =
  let session = Session.create_new ~agent:"build" ~model () in
  ignore (Session_store.put store session);
  Session.add_user session "first task";
  ignore
    (Session.add_message session
       (Message.assistant_text ~agent:"build" ~model "working"));
  Session.add_user session "second task";
  session

let error type_ =
  { Message.type_; message = type_; status = None; retryAfterMs = None }

let () =
  (* Retained window: media parts kept, skills stripped, only task
     inputs, sized by the shaped estimate (image = 1500). *)
  let entries =
    [
      Compaction.Message (user_with_image "look at this");
      Compaction.Message
        (Message.Synthetic
           {
             base =
               {
                 (Message.base ()) with
                 metadata =
                   Some [ ("source", Message.String "automation") ];
               };
             text = "automation task";
             description = None;
           });
      Compaction.Message (Message.synthetic "plain synthetic");
      Compaction.Message (Message.user "latest");
    ]
  in
  let retained = Compaction.retained_window_json entries 15_000 in
  assert (List.length retained = 3);
  let rendered =
    String.concat "" (List.map Provider_openai.json_to_string retained)
  in
  let contains needle =
    let rec go i =
      i + String.length needle <= String.length rendered
      && (String.sub rendered i (String.length needle) = needle || go (i + 1))
    in
    go 0
  in
  assert (contains "\"type\":\"media\"");
  assert (contains "\"mediaType\":\"image/png\"");
  assert (contains "automation task");
  assert (not (contains "skill body"));
  assert (not (contains "plain synthetic"));
  (* keep too small for the image message: it drops whole *)
  let retained_small = Compaction.retained_window_json entries 100 in
  assert (List.length retained_small = 2);

  (* Estimate: shaped parts, anchor tool results, system/tools. *)
  let image_entry = Compaction.Message (user_with_image "hi") in
  (* text 1 + skill text 3 + image 1500 *)
  assert (Compaction.estimate_entry image_entry = 1504);
  let anchor =
    Message.Assistant
      {
        base = Message.base ();
        agent = "build";
        model;
        credentialID = None;
        content =
          [
            Message.Text { text = String.make 400 'a'; native = None };
            Message.Tool
              {
                id = "call1";
                name = "read";
                executed = None;
                native = None;
                state =
                  Message.Completed
                    {
                      input = [ ("path", Message.String "x") ];
                      content = [ Message.ToolText { text = String.make 400 'b' } ];
                      metadata = None;
                    };
                time_created = 0L;
                time_ran = None;
                time_completed = None;
              };
          ];
        finish = Some "tool-calls";
        rawFinish = None;
        cost = None;
        tokens =
          Some
            {
              Message.input = 1000.;
              output = 50.;
              reasoning = 0.;
              cache_read = 0.;
              cache_write = 0.;
            };
        error = None;
        time_first_token = None;
        time_streamed = None;
        snapshot = None;
        native = None;
        retry = None;
        time_completed = None;
      }
  in
  let estimate =
    Compaction.estimate_prompt ~system:[ String.make 400 's' ]
      ~tools:[ String.make 400 't' ] ~model
      [ Compaction.Message anchor; Compaction.Message (Message.user "next") ]
  in
  (* measured 1050; estimated = anchor local tool result 100 + user 1;
     system/tools already covered by the measured prompt *)
  assert (estimate.measured = 1050);
  assert (estimate.estimated = 101);
  let no_anchor =
    Compaction.estimate_prompt ~system:[ String.make 400 's' ]
      ~tools:[ String.make 400 't' ] ~model
      [ Compaction.Message (Message.user "next") ]
  in
  assert (no_anchor.estimated = 201);
  assert (
    Compaction.measured_prompt
      ~model:{ model with variant = Some "high" }
      [ Compaction.Message anchor ]
    = None);
  assert (Compaction.measured_prompt ~model [ Compaction.Message anchor ] <> None);

  (* Native window decode: user media and tool results round-trip. *)
  let native_messages =
    [
      Message.Object
        [
          ("role", Message.String "user");
          ( "content",
            Message.Array
              [
                Message.Object
                  [ ("type", Message.String "text"); ("text", Message.String "see") ];
                Message.Object
                  [
                    ("type", Message.String "media");
                    ( "media",
                      Message.Object
                        [
                          ("type", Message.String "base64");
                          ("data", Message.String "aGVsbG8=");
                          ("mediaType", Message.String "image/png");
                        ] );
                    ("filename", Message.String "shot.png");
                  ];
              ] );
        ];
      Message.Object
        [
          ("role", Message.String "assistant");
          ( "content",
            Message.Array
              [
                Message.Object
                  [
                    ("type", Message.String "tool-call");
                    ("id", Message.String "call1");
                    ("name", Message.String "read");
                    ( "input",
                      Message.Object [ ("path", Message.String "x") ] );
                  ];
                Message.Object
                  [
                    ("type", Message.String "tool-result");
                    ("id", Message.String "call1");
                    ("name", Message.String "read");
                    ( "result",
                      Message.Object
                        [
                          ("type", Message.String "content");
                          ( "value",
                            Message.Array
                              [
                                Message.Object
                                  [
                                    ("type", Message.String "file");
                                    ( "uri",
                                      Message.String
                                        "data:image/png;base64,aGVsbG8=" );
                                    ("mime", Message.String "image/png");
                                  ];
                              ] );
                        ] );
                  ];
              ] );
        ];
    ]
  in
  let checkpoint =
    Message.Compaction
      {
        base = Message.base ();
        reason = "auto";
        status =
          Message.Compaction_completed
            {
              model = Some model;
              credentialID = None;
              native_messages = Some native_messages;
              native_extra = [];
              summary = "";
              cost = None;
              tokens = None;
            };
      }
  in
  (match Compaction.window_history [ checkpoint ] with
   | [
       Message.User { text = "see"; files = Some [ file ]; _ };
       Message.Assistant { content = [ Message.Tool tool ]; _ };
     ] ->
       let rendered = Provider_openai.json_to_string file in
       assert (String.length rendered > 0);
       (match tool.state with
        | Message.Completed { content = [ Message.ToolFile { mime; _ } ]; _ } ->
            assert (mime = "image/png")
        | _ -> assert false)
   | _ -> assert false);

  (* deliver retry + fitOutput cap observed by the summary call. *)
  let store = Session_store.create_store () in
  let deep = Session_deep.make_state () in
  let session = make_session store in
  let calls = ref 0 in
  let sleeps = ref [] in
  let hooks = ref [] in
  let caps = ref [] in
  let cap_table = Hashtbl.create 4 in
  let ops =
    {
      (Compaction_exec.default_ops
         ~summarize:(fun ~session_id:_ ~messages:_ ->
           incr calls;
           caps := Hashtbl.find_opt cap_table (Session.id session) :: !caps;
           if !calls < 3 then Error (Session_runner.provider_error (error "rate-limit"), None)
           else Ok { Compaction_exec.text = summary_text; usage = None }))
      with
      limit_of =
        (fun _ -> { Compaction.context = 20_000; input = 0; output = 16_000 });
      retry_sleep = (fun ms -> sleeps := ms :: !sleeps);
      retry_hook =
        (fun ~session_id:_ ~agent:_ ~model:_ ~attempt ~error:_ ~body:_ ~delay_ms ->
          hooks := (attempt, delay_ms) :: !hooks;
          Some delay_ms);
      output_cap = cap_table;
    }
  in
  let exec = Compaction_exec.create ~deep ~store ~ops in
  ignore (Compaction_exec.compact exec ~session_id:(Session.id session) ());
  assert (!calls = 3);
  assert (List.rev !sleeps = [ 2000; 4000 ]);
  assert (List.rev !hooks = [ (2, 2000); (3, 4000) ]);
  assert (List.for_all (fun cap -> cap = Some 3000) !caps);
  assert (Hashtbl.find_opt cap_table (Session.id session) = None);

  (* Hook refusal stops the retry; template failure never retries. *)
  let store2 = Session_store.create_store () in
  let deep2 = Session_deep.make_state () in
  let session2 = make_session store2 in
  let calls2 = ref 0 in
  let ops2 =
    {
      (Compaction_exec.default_ops
         ~summarize:(fun ~session_id:_ ~messages:_ ->
           incr calls2;
           Error (Session_runner.provider_error (error "rate-limit"), None)))
      with
      retry_sleep = (fun _ -> assert false);
      retry_hook = (fun ~session_id:_ ~agent:_ ~model:_ ~attempt:_ ~error:_ ~body:_ ~delay_ms:_ -> None);
    }
  in
  let exec2 = Compaction_exec.create ~deep:deep2 ~store:store2 ~ops:ops2 in
  ignore (Compaction_exec.compact exec2 ~session_id:(Session.id session2) ());
  assert (!calls2 = 1);

  (* Background jobs list: shell/image/video/codemode of this
     session, subagent and other sessions excluded. *)
  let store3 = Session_store.create_store () in
  let deep3 = Session_deep.make_state () in
  let session3 = make_session store3 in
  let id3 = Session.id session3 in
  let item fields = Message.Object fields in
  let str key value = (key, Message.String value) in
  let ops3 =
    {
      (Compaction_exec.default_ops
         ~summarize:(fun ~session_id:_ ~messages:_ ->
           Ok { Compaction_exec.text = summary_text; usage = None }))
      with
      jobs = true;
      running_background =
        (fun () ->
          [
            item
              [
                str "kind" "shell";
                str "sessionID" id3;
                str "shellID" "sh1";
                str "command" "make  test";
              ];
            item
              [
                str "kind" "image";
                str "sessionID" id3;
                str "path" "/tmp/a.png";
                str "model" "img-1";
              ];
            item
              [ str "kind" "video"; str "sessionID" id3; str "path" "/tmp/v.mp4" ];
            item
              [
                str "kind" "codemode";
                str "sessionID" id3;
                str "jobID" "job1";
              ];
            item
              [
                str "kind" "subagent";
                str "sessionID" id3;
                str "childSessionID" "ses_child";
                str "agent" "explore";
                str "description" "look";
              ];
            item
              [
                str "kind" "shell";
                str "sessionID" "ses_other";
                str "shellID" "sh2";
                str "command" "elsewhere";
              ];
          ]);
    }
  in
  let exec3 = Compaction_exec.create ~deep:deep3 ~store:store3 ~ops:ops3 in
  ignore (Compaction_exec.compact exec3 ~session_id:id3 ());
  (match List.rev (Session.history session3) with
   | Message.Compaction { base; _ } :: _ -> (
       let metadata = Option.value base.metadata ~default:[] in
       match List.assoc_opt "background" metadata with
       | Some (Message.Array items) ->
           assert (List.length items = 4);
           let rendered =
             String.concat "" (List.map Provider_openai.json_to_string items)
           in
           assert (String.length rendered > 0)
       | _ -> assert false)
   | _ -> assert false);
  (* checkpoint text lists the background work *)
  let window = Compaction.window_history (Session.history session3) in
  (match window with
   | Message.Synthetic { text; _ } :: _ ->
       let contains needle =
         let rec go i =
           i + String.length needle <= String.length text
           && (String.sub text i (String.length needle) = needle || go (i + 1))
         in
         go 0
       in
       assert (contains "<background-work>");
       assert (contains "- shell (sh1): make test");
       assert (contains "- image (img-1): /tmp/a.png");
       assert (contains "- video (/tmp/v.mp4)");
       assert (contains "- Code Mode script (job1)")
   | _ -> assert false);

  (* Native deliver: media-limit resends as text, rate-limit retries. *)
  let store4 = Session_store.create_store () in
  let deep4 = Session_deep.make_state () in
  let session4 = make_session store4 in
  let native_calls = ref [] in
  let sleeps4 = ref [] in
  let ops4 =
    {
      (Compaction_exec.default_ops
         ~summarize:(fun ~session_id:_ ~messages:_ -> assert false))
      with
      native_of = (fun _ -> true);
      retry_sleep = (fun ms -> sleeps4 := ms :: !sleeps4);
      native_compact =
        (fun ~session_id:_ ~messages ~keep:_ ~budget:_ ->
          native_calls := messages :: !native_calls;
          match List.length !native_calls with
          | 1 -> Error (Session_runner.provider_error (error "media-limit"), None)
          | 2 -> Error (Session_runner.provider_error (error "rate-limit"), None)
          | _ ->
              Ok
                {
                  Compaction_exec.native_messages =
                    [
                      Message.Object
                        [
                          ("role", Message.String "assistant");
                          ( "content",
                            Message.Array
                              [
                                Message.Object
                                  [
                                    ("type", Message.String "compaction");
                                    ("provider", Message.String "prov");
                                    ("encrypted", Message.String "blob");
                                  ];
                              ] );
                        ];
                    ];
                  usage = None;
                });
    }
  in
  let exec4 = Compaction_exec.create ~deep:deep4 ~store:store4 ~ops:ops4 in
  ignore (Compaction_exec.compact exec4 ~session_id:(Session.id session4) ());
  assert (List.length !native_calls = 3);
  assert (!sleeps4 = [ 2000 ]);
  (* second attempt is the flattened transcript, one user message *)
  (match List.rev !native_calls with
   | _ :: [ Message.User _ ] :: _ -> ()
   | _ -> assert false);
  print_endline "test_compact3 ok"
