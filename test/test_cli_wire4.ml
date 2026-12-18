(* cli wiring residuals: turn-failure shape, per-step fold +
   intermediate persistence contract, catalog gates from ctx,
   ACP permission round trip params/reply, panel data feeding.
   (Named wire4: test_cli_wire3 already exists from batch 12.) *)

open Ocaml_opencode_lib

let contains haystack needle =
  let n = String.length needle and h = String.length haystack in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  go 0

let finish_event reason =
  Turn.Finish
    {
      finish =
        {
          Turn.reason;
          raw = None;
          detail = None;
        };
      usage = None;
      native = None;
    }

let text_event id text = Turn.Text_delta { id; text; native = None }

let () =
  (* Per-step fold: Step_start after a finish resets content so
     the surface settles only the final step; the intermediate
     step was persisted by stream_turn as its own message. *)
  let folded =
    Turn.fold
      [
        Turn.Step_start { index = 1 };
        text_event "t1" "first";
        finish_event Turn.Tool_calls;
        Turn.Step_start { index = 2 };
        text_event "t2" "second";
        finish_event Turn.Stop;
      ]
  in
  (match Turn.complete folded with
   | Ok result ->
       assert (Turn.text folded = "second");
       assert (result.Turn.finish.reason = Turn.Stop)
   | Error message -> failwith message);
  (* Step_start inside one response (no finish yet) is a no-op. *)
  let folded =
    Turn.fold
      [
        Turn.Step_start { index = 1 };
        text_event "t1" "a";
        Turn.Step_start { index = 1 };
        text_event "t1" "b";
        finish_event Turn.Stop;
      ]
  in
  assert (Turn.text folded = "ab");

  (* Turn failure: assistant error + Idle failed, no system msg. *)
  let session = Session.create "ses_wire4" in
  Session.add_user session "hi";
  Session.record_turn_failure ~agent:"build"
    ~model:{ Message.id = "m"; providerID = "p"; variant = None }
    session "boom";
  let history = Session.history session in
  assert (List.length history = 3);
  (match List.nth history 1 with
   | Message.Assistant message ->
       assert (message.finish = Some "error");
       (match message.error with
        | Some error -> assert (error.message = "boom")
        | None -> assert false)
   | _ -> assert false);
  (match List.nth history 2 with
   | Message.Idle { outcome; _ } -> assert (outcome = "failed")
   | _ -> assert false);
  assert (session.outcome = Some "failed");

  (* Catalog gates from ctx: machines gate controls whether the
     machine namespace appears in the system-prompt catalog. *)
  let model : Models_catalog.model_info =
    {
      id = "m";
      model_id = "m";
      provider_id = "p";
      canonical = None;
      type_ = "chat";
      family = None;
      name = "M";
      package = None;
      settings = None;
      headers = None;
      body = None;
      capabilities =
        {
          Models_catalog.tools = true;
          input = [ "text" ];
          output = [ "text" ];
          temperature = None;
          reasoning_updates = None;
          tools_async = None;
        reasoning_block_binding = None;
        tools_freeform = None; tools_updates = []; system_updates = None;
        };
      variants = [];
      released = 1.;
      cost = [];
      status = "active";
      enabled = true;
      limit_context = 200_000;
      limit_input = None;
      speed = None;
      promotion = None;
      limit_output = 4096;
    }
  in
  let request : Session_runner.request =
    {
      session_id = "ses_wire4";
      agent = Agent.default_info "build";
      model = { Message.id = "m"; providerID = "p"; variant = None };
      step = 1;
      attempt = 1;
      last_step = false;
      system = [ System_prompt.make [ "execute"; "skill" ] ];
      history = [];
    }
  in
  let catalog_text config =
    let optimized = Runner_provider.optimize_system config request model in
    String.concat "\n" optimized.system
  in
  let default_config =
    Runner_provider.create ~catalog:[]
      ~credentials:(Credential.create_store ()) ()
  in
  assert (not default_config.catalog_gates.machines);
  assert (not (contains (catalog_text default_config) "- machine ("));
  let gated_config =
    Runner_provider.create ~catalog:[]
      ~credentials:(Credential.create_store ())
      ~catalog_gates:Tool_namespace.all_gates ~catalog_image:false
      ~catalog_video:false ()
  in
  assert (gated_config.catalog_gates.machines);
  assert (contains (catalog_text gated_config) "- machine (");
  assert (not (contains (catalog_text gated_config) "generate_image"));

  (* ACP permission: params shape + reply mapping. *)
  let permission_request =
    Permission.make_request ~session_id:"ses_wire4" ~action:"read"
      ~resources:[ ".env"; "src/*" ] ~save:[ ".env" ]
      ~source:{ Permission.message_id = "msg_1"; id = "call_1" } ()
  in
  let params =
    Acp.permission_params ~cwd:"/work" permission_request |> Json.to_string
  in
  assert (contains params "\"sessionId\":\"ses_wire4\"");
  assert (contains params "\"toolCallId\":\"call_1\"");
  assert (contains params "\"kind\":\"read\"");
  assert (contains params "\"status\":\"pending\"");
  assert (contains params "\"path\":\"/work/.env\"");
  assert (contains params "\"path\":\"/work/src\"");
  assert (contains params "\"optionId\":\"once\"");
  assert (contains params "\"optionId\":\"always\"");
  assert (contains params "\"optionId\":\"reject\"");
  let no_save =
    Permission.make_request ~session_id:"ses_wire4" ~action:"shell"
      ~resources:[ "ls" ] ()
  in
  let params = Acp.permission_params ~cwd:"/work" no_save |> Json.to_string in
  assert (contains params "\"kind\":\"execute\"");
  assert (not (contains params "\"optionId\":\"always\""));
  let reply outcome =
    Acp.permission_reply_of_response (Json.Object [ ("outcome", outcome) ])
  in
  assert (
    reply
      (Json.Object
         [
           ("outcome", Json.String "selected");
           ("optionId", Json.String "once");
         ])
    = Permission.Once);
  assert (
    reply
      (Json.Object
         [
           ("outcome", Json.String "selected");
           ("optionId", Json.String "always");
         ])
    = Permission.Always);
  assert (
    reply (Json.Object [ ("outcome", Json.String "cancelled") ])
    = Permission.Reject);
  assert (reply Json.Null = Permission.Reject);

  (* Panel data: stats lines + compact numbers + diff of a
     non-repo directory. *)
  assert (Tui_data.stats_number 999. = "999");
  assert (Tui_data.stats_number 1500. = "1.5K");
  assert (Tui_data.stats_number 2_000_000. = "2M");
  let store = Session_store.create_store () in
  assert (Tui_data.stats_lines_of store = []);
  let session =
    match Session_store.create store ~id:"ses_stats" () with
    | Ok session -> session
    | Error _ -> failwith "create session"
  in
  Session.add_assistant session "hello";
  let lines = Tui_data.stats_lines_of store in
  assert (List.mem "sessions 1" lines);
  assert (List.exists (fun line -> contains line "TOKENS") lines);
  assert (Tui_data.diff_lines_of ~directory:"/nonexistent-wire4" = []);

  print_endline "test_cli_wire4 ok"
