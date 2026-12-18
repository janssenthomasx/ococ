open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let contains haystack needle =
  let rec find i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || find (i + 1))
  in
  find 0

let () =
  (* --- codemode progress: displayInput / capInput --- *)
  check "display empty" (Codemode_exec.display_input (Message.Object []) = None);
  check "display null" (Codemode_exec.display_input Message.Null = None);
  check "display wrap"
    (Codemode_exec.display_input (Message.String "x")
    = Some (Message.Object [ ("input", Message.String "x") ]));
  let shown = ref 0 in
  let long = String.make 20_000 'a' in
  (match
     Codemode_exec.cap_input shown
       (Message.Object [ ("code", Message.String long) ])
   with
  | Message.Object [ ("code", Message.String capped) ] ->
      check "cap head" (String.length capped > 16_000);
      check "cap note" (contains capped "[4000 more chars]");
      check "shown counts kept" (!shown = 16_000)
  | _ -> failwith "cap shape");
  let shown = ref 1_000_000 in
  (match
     Codemode_exec.cap_input shown
       (Message.Object [ ("code", Message.String (String.make 500 'b')) ])
   with
  | Message.Object [ ("code", Message.String capped) ] ->
      check "preview cap" (contains capped "[300 more chars]")
  | _ -> failwith "preview shape");
  (* inner call start/settle publish progress, not only diffs *)
  let handler =
    {
      Codemode_exec.call_tool =
        (fun _ _ -> Ok (Message.String "done"));
      agents = None;
    }
  in
  let entries =
    [ Codemode_exec.entry ~path:"read" ~description:"read" () ]
  in
  let host = Codemode_exec.spawn ~entries ~handler () in
  let progress = ref [] in
  (match
     Codemode_exec.execute_tool_full host ~session_id:"ses_test"
       ~progress:(fun metadata -> progress := metadata :: !progress)
       (Message.Object
          [ ("code", Message.String "let a = tools.read { path = \"x.txt\" } in return a") ])
   with
  | Ok result -> check "execute ok" (not result.error)
  | Error message -> failwith ("execute: " ^ message));
  check "progress published on start/settle" (!progress <> []);
  let statuses =
    List.concat_map
      (fun metadata ->
        match List.assoc_opt "toolCalls" metadata with
        | Some (Message.Array calls) ->
            List.filter_map
              (function
                | Message.Object fields -> (
                    match List.assoc_opt "status" fields with
                    | Some (Message.String s) -> Some s
                    | _ -> None)
                | _ -> None)
              calls
        | _ -> [])
      !progress
  in
  check "running row seen" (List.mem "running" statuses);
  (* --- ACP child.ts --- *)
  let child : Acp.child_session =
    {
      child_id = "ses_child";
      parent_id = "ses_root";
      depth = 1;
      child_title = Some "Explore";
    }
  in
  check "child tool id"
    (Acp.child_tool_call_id (Some child) "call_1" = "ses_child:call_1");
  check "child title prefix"
    (Acp.child_prefix_title (Some child) "Read" = "Explore: Read");
  let projected =
    Acp.child_project child
      (Acp.tool_call ~tool_call_id:"call_1" ~title:"Read" ())
  in
  let text = Json.to_string projected in
  check "project id" (contains text "ses_child:call_1");
  check "project title" (contains text "Explore: Read");
  check "project meta" (contains text "opencode/child-session");
  let note =
    Acp.child_update_notification ~root_session_id:"ses_root" child
      (Acp.Child_status { status = "completed"; error = None })
  in
  let text = Json.to_string note in
  check "child method" (contains text "opencode/session/child_update");
  check "child status" (contains text "\"completed\"");
  (* --- ACP replay.ts --- *)
  let session = Session.create_new () in
  Session.add_user session "hi";
  let assistant =
    Message.Assistant
      {
        base = Message.base ~id:"msg_1" ();
        agent = "build";
        model = { Message.id = "m"; providerID = "p"; variant = None };
        credentialID = None;
        content =
          [
            Message.Reasoning
              {
                text = "think";
                native = None;
                time_created = None;
                time_completed = None;
              };
            Message.Text { text = "hello"; native = None };
            Message.Tool
              {
                id = "call_1";
                name = "read";
                executed = None;
                native = None;
                state =
                  Message.Completed
                    {
                      input = [ ("path", Message.String "x.txt") ];
                      content = [ Message.ToolText { text = "body" } ];
                      metadata = None;
                    };
                time_created = 0L;
                time_ran = None;
                time_completed = None;
              };
          ];
        finish = Some "stop";
        rawFinish = None;
        cost = None;
        tokens = None;
        error = None;
        time_first_token = None;
        time_streamed = None;
        snapshot = None;
        native = None;
        retry = None;
        time_completed = None;
      }
  in
  ignore (Session.add_message session assistant);
  let updates = Acp.replay_history ~cwd:"/tmp" session in
  let kinds =
    List.filter_map
      (fun update ->
        match Json.find "sessionUpdate" update with
        | Some (Json.String s) -> Some s
        | _ -> None)
      updates
  in
  check "replay order"
    (kinds
    = [
        "user_message_chunk";
        "agent_thought_chunk";
        "agent_message_chunk";
        "tool_call";
        "tool_call_update";
      ]);
  check "reasoning ordinal id"
    (contains (Json.to_string (List.nth updates 1)) "msg_1:reasoning:0");
  (* session/load emits replay before response *)
  let server =
    Acp.create_server
      ~turn:(fun ~session_id:_ ~prompt:_ ~emit:_ ->
        Ok (Acp.prompt_response ~terminal:Acp.Succeeded ()))
      ()
  in
  ignore (Session_store.put server.Acp.store session);
  let lines =
    Acp.handle server
      (Json.Object
         [
           ("jsonrpc", Json.String "2.0");
           ("id", Json.Number "1");
           ("method", Json.String "session/load");
           ( "params",
             Json.Object
               [
                 ("sessionId", Json.String session.Session.id);
                 ("cwd", Json.String "/tmp");
               ] );
         ])
  in
  check "load replay lines" (List.length lines = 6);
  check "load response last"
    (contains (Json.to_string (List.nth lines 5)) "configOptions");
  (* --- artifact publish_input extension --- *)
  let input : Artifact_provider.publish_input =
    {
      id = "art_1";
      title = "T";
      entry = "index.html";
      visibility = "private";
      destination = "console:ws";
      manifest = Json.Object [ ("spa", Json.Bool false) ];
      assets = [ ("index.html", "<h1>x</h1>") ];
      server_files = [ ("server/index.js", "export default {}") ];
      receipt = Some (Json.Object [ ("slug", Json.String "t-1") ]);
      session_id = Some "ses_1";
    }
  in
  check "publish visibility" (input.visibility = "private");
  check "publish server files" (List.length input.server_files = 1);
  check "publish receipt" (input.receipt <> None);
  print_endline "test_wire5 ok"
