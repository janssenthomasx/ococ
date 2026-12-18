(* par75: CLI/config/tools/provider sweep fixes. *)
open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par75: " ^ name)

let parse text =
  match Json.parse text with Ok json -> json | Error _ -> failwith "par75 parse"

let field name = function
  | Json.Object fields -> List.assoc_opt name fields
  | _ -> None

let () =
  (* mcp add: empty --url is falsy (add.ts) *)
  let add ?url command =
    Mcp.add_server
      {
        Mcp.name = "x";
        command;
        url;
        headers = None;
        environment = None;
        global = false;
      }
  in
  check "empty url with command is local"
    (match add ~url:"" [ "srv" ] with Ok (Mcp.Local _) -> true | _ -> false);
  check "empty url alone"
    (add ~url:"" []
    = Error "Provide either --url <url> or a command after --");

  (* MCP timeout: PositiveInt leaves, excess ignored, {} kept *)
  let normalized text = fst (Config_load.normalize_legacy (parse text)) in
  let server_timeout text =
    match field "mcp" (normalized text) with
    | Some mcp -> (
        match field "servers" mcp with
        | Some servers -> (
            match field "s" servers with
            | Some server -> field "timeout" server
            | None -> None)
        | None -> None)
    | None -> None
  in
  check "timeout empty object kept"
    (server_timeout
       {|{"mcp":{"servers":{"s":{"type":"local","command":["x"],"timeout":{}}}}}|}
    = Some (Json.Object []));
  check "timeout unknown leaf ignored"
    (server_timeout
       {|{"mcp":{"servers":{"s":{"type":"local","command":["x"],"timeout":{"startup":1000,"bogus":5}}}}}|}
    = Some (Json.Object [ ("startup", Json.Number "1000") ]));
  check "timeout zero leaf dropped"
    (server_timeout
       {|{"mcp":{"servers":{"s":{"type":"local","command":["x"],"timeout":{"startup":0,"catalog":2000}}}}}|}
    = Some (Json.Object [ ("catalog", Json.Number "2000") ]));
  check "timeout fractional leaf dropped"
    (server_timeout
       {|{"mcp":{"servers":{"s":{"type":"local","command":["x"],"timeout":{"startup":1.5,"catalog":2000}}}}}|}
    = Some (Json.Object [ ("catalog", Json.Number "2000") ]));

  (* agent markdown: native variant joins model, empty file skipped *)
  (match
     Agent.parse_agent_markdown ~directory:"/repo/.opencode"
       ~filepath:"/repo/.opencode/agents/reviewer.md" ~primary:false
       "---\nmodel: example/chat\nvariant: high\nsystem: Be terse.\n---\nReview."
   with
   | Some (_, agent) ->
       check "native variant joined"
         (Option.map Model_ref.to_string agent.Config.model
         = Some "example/chat#high")
   | None -> check "native variant joined" false);
  check "empty agent file skipped"
    (Agent.parse_agent_markdown ~directory:"/repo/.opencode"
       ~filepath:"/repo/.opencode/agents/empty.md" ~primary:false ""
    = None);

  (* Responses: same-provider video ref + audio lowering *)
  let video_ref =
    Ai_core.Media.of_source
      (Ai_core.Media.Ref
         { provider = "openai"; id = "file_123"; media_type = Some "video/mp4" })
  in
  (match Provider_responses.lower_media_part ~provider:"openai" video_ref None with
   | Message.Object fields ->
       check "video ref type"
         (List.assoc_opt "type" fields
         = Some (Message.String "input_video_reference"));
       check "video ref file id"
         (List.assoc_opt "file_id" fields = Some (Message.String "file_123"));
       check "video ref execution"
         (List.assoc_opt "execution" fields = Some (Message.String "server"))
   | _ -> check "video ref object" false);
  let audio =
    Ai_core.Media.of_source
      (Ai_core.Media.Url
         {
           url = "https://e.example/a.wav";
           media_type = Some "audio/wav";
           expires_at = None;
         })
  in
  (match Provider_responses.lower_media_part ~provider:"openai" audio None with
   | Message.Object fields ->
       check "audio type"
         (List.assoc_opt "type" fields = Some (Message.String "input_audio"))
   | _ -> check "audio object" false);

  (* session import: --directory overrides location/project *)
  let store = Session_store.create_store () in
  let text =
    {|{"info":{"id":"ses_par75import","projectID":"oldproj","cost":0,"tokens":{"input":0,"output":0,"reasoning":0,"cache":{"read":0,"write":0}},"time":{"created":1000,"updated":2000},"location":{"directory":"/old/dir"}},"messages":[]}|}
  in
  (match
     Session_cmd.import_into ~directory:"/new/dir" ~project_id:"newproj" store
       text
   with
   | Ok (Session_cmd.Imported _) -> (
       match Session_store.get store "ses_par75import" with
       | Some session ->
           check "import directory override"
             (session.Session.location.directory = "/new/dir");
           check "import project override"
             (session.Session.projectID = "newproj")
       | None -> check "import stored" false)
   | _ -> check "import ok" false);

  (* grep render honors configured max_bytes *)
  let matches =
    List.init 20 (fun i ->
        {
          Tool_grep.entry_path = "/tmp/f.txt";
          entry_type = "file";
          line = i + 1;
          offset = 0;
          text = String.make 100 'x';
          submatches = [];
        })
  in
  let content, truncated = Tool_grep.render ~max_bytes:500 matches false in
  check "grep max_bytes truncates" truncated;
  check "grep max_bytes bounded" (String.length content <= 700);

  print_endline "par75 ok"
