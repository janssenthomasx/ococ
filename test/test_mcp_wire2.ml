(* MCP cli wiring seams: form_state/kv_db/workspace_id reach the
   registry, artifact tools dispatch to a non-local provider, ACP
   elicitation/create round trip over stdio pipes. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let contains haystack needle =
  let rec go i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || go (i + 1))
  in
  go 0

let obj fields = Message.Object fields
let str value = Message.String value

let content_of = function
  | Ok (content, _, _) -> content
  | Error message -> failwith ("unexpected error: " ^ message)

let () =
  let tmp =
    Filename.concat (Filename.get_temp_dir_name ())
      ("mcp-wire2-" ^ string_of_int (Unix.getpid ()))
  in
  Unix.mkdir tmp 0o755;
  (* --- MCP registry carries form_state / kv_db / workspace_id --- *)
  let deep = Session_deep.make_state () in
  let db =
    match Sqlite_store.open_store (Filename.concat tmp "kv.db") with
    | Ok db -> db
    | Error _ -> failwith "db"
  in
  let registry =
    Mcp_wiring.of_config ~directory:tmp ~version:"test"
      ~form_state:deep ~kv_db:db ~workspace_id:"ws_1"
      ~credentials:(Credential.create_store ()) Config.empty
  in
  check "form_state wired" (registry.Mcp_wiring.form_state = Some deep);
  check "kv_db wired" (registry.Mcp_wiring.kv_db = Some db);
  check "workspace wired" (registry.Mcp_wiring.workspace_id = Some "ws_1");
  (* elicitation ask defaults to the form state surface *)
  let ask = Mcp_wiring.form_ask_of_state deep in
  let ask_thread =
    Thread.create
      (fun () ->
        ignore
          (ask
             {
               Mcp.id = Some "form_test";
               session_id = "ses_test";
               title = "Pick";
               metadata = Json.Object [];
               fields =
                 [
                   {
                     Auth_login.key = "choice";
                     field_type = "string";
                     title = None;
                     description = None;
                     required = true;
                     hidden = false;
                     when_ = [];
                     format = None;
                     min_length = None;
                     max_length = None;
                     pattern = None;
                     minimum = None;
                     maximum = None;
                     min_items = None;
                     max_items = None;
                     default = None;
                     options = [];
                     option_descriptions = [];
                     placeholder = None;
                     custom = false;
                     url = None;
                   };
                 ];
             }))
      ()
  in
  let rec wait_form tries =
    if Session_deep.form_get deep "form_test" <> None then ()
    else if tries <= 0 then
      failwith "check failed: form registered in deep state"
    else begin
      Thread.delay 0.1;
      wait_form (tries - 1)
    end
  in
  wait_form 100;
  ignore (Session_deep.form_cancel deep ~id:"form_test" ~message:None);
  Thread.join ask_thread;
  (* --- artifact console provider dispatch --- *)
  let store = Session_store.create_store () in
  let caller =
    match
      Session_store.create store ~projectID:"proj" ~agent:"build"
        ~title:"Caller"
        ~location:{ directory = tmp; workspaceID = None } ()
    with
    | Ok session -> session
    | Error _ -> failwith "caller"
  in
  let published = ref [] in
  let console : Artifact_provider.provider =
    {
      id = "console";
      name = "OpenCode Console";
      capabilities = [ "static" ];
      audiences = [ "private" ];
      default_audience = "private";
      prompt = "console prompt";
      destination = (fun _target -> Ok "workspace");
      create =
        (fun input ->
          published := input.id :: !published;
          Ok { Artifact_provider.url = Some ("https://console.example/" ^ input.id); receipt = None });
      update = (fun id _ -> Ok { Artifact_provider.url = Some ("https://console.example/" ^ id); receipt = None });
      read = (fun _ _ -> Ok [ ("index.html", "<h1>hi</h1>") ]);
      delete = (fun _ _ -> Ok ());
    }
  in
  let providers = Artifact_provider.create_registry () in
  Artifact_provider.add providers console;
  Artifact_provider.set_default providers "console";
  Tool_namespace_wire.artifact_providers := providers;
  let worktree_service =
    {
      Worktree.store = Worktree.store_create ();
      local = true;
      load_settings =
        (fun _ ->
          Ok (Worktree.default_settings ~data_dir:tmp ~project_id:"proj"));
      on_updated = (fun _ -> ());
    }
  in
  let env : Tool_namespace_wire.env =
    {
      session_id = caller.Session.id;
      store;
      deep;
      agents = Agent.registry_of (Agent.builtins ~home:tmp ());
      catalog = [];
      project_id = "proj";
      directory = tmp;
      home = tmp;
      gates = Tool_namespace.all_gates;
      persist = (fun _ -> ());
      deliver_prompt = (fun ~session_id:_ ~text:_ ~delivery:_ ~origin:_ -> ());
      interrupt_session = (fun _ -> ());
      worktree =
        (fun () ->
          ( worktree_service,
            { Worktree.id = "proj"; worktree = tmp; start_command = None } ));
      server_state = Server_gap.make_state ~directory:tmp ~project_id:"proj" ();
      mcp = (fun () -> registry);
    }
  in
  let call path input = Tool_namespace_wire.handler env path input in
  (* artifact_publish approval, as the tool loop installs it *)
  Permission.publish_authorizer := Some (fun _ -> Ok ());
  let created =
    content_of
      (call "opencode.artifact_create"
         (obj
            [
              ("title", str "Demo");
              ( "files",
                obj [ ("index.html", str "<h1>hi</h1>") ] );
            ]))
  in
  check "console create dispatched"
    (contains created "via console"
    && contains created "https://console.example/art_");
  let id = List.hd !published in
  check "console read dispatched"
    (contains
       (content_of (call "opencode.artifact_read" (obj [ ("id", str id) ])))
       "1 files");
  check "console update dispatched"
    (contains
       (content_of
          (call "opencode.artifact_update"
             (obj
                [
                  ("id", str id);
                  ("files", obj [ ("index.html", str "<h1>v2</h1>") ]);
                ])))
       "Updated");
  check "console delete dispatched"
    (contains
       (content_of (call "opencode.artifact_delete" (obj [ ("id", str id) ])))
       "Deleted");
  (* --- ACP elicitation/create round trip (inside a prompt turn,
     as in production) --- *)
  let elicited = ref None in
  let server_ref = ref None in
  let server =
    Acp.create_server ~version:"test"
      ~turn:(fun ~session_id ~prompt:_ ~emit:_ ->
        (match !server_ref with
        | Some server ->
            elicited :=
              Some
                (Acp.elicit server
                   (Form_elicitation.create_params ~session_id
                      ~message:"Pick one"
                      ~requested_schema:
                        (Json.Object [ ("type", Json.String "object") ])
                      ()))
        | None -> ());
        Ok (Acp.prompt_response ~terminal:Acp.Succeeded ()))
      ()
  in
  server_ref := Some server;
  let in_read, in_write = Unix.pipe () in
  let out_read, out_write = Unix.pipe () in
  let input = Unix.in_channel_of_descr in_read in
  let output = Unix.out_channel_of_descr out_write in
  let client_buf = Buffer.create 4096 in
  let client_read_line () =
    let rec find_newline () =
      let contents = Buffer.contents client_buf in
      match String.index_opt contents '\n' with
      | Some index ->
          let line = String.sub contents 0 index in
          Buffer.clear client_buf;
          Buffer.add_string client_buf
            (String.sub contents (index + 1)
               (String.length contents - index - 1));
          line
      | None ->
          let chunk = Bytes.create 4096 in
          let count = Unix.read out_read chunk 0 4096 in
          if count = 0 then failwith "client eof";
          Buffer.add_subbytes client_buf chunk 0 count;
          find_newline ()
    in
    find_newline ()
  in
  let client_write text =
    ignore (Unix.write in_write (Bytes.of_string text) 0 (String.length text))
  in
  let thread =
    Thread.create (fun () -> Acp.serve_stdio server ~input ~output ()) ()
  in
  client_write
    "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{\"clientCapabilities\":{\"elicitation\":{\"form\":{}}}}}\n";
  let init_line = client_read_line () in
  check "initialize answered" (contains init_line "\"id\":1");
  check "form elicitation capability parsed"
    server.Acp.capabilities.Acp.form_elicitation;
  client_write
    (Printf.sprintf
       "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"session/new\",\"params\":{\"cwd\":%s}}\n"
       (Json.to_string (Json.String tmp)));
  let new_line = client_read_line () in
  let session_id =
    match Json.parse new_line with
    | Ok json -> (
        match
          Option.bind (Json.find "result" json) (Json.find "sessionId")
        with
        | Some (Json.String id) -> id
        | _ -> failwith ("session id: " ^ new_line))
    | Error _ -> failwith "session parse"
  in
  client_write
    (Printf.sprintf
       "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"session/prompt\",\"params\":{\"sessionId\":%s,\"prompt\":[{\"type\":\"text\",\"text\":\"hi\"}]}}\n"
       (Json.to_string (Json.String session_id)));
  let request_line = client_read_line () in
  check "elicitation/create sent"
    (contains request_line "\"method\":\"elicitation/create\""
    && contains request_line "\"mode\":\"form\"");
  let request_id =
    match Json.parse request_line with
    | Ok json -> (
        match Json.find "id" json with
        | Some (Json.Number text) -> text
        | _ -> failwith "request id")
    | Error _ -> failwith "request parse"
  in
  client_write
    (Printf.sprintf
       "{\"jsonrpc\":\"2.0\",\"id\":%s,\"result\":{\"action\":\"accept\",\"content\":{\"choice\":\"a\"}}}\n"
       request_id);
  let prompt_line = client_read_line () in
  check "prompt answered after elicitation" (contains prompt_line "\"id\":3");
  (match !elicited with
  | Some (Ok response) ->
      check "elicitation answer mapped"
        (Form_elicitation.answer
           ~fields:
             [
               Json.Object
                 [
                   ("key", Json.String "choice");
                   ("type", Json.String "string");
                 ];
             ]
           ~action:"accept" ~content:(Json.find "content" response)
        = Some [ ("choice", Json.String "a") ])
  | _ -> failwith "elicitation result");
  Unix.close in_write;
  Thread.join thread;
  print_endline "test_mcp_wire2 ok"
