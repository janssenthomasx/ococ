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
  (* --- ACP background child (turn.ts handoff/followBackground):
     updates after the root turn ends reach the wire through the
     background writer instead of being dropped with
     current_emit = None. --- *)
  let turn ~session_id:_ ~prompt:_ ~emit:_ = Ok (Json.Object []) in
  let server = Acp.create_server ~turn () in
  let child =
    {
      Acp.child_id = "ses_child";
      parent_id = "ses_root";
      depth = 1;
      child_title = Some "kid";
    }
  in
  let written = ref [] in
  server.Acp.background_write <- Some (fun n -> written := n :: !written);
  server.Acp.capabilities <-
    { Acp.no_capabilities with child_session_updates = true };
  Acp.emit_child_live server ~root_session_id:"ses_root" child
    (Acp.Child_update (Acp.agent_message_chunk ~message_id:"msg_1" "late"));
  Acp.emit_child_live server ~root_session_id:"ses_root" child
    (Acp.Child_status { status = "completed"; error = None });
  let rendered = Json.to_string (Json.Array (List.rev !written)) in
  check "background child update written"
    (List.length !written = 2
    && contains rendered "opencode/session/child_update"
    && contains rendered "late"
    && contains rendered "completed");
  (* Without child-session-updates the projected update still
     lands on the root session after the turn. *)
  written := [];
  server.Acp.capabilities <- Acp.no_capabilities;
  Acp.emit_child_live server ~root_session_id:"ses_root" child
    (Acp.Child_update (Acp.agent_message_chunk ~message_id:"msg_2" "yo"));
  Acp.emit_session_update server ~session_id:"ses_root"
    (Acp.agent_message_chunk ~message_id:"msg_3" "woken");
  let rendered = Json.to_string (Json.Array (List.rev !written)) in
  check "background fallback + woken turn written"
    (List.length !written = 2
    && contains rendered "session/update"
    && contains rendered "\"sessionId\":\"ses_root\""
    && contains rendered "woken");
  (* In-flight dispatch still buffers ahead of the response. *)
  written := [];
  let buffered = ref [] in
  server.Acp.current_emit <- Some (fun n -> buffered := n :: !buffered);
  Acp.emit_child_live server ~root_session_id:"ses_root" child
    (Acp.Child_update (Acp.agent_message_chunk ~message_id:"msg_4" "live"));
  check "dispatch buffer wins while turn runs"
    (List.length !buffered = 1 && !written = []);
  server.Acp.current_emit <- None;

  (* --- serve_stdio multiplex: a background thread's
     server->client request routes its response while the main
     loop is idle, and a background notification is written. --- *)
  let in_read, in_write = Unix.pipe () in
  let out_read, out_write = Unix.pipe () in
  let server2 = Acp.create_server ~turn () in
  let serve_thread =
    Thread.create
      (fun () ->
        Acp.serve_stdio server2
          ~input:(Unix.in_channel_of_descr in_read)
          ~output:(Unix.out_channel_of_descr out_write)
          ())
      ()
  in
  let write_line fd text =
    let bytes = Bytes.of_string (text ^ "\n") in
    ignore (Unix.write fd bytes 0 (Bytes.length bytes))
  in
  let read_line fd =
    let buffer = Buffer.create 256 in
    let byte = Bytes.create 1 in
    let rec go () =
      let count = Unix.read fd byte 0 1 in
      if count = 0 then Buffer.contents buffer
      else if Bytes.get byte 0 = '\n' then Buffer.contents buffer
      else begin
        Buffer.add_bytes buffer byte;
        go ()
      end
    in
    go ()
  in
  write_line in_write
    "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":\
     {\"protocolVersion\":1,\"clientCapabilities\":{}}}";
  let init_response = read_line out_read in
  check "initialize responds" (contains init_response "\"id\":1");
  (* Background child notification with no dispatch in flight. *)
  Acp.emit_child_live server2 ~root_session_id:"ses_root" child
    (Acp.Child_update (Acp.agent_message_chunk ~message_id:"msg_5" "bg"));
  let notification = read_line out_read in
  check "background notification on wire"
    (contains notification "session/update" && contains notification "bg");
  (* Background permission ask: request goes out, response routes
     back to the waiting thread. *)
  let request =
    Permission.make_request ~session_id:"ses_child" ~action:"read"
      ~resources:[ "/tmp/x" ] ~tool_name:"read" ()
  in
  let reply = ref None in
  let ask_thread =
    Thread.create
      (fun () ->
        reply :=
          Some
            (Acp.request_permission server2 ~child ~cwd:"/tmp" request))
      ()
  in
  let ask_line = read_line out_read in
  check "background ask on wire"
    (contains ask_line "session/request_permission");
  let ask_id =
    match Json.parse ask_line with
    | Ok message -> (
        match Json.find "id" message with
        | Some (Json.Number text) -> text
        | _ -> failwith "ask id missing")
    | Error _ -> failwith "ask line not json"
  in
  write_line in_write
    (Printf.sprintf
       "{\"jsonrpc\":\"2.0\",\"id\":%s,\"result\":{\"outcome\":\
        {\"outcome\":\"selected\",\"optionId\":\"once\"}}}"
       ask_id);
  Thread.join ask_thread;
  check "background ask reply routed"
    (!reply = Some (Ok Permission.Once));
  Unix.close in_write;
  Thread.join serve_thread;

  (* --- simulated namespace catalog path (simulated-provider.ts
     draft.add name + options.namespace): catalog lists ns.leaf,
     direct name stays the exposed ns_leaf. --- *)
  let simulated =
    [
      ( "github_get_issue",
        "get issue",
        Message.Object [ ("type", Message.String "object") ],
        None,
        "github_get_issue",
        true,
        "github.get_issue" );
      ( "sim_direct",
        "direct",
        Message.Object [ ("type", Message.String "object") ],
        None,
        "sim_direct",
        false,
        "sim_direct" );
    ]
  in
  let tools = Runner_provider.model_tools ~simulated () in
  let names = List.map (fun (t : Provider_openai.tool) -> t.name) tools in
  check "namespaced simulated not direct"
    (not (List.mem "github_get_issue" names));
  let catalog_paths =
    List.map
      (fun (entry : Codemode_exec.tool_entry) -> entry.path)
      !Runner_provider.simulated_catalog_entries
  in
  check "catalog path is ns.leaf"
    (List.mem "github.get_issue" catalog_paths
    && not (List.mem "github_get_issue" catalog_paths));
  print_endline "test_wire8 ok"
