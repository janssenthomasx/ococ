open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let field name json = Json.find name json
let str_field name json = Option.bind (field name json) Json.as_string

let () =
  (* Shared store + persist hook: a second server over the same
     store lists/loads the session; delete removes it for both. *)
  let store = Session_store.create_store () in
  let persisted = ref [] in
  let turn ~session_id:_ ~prompt ~emit =
    emit (Acp.agent_message_chunk ~message_id:"m" prompt.Acp.text);
    Ok (Acp.prompt_response ~terminal:Acp.Succeeded ())
  in
  let server =
    Acp.create_server ~turn ~store
      ~persist:(fun s -> persisted := s.Session.id :: !persisted)
      ()
  in
  let rpc server line = Acp.handle_line server line in
  let result_of responses =
    match responses with
    | r :: _ -> Option.get (field "result" r)
    | [] -> failwith "no response"
  in
  let created =
    result_of
      (rpc server
         {|{"jsonrpc":"2.0","id":1,"method":"session/new","params":{"cwd":"/tmp","mcpServers":[]}}|})
  in
  let session_id = Option.get (str_field "sessionId" created) in
  check "persist on new" (List.mem session_id !persisted);
  let server2 = Acp.create_server ~turn ~store () in
  let listed =
    result_of
      (rpc server2
         {|{"jsonrpc":"2.0","id":2,"method":"session/list","params":{"cwd":"/tmp"}}|})
  in
  (match field "sessions" listed with
   | Some (Json.Array [ one ]) ->
       check "shared store list" (str_field "sessionId" one = Some session_id)
   | _ -> failwith "shared store list shape");
  let mismatch =
    rpc server2
      (Printf.sprintf
         {|{"jsonrpc":"2.0","id":3,"method":"session/load","params":{"sessionId":%S,"cwd":"/elsewhere","mcpServers":[]}}|}
         session_id)
  in
  check "load mismatch from location"
    (match mismatch with
     | [ r ] -> field "error" r <> None
     | _ -> false);
  ignore
    (rpc server2
       (Printf.sprintf
          {|{"jsonrpc":"2.0","id":4,"method":"session/delete","params":{"sessionId":%S}}|}
          session_id));
  check "delete removes from shared store"
    (Session_store.get store session_id = None);

  (* Concurrent dispatch over stdio: while a prompt turn blocks,
     cancel + steering + a second prompt are handled; updates
     stream before the prompt response; cancel settles the prompt
     as cancelled. *)
  let release = ref false in
  let cancelled = ref [] in
  let steered = ref false in
  let slow_turn ~session_id:_ ~prompt ~emit =
    emit (Acp.agent_message_chunk ~message_id:"m" "first");
    while not !release do
      Thread.delay 0.01
    done;
    ignore prompt;
    Ok (Acp.prompt_response ~terminal:Acp.Succeeded ())
  in
  let server3 = Acp.create_server ~turn:slow_turn () in
  server3.Acp.cancel_handler <-
    Some
      (fun id ->
        cancelled := id :: !cancelled;
        release := true);
  server3.Acp.steer_handler <-
    Some
      (fun _ _ ->
        steered := true;
        true);
  let in_r, in_w = Unix.pipe () in
  let out_r, out_w = Unix.pipe () in
  let input = Unix.in_channel_of_descr in_r in
  let output = Unix.out_channel_of_descr out_w in
  let serve_thread =
    Thread.create (fun () -> Acp.serve_stdio server3 ~input ~output ()) ()
  in
  let send line =
    let text = line ^ "\n" in
    ignore (Unix.write in_w (Bytes.of_string text) 0 (String.length text))
  in
  let lines = ref [] in
  let reader =
    Thread.create
      (fun () ->
        let ic = Unix.in_channel_of_descr out_r in
        try
          while true do
            lines := input_line ic :: !lines
          done
        with End_of_file -> ())
      ()
  in
  let wait_for pred =
    let deadline = Unix.gettimeofday () +. 5.0 in
    while
      (not (List.exists pred !lines)) && Unix.gettimeofday () < deadline
    do
      Thread.delay 0.01
    done;
    List.exists pred !lines
  in
  let contains needle line =
    let n = String.length needle and m = String.length line in
    let rec go i = i + n <= m && (String.sub line i n = needle || go (i + 1)) in
    go 0
  in
  send
    {|{"jsonrpc":"2.0","id":1,"method":"session/new","params":{"cwd":"/tmp","mcpServers":[]}}|};
  check "new response" (wait_for (contains {|"id":1|}));
  let new_line = List.find (contains {|"id":1|}) !lines in
  let sid =
    match Json.parse new_line with
    | Ok json ->
        Option.get
          (str_field "sessionId" (Option.get (field "result" json)))
    | Error _ -> failwith "parse new"
  in
  send
    (Printf.sprintf
       {|{"jsonrpc":"2.0","id":2,"method":"session/prompt","params":{"sessionId":%S,"prompt":[{"type":"text","text":"hi"}]}}|}
       sid);
  (* streaming: the chunk arrives while the turn is still blocked *)
  check "update streams before response"
    (wait_for (contains "agent_message_chunk")
    && not (List.exists (contains {|"id":2|}) !lines));
  (* second concurrent prompt on same session fails fast *)
  send
    (Printf.sprintf
       {|{"jsonrpc":"2.0","id":3,"method":"session/prompt","params":{"sessionId":%S,"prompt":[{"type":"text","text":"again"}]}}|}
       sid);
  check "concurrent prompt rejected"
    (wait_for (contains "already has an active ACP prompt"));
  (* steering handled during the turn *)
  send
    (Printf.sprintf
       {|{"jsonrpc":"2.0","id":4,"method":"_session/steering","params":{"sessionId":%S,"prompt":[{"type":"text","text":"steer"}]}}|}
       sid);
  check "steer during turn" (wait_for (contains "injected") && !steered);
  (* cancel handled during the turn and settles it cancelled *)
  send
    (Printf.sprintf
       {|{"jsonrpc":"2.0","method":"session/cancel","params":{"sessionId":%S}}|}
       sid);
  check "cancel during turn" (wait_for (contains {|"id":2|}));
  check "cancel handler ran" (!cancelled = [ sid ]);
  let prompt_line = List.find (contains {|"id":2|}) !lines in
  check "stopReason cancelled" (contains {|"stopReason":"cancelled"|} prompt_line);
  Unix.close in_w;
  Thread.join serve_thread;
  Unix.close out_w;
  Thread.join reader;
  print_endline "test_par57 ok"
