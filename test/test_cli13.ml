open Ocaml_opencode_lib

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let assert_contains name hay needle =
  let hn = String.length hay and nn = String.length needle in
  let rec go i = i + nn <= hn && (String.sub hay i nn = needle || go (i + 1)) in
  assert_true name (go 0)

(* masked client frame *)
let client_frame payload =
  let len = String.length payload in
  let mask = "\x01\x02\x03\x04" in
  let header =
    if len < 126 then
      String.init 2 (fun i ->
          if i = 0 then '\x81' else Char.chr (0x80 lor len))
    else
      String.init 4 (fun i ->
          match i with
          | 0 -> '\x81'
          | 1 -> Char.chr (0x80 lor 126)
          | 2 -> Char.chr (len lsr 8)
          | _ -> Char.chr (len land 0xff))
  in
  header ^ mask
  ^ String.init len (fun i ->
        Char.chr (Char.code payload.[i] lxor Char.code mask.[i mod 4]))

let write_all fd text =
  let bytes = Bytes.of_string text in
  let rec go offset =
    if offset < Bytes.length bytes then
      go (offset + Unix.write fd bytes offset (Bytes.length bytes - offset))
  in
  go 0

type conn = { fd : Unix.file_descr; mutable pending : string }

let connect port =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  write_all fd
    "GET / HTTP/1.1\r\nhost: localhost\r\nHost: 127.0.0.1\r\nUpgrade: websocket\r\n\
     Connection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\
     Sec-WebSocket-Version: 13\r\n\r\n";
  let buf = Buffer.create 1024 in
  let chunk = Bytes.create 4096 in
  let rec read_headers () =
    let text = Buffer.contents buf in
    let rec find i =
      if i + 4 > String.length text then None
      else if String.sub text i 4 = "\r\n\r\n" then Some i
      else find (i + 1)
    in
    match find 0 with
    | Some i ->
        assert_contains "upgrade 101" (String.sub text 0 i) "101";
        {
          fd;
          pending =
            String.sub text (i + 4) (String.length text - i - 4);
        }
    | None ->
        let n = Unix.read fd chunk 0 (Bytes.length chunk) in
        assert_true "handshake read" (n > 0);
        Buffer.add_subbytes buf chunk 0 n;
        read_headers ()
  in
  read_headers ()

let recv_text conn =
  let chunk = Bytes.create 65536 in
  let rec frame () =
    let data = conn.pending in
    if String.length data < 2 then fill ()
    else
      let len0 = Char.code data.[1] land 0x7f in
      let header, len =
        if len0 < 126 then (2, len0)
        else if len0 = 126 then
          if String.length data < 4 then (-1, 0)
          else
            (4, (Char.code data.[2] lsl 8) lor Char.code data.[3])
        else (-1, 0)
      in
      if header < 0 || String.length data < header + len then fill ()
      else begin
        conn.pending <-
          String.sub data (header + len)
            (String.length data - header - len);
        String.sub data header len
      end
  and fill () =
    let n = Unix.read conn.fd chunk 0 (Bytes.length chunk) in
    assert_true "frame read" (n > 0);
    conn.pending <- conn.pending ^ Bytes.sub_string chunk 0 n;
    frame ()
  in
  frame ()

let rpc conn id method_ params =
  write_all conn.fd
    (client_frame
       (Json.to_string
          (Json.Object
             [
               ("jsonrpc", Json.String "2.0");
               ("id", Json.Number (string_of_int id));
               ("method", Json.String method_);
               ("params", params);
             ])));
  recv_text conn

let port_of url = int_of_string (String.sub url 15 (String.length url - 15))

let handshake conn id role =
  rpc conn id "simulation.handshake"
    (Json.Object
       [
         ( "client",
           Json.Object
             [ ("name", Json.String "driver"); ("version", Json.String "1") ] );
         ("expectedRole", Json.String role);
         ("offeredVersions", Json.Array [ Json.Number "1" ]);
         ("requiredCapabilities", Json.Array []);
         ("optionalCapabilities", Json.Array []);
       ])

let () =
  (* --- simulated tools in model_tools: codemode catalog by
     default, direct when codemode:false, denied dropped --- *)
  let simulated =
    [
      ( "sim_echo",
        "echo tool",
        Message.Object [ ("type", Message.String "object") ],
        None,
        "sim_echo",
        true,
        "sim_echo" );
      ( "sim_direct",
        "direct tool",
        Message.Object [ ("type", Message.String "object") ],
        None,
        "sim_direct",
        false,
        "sim_direct" );
      ( "sim_denied",
        "denied tool",
        Message.Object [ ("type", Message.String "object") ],
        None,
        "sim_secret",
        false,
        "sim_denied" );
    ]
  in
  let tools =
    Runner_provider.model_tools ~simulated ~denied_actions:[ "sim_secret" ] ()
  in
  let names = List.map (fun (t : Provider_openai.tool) -> t.name) tools in
  assert_true "direct simulated offered" (List.mem "sim_direct" names);
  assert_true "codemode simulated not direct" (not (List.mem "sim_echo" names));
  assert_true "denied simulated dropped" (not (List.mem "sim_denied" names));
  let execute =
    List.find (fun (t : Provider_openai.tool) -> t.name = "execute") tools
  in
  assert_true "execute offered" (execute.name = "execute");
  let catalog_paths =
    List.map
      (fun (entry : Codemode_exec.tool_entry) -> entry.path)
      !Runner_provider.simulated_catalog_entries
  in
  assert_true "catalog carries sim_echo" (List.mem "sim_echo" catalog_paths);
  assert_true "catalog excludes denied"
    (not (List.mem "sim_denied" catalog_paths));
  assert_contains "catalog text carries sim_echo"
    (Codemode_exec.catalog_text !Runner_provider.simulated_catalog_entries)
    "sim_echo";
  (* --- Tool_loop dispatch to simulated handler --- *)
  let context =
    Tool_loop.make_context ~cwd:"/tmp" ~session_id:"ses_1"
      ~policy:(Permission.from_rules [ [ { Permission.action = "*"; resource = "*"; effect = Permission.Allow } ] ]) ~ask:(fun _ -> (Permission.Once, None))
      ~simulated_tools:[ ("sim_echo", "sim_echo") ]
      ~simulated_handler:(fun name input ->
        assert_true "handler name" (name = "sim_echo");
        Ok
          ( [ Message.ToolText { text = "echoed" } ],
            Some input,
            None ))
      ()
  in
  let settled =
    Tool_loop.execute_call context
      {
        Tool_loop.id = "call_1";
        name = "sim_echo";
        input = Message.Object [ ("text", Message.String "hi") ];
        provider_executed = false;
      }
  in
  (match settled.Tool_loop.outcome with
  | Tool_loop.Completed { content; _ } ->
      assert_true "simulated completed"
        (content = [ Message.ToolText { text = "echoed" } ])
  | _ -> failwith "simulated call not completed");
  (* --- generation guard + invoke over the Drive socket --- *)
  let provider =
    Simulated_provider.start ~endpoint:"ws://127.0.0.1:0" ~version:"2.5.1"
  in
  let conn = connect (port_of (Simulated_provider.url provider)) in
  ignore (handshake conn 1 "backend");
  let attach id =
    rpc conn id "tool.attach"
      (Json.Object
         [
           ( "tools",
             Json.Array
               [
                 Json.Object
                   [
                     ("name", Json.String "echo");
                     ("description", Json.String "echo");
                     ( "inputSchema",
                       Json.Object [ ("type", Json.String "object") ] );
                   ];
               ] );
         ])
  in
  ignore (attach 2);
  let generation, registrations =
    Simulated_provider.registrations_snapshot provider
  in
  assert_true "registration recorded" (List.length registrations = 1);
  ignore (attach 3);
  (match
     (try
        Simulated_provider.invoke_tool provider ~name:"echo"
       ~input:(Json.Object []) ~session_id:"ses_1" ~agent:"build"
       ~message_id:"msg_1" ~call_id:"call_1" ~progress:(fun _ -> ())
       ~generation:(Some generation) ()
      with Failure message -> Error message)
   with
  | Error message ->
      assert_contains "stale generation" message
        "Simulated tool registration is no longer active: echo"
  | Ok _ -> failwith "stale generation invoked");
  Simulated_provider.stop provider;
  (* --- frontend ui endpoint --- *)
  let typed = ref "" in
  let harness : Drive_ui.harness =
    {
      capture =
        (fun () ->
          Json.Object
            [
              ("cols", Json.Number "80");
              ("rows", Json.Number "24");
              ("cursor", Json.Array [ Json.Number "0"; Json.Number "0" ]);
              ("lines", Json.Array []);
            ]);
      state =
        (fun () ->
          Json.Object
            [ ("focused", Json.Null); ("elements", Json.Array []) ]);
      snapshot =
        (fun () ->
          Json.Object
            [
              ("format", Json.String "opencode-ui-snapshot-v1");
              ("nodes", Json.Array []);
            ]);
      matches = (fun text -> text = "hello");
      execute =
        (fun method_ params ->
          match method_ with
          | "ui.type" ->
              (match Json.find "text" params with
              | Some (Json.String text) -> typed := !typed ^ text
              | _ -> ());
              Ok (Json.Object [ ("elements", Json.Array []) ])
          | "ui.resize" -> Error "resize cols and rows must be positive integers"
          | other -> Error ("unhandled " ^ other));
    }
  in
  let ui =
    Drive_ui.start ~endpoint:"ws://127.0.0.1:0" ~version:"2.5.1" harness
  in
  let conn = connect (port_of (Drive_ui.url ui)) in
  let bad = handshake conn 1 "backend" in
  assert_contains "ui role mismatch" bad
    "Expected simulation endpoint role backend, received ui";
  let hello = handshake conn 2 "ui" in
  assert_contains "ui handshake role" hello "\"role\":\"ui\"";
  assert_contains "ui surface" hello "\"surface\":\"terminal\"";
  assert_contains "ui capability" hello "ui.capture";
  let capture = rpc conn 3 "ui.capture" (Json.Object []) in
  assert_contains "capture cols" capture "\"cols\":80";
  let matches =
    rpc conn 4 "ui.matches"
      (Json.Object [ ("text", Json.String "hello") ])
  in
  assert_contains "matches true" matches "true";
  let typed_result =
    rpc conn 5 "ui.type" (Json.Object [ ("text", Json.String "hi") ])
  in
  assert_contains "type returns state" typed_result "elements";
  assert_true "typed recorded" (!typed = "hi");
  let resize =
    rpc conn 6 "ui.resize"
      (Json.Object [ ("cols", Json.Number "0"); ("rows", Json.Number "0") ])
  in
  assert_contains "resize error" resize
    "resize cols and rows must be positive integers";
  let recording = rpc conn 7 "ui.recording.finish" (Json.Object []) in
  assert_contains "recording unavailable" recording
    "UI recording is not available";
  Drive_ui.stop ui;
  print_endline "test_cli13 ok"
