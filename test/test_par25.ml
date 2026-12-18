(* par25 codemode: repl persistent bindings, suspend journal with
   fetch replay, agents/fetch/Bun extension globals on the OCaml
   surface (original: core codemode repl.ts/fetch.ts/agents.ts/
   bun.ts). *)
open Ocaml_opencode_lib

module CE = Codemode_exec

let entry path =
  {
    CE.path;
    description = path;
    signature = "tools." ^ path ^ "(input: object): Promise<object>";
    freeform = false;
    parameters = [];
    namespace_description = [];
    input_schema = None;
    output_schema = None;
    pinned = false;
  }

let entries = [ entry "read" ]

let value_of = function
  | CE.Success { value; _ } -> value
  | CE.Failure { error; _ } ->
      failwith ("expected success: " ^ error.kind ^ " " ^ error.message)

let failure_of = function
  | CE.Failure { error; _ } -> error.message
  | CE.Success { value; _ } ->
      failwith ("expected failure, got " ^ Codemode.json_compact value)

let contains haystack needle =
  let rec go i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || go (i + 1))
  in
  needle = "" || go 0

let agents_handler seen =
  {
    CE.agent =
      (fun args ->
        seen := ("agent", args) :: !seen;
        Ok (Message.String "agent-result"));
    llm =
      (fun args ->
        seen := ("llm", args) :: !seen;
        Ok (Message.String "llm-result"));
    agent_start =
      (fun args ->
        seen := ("agent_start", args) :: !seen;
        Ok (Message.Object [ ("id", Message.String "w1") ]));
    worker =
      (fun op args ->
        seen := ("worker:" ^ op, args) :: !seen;
        Ok (Message.String ("worker-" ^ op)));
  }

let handler seen =
  {
    CE.call_tool =
      (fun path _ ->
        match path with
        | "read" -> Ok (Message.Object [ ("value", Message.Int 7) ])
        | _ -> Ok Message.Null);
    agents = Some (agents_handler seen);
  }

(* Loopback HTTP server: /hello, /redirect -> /hello, /echo. *)
let start_server hits =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt sock Unix.SO_REUSEADDR true;
  Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen sock 8;
  let port =
    match Unix.getsockname sock with
    | Unix.ADDR_INET (_, port) -> port
    | _ -> assert false
  in
  let respond fd status headers body =
    let head =
      Printf.sprintf "HTTP/1.1 %d X\r\nContent-Length: %d\r\n%s\r\n" status
        (String.length body)
        (String.concat ""
           (List.map (fun (n, v) -> n ^ ": " ^ v ^ "\r\n") headers))
    in
    ignore (Unix.write_substring fd head 0 (String.length head));
    ignore (Unix.write_substring fd body 0 (String.length body))
  in
  ignore
    (Thread.create
       (fun () ->
         while true do
           let fd, _ = Unix.accept sock in
           ignore
             (Thread.create
                (fun () ->
                  let buf = Bytes.create 8192 in
                  let n = Unix.read fd buf 0 (Bytes.length buf) in
                  let request = Bytes.sub_string buf 0 n in
                  incr hits;
                  if contains request " /redirect" then
                    respond fd 302 [ ("Location", "/hello") ] ""
                  else if contains request " /echo" then
                    respond fd 201 [ ("X-Test", "yes") ] request
                  else respond fd 200 [] "hello-body";
                  Unix.close fd)
                ())
         done)
       ());
  port

let () =
  let seen = ref [] in
  let host = CE.spawn ~entries ~handler:(handler seen) () in
  let repl_mode =
    { Codemode.full = false; agents = true; repl = true; subagent = false }
  in
  (* repl bindings persist across execute calls, redeclarable *)
  let v =
    value_of
      (CE.execute host ~session_id:"s1" ~mode:repl_mode
         "let x = 40 ;; let y = x + 2 ;; return y")
  in
  assert (v = Message.Int 42);
  let v =
    value_of
      (CE.execute host ~session_id:"s1" ~mode:repl_mode "let z = x + y in return z")
  in
  assert (v = Message.Int 82);
  ignore
    (value_of
       (CE.execute host ~session_id:"s1" ~mode:repl_mode
          "let x = 1 ;; return x"));
  let v =
    value_of (CE.execute host ~session_id:"s1" ~mode:repl_mode "let z = x in return z")
  in
  assert (v = Message.Int 1);
  (* other session does not see them; repl off does not either *)
  let msg =
    failure_of (CE.execute host ~session_id:"s2" ~mode:repl_mode "let z = x in return z")
  in
  assert (contains msg "unbound value x");
  let msg =
    failure_of
      (CE.execute host ~session_id:"s1"
         ~mode:{ repl_mode with repl = false } "let z = x in return z")
  in
  assert (contains msg "unbound value x");
  (* closure binding persists in memory, snapshots as LostNative *)
  ignore
    (value_of
       (CE.execute host ~session_id:"s1" ~mode:repl_mode
          "let double = fun n -> n * 2 ;; return (double 3)"));
  let v =
    value_of
      (CE.execute host ~session_id:"s1" ~mode:repl_mode "let z = double 21 in return z")
  in
  assert (v = Message.Int 42);
  let snap = CE.snapshot host ~session_id:"s1" in
  (match snap.bindings with
  | Message.Object fields ->
      assert (List.assoc_opt "x" fields = Some (Message.Int 1));
      assert (
        List.assoc_opt "double" fields
        = Some (Message.Object [ ("$lostNative", Message.Bool true) ]))
  | _ -> assert false);
  let host2 = CE.spawn ~entries ~handler:(handler seen) () in
  CE.restore host2 snap;
  let v =
    value_of
      (CE.execute host2 ~session_id:"s1" ~mode:repl_mode "let z = x + y in return z")
  in
  assert (v = Message.Int 43);
  CE.drop_session host2 ~session_id:"s1";
  assert (CE.bindings host2 ~session_id:"s1" = []);
  assert (CE.session_bindings_info host ~session_id:"s1" <> []);

  (* agents extension globals, journaled execute_tool path *)
  let tool_value mode code =
    match
      CE.execute_tool host ~session_id:"s1" ~mode
        (Message.Object [ ("code", Message.String code) ])
    with
    | Ok (text, _, _) -> text
    | Error message -> failwith message
  in
  let text =
    tool_value repl_mode
      "let a = agent { prompt = \"scout\"; agent = \"explore\" } in \
       let l = llm { prompt = \"classify\" } in \
       let w = agent_start { agent = \"general\" } in \
       let r = worker_ask { id = w.id; prompt = \"again\" } in \
       return (a ^ \"|\" ^ l ^ \"|\" ^ r)"
  in
  assert (contains text "agent-result|llm-result|worker-ask");
  assert (List.mem_assoc "agent" !seen);
  assert (List.mem_assoc "llm" !seen);
  assert (List.mem_assoc "worker:ask" !seen);
  (* agent args: prompt first, options record second *)
  (match List.assoc_opt "agent" !seen with
  | Some [ Message.String "scout"; Message.Object fields ] ->
      assert (List.assoc_opt "agent" fields = Some (Message.String "explore"))
  | _ -> assert false);
  (* agents off: global unbound *)
  let text =
    tool_value
      { repl_mode with agents = false }
      "let a = agent { prompt = \"x\" } in return a"
  in
  assert (contains text "unbound value agent");

  (* fetch extension against loopback, permission + redirect *)
  let hits = ref 0 in
  let port = start_server hits in
  let base = Printf.sprintf "http://127.0.0.1:%d" port in
  let authorized = ref [] in
  CE.set_fetch_permission host
    ~authorize:(fun ~url ~save:_ ->
      authorized := url :: !authorized;
      Ok ())
    ~assert_not_denied:(fun ~url ~redirected_from:_ ->
      if contains url "/hello" then Ok () else Error "denied hop")
    ();
  let text =
    tool_value repl_mode
      (Printf.sprintf
         "let r = fetch \"%s/hello\" in return (r.body ^ \":\" ^ \
          string_of_json r.status)"
         base)
  in
  assert (contains text "hello-body:200");
  assert (!authorized <> []);
  let text =
    tool_value repl_mode
      (Printf.sprintf
         "let r = fetch \"%s/redirect\" in return (r.body ^ \":\" ^ \
          string_of_json r.redirected)"
         base)
  in
  assert (contains text "hello-body:true");
  let text =
    tool_value repl_mode
      (Printf.sprintf
         "let r = fetch { url = \"%s/echo\"; method = \"POST\"; \
          body = \"payload\" } in return r.body"
         base)
  in
  assert (contains text "POST /echo");
  assert (contains text "payload");
  (* file: and credential URLs refused before permission *)
  let before = List.length !authorized in
  let text = tool_value repl_mode "let r = fetch \"file:///etc/passwd\" in return r" in
  assert (contains text "fetch cannot be used for filesystem access");
  assert (List.length !authorized = before);

  (* Bun extension under full codemode *)
  let dir = Filename.temp_file "par25" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o755;
  let path = Filename.concat dir "note.txt" in
  let full_mode = { repl_mode with full = true } in
  let text =
    tool_value full_mode
      (Printf.sprintf
         "let n = Bun.write { path = \"%s\"; data = \"bun-data\" } in \
          let c = Bun.file_text \"%s\" in return c"
         path path)
  in
  assert (contains text "bun-data");
  let text =
    tool_value full_mode
      (Printf.sprintf "let g = Bun.glob { cwd = \"%s\" } in return g" dir)
  in
  assert (contains text "note.txt");
  (* bun off in plain mode *)
  let text =
    tool_value repl_mode
      (Printf.sprintf "let c = Bun.file_text \"%s\" in return c" path)
  in
  assert (contains text "unbound value Bun");

  (* suspend journal: settled fetch replays, no refetch on resume *)
  let hits_before = !hits in
  let gate = Mutex.create () in
  Mutex.lock gate;
  let read_calls = ref 0 in
  let slow_handler =
    {
      CE.call_tool =
        (fun path _ ->
          match path with
          | "read" ->
              incr read_calls;
              if !read_calls = 1 then begin
                Mutex.lock gate;
                Mutex.unlock gate
              end;
              Ok (Message.Object [ ("value", Message.Int 7) ])
          | _ -> Ok Message.Null);
      agents = Some (agents_handler seen);
    }
  in
  let code =
    Printf.sprintf
      "let r = fetch \"%s/hello\" in let body = r.body in let a = \
       tools.read { path = \"x\" } in return (body ^ string_of_json a.value)"
      base
  in
  let program =
    CE.make_program ~entries ~handler:slow_handler ~mode:repl_mode
      ~session_id:"s9" ~run_id:"par25-fetch" code
  in
  CE.set_program_tool_kind program "read" CE.Idempotent;
  let result = ref None in
  let thread =
    Thread.create
      (fun () -> result := Some (CE.run_program program))
      ()
  in
  let rec wait_read n =
    if !read_calls >= 1 then ()
    else if n <= 0 then failwith "read never called"
    else begin
      Thread.delay 0.01;
      wait_read (n - 1)
    end
  in
  wait_read 500;
  let state =
    match CE.suspend_program program with
    | Ok (CE.Suspended state) -> state
    | Ok _ -> failwith "expected suspended"
    | Error e -> failwith e.message
  in
  Mutex.unlock gate;
  Thread.join thread;
  let resumed =
    CE.resume_program ~entries ~handler:slow_handler state
  in
  CE.set_program_tool_kind resumed "read" CE.Idempotent;
  (match CE.run_program resumed with
  | Ok (CE.Completed outcome) ->
      assert (value_of outcome = Message.String "hello-body7")
  | Ok _ -> failwith "expected completed"
  | Error e -> failwith e.message);
  (* exactly one HTTP hit across suspend+resume: fetch replayed *)
  assert (!hits = hits_before + 1);
  print_endline "test_par25 ok"
