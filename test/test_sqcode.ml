(* 0.1.13 codemode OCaml 化 + responses_ws sqrequest WS mode *)
open Ocaml_opencode_lib

let entries =
  [
    Codemode_exec.entry ~path:"read" ~description:"Read a file" ();
    Codemode_exec.entry ~path:"grep" ~description:"Search contents" ();
    Codemode_exec.entry ~path:"github.get_issue"
      ~description:"Get a GitHub issue" ();
  ]

let handler : Codemode_exec.handler =
  {
    call_tool =
      (fun path input ->
        let field name =
          match input with
          | Message.Object fields -> List.assoc_opt name fields
          | _ -> None
        in
        match path with
        | "read" ->
            Ok
              (Message.Object
                 [
                   ( "content",
                     Message.String
                       ("contents of "
                       ^ (match field "path" with
                          | Some (Message.String p) -> p
                          | _ -> "?")) );
                 ])
        | "grep" ->
            Ok
              (Message.Object
                 [ ("output", Message.String "match1\nmatch2") ])
        | "github.get_issue" ->
            Ok (Message.Object [ ("title", Message.String "bug") ])
        | _ ->
            Error
              (Codemode_exec.diagnostic "ToolFailure" ("no tool " ^ path)));
    agents = None;
  }

let () =
  (* no JS host: bogus runtime is ignored, nothing is spawned *)
  let host =
    Codemode_exec.spawn ~runtime:"/nonexistent/bun" ~entries ~handler ()
  in
  (* multi-tool orchestration + result backfill *)
  (match
     Codemode_exec.execute host ~session_id:"ses_1"
       "let a = tools.read {|{\"path\":\"README.md\"}|} in\n\
        let b = tools.grep { pattern = \"TODO\" } in\n\
        return (a.content ^ \"|\" ^ b.output)"
   with
   | Codemode_exec.Success { value; tool_calls; _ } ->
       assert (
         value
         = Message.String "contents of README.md|match1\nmatch2");
       assert (List.length tool_calls = 2);
       assert ((List.nth tool_calls 0).name = "read")
   | Codemode_exec.Failure { error; _ } ->
       failwith ("ocaml codemode failed: " ^ error.message));
  (* namespace bracket notation + field/index/list builtins *)
  (match
     Codemode_exec.execute host ~session_id:"ses_1"
       "let issue = tools.github.[\"get_issue\"] {|{\"id\":7}|} in\n\
        let xs = List.map (fun x -> x + 1) [1; 2; 3] in\n\
        return (issue.title ^ string_of_json xs)"
   with
   | Codemode_exec.Success { value; _ } ->
       assert (value = Message.String "bug[2,3,4]")
   | Codemode_exec.Failure { error; _ } ->
       failwith ("bracket codemode failed: " ^ error.message));
  (* parallel all *)
  (match
     Codemode_exec.execute host ~session_id:"ses_1"
       "let rs = all [fun () -> tools.read {|{\"path\":\"a\"}|};\n\
        fun () -> tools.read {|{\"path\":\"b\"}|}] in\n\
        return (rs.(0).content ^ rs.(1).content)"
   with
   | Codemode_exec.Success { value; _ } ->
       assert (value = Message.String "contents of acontents of b")
   | Codemode_exec.Failure { error; _ } ->
       failwith ("parallel codemode failed: " ^ error.message));
  (* search + inputs + session_id *)
  (match
     Codemode_exec.execute host ~session_id:"ses_42"
       "// @input: note <<'END'\nhello inputs\nEND\n\
        let found = search \"read\" in\n\
        return (session_id ^ \":\" ^ inputs.note)"
   with
   | Codemode_exec.Success { value; _ } ->
       assert (
         match value with
         | Message.String v ->
             String.length v >= 19
             && String.sub v 0 19 = "ses_42:hello inputs"
         | _ -> false)
   | Codemode_exec.Failure { error; _ } ->
       failwith ("search/inputs failed: " ^ error.message));
  (* unknown tool is a diagnostic failure, not a crash *)
  (match
     Codemode_exec.execute host ~session_id:"ses_1"
       "let x = tools.nope {|{}|} in return x"
   with
   | Codemode_exec.Failure _ -> ()
   | Codemode_exec.Success _ -> failwith "unknown tool must fail");
  (* JS/TS program: migration error, never run, never spawned *)
  (match
     Codemode_exec.execute host ~session_id:"ses_1"
       "const a = await tools.read({ path: 'README.md' }); return a.content"
   with
   | Codemode_exec.Failure { error; _ } ->
       assert (
         let needle = "JS/TS codemode program is not supported" in
         let rec find i =
           i + String.length needle <= String.length error.message
           && (String.sub error.message i (String.length needle) = needle
              || find (i + 1))
         in
         find 0)
   | Codemode_exec.Success _ -> failwith "JS program must not run");
  (* execute tool (program/journal path) runs OCaml too *)
  (match
     Codemode_exec.execute_tool host ~session_id:"ses_1"
       (Message.Object
          [
            ( "code",
              Message.String
                "let a = tools.read {|{\"path\":\"x\"}|} in return a.content" );
          ])
   with
   | Ok (text, None, _) -> assert (text = "contents of x")
   | Ok _ -> failwith "execute_tool shape"
   | Error message -> failwith message);
  Codemode_exec.shutdown host;
  (* limits *)
  let host =
    Codemode_exec.spawn ~runtime:"/nonexistent/bun" ~entries ~handler
      ~limits:
        { Codemode_exec.no_limits with max_tool_calls = Some 1 }
      ()
  in
  (match
     Codemode_exec.execute host ~session_id:"ses_1"
       "let a = tools.read {|{\"path\":\"a\"}|} in\n\
        let b = tools.read {|{\"path\":\"b\"}|} in return b"
   with
   | Codemode_exec.Failure { error; _ } ->
       assert (
         let m = error.message in
         String.length m > 0)
   | Codemode_exec.Success _ -> failwith "limit must fail");
  Codemode_exec.shutdown host;
  (* description instructs OCaml *)
  let desc =
    Codemode.execute_description ~full:false ~repl:false ~wait:false
  in
  assert (
    let rec contains i =
      i + 9 <= String.length desc
      && (String.sub desc i 9 = "Run OCaml" || contains (i + 1))
    in
    contains 0);
  (* sqrequest --ws echo against a local RFC 6455 server *)
  (match Sys.getenv_opt "OPENCODE_SQREQUEST" with
   | None -> ()
   | Some sqrequest ->
       let server = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
       Unix.setsockopt server Unix.SO_REUSEADDR true;
       Unix.bind server (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
       Unix.listen server 1;
       let port =
         match Unix.getsockname server with
         | Unix.ADDR_INET (_, p) -> p
         | _ -> failwith "no port"
       in
       let server_thread =
         Thread.create
           (fun () ->
             let client, _ = Unix.accept server in
             let buf = Bytes.create 65536 in
             let head = ref "" in
             while
               not
                 (let s = !head in
                  String.length s >= 4
                  && String.sub s (String.length s - 4) 4 = "\r\n\r\n")
             do
               let n = Unix.read client buf 0 (Bytes.length buf) in
               head := !head ^ Bytes.sub_string buf 0 n
             done;
             (* extract key, answer 101 *)
             let key =
               let lines = String.split_on_char '\n' !head in
               List.find_map
                 (fun line ->
                   let lower = String.lowercase_ascii line in
                   if
                     String.length lower > 18
                     && String.sub lower 0 18 = "sec-websocket-key:"
                   then
                     Some
                       (String.trim
                          (String.sub line 18
                             (String.length line - 18)))
                   else None)
                 lines
               |> Option.get
             in
             let response =
               "HTTP/1.1 101 Switching Protocols\r\nUpgrade: \
                websocket\r\nConnection: Upgrade\r\n\
                Sec-WebSocket-Accept: "
               ^ Websocket.accept_key key ^ "\r\n\r\n"
             in
             ignore
               (Unix.write client (Bytes.of_string response) 0
                  (String.length response));
             (* read one masked text frame, echo unmasked *)
             let read_exact n =
               let b = Bytes.create n in
               let rec go off =
                 if off < n then
                   go (off + Unix.read client b off (n - off))
               in
               go 0;
               Bytes.to_string b
             in
             let header = read_exact 2 in
             let len = Char.code header.[1] land 0x7f in
             let mask = read_exact 4 in
             let payload = read_exact len in
             let text =
               String.init len (fun i ->
                   Char.chr
                     (Char.code payload.[i]
                     lxor Char.code mask.[i mod 4]))
             in
             let frame = Websocket.text_frame ("echo:" ^ text) in
             ignore
               (Unix.write client (Bytes.of_string frame) 0
                  (String.length frame));
             Thread.delay 0.2;
             Unix.close client)
           ()
       in
       let to_r, to_w = Unix.pipe ~cloexec:true () in
       let from_r, from_w = Unix.pipe ~cloexec:true () in
       let pid =
         Unix.create_process sqrequest [| sqrequest; "--ws" |] to_r
           from_w Unix.stderr
       in
       Unix.close to_r;
       Unix.close from_w;
       let write_line s =
         let b = Bytes.of_string (s ^ "\n") in
         ignore (Unix.write to_w b 0 (Bytes.length b))
       in
       let read_line () =
         let buf = Buffer.create 128 in
         let one = Bytes.create 1 in
         let rec go () =
           let n = Unix.read from_r one 0 1 in
           if n = 0 then Buffer.contents buf
           else if Bytes.get one 0 = '\n' then Buffer.contents buf
           else begin
             Buffer.add_bytes buf one;
             go ()
           end
         in
         go ()
       in
       write_line
         (Printf.sprintf
            "{\"init\":true,\"url\":\"ws://127.0.0.1:%d/responses\",\"headers\":{}}"
            port);
       assert (read_line () = "{\"ready\":true}");
       write_line "{\"message\":\"hello\"}";
       assert (read_line () = "{\"frame\":\"echo:hello\"}");
       write_line "{\"close\":true}";
       Thread.join server_thread;
       (try Unix.close to_w with _ -> ());
       (try Unix.close from_r with _ -> ());
       (try ignore (Unix.waitpid [] pid) with _ -> ());
       Unix.close server);
  print_endline "test_sqcode ok"
