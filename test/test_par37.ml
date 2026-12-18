open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let parse text =
  match Json.parse text with
  | Ok value -> value
  | Error e -> failwith (Json.error_to_string e)

let field name json = Json.find name json

let () =
  (* auth.terminal false: no terminal type (JS truthiness) *)
  let result =
    Acp.initialize_result
      (parse
         {|{"clientCapabilities":{"auth":{"terminal":false}}}|})
  in
  let methods = Option.get (Json.as_array (Option.get (field "authMethods" result))) in
  check "terminal false no type" (field "type" (List.hd methods) = None);
  (* directories resolve/dedupe/drop cwd *)
  (match
     Acp.parse_directories ~cwd:"/a/b"
       [ "/a/b/"; "/a/./c"; "/a/x/../c"; "/a/c" ]
   with
   | Ok dirs -> check "directories resolved" (dirs = [ "/a/c" ])
   | Error _ -> failwith "directories");
  (* slash: whitespace split, "/ name" not a command *)
  check "slash tab" (Acp.detect_slash "/compact\tnow" = Some ("compact", "now"));
  check "slash space name" (Acp.detect_slash "/ compact" = None);
  check "slash alone" (Acp.detect_slash "/" = None);
  (* content semantics *)
  let prepared =
    match
      Acp.prepare_prompt
        (List.map parse
           [
             {|{"type":"text","text":"visible"}|};
             {|{"type":"text","text":"hidden","annotations":{"audience":["assistant"]}}|};
             {|{"type":"text","text":"ignored","annotations":{"audience":["user"]}}|};
             {|{"type":"image","data":"aGk=","mimeType":"image/png"}|};
             {|{"type":"resource","resource":{"uri":"file:///tmp/x.ts#L12","text":"code"}}|};
             {|{"type":"resource_link","uri":"https://example.com/a","name":"A"}|};
             {|{"type":"resource_link","uri":"file:///nonexistent-par37/x.txt","name":"x"}|};
           ])
    with
    | Ok prepared -> prepared
    | Error _ -> failwith "prepare"
  in
  check "visible text"
    (prepared.Acp.text
     = "visible\n[/tmp/x.ts:12]\ncode\n[A](https://example.com/a)\n\
        [x](file:///nonexistent-par37/x.txt)");
  check "synthetic" (prepared.Acp.synthetic = [ "hidden" ]);
  check "image data file"
    (prepared.Acp.files = [ ("data:image/png;base64,aGk=", Some "image") ]);
  (* empty image data/uri rejected *)
  (match
     Acp.prepare_prompt [ parse {|{"type":"image","data":"","uri":""}|} ]
   with
   | Error _ -> ()
   | Ok _ -> failwith "empty image accepted");
  (* steering validation *)
  let turn ~session_id:_ ~prompt:_ ~emit:_ = Ok (Json.Object []) in
  let server = Acp.create_server ~turn () in
  let responses =
    Acp.handle_line server
      {|{"jsonrpc":"2.0","id":9,"method":"_session/steering","params":{"sessionId":"ses_x"}}|}
  in
  (match responses with
   | [ response ] ->
       let error = Option.get (field "error" response) in
       check "steering invalid code"
         (field "code" error = Some (Json.Number "-32602"))
   | _ -> failwith "steering response");
  print_endline "test_par37 ok"
