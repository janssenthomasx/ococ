open Ocaml_opencode_lib

let call state method_ path =
  let request =
    match
      Http_server.parse_request
        (Printf.sprintf "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: 0\r\n\r\n" method_
           path)
    with
    | Ok request -> request
    | Error message -> failwith message
  in
  Http_server.handle ~handler:(Server_gap.handler state) request

let () =
  (* capabilities record carries tools_async (test_tui_wiring regression) *)
  let caps : Models_catalog.capabilities =
    {
      tools = true;
      input = [ "text" ];
      output = [ "text" ];
      temperature = None;
      reasoning_updates = None;
      tools_async = Some true;
      reasoning_block_binding = None;
        tools_freeform = None; tools_updates = []; system_updates = None;
    }
  in
  assert (caps.tools_async = Some true);
  (* vcs info outside any repo: no provider field
     (test_server2 regression: TMPDIR inside repo made temp dir a repo) *)
  let dir = Filename.temp_file ~temp_dir:"/tmp" "audit7" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let state = Server_gap.make_state ~directory:dir () in
  let response = call state "GET" "/api/vcs" in
  assert (response.status = 200);
  (match Json.parse response.body with
  | Ok json -> (
      match Json.find "data" json with
      | Some (Json.Object fields) ->
          assert (not (List.mem_assoc "provider" fields))
      | _ -> failwith "vcs data")
  | Error e -> failwith (Json.error_to_string e));
  (* validation ordering: local > arity > global, duplicate first *)
  let run args =
    let tmp = Filename.temp_file "audit7" ".txt" in
    let oc = open_out tmp in
    let old_out = Unix.dup Unix.stdout in
    let old_err = Unix.dup Unix.stderr in
    Unix.dup2 (Unix.descr_of_out_channel oc) Unix.stdout;
    Unix.dup2 (Unix.descr_of_out_channel oc) Unix.stderr;
    let code = try Cli.run args with _ -> -1 in
    flush stdout;
    flush stderr;
    Unix.dup2 old_out Unix.stdout;
    Unix.dup2 old_err Unix.stderr;
    close_out oc;
    let ic = open_in tmp in
    let text = really_input_string ic (in_channel_length ic) in
    close_in ic;
    Sys.remove tmp;
    (code, text)
  in
  let contains hay needle =
    let n = String.length needle and h = String.length hay in
    let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
    go 0
  in
  let check args needle =
    let code, text = run (Array.of_list ("opencode" :: args)) in
    assert (code = 1);
    assert (contains text needle)
  in
  check [ "auth"; "list"; "--format"; "bogus"; "extra" ]
    "Invalid value for flag --format";
  check [ "pair"; "--url"; "notaurl"; "extra" ]
    "Invalid value for flag --url";
  check [ "pair"; "--url"; "a"; "--url"; "b" ] "2 occurrences";
  check [ "api"; "--log-level"; "bogus" ] "Missing required argument";
  check [ "api"; "--log-level"; "bogus"; "a"; "b"; "c" ]
    "Unexpected positional argument";
  check [ "auth"; "list"; "extra"; "--log-level"; "bogus" ]
    "Unexpected positional argument";
  print_endline "test_audit7 ok"
