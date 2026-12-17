open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("sqinteg: " ^ name)

let write_script path body =
  let oc = open_out path in
  output_string oc body;
  close_out oc;
  Unix.chmod path 0o755

let () =
  (* mode parsing *)
  check "mode default" (Sqrequest.mode_of_string None = Sqrequest.Auto);
  check "mode sqrequest"
    (Sqrequest.mode_of_string (Some "sqrequest")
     = Sqrequest.Sqrequest_only);
  check "mode bun removed, behaves as auto"
    (Sqrequest.mode_of_string (Some "BUN") = Sqrequest.Auto);
  check "mode unknown auto"
    (Sqrequest.mode_of_string (Some "wat") = Sqrequest.Auto);
  (* frame codec *)
  let frame =
    Sqrequest.request_frame ~id:7 ~url:"https://x.test/v1"
      ~method_:"POST"
      ~headers:[ ("authorization", "Bearer s"); ("x-empty", "") ]
      ~body:"{\"a\":1}"
  in
  check "frame meta+body"
    (String.length frame > 10
    && String.sub frame (String.length frame - 7) 7 = "{\"a\":1}");
  check "cancel frame"
    (Sqrequest.cancel_frame ~id:7 = "{\"id\":7,\"cancel\":true}\n");
  (match
     Sqrequest.parse_response_frame
       "{\"id\":7,\"type\":\"head\",\"status\":429,\"headers\":\
        {\"retry-after-ms\":\"5\"}}"
   with
   | Some (Sqrequest.Head { id = 7; status = 429; headers }) ->
       check "head headers" (headers = [ ("retry-after-ms", "5") ])
   | _ -> check "head frame" false);
  (match
     Sqrequest.parse_response_frame "{\"id\":7,\"type\":\"chunk\",\"len\":3}"
   with
   | Some (Sqrequest.Chunk { id = 7; len = 3 }) -> ()
   | _ -> check "chunk frame" false);
  check "bad frame" (Sqrequest.parse_response_frame "nope" = None);
  (* fake sqrequest: --curl-compat one-shot success *)
  let dir = Filename.temp_file "sqinteg-" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o755;
  let ok_sq = Filename.concat dir "sqrequest-ok" in
  write_script ok_sq
    "#!/bin/sh\ncat >/dev/null\nprintf 'HTTP/1.1 200 OK\\r\\n\
     content-type: text/event-stream\\r\\n\\r\\ndata: hi\\n\\n'\n";
  (* fake scripts speak one-shot only; pin that engine here,
     host mode is covered by test_sqhost *)
  Unix.putenv "OPENCODE_SQREQUEST_HOST" "0";
  Unix.putenv "OPENCODE_SQREQUEST" ok_sq;
  Unix.putenv "OPENCODE_TRANSPORT" "sqrequest";
  check "find env" (Sqrequest.find () = Some ok_sq);
  let request =
    Provider_transport.make_request ~url:"https://example.invalid/v1"
      ~body:"{}" ()
  in
  (match Provider_transport.send_collect request with
   | Ok (_, body) -> check "sqrequest body" (body = "data: hi\n\n")
   | Error e -> check ("sqrequest send: " ^ e.message) false);
  check "engine sqrequest"
    (match !Sqrequest.last_engine with
     | Some (Sqrequest.Sqrequest _) -> true
     | _ -> false);
  (* sqrequest-only with missing binary fails loudly, no fallback *)
  Unix.putenv "OPENCODE_SQREQUEST" (Filename.concat dir "absent");
  (match Provider_transport.send_collect request with
   | Error _ -> ()
   | Ok _ -> check "missing sqrequest must fail" false);
  (* auto: a failing sqrequest is final, no fallback retry on
     another engine *)
  let bad_sq = Filename.concat dir "sqrequest-bad" in
  write_script bad_sq "#!/bin/sh\ncat >/dev/null\necho boom >&2\nexit 1\n";
  Unix.putenv "OPENCODE_SQREQUEST" bad_sq;
  Unix.putenv "OPENCODE_TRANSPORT" "auto";
  (match Provider_transport.send_collect request with
   | Error _ -> ()
   | Ok _ -> check "failing sqrequest must not fall back" false);
  check "engine stays sqrequest after failure"
    (match !Sqrequest.last_engine with
     | Some (Sqrequest.Sqrequest _) -> true
     | _ -> false);
  print_endline "test_sqinteg ok"
