open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("test_ut_core14: " ^ name)

let contains haystack needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec go i =
    i + nlen <= hlen && (String.sub haystack i nlen = needle || go (i + 1))
  in
  nlen = 0 || go 0

(* ---------- util/error-summary.test.ts ---------- *)
let () =
  let root =
    Error_summary.make ~name:"Error"
      ~message:"connect ECONNREFUSED 127.0.0.1:443"
      ~code:(`String "ECONNREFUSED") ~errno:(-61.) ()
  in
  let error =
    Error_summary.make ~name:"Error"
      ~message:
        "Incompatible auth server: does not support dynamic client registration"
      ~cause:root ()
  in
  (match Error_summary.from (Some error) with
  | [ first; second ] ->
      check "error-summary first type" (first.Error_summary.type_ = "Error");
      check "error-summary first message"
        (first.message
        = Some
            "Incompatible auth server: does not support dynamic client \
             registration");
      check "error-summary first no code" (first.code = None && first.errno = None);
      check "error-summary second type" (second.type_ = "Error");
      check "error-summary second message"
        (second.message = Some "connect ECONNREFUSED 127.0.0.1:443");
      check "error-summary second code"
        (second.code = Some (`String "ECONNREFUSED"));
      check "error-summary second errno" (second.errno = Some (-61.))
  | _ -> check "error-summary chain length" false);
  let summary =
    Error_summary.from
      (Some (Error_summary.make ~name:"Error" ~message:"" ()))
  in
  (match summary with
  | [ only ] ->
      check "error-summary empty message omitted"
        (only.type_ = "Error" && only.message = None)
  | _ -> check "error-summary empty length" false);
  (match
     Error_summary.to_json
       (Some (Error_summary.make ~name:"Error" ~message:"" ()))
   with
  | Message.Array [ Message.Object fields ] ->
      check "error-summary no stack" (not (List.mem_assoc "stack" fields));
      check "error-summary json shape" (fields = [ ("type", Message.String "Error") ])
  | _ -> check "error-summary json shape" false)

(* ---------- pty/info-schema.test.ts ---------- *)
let () =
  let sample pid =
    Json.Object
      [
        ("id", Json.String "pty_01J5Y5H0AH4Q4NXJ6P4C3P5V2K");
        ("title", Json.String "demo");
        ("command", Json.String "cmd.exe");
        ("args", Json.Array []);
        ("cwd", Json.String "C:\\");
        ("status", Json.String "running");
        ("pid", Json.Number (string_of_int pid));
      ]
  in
  (match Pty_info.decode (sample 0) with
  | Ok info -> check "pty info pid 0" (info.Pty.pid = 0)
  | Error _ -> check "pty info pid 0" false);
  (match Pty_info.decode (sample (-1)) with
  | Ok _ -> check "pty info negative pid rejected" false
  | Error _ -> ())

(* ---------- pty/protocol.test.ts ---------- *)
let () =
  check "pty decode text"
    (Pty_protocol.decode_input (Pty_protocol.Text "ready") = Some "ready");
  check "pty decode invalid binary dropped"
    (Pty_protocol.decode_input (Pty_protocol.Binary "\xff\xfe\xfd") = None);
  check "pty decode valid binary"
    (Pty_protocol.decode_input (Pty_protocol.Binary "hello") = Some "hello");
  (* ArrayBuffer form carries the same bytes. *)
  check "pty decode buffer binary"
    (Pty_protocol.decode_input (Pty_protocol.Binary "hello") = Some "hello");
  let frame = Pty_protocol.meta_frame 42 in
  check "pty meta frame prefix" (frame.[0] = '\000');
  (match Json.parse (String.sub frame 1 (String.length frame - 1)) with
  | Ok json ->
      check "pty meta frame cursor"
        (Json.find "cursor" json = Some (Json.Number "42"))
  | Error _ -> check "pty meta frame json" false);
  check "pty chunks empty" (Pty_protocol.chunks "" = []);
  check "pty chunks small" (Pty_protocol.chunks "abc" = [ "abc" ]);
  let big = String.make (Pty_protocol.replay_chunk + 1) 'x' in
  let frames = Pty_protocol.chunks big in
  check "pty chunks count" (List.length frames = 2);
  check "pty chunks first bounded"
    (String.length (List.hd frames) = Pty_protocol.replay_chunk);
  check "pty chunks join" (String.concat "" frames = big)

(* ---------- config/model.test.ts ---------- *)
let () =
  (match Config_model.decode (Json.String "openrouter/openai/gpt-5#high") with
  | Ok selection ->
      check "config model short provider"
        (selection.Config_model.provider_id = "openrouter");
      check "config model short model" (selection.model = "openai/gpt-5");
      check "config model short variant" (selection.variant = Some "high")
  | Error _ -> check "config model short" false);
  (match
     Config_model.decode
       (Json.Object
          [
            ("providerID", Json.String "anthropic");
            ("model", Json.String "claude-sonnet");
            ("variant", Json.String "high");
          ])
   with
  | Ok selection ->
      check "config model explicit provider"
        (selection.provider_id = "anthropic");
      check "config model explicit model" (selection.model = "claude-sonnet");
      check "config model explicit variant" (selection.variant = Some "high")
  | Error _ -> check "config model explicit" false);
  let rejects value =
    match Config_model.decode value with Ok _ -> false | Error _ -> true
  in
  check "config model rejects no provider" (rejects (Json.String "gpt-5"));
  check "config model rejects empty variant"
    (rejects (Json.String "openai/gpt-5#"));
  check "config model rejects reserved fragment"
    (rejects
       (Json.Object
          [
            ("providerID", Json.String "openai");
            ("model", Json.String "gpt-5#high");
          ]))

(* ---------- shell-result.test.ts ---------- *)
let shell_info status : Shell_result.info =
  {
    id = "sh_result";
    status;
    command = "work";
    cwd = "/tmp";
    shell = "/bin/sh";
    file = "/tmp/sh_result.out";
    exit = None;
    signal = None;
  }

let () =
  let result =
    Shell_result.interrupted
      {
        Shell_result.info = shell_info "killed";
        capture = Some { output = "partial\n"; truncated = false; killed = None };
      }
  in
  check "shell interrupted output" (result.output = "partial");
  check "shell interrupted notice"
    (result.notice
    = "[full output saved to /tmp/sh_result.out]\n\n\
       Command interrupted by the user (shell ID: sh_result).");
  check "shell interrupted message"
    (result.message
    = "partial\n\n[full output saved to /tmp/sh_result.out]\n\n\
       Command interrupted by the user (shell ID: sh_result).");
  let output =
    "tail\n\n[showing lines 9-10 of 10; full output saved to \
     /tmp/sh_result.out]"
  in
  let result =
    Shell_result.interrupted
      {
        Shell_result.info = shell_info "killed";
        capture = Some { output; truncated = true; killed = None };
      }
  in
  check "shell interrupted truncated output" (result.output = output);
  check "shell interrupted truncated notice"
    (result.notice = "Command interrupted by the user (shell ID: sh_result).");
  check "shell interrupted truncated message"
    (result.message
    = output ^ "\n\nCommand interrupted by the user (shell ID: sh_result).");
  let result =
    Shell_result.interrupted
      {
        Shell_result.info = shell_info "running";
        capture = Some { output = ""; truncated = false; killed = None };
      }
  in
  check "shell interrupted empty output" (result.output = "");
  check "shell interrupted empty notice"
    (result.notice
    = "[no output; output file: /tmp/sh_result.out]\n\n\
       Command interrupted by the user (shell ID: sh_result); it is still \
       being stopped.");
  check "shell interrupted empty message" (result.message = result.notice);
  let lost =
    Shell_result.output
      {
        Shell_result.info = shell_info "killed";
        capture =
          Some
            {
              output = "partial\n";
              truncated = false;
              killed = Some "Command was killed: the process daemon stopped";
            };
      }
  in
  check "shell lost notice"
    (Shell_result.notice lost
    = Some "Command was killed: the process daemon stopped");
  check "shell lost metadata killed"
    (List.assoc_opt "killed" (Shell_result.metadata lost)
    = Some (Json.Bool true));
  let removed =
    Shell_result.output { Shell_result.info = shell_info "killed"; capture = None }
  in
  check "shell removed output"
    (removed.output = Shell_result.unavailable.unavailable_output);
  check "shell removed truncated" (removed.truncated = false);
  check "shell removed notice" (Shell_result.notice removed = None)

(* ---------- private-executable.test.ts ---------- *)
let () =
  let bytes = "#!/bin/sh\necho ok\n" in
  let root =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "ocaml-opencode-ut-core14-%d" (Unix.getpid ()))
  in
  let tool_root = Filename.concat root "tool" in
  let install ?replace_invalid ~read () =
    Private_executable.install ?replace_invalid ~root:tool_root ~name:"tool"
      ~version:"1.0.0" ~sha256:(Private_executable.sha256 bytes) ~read ()
  in
  let installed = install ~read:(fun () -> bytes) () in
  let relative_dir =
    let dir = Filename.dirname installed in
    String.sub dir (String.length root + 1)
      (String.length dir - String.length root - 1)
  in
  check "private executable folder"
    (relative_dir
    = Filename.concat "tool"
        ("1.0.0-" ^ String.sub (Private_executable.sha256 bytes) 0 16));
  check "private executable reuse valid"
    (install ~read:(fun () -> failwith "read") () = installed);
  let channel = open_out_bin installed in
  output_string channel "corrupt";
  close_out channel;
  (match install ~read:(fun () -> bytes) () with
  | _ -> check "private executable corrupted rejected" false
  | exception Failure message ->
      check "private executable corrupted message"
        (contains message "Cached tool checksum mismatch"));
  check "private executable replace invalid"
    (install ~replace_invalid:true ~read:(fun () -> bytes) () = installed);
  let channel = open_in_bin installed in
  let content = really_input_string channel (in_channel_length channel) in
  close_in channel;
  check "private executable restored bytes" (content = bytes);
  (* Embedded bytes that don't match their hash: fresh root so no
     valid cached copy short-circuits the read. *)
  let other_root = Filename.concat root "other" in
  (match
     Private_executable.install ~root:other_root ~name:"tool" ~version:"1.0.0"
       ~sha256:(Private_executable.sha256 bytes) ~read:(fun () -> "other") ()
   with
  | _ -> check "private executable embedded mismatch rejected" false
  | exception Failure message ->
      check "private executable embedded message"
        (message = "Embedded tool checksum mismatch"))

let () = print_endline "test_ut_core14 ok"
