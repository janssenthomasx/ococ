open Ocaml_opencode_lib

(* Ported unit tests, next core batch: codemode-handoff-signal.test.ts,
   codemode/fetch.test.ts, codemode/idempotent.test.ts,
   codemode-input-blocks.test.ts (explain cases),
   config/provider-options.test.ts, session-environment.test.ts,
   util/git-executable.test.ts, pty/protocol.test.ts,
   shell-result.test.ts, private-executable.test.ts,
   util/fs-util.test.ts. Effect-harness wiring (layers, services) is
   not ported; the pure decisions those tests assert are. *)

let tmpdir () =
  let dir = Filename.temp_file "ut-core5" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let write path content =
  let channel = open_out_bin path in
  output_string channel content;
  close_out channel

let read path =
  let channel = open_in_bin path in
  let content = really_input_string channel (in_channel_length channel) in
  close_in channel;
  content

let expect_failure needle f =
  match f () with
  | exception Failure message ->
      let rec contains i =
        i + String.length needle <= String.length message
        && (String.sub message i (String.length needle) = needle || contains (i + 1))
      in
      assert (contains 0)
  | _ -> assert false

(* ---------- codemode-handoff-signal.test.ts ---------- *)

let () =
  let now = ref 1_000 in
  let handoff = Handoff_signal.make ~ttl_ms:10_000 ~now:(fun () -> !now) () in
  assert (not (Handoff_signal.active handoff));
  Handoff_signal.begin_ handoff;
  assert (Handoff_signal.active handoff);
  now := !now + 9_999;
  assert (Handoff_signal.active handoff);
  now := !now + 1;
  assert (not (Handoff_signal.active handoff));
  Handoff_signal.begin_ handoff;
  Handoff_signal.clear handoff;
  assert (not (Handoff_signal.active handoff));
  (* Clearing and beginning again starts a fresh lifetime. *)
  Handoff_signal.begin_ handoff;
  now := !now + 9_999;
  assert (Handoff_signal.active handoff);
  assert (Handoff_signal.ttl_ms = 120_000);
  assert (
    Handoff_signal.refused
    = "The server is restarting, so this Code Mode script was not started. Run it \
       again after the restart.")

(* ---------- codemode/fetch.test.ts ---------- *)

let () =
  let idempotent init =
    Codemode_fetch.idempotent
      (Json.String "https://example.com/"
      :: (match init with Some init -> [ init ] | None -> []))
  in
  let init fields = Some (Json.Object fields) in
  assert (idempotent None);
  assert (idempotent (init []));
  assert (idempotent (init [ ("method", Json.String "get") ]));
  assert (idempotent (init [ ("method", Json.String "HEAD") ]));
  assert (not (idempotent (init [ ("method", Json.String "post") ])));
  assert (not (idempotent (init [ ("method", Json.String "DELETE") ])));
  assert (not (idempotent (init [ ("method", Json.Number "200") ])));
  assert (not (idempotent (init [ ("method", Json.Null) ])));
  assert (not (idempotent (init [ ("method", Json.Object []) ])))

(* ---------- codemode/idempotent.test.ts ---------- *)

let () =
  let registration name codemode =
    Codemode_inventory.registration ~name
      ~description:("The " ^ name ^ " tool")
      ?codemode ()
  in
  let tools =
    Codemode_inventory.inventory_tools
      [
        registration "read"
          (Some (Json.Object [ ("idempotent", Json.Bool true) ]));
        registration "write" (Some (Json.Bool true));
        registration "edit"
          (Some (Json.Object [ ("idempotent", Json.Bool false) ]));
      ]
  in
  let shape name = List.assoc name tools in
  assert (Codemode_inventory.execute_tag (shape "read") = Some "CodeModeIdempotent");
  assert (Codemode_inventory.execute_tag (shape "write") = None);
  assert (Codemode_inventory.execute_tag (shape "edit") = None)

(* ---------- codemode-input-blocks.test.ts (explain) ---------- *)

let () =
  let source =
    String.concat "\n"
      [ "// @input: script <<'EOF'"; "cat <<EOF"; "EOF"; "echo done"; "EOF" ]
  in
  let parsed =
    match Codemode.parse_input_blocks source with
    | Ok parsed -> parsed
    | Error _ -> failwith "expected the blocks to parse"
  in
  let hint =
    "Line 5 equals the tag of the input block opened at line 1; if the block ended \
     early before line 5, pick a tag the text doesn't contain."
  in
  let explained =
    Codemode.explain_input_error parsed
      {
        Codemode.kind = "ParseError";
        message =
          "SyntaxError: Unexpected token. Code must be plain JavaScript written as a \
           program body.\n    at <program>:4:6";
        line = 4;
        column = 6;
      }
  in
  assert (
    explained.Codemode.message
    = "SyntaxError: Unexpected token. Code must be plain JavaScript written as a \
       program body. " ^ hint ^ "\n    at <program>:4:6");
  let explained =
    Codemode.explain_input_error parsed
      {
        Codemode.kind = "ParseError";
        message = "SyntaxError: Unexpected token";
        line = 0;
        column = 0;
      }
  in
  assert (explained.Codemode.message = "SyntaxError: Unexpected token. " ^ hint)

(* ---------- config/provider-options.test.ts ---------- *)

let () =
  let result =
    Provider_options_v1.provider
      (Json.Object
         [
           ("apiKey", Json.String "key");
           ("baseURL", Json.String "https://openai.example/v1");
           ("organization", Json.String "org");
           ( "headers",
             Json.Object [ ("x-test", Json.String "1"); ("invalid", Json.Bool true) ] );
           ("body", Json.Object [ ("store", Json.Bool true) ]);
           ("nested", Json.Object [ ("camelCase", Json.Bool true) ]);
         ])
  in
  assert (
    result.Provider_options_v1.settings
    = [
        ("apiKey", Json.String "key");
        ("baseURL", Json.String "https://openai.example/v1");
        ("organization", Json.String "org");
        ("nested", Json.Object [ ("camelCase", Json.Bool true) ]);
      ]);
  assert (result.Provider_options_v1.headers = Some [ ("x-test", "1") ]);
  assert (result.Provider_options_v1.body = Some [ ("store", Json.Bool true) ]);
  let compatible =
    Provider_options_v1.compatible_model
      (Json.Object
         [
           ("reasoningEffort", Json.String "high");
           ("timeout", Json.Number "1000");
           ("allowed_openai_params", Json.Array [ Json.String "reasoning_effort" ]);
           ( "chat_template_kwargs",
             Json.Object [ ("enable_thinking", Json.Bool true) ] );
         ])
  in
  assert (
    compatible.Provider_options_v1.compatible_settings
    = [ ("reasoningEffort", Json.String "high"); ("timeout", Json.Number "1000") ]);
  assert (
    compatible.Provider_options_v1.compatible_body
    = Some
        [
          ("allowed_openai_params", Json.Array [ Json.String "reasoning_effort" ]);
          ("chat_template_kwargs", Json.Object [ ("enable_thinking", Json.Bool true) ]);
        ]);
  let compatible =
    Provider_options_v1.compatible_model
      (Json.Object [ ("reasoningEffort", Json.String "low") ])
  in
  assert (
    compatible.Provider_options_v1.compatible_settings
    = [ ("reasoningEffort", Json.String "low") ]);
  assert (compatible.Provider_options_v1.compatible_body = None);
  let result =
    Provider_options_v1.provider (Json.Object [ ("enabled", Json.Bool true) ])
  in
  assert (result.Provider_options_v1.settings = [ ("enabled", Json.Bool true) ]);
  assert (result.Provider_options_v1.headers = None);
  assert (result.Provider_options_v1.body = None)

(* ---------- session-environment.test.ts ---------- *)

let () =
  let environments = Session_environment.create () in
  let first = "ses_environment_first" and second = "ses_environment_second" in
  Session_environment.set environments first
    [ ("TOOLCHAIN", "first"); ("PATH", "/first/bin") ];
  Session_environment.set environments second [ ("TOOLCHAIN", "second") ];
  Session_environment.set environments first [ ("TOOLCHAIN", "updated") ];
  assert (Session_environment.get environments first = Some [ ("TOOLCHAIN", "updated") ]);
  assert (Session_environment.get environments second = Some [ ("TOOLCHAIN", "second") ]);
  Session_environment.clear environments first;
  assert (Session_environment.get environments first = None);
  assert (Session_environment.get environments second = Some [ ("TOOLCHAIN", "second") ])

(* ---------- util/git-executable.test.ts ---------- *)

let () =
  assert (
    Git_executable.resolve_git_executable "win32" (Some "bin/git.exe")
    = Filename.concat (Sys.getcwd ()) "bin/git.exe");
  let calls = ref 0 in
  let resolved =
    Git_executable.resolve_git_executable "darwin" (Some "/opt/homebrew/bin/git")
      ~developer_dirs:[ "/Library/Developer/CommandLineTools" ]
      ~exists:(fun _ ->
        incr calls;
        true)
  in
  assert (resolved = "/opt/homebrew/bin/git");
  assert (!calls = 0);
  let resolved =
    Git_executable.resolve_git_executable "darwin" (Some "/usr/bin/git")
      ~developer_dirs:
        [ "/Applications/Xcode.app/Contents/Developer"; "/Library/Developer/CommandLineTools" ]
      ~exists:(fun file -> file = "/Library/Developer/CommandLineTools/usr/bin/git")
  in
  assert (resolved = "/Library/Developer/CommandLineTools/usr/bin/git");
  assert (
    Git_executable.resolve_git_executable "darwin" (Some "/usr/bin/git")
      ~developer_dirs:
        [ "/Applications/Xcode.app/Contents/Developer"; "/Library/Developer/CommandLineTools" ]
      ~exists:(fun _ -> false)
    = "git");
  assert (
    Git_executable.resolve_git_executable "darwin" (Some "/usr/bin/git")
      ~developer_dirs:[ "relative/dir" ] ~exists:(fun _ -> true)
    = "git");
  assert (
    Git_executable.resolve_git_executable "darwin" (Some "/usr/bin/git")
      ~developer_dirs:[ "/" ] ~exists:(fun _ -> true)
    = "git");
  assert (
    Git_executable.resolve_git_executable "darwin" None
      ~developer_dirs:[ "/Library/Developer/CommandLineTools" ]
      ~exists:(fun _ -> true)
    = "git");
  assert (
    Git_executable.darwin_developer_dirs ~developer_dir:"/Custom/Developer"
      ~read_link:(fun _ -> Some "/Library/Developer/CommandLineTools")
      ()
    = [ "/Custom/Developer" ]);
  assert (
    Git_executable.darwin_developer_dirs ~developer_dir:""
      ~read_link:(fun _ -> Some "/Applications/Xcode-beta.app/Contents/Developer")
      ()
    = [
        "/Applications/Xcode-beta.app/Contents/Developer";
        "/Applications/Xcode.app/Contents/Developer";
        "/Library/Developer/CommandLineTools";
      ]);
  assert (
    Git_executable.darwin_developer_dirs ~developer_dir:"" ~read_link:(fun _ -> None) ()
    = [ "/Applications/Xcode.app/Contents/Developer"; "/Library/Developer/CommandLineTools" ]);
  assert (Git_executable.resolve_git_executable "linux" (Some "/usr/bin/git") = "git");
  assert (Git_executable.resolve_git_executable "win32" None = "git")

(* ---------- pty/protocol.test.ts ---------- *)

let () =
  assert (Pty_protocol.decode_input (Pty_protocol.Text "ready") = Some "ready");
  assert (Pty_protocol.decode_input (Pty_protocol.Binary "\xff\xfe\xfd") = None);
  assert (Pty_protocol.decode_input (Pty_protocol.Binary "hello") = Some "hello");
  let frame = Pty_protocol.meta_frame 42 in
  assert (frame.[0] = '\000');
  assert (String.sub frame 1 (String.length frame - 1) = "{\"cursor\":42}");
  assert (Pty_protocol.chunks "" = []);
  assert (Pty_protocol.chunks "abc" = [ "abc" ]);
  let big = String.make (Pty_protocol.replay_chunk + 1) 'x' in
  let frames = Pty_protocol.chunks big in
  assert (List.length frames = 2);
  assert (String.length (List.hd frames) = Pty_protocol.replay_chunk);
  assert (String.concat "" frames = big)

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
  let interrupted =
    Shell_result.interrupted
      {
        Shell_result.info = shell_info "killed";
        capture = Some { Shell_result.output = "partial\n"; truncated = false; killed = None };
      }
  in
  assert (interrupted.Shell_result.output = "partial");
  assert (
    interrupted.Shell_result.notice
    = "[full output saved to /tmp/sh_result.out]\n\nCommand interrupted by the user \
       (shell ID: sh_result).");
  assert (
    interrupted.Shell_result.message
    = "partial\n\n[full output saved to /tmp/sh_result.out]\n\nCommand interrupted by \
       the user (shell ID: sh_result).");
  let output = "tail\n\n[showing lines 9-10 of 10; full output saved to /tmp/sh_result.out]" in
  let interrupted =
    Shell_result.interrupted
      {
        Shell_result.info = shell_info "killed";
        capture = Some { Shell_result.output; truncated = true; killed = None };
      }
  in
  assert (interrupted.Shell_result.output = output);
  assert (
    interrupted.Shell_result.notice
    = "Command interrupted by the user (shell ID: sh_result).");
  assert (
    interrupted.Shell_result.message
    = output ^ "\n\nCommand interrupted by the user (shell ID: sh_result).");
  let interrupted =
    Shell_result.interrupted
      {
        Shell_result.info = shell_info "running";
        capture = Some { Shell_result.output = ""; truncated = false; killed = None };
      }
  in
  assert (interrupted.Shell_result.output = "");
  assert (
    interrupted.Shell_result.notice
    = "[no output; output file: /tmp/sh_result.out]\n\nCommand interrupted by the \
       user (shell ID: sh_result); it is still being stopped.");
  assert (interrupted.Shell_result.message = interrupted.Shell_result.notice);
  let lost =
    Shell_result.output
      {
        Shell_result.info = shell_info "killed";
        capture =
          Some
            {
              Shell_result.output = "partial\n";
              truncated = false;
              killed = Some "Command was killed: the process daemon stopped";
            };
      }
  in
  assert (Shell_result.notice lost = Some "Command was killed: the process daemon stopped");
  assert (List.assoc_opt "killed" (Shell_result.metadata lost) = Some (Json.Bool true));
  let removed =
    Shell_result.output { Shell_result.info = shell_info "killed"; capture = None }
  in
  assert (removed.Shell_result.output = Shell_result.unavailable.Shell_result.unavailable_output);
  assert (not removed.Shell_result.truncated);
  assert (Shell_result.notice removed = None)

(* ---------- private-executable.test.ts ---------- *)

let () =
  let bytes = "#!/bin/sh\necho ok\n" in
  let digest = Private_executable.sha256 bytes in
  let install root ?replace_invalid read =
    Private_executable.install ~root ~name:"tool" ~version:"1.0.0" ~sha256:digest
      ?replace_invalid ~read ()
  in
  let tmp = tmpdir () in
  let installed = install (Filename.concat tmp "tool") (fun () -> bytes) in
  assert (
    Filename.dirname installed
    = Filename.concat (Filename.concat tmp "tool")
        ("1.0.0-" ^ String.sub digest 0 16));
  assert (
    install (Filename.concat tmp "tool") (fun () -> failwith "read") = installed);
  let tmp = tmpdir () in
  let installed = install (Filename.concat tmp "tool") (fun () -> bytes) in
  write installed "corrupt";
  expect_failure "Cached tool checksum mismatch" (fun () ->
      install (Filename.concat tmp "tool") (fun () -> bytes));
  assert (
    install (Filename.concat tmp "tool") ~replace_invalid:true (fun () -> bytes)
    = installed);
  assert (read installed = bytes);
  let tmp = tmpdir () in
  expect_failure "Embedded tool checksum mismatch" (fun () ->
      install (Filename.concat tmp "tool") (fun () -> "other"))

(* ---------- util/fs-util.test.ts ---------- *)

let () =
  let failure tag code method_ path : Fs_util.failure =
    { Fs_util.tag; code = Some code; method_; path }
  in
  List.iter
    (fun (tag, code) ->
      let denied method_ path = Fs_util.Failed (failure tag code method_ path) in
      assert (
        Fs_util.resolve ~real_path:(denied "realPath") "/denied/.agents"
        = "/denied/.agents");
      assert (
        Fs_util.read_file_string_safe ~read_file:(denied "readFile") "/denied/AGENTS.md"
        = None))
    [ ("PermissionDenied", "EACCES"); ("Unknown", "EPERM") ];
  (* Other realPath failures stay fatal. *)
  (match
     Fs_util.resolve
       ~real_path:(fun path -> Fs_util.Failed (failure "Unknown" "EIO" "realPath" path))
       "/broken"
   with
  | exception Failure _ -> ()
  | _ -> assert false)

let () = print_endline "test_ut_core5 ok"
