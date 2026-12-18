open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let allow _ = Ok ()
let input command =
  { Tool_bash.command; workdir = None; timeout = None; background = None }

let properties schema =
  match schema with
  | Message.Object fields -> (
      match List.assoc_opt "properties" fields with
      | Some (Message.Object properties) -> properties
      | _ -> [])
  | _ -> []

let description_of schema name =
  match List.assoc_opt name (properties schema) with
  | Some (Message.Object fields) -> (
      match List.assoc_opt "description" fields with
      | Some (Message.String text) -> text
      | _ -> "")
  | _ -> ""

let () =
  (* --- shell schemas: codemode drops background/timeout --- *)
  let codemode_entries =
    Codemode_exec.registry_entries
      ~mode:{ Codemode.plain_mode with full = true }
      ~input_schemas:Runner_provider.tool_schemas
      ~output_schemas:Runner_provider.tool_output_schemas ()
  in
  let shell_entry =
    List.find
      (fun (e : Codemode_exec.tool_entry) -> e.path = "shell")
      codemode_entries
  in
  (match shell_entry.input_schema with
   | Some schema ->
       let names = List.map fst (properties schema) in
       assert (names = [ "command"; "workdir" ])
   | None -> assert false);
  (match shell_entry.output_schema with
   | Some schema ->
       let names = List.map fst (properties schema) in
       assert (not (List.mem "shellID" names));
       assert (not (List.mem "pid" names));
       assert (List.mem "killed" names)
   | None -> assert false);
  assert (contains shell_entry.description "Commands run until they exit.");
  (* codemode_shell_timeout adds timeout with its own description *)
  let timeout_entries =
    Codemode_exec.registry_entries
      ~mode:{ Codemode.plain_mode with full = true }
      ~input_schemas:Runner_provider.tool_schemas
      ~output_schemas:Runner_provider.tool_output_schemas
      ~codemode_shell_timeout:true ~subagent_join:true ()
  in
  let shell_entry =
    List.find
      (fun (e : Codemode_exec.tool_entry) -> e.path = "shell")
      timeout_entries
  in
  (match shell_entry.input_schema with
   | Some schema ->
       let names = List.map fst (properties schema) in
       assert (names = [ "command"; "workdir"; "timeout"; "persistent" ]);
       assert (
         description_of schema "timeout"
         = "Stops the command and throws after this many milliseconds (default 600000, max 7200000).");
       assert (
         description_of schema "persistent" = Tool_bash.persistent_marker)
   | None -> assert false);
  assert (
    contains shell_entry.description
      "A command still running after its timeout is stopped and the call throws.");
  assert (contains shell_entry.description Tool_bash.persistent_cleanup);
  (* persistent output keeps shellID/pid *)
  (match shell_entry.output_schema with
   | Some schema ->
       let names = List.map fst (properties schema) in
       assert (List.mem "shellID" names && List.mem "pid" names)
   | None -> assert false);
  (* direct schema: wait wording + persistent *)
  let direct =
    Runner_provider.shell_input_schema ~wait:true ~persistent:true ()
  in
  assert (
    contains (description_of direct "background") "call `wait`");
  assert (List.mem_assoc "persistent" (properties direct));
  (* description names OS + shell *)
  assert (
    contains
      (Tool_bash.description ~shell:"zsh" ~persistent:true ())
      ("Commands run on " ^ Tool_bash.os_name ^ " using zsh."));
  assert (
    contains
      (Tool_bash.description ~shell:"zsh" ~persistent:true ())
      Tool_bash.persistent_cleanup);
  assert (
    contains (Tool_bash.background_instruction ~wait:true ())
      "call `wait`");

  (* --- shell selection compat --- *)
  assert (Shell_select.compatible "/usr/bin/fish" = false);
  assert (Shell_select.compatible "/usr/bin/nu" = false);
  assert (Shell_select.compatible "/opt/custom/xonsh" = true);
  assert (Shell_select.compatible "/bin/bash" = true);

  (* --- env unification --- *)
  let env =
    Tool_bash.shell_environment ~session_id:"ses_test" ()
    |> Array.to_list
  in
  let has entry = List.mem entry env in
  assert (has "TERM=xterm-256color");
  assert (has "OPENCODE_TERMINAL=1");
  assert (has "AGENT=1");
  assert (has "OPENCODE=1");
  assert (has "OPENCODE_SESSION_ID=ses_test");
  assert (
    List.exists
      (fun e -> String.length e > 9 && String.sub e 0 9 = "AI_AGENT=")
      env);
  (match Tool_bash.installed_rg () with
   | Some rg ->
       let path =
         List.find
           (fun e -> String.length e > 5 && String.sub e 0 5 = "PATH=")
           env
       in
       assert (contains path (Filename.dirname rg))
   | None -> ());

  (* --- execution: env, non-UTF8, persistent, automation --- *)
  let cwd = Filename.get_temp_dir_name () in
  (match
     Tool_bash.execute ~authorize:allow ~cwd ~session_id:"ses_x"
       (input
          "printf '%s %s %s %s' \"$TERM\" \"$OPENCODE_TERMINAL\" \"$AGENT\" \"$OPENCODE_SESSION_ID\"")
   with
   | Ok output ->
       assert (output.output = "xterm-256color 1 1 ses_x")
   | Error message -> failwith message);
  (match
     Tool_bash.execute ~authorize:allow ~cwd
       (input "printf 'a\\377b\\303'")
   with
   | Ok output ->
       assert (output.output = "a\xef\xbf\xbdb\xef\xbf\xbd")
   | Error message -> failwith message);
  (* persistent implies background, no timeout *)
  (match
     Tool_bash.execute ~authorize:allow ~cwd ~persistent:true
       ~subagent_join:true
       { (input "sleep 0.2; echo done") with timeout = Some 1 }
   with
   | Ok output ->
       assert (output.status = Tool_bash.Running);
       assert (output.shell_id <> None && output.pid <> None)
   | Error message -> failwith message);
  (* persistent in automation is the original error *)
  (match
     Tool_bash.execute ~authorize:allow ~cwd ~persistent:true
       ~subagent_join:true ~automation:true (input "true")
   with
   | Error message ->
       assert (message = "Persistent shells cannot be started inside automations.")
   | Ok _ -> assert false);
  (* codemode does not honor background *)
  (match
     Tool_bash.execute ~authorize:allow ~cwd ~codemode:true
       { (input "echo hi") with background = Some true }
   with
   | Ok output ->
       assert (output.status = Tool_bash.Completed);
       assert (output.shell_id = None)
   | Error message -> failwith message);
  (* codemode timeout stops and throws the timedOut wording *)
  (match
     Tool_bash.execute ~authorize:allow ~cwd ~codemode:true
       ~codemode_timeout:true
       { (input "sleep 5") with timeout = Some 100 }
   with
   | Error message ->
       assert (contains message "was stopped at its 0-second timeout");
       assert (contains message "pass a larger timeout (max 7200000)")
   | Ok _ -> assert false);
  (* explicit background timeout: notice carries 143 (SIGTERM) *)
  let out : Tool_bash.output =
    {
      status = Completed;
      exit_code = None;
      signal = Some "SIGTERM";
      truncated = false;
      full_output_path = None;
      shell_id = None;
      pid = None;
      wall_time_seconds = 1.;
      output = "x";
      timeout = true;
    }
  in
  assert (
    Tool_bash.notice out 5000
    = Some
        "Command timed out after 5 seconds. If it needs longer and isn't waiting for input, rerun with a larger timeout.\nExit code: 143 (SIGTERM)");
  assert (
    Tool_bash.notice { out with timeout = false; signal = Some "SIGFOO" } 0
    = Some "Exit code: unknown");
  assert (Tool_bash.signal_name 28 = "SIGWINCH");
  assert (Tool_bash.signal_name Sys.sigpoll = "SIGPOLL");

  (* --- truncation: config limits, keepEnds, join --- *)
  let many =
    String.concat "\n" (List.init 100 (fun i -> "line" ^ string_of_int i))
    ^ "\n"
  in
  let text, truncated =
    Tool_bash.truncate_output ~max_lines:10 ~max_bytes:100000
      ~full_output_path:"/tmp/full.out" many
  in
  assert truncated;
  assert (contains text "lines 6-95 of 100 cut");
  assert (contains text "line0\nline1");
  assert (contains text "line99");
  (* parts join with one blank line, trailing breaks stripped *)
  assert (not (contains text "\n\n\n"));
  let text, truncated =
    Tool_bash.truncate_output ~max_lines:2000 ~max_bytes:20
      ~full_output_path:"/tmp/full.out"
      (String.make 100 'a' ^ "\n" ^ String.make 100 'b' ^ "\n")
  in
  assert truncated;
  assert (contains text "part of lines 1-2 of 2 cut");
  (* whole-character cut: a 3-byte char straddling the head budget *)
  let text, _ =
    Tool_bash.truncate_output ~max_lines:2000 ~max_bytes:10
      ~full_output_path:"/tmp/full.out"
      ("abcd\xe2\x82\xac" ^ String.make 50 'x')
  in
  assert (not (contains text "\xe2\x82"));
  (* config limits through execute *)
  (match
     Tool_bash.execute ~authorize:allow ~cwd ~max_lines:4 ~max_bytes:100000
       (input "seq 1 50")
   with
   | Ok output ->
       assert output.truncated;
       assert (contains output.output "cut")
   | Error message -> failwith message);

  (* --- glob/grep --- *)
  let dir = Filename.temp_file "par85b" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  Unix.mkdir (dir ^ "/sub") 0o755;
  Unix.mkdir (dir ^ "/.git") 0o755;
  let write path content =
    let oc = open_out_bin path in
    output_string oc content;
    close_out oc
  in
  write (dir ^ "/sub/a.txt") "needle\n";
  write (dir ^ "/b.txt") "needle\n";
  (* structured paths relative to Location, cwd inside sub *)
  (match
     Tool_glob.execute ~location:dir ~project_directory:dir
       ~cwd:(dir ^ "/sub") ~authorize:(fun _ -> true)
       { pattern = "**/*.txt"; path = Some ".."; hidden = None; limit = None }
   with
   | Ok result ->
       let paths = List.map (fun e -> e.Tool_glob.path) result.entries in
       assert (List.mem "b.txt" paths && List.mem "sub/a.txt" paths)
   | Error message -> failwith message);
  (* external: worktree internal, save is project root glob *)
  let requests =
    Tool_glob.permission_requests ~project_directory:dir ~cwd:(dir ^ "/sub")
      { pattern = "*.txt"; path = Some dir; hidden = None; limit = None }
  in
  assert (
    List.for_all
      (fun (r : Tool_glob.permission_request) ->
        r.action <> "external_directory")
      requests);
  let outside = Filename.get_temp_dir_name () in
  let requests =
    Tool_glob.permission_requests ~project_directory:dir ~cwd:dir
      {
        pattern = "*.txt";
        path = Some outside;
        hidden = Some true;
        limit = Some 5;
      }
  in
  (match requests with
   | [ external_; glob_req ] ->
       assert (external_.action = "external_directory");
       assert (glob_req.save = Some [ "*" ]);
       (* native metadata types, undefined omitted *)
       assert (
         glob_req.metadata
         = [
             ("root", Message.String outside);
             ("path", Message.String outside);
             ("hidden", Message.Bool true);
             ("limit", Message.Int 5);
           ])
   | _ -> assert false);
  (* grep include:"" ignored; metadata native *)
  (match
     Tool_grep.execute ~location:dir ~project_directory:dir ~cwd:dir
       ~authorize:(fun _ -> true)
       {
         pattern = "needle";
         path = None;
         include_ = Some "";
         literal = None;
         case_sensitive = None;
         limit = None;
       }
   with
   | Ok result -> assert (result.count = 2)
   | Error message -> failwith message);
  (* long line UTF-16 preview: astral chars count 2 *)
  let long =
    String.concat "" (List.init 1500 (fun _ -> "\xf0\x9f\x98\x80"))
    ^ "needle"
  in
  let preview = Tool_grep.preview long (String.length long - 6) in
  assert (Tool_grep.utf16_length preview <= 2006);
  assert (contains preview "needle");
  assert (Tool_grep.utf16_length "\xf0\x9f\x98\x80" = 2);
  (* non-UTF8 grep line replaced *)
  write (dir ^ "/bin.txt") "a\xffb needle\n";
  (match
     Tool_grep.execute ~cwd:dir ~authorize:(fun _ -> true)
       {
         pattern = "needle";
         path = Some "bin.txt";
         include_ = None;
         literal = None;
         case_sensitive = None;
         limit = None;
       }
   with
   | Ok result ->
       assert (contains (List.hd result.matches).text "\xef\xbf\xbd")
   | Error message -> failwith message);
  (* codemode glob Entry type required *)
  (match List.assoc_opt "glob" Runner_provider.tool_output_schemas with
   | Some (Message.Object fields) -> (
       match List.assoc_opt "items" fields with
       | Some (Message.Object item) -> (
           match List.assoc_opt "required" item with
           | Some (Message.Array required) ->
               assert (List.mem (Message.String "type") required)
           | _ -> assert false)
       | _ -> assert false)
   | _ -> assert false);

  (* --- cd classify / session cwd --- *)
  let module Cd = Tool_cd_classify.Cd in
  assert (Cd.classify "foo:bar" = Cd.Local "foo:bar");
  assert (Cd.classify "a:b" = Cd.Local "a:b");
  assert (Cd.classify "./foo:/bar" = Cd.Local "./foo:/bar");
  assert (Cd.classify "local:/tmp" = Cd.Local "/tmp");
  assert (Cd.classify "local:~/x" = Cd.Local "~/x");
  assert (Cd.classify "gpu:/work" = Cd.Machine ("gpu", "/work"));
  (match Cd.classify "GPU:/work" with
   | Cd.Refused message -> assert (contains message "No machine named")
   | _ -> assert false);
  (match Cd.classify "local:relative" with
   | Cd.Refused message -> assert (contains message "Machine paths are absolute")
   | _ -> assert false);
  let session = Session.create_new () in
  Session.set_cwd session (Some ("/tmp", "local"));
  assert (Session.cwd session = Some ("/tmp", "local"));
  assert (Session.public_metadata session = None);
  Session.set_cwd session None;
  assert (Session.cwd session = None);

  (* --- invalid arguments Expected input (shared) --- *)
  let context =
    Tool_loop.make_context ~cwd:dir ~session_id:"ses_test"
      ~ask:(fun _ -> (Permission.Always, None)) ()
  in
  let settled =
    Tool_loop.execute_call context
      (Tool_loop.call ~id:"1" ~name:"glob"
         (Message.Object [ ("pattern", Message.Int 3) ]))
  in
  (match settled.outcome with
   | Tool_loop.Failed error ->
       assert (contains error.message "Invalid arguments for tool \"glob\":");
       assert (contains error.message "Expected input: { pattern: string;");
       assert (contains error.message "Arguments provided:")
   | _ -> assert false);
  let settled =
    Tool_loop.execute_call context
      (Tool_loop.call ~id:"2" ~name:"cd"
         (Message.Object [ ("path", Message.Int 3) ]))
  in
  (match settled.outcome with
   | Tool_loop.Failed error ->
       assert (contains error.message "Expected input: { path: string | null }")
   | _ -> assert false);
  let settled =
    Tool_loop.execute_call context
      (Tool_loop.call ~id:"3" ~name:"shell" (Message.Object []))
  in
  (match settled.outcome with
   | Tool_loop.Failed error ->
       assert (contains error.message "Expected input: { command: string;")
   | _ -> assert false);

  (* --- shell metadata order through tool_loop --- *)
  let settled =
    Tool_loop.execute_call context
      (Tool_loop.call ~id:"4" ~name:"shell"
         (Message.Object
            [ ("command", Message.String "echo hi; exit 2") ]))
  in
  (match settled.outcome with
   | Tool_loop.Completed { metadata = Some metadata; _ } ->
       assert (
         List.map fst metadata
         = [ "status"; "truncated"; "exit" ])
   | Tool_loop.Failed error -> failwith error.message
   | _ -> assert false);
  print_endline "par85b ok"
