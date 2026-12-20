(* Differential oracle for the tool_bash crate: runs
   the real lib/tool_bash.ml (over real json,
   shell_result, file_access, shell_analysis,
   which_util, deps and global_paths, plus mirror stubs
   for shell_select, tool_read, tui_util, message,
   background_jobs and permission) and prints the same
   canonical lines as tool_bash_harness.sla. Execute
   cases run real /bin/sh children in temp dirs;
   environment cases self-reexec with crafted
   environments. *)

let work = Sys.argv.(1)

let w suffix = work ^ suffix

let proj = w "/proj"

(* ---- canonical printing (mirrored in the harness) ---- *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun ch ->
      let b = Char.code ch in
      if b = 92 then Buffer.add_string buf "\\\\"
      else if b >= 32 && b < 127 then Buffer.add_char buf ch
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let hash_s s =
  let h = ref 5381 in
  String.iter (fun ch -> h := (!h * 33 + Char.code ch) mod 1000000007) s;
  !h

let canon s =
  let n = String.length s in
  if n <= 120 then esc s
  else
    Printf.sprintf "len=%d h=%d head=%s tail=%s" n (hash_s s)
      (esc (String.sub s 0 40))
      (esc (String.sub s (n - 40) 40))

let replace_all s needle repl =
  if needle = "" then s
  else begin
    let n = String.length s and m = String.length needle in
    let buf = Buffer.create n in
    let i = ref 0 in
    while !i < n do
      if !i + m <= n && String.sub s !i m = needle then begin
        Buffer.add_string buf repl;
        i := !i + m
      end
      else begin
        Buffer.add_char buf s.[!i];
        incr i
      end
    done;
    Buffer.contents buf
  end

let is_hex b = (b >= 48 && b <= 57) || (b >= 97 && b <= 102)

let norm_sh_paths s =
  let n = String.length s in
  let buf = Buffer.create n in
  let i = ref 0 in
  while !i < n do
    let matched = ref false in
    if !i + 4 <= n && String.sub s !i 4 = "/sh_" then begin
      let j = ref (!i + 4) in
      let scan = ref true in
      while !scan && !j + 4 <= n do
        if String.sub s !j 4 = ".out" then begin
          Buffer.add_string buf "/<OUT>";
          i := !j + 4;
          matched := true;
          scan := false
        end
        else if s.[!j] = '/' || s.[!j] = '\n' then scan := false
        else incr j
      done
    end;
    if not !matched then begin
      Buffer.add_char buf s.[!i];
      incr i
    end
  done;
  Buffer.contents buf

let norm_sh_ids s =
  let n = String.length s in
  let buf = Buffer.create n in
  let i = ref 0 in
  while !i < n do
    let matched = ref false in
    if !i + 15 <= n && String.sub s !i 3 = "sh_" then begin
      let ok = ref true in
      for k = 0 to 11 do
        if not (is_hex (Char.code s.[!i + 3 + k])) then ok := false
      done;
      if !ok then begin
        Buffer.add_string buf "<ID>";
        i := !i + 15;
        matched := true
      end
    end;
    if not !matched then begin
      Buffer.add_char buf s.[!i];
      incr i
    end
  done;
  Buffer.contents buf

let norm_pid s =
  let n = String.length s in
  let buf = Buffer.create n in
  let i = ref 0 in
  while !i < n do
    let matched = ref false in
    if !i + 5 <= n && String.sub s !i 5 = "PID: " then begin
      let j = ref (!i + 5) in
      if !j < n && s.[!j] >= '0' && s.[!j] <= '9' then begin
        while !j < n && s.[!j] >= '0' && s.[!j] <= '9' do
          incr j
        done;
        Buffer.add_string buf "PID: <PID>";
        i := !j;
        matched := true
      end
    end;
    if not !matched then begin
      Buffer.add_char buf s.[!i];
      incr i
    end
  done;
  Buffer.contents buf

let norm s = norm_pid (norm_sh_ids (norm_sh_paths (replace_all s work "<W>")))

let pline parts =
  print_string (String.concat "" parts);
  print_newline ()

let out_s label s = pline [ label; " "; canon (norm s) ]
let out_raw label s = pline [ label; " "; s ]
let out_i label v = out_raw label (string_of_int v)
let out_b label v = out_raw label (if v then "true" else "false")

let out_opt_s label = function
  | Some s -> out_s label s
  | None -> out_raw label "-"

let out_opt_i label = function
  | Some n -> out_i label n
  | None -> out_raw label "-"

let strs_canon v =
  "[" ^ String.concat ";" (List.map (fun s -> canon (norm s)) v) ^ "]"

let json_canon (v : Json.t) =
  match v with
  | Json.Null -> "null"
  | Json.Bool b -> if b then "true" else "false"
  | Json.Number raw -> raw
  | Json.String s -> canon (norm s)
  | Json.Array _ -> "[arr]"
  | Json.Object _ -> "[obj]"

let meta_canon meta =
  "["
  ^ String.concat ";"
      (List.map (fun (k, v) -> k ^ ":" ^ json_canon v) meta)
  ^ "]"

let perm_req_line prefix idx (r : Tool_bash.permission_request) =
  let save_s =
    match r.save with Some sv -> strs_canon sv | None -> "-"
  in
  let meta_s =
    "["
    ^ String.concat ";"
        (List.map (fun (k, v) -> k ^ "=" ^ canon (norm v)) r.metadata)
    ^ "]"
  in
  pline
    [
      prefix;
      " r";
      string_of_int idx;
      " action=";
      r.action;
      " res=";
      strs_canon r.resources;
      " save=";
      save_s;
      " meta=";
      meta_s;
    ]

let pr label result =
  match result with
  | Ok reqs ->
      out_raw label (Printf.sprintf "ok n=%d" (List.length reqs));
      List.iteri (perm_req_line label) reqs
  | Error message -> out_s label ("err " ^ message)

let prf label reqs =
  out_raw label (Printf.sprintf "n=%d" (List.length reqs));
  List.iteri (perm_req_line label) reqs

let wall_bucket seconds =
  if seconds < 0.4 then "fast" else if seconds < 2.0 then "mid" else "slow"

type ex_result =
  | Ex_ok of Tool_bash.output
  | Ex_err of string
  | Ex_raise of string * string * string

let ex label result timeout_ms wait_flag auth_log reg_log intr_log files =
  (match result with
   | Ex_ok (o : Tool_bash.output) ->
       let status_s =
         match o.status with Completed -> "completed" | Running -> "running"
       in
       let exit_s =
         match o.exit_code with Some c -> string_of_int c | None -> "-"
       in
       let sig_s = match o.signal with Some s -> s | None -> "-" in
       let fop_s =
         match o.full_output_path with
         | Some p -> canon (norm p)
         | None -> "-"
       in
       let sid_s = match o.shell_id with Some _ -> "<ID>" | None -> "-" in
       let pid_s = match o.pid with Some _ -> "pos" | None -> "-" in
       pline
         [
           label;
           " kind=ok status=";
           status_s;
           " exit=";
           exit_s;
           " sig=";
           sig_s;
           " trunc=";
           (if o.truncated then "true" else "false");
           " fop=";
           fop_s;
           " sid=";
           sid_s;
           " pid=";
           pid_s;
           " wall=";
           wall_bucket o.wall_time_seconds;
           " timeout=";
           (if o.timeout then "true" else "false");
         ];
       out_s label ("out " ^ o.output);
       let content = Tool_bash.to_model_content ~wait:wait_flag o timeout_ms in
       out_raw label (Printf.sprintf "content n=%d" (List.length content));
       List.iteri
         (fun i c ->
           pline [ label; " c"; string_of_int i; " "; canon (norm c) ])
         content
   | Ex_err message -> out_s label ("kind=err err=" ^ message)
   | Ex_raise (kind, fn, arg) ->
       pline
         [
           label;
           " kind=raise raise=";
           kind;
           " fn=";
           canon (norm fn);
           " arg=";
           canon (norm arg);
         ]);
  out_raw label (Printf.sprintf "auth n=%d" (List.length auth_log));
  List.iteri (perm_req_line label) auth_log;
  out_raw label (Printf.sprintf "reg n=%d" (List.length reg_log));
  List.iteri
    (fun i g -> pline [ label; " g"; string_of_int i; " "; canon (norm g) ])
    reg_log;
  out_raw label (Printf.sprintf "intr n=%d" (List.length intr_log));
  List.iteri
    (fun i (k, v) ->
      pline [ label; " i"; string_of_int i; " "; k; "="; canon (norm v) ])
    intr_log;
  out_raw label (Printf.sprintf "files=%d" files)

let poll_line label settled status_text text meta elapsed =
  pline
    [
      label;
      " settled=";
      (if settled then "true" else "false");
      " status=";
      (if settled then status_text else "-");
      " pollwall=";
      wall_bucket elapsed;
      " meta=";
      meta_canon meta;
      " text=";
      canon (norm text);
    ]

(* ---- filesystem layout ---- *)

let mkdir_p path =
  let rec go p =
    if p <> "" && p <> "/" && not (Sys.file_exists p) then begin
      go (Filename.dirname p);
      try Unix.mkdir p 0o755 with Unix.Unix_error _ -> ()
    end
  in
  go path

let write_file path contents perm =
  let oc = open_out_bin path in
  output_string oc contents;
  close_out oc;
  Unix.chmod path perm

let setup () =
  mkdir_p (w "/proj/.git");
  mkdir_p (w "/proj/sub");
  mkdir_p (w "/outside");
  mkdir_p (w "/home");
  mkdir_p (w "/tmp");
  mkdir_p (w "/emptybin");
  mkdir_p (w "/pathbin");
  write_file (w "/proj/file.txt") "file\n" 0o644;
  write_file (w "/fakerg") "fake\n" 0o644;
  write_file (w "/notexec") "echo nope\n" 0o644;
  write_file (w "/pathbin/rg") "#!/bin/sh\n" 0o755;
  mkdir_p (w "/home6/.cache/opencode/bin/ripgrep/16.0.0");
  write_file (w "/home6/.cache/opencode/bin/ripgrep/16.0.0/rg") "#!/bin/sh\n"
    0o755;
  mkdir_p (w "/home7/.cache/opencode/bin/ripgrep/10.0.0");
  write_file (w "/home7/.cache/opencode/bin/ripgrep/10.0.0/rg") "#!/bin/sh\n"
    0o644;
  mkdir_p (w "/home7/.cache/opencode/bin/ripgrep/2.0.0");
  write_file (w "/home7/.cache/opencode/bin/ripgrep/2.0.0/rg") "#!/bin/sh\n"
    0o755;
  mkdir_p (w "/home7/.cache/opencode/bin/ripgrep/9.0.0");
  mkdir_p (w "/home8");
  let link target path =
    try Unix.symlink target path with Unix.Unix_error _ -> ()
  in
  link (w "/outside") (w "/proj/link");
  link (w "/proj/sub") (w "/proj/linkin");
  link (w "/nonexistent") (w "/proj/linkdangle")

let clean_tmp () =
  let dir = w "/tmp" in
  Array.iter
    (fun name ->
      if String.length name >= 3 && String.sub name 0 3 = "sh_" then
        try Sys.remove (Filename.concat dir name) with Sys_error _ -> ())
    (Sys.readdir dir)

let count_tmp () =
  let dir = w "/tmp" in
  Array.fold_left
    (fun acc name ->
      if String.length name >= 3 && String.sub name 0 3 = "sh_" then acc + 1
      else acc)
    0 (Sys.readdir dir)

let rep_str s n =
  let buf = Buffer.create (String.length s * n) in
  for _ = 1 to n do
    Buffer.add_string buf s
  done;
  Buffer.contents buf

let bytes_of list =
  let buf = Buffer.create (List.length list) in
  List.iter (fun b -> Buffer.add_char buf (Char.chr b)) list;
  Buffer.contents buf

(* ---- environment child mode ---- *)

let env_child id =
  let label = "C4 " ^ id in
  let session_id, extra =
    match id with
    | "E2" -> (Some "sess-42", [ ("TERM", "custom"); ("NEWKEY", "v") ])
    | "E12a" -> (Some "new", [])
    | _ -> (None, [])
  in
  out_opt_s label (Tool_bash.installed_rg ());
  let env = Tool_bash.shell_environment ?session_id ~extra_env:extra () in
  out_raw label (Printf.sprintf "n=%d" (Array.length env));
  Array.iteri
    (fun i e -> pline [ label; " e"; string_of_int i; " "; canon (norm e) ])
    env

let spawn_child args env =
  let out_path = w "/child_out.txt" in
  let fd =
    Unix.openfile out_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644
  in
  let pid =
    Unix.create_process_env Sys.argv.(0)
      (Array.of_list (Sys.argv.(0) :: work :: args))
      (Array.of_list env) Unix.stdin fd Unix.stderr
  in
  Unix.close fd;
  ignore (Unix.waitpid [] pid);
  let ic = open_in_bin out_path in
  let len = in_channel_length ic in
  let text = really_input_string ic len in
  close_in ic;
  print_string text;
  flush stdout

let resolve_nohome_child () =
  out_s "C1 res_nh_tilde" (Tool_bash.resolve ~cwd:proj "~");
  out_s "C1 res_nh_tilde_x" (Tool_bash.resolve ~cwd:proj "~/x");
  out_s "C1 res_nh_tilde_slash" (Tool_bash.resolve ~cwd:proj "~/");
  out_s "C1 res_nh_local" (Tool_bash.resolve ~cwd:proj "local:/a")

(* ---- C11 first: shell counter starts at 0 ---- *)

let c11 () =
  out_s "C11 id0" (Tool_bash.shell_id_of_pid 0);
  out_s "C11 id1" (Tool_bash.shell_id_of_pid 1);
  out_s "C11 id42" (Tool_bash.shell_id_of_pid 42);
  out_s "C11 id_big" (Tool_bash.shell_id_of_pid 1193046);
  out_s "C11 id_bigger" (Tool_bash.shell_id_of_pid 19088743);
  out_s "C11 id_neg" (Tool_bash.shell_id_of_pid (-1));
  out_s "C11 id_max" (Tool_bash.shell_id_of_pid 16777215);
  out_i "C11 counter" 7

let c0 () =
  out_s "C0 name" Tool_bash.name;
  out_s "C0 id" Tool_bash.id;
  out_i "C0 default_timeout_ms" Tool_bash.default_timeout_ms;
  out_i "C0 max_timeout_ms" Tool_bash.max_timeout_ms;
  out_i "C0 codemode_timeout_ms" Tool_bash.codemode_timeout_ms;
  out_i "C0 codemode_max_timeout_ms" Tool_bash.codemode_max_timeout_ms;
  out_i "C0 max_lines" Tool_bash.max_lines;
  out_i "C0 max_bytes" Tool_bash.max_bytes;
  out_s "C0 persistent_marker" Tool_bash.persistent_marker;
  out_s "C0 persistent_cleanup" Tool_bash.persistent_cleanup;
  out_s "C0 persistent_automation_error"
    Tool_bash.persistent_automation_error;
  out_s "C0 os_name" Tool_bash.os_name;
  out_s "C0 desc_none" (Tool_bash.description ());
  out_s "C0 desc_shell" (Tool_bash.description ~shell:"/bin/bash" ());
  out_s "C0 desc_persistent"
    (Tool_bash.description ~shell:"zsh" ~persistent:true ());
  out_s "C0 cm_desc" (Tool_bash.codemode_description ());
  out_s "C0 cm_desc_timeout"
    (Tool_bash.codemode_description ~shell:"/bin/sh" ~timeout:true ());
  out_s "C0 cm_desc_persistent"
    (Tool_bash.codemode_description ~timeout:true ~persistent:true ());
  out_s "C0 bg_param" (Tool_bash.background_parameter ());
  out_s "C0 bg_param_wait" (Tool_bash.background_parameter ~wait:true ());
  out_s "C0 bg_instr" (Tool_bash.background_instruction ());
  out_s "C0 bg_instr_wait" (Tool_bash.background_instruction ~wait:true ());
  out_s "C0 bg_instr_text" Tool_bash.background_instruction_text

let c1 () =
  let norm1 label path = out_s label (Tool_bash.normalize path) in
  norm1 "C1 norm_abs" "/a//b/./c/../d";
  norm1 "C1 norm_rel_up" "a/../../b";
  norm1 "C1 norm_empty" "";
  norm1 "C1 norm_dot" ".";
  norm1 "C1 norm_dotdot" "..";
  norm1 "C1 norm_root" "/";
  norm1 "C1 norm_trail" "a/b/";
  norm1 "C1 norm_double" "//double//x";
  norm1 "C1 norm_mid" "/a/b/../../c";
  norm1 "C1 norm_rel" "x/y/./z";
  let res label path = out_s label (Tool_bash.resolve ~cwd:proj path) in
  res "C1 res_tilde" "~";
  res "C1 res_tilde_slash" "~/";
  res "C1 res_tilde_x" "~/x";
  res "C1 res_tildeuser" "~x";
  res "C1 res_tilde_dslash" "~//x";
  res "C1 res_local_abs" "local:/a/b";
  res "C1 res_local_rel" "local:rel";
  res "C1 res_local_empty" "local:";
  res "C1 res_localx" "localx:/a";
  res "C1 res_abs" "/etc/passwd";
  res "C1 res_rel" "sub/dir";
  res "C1 res_up" "../outside";
  res "C1 res_tilde_up" "~/../etc";
  spawn_child [ "resolve-nohome" ] [ "PATH=/usr/bin:/bin" ];
  out_b "C1 contains_eq" (Tool_bash.contains ~root:proj proj);
  out_b "C1 contains_child" (Tool_bash.contains ~root:proj (w "/proj/sub"));
  out_b "C1 contains_sibling" (Tool_bash.contains ~root:proj (w "/projx"));
  out_b "C1 contains_parent" (Tool_bash.contains ~root:proj work);
  out_b "C1 contains_root" (Tool_bash.contains ~root:"/" "/etc");
  out_b "C1 contains_root2" (Tool_bash.contains ~root:"/" "/");
  out_s "C1 dirname_root" (Tool_bash.dirname "/");
  out_s "C1 dirname_a" (Tool_bash.dirname "/a");
  out_s "C1 dirname_ab" (Tool_bash.dirname "a/b");
  out_s "C1 dirname_plain" (Tool_bash.dirname "a");
  out_s "C1 dirname_empty" (Tool_bash.dirname "");
  out_s "C1 dirname_trail" (Tool_bash.dirname "/a/");
  out_b "C1 isabs_yes" (Tool_bash.is_absolute "/x");
  out_b "C1 isabs_no" (Tool_bash.is_absolute "x");
  out_b "C1 isabs_empty" (Tool_bash.is_absolute "");
  let t_sub = Tool_read.resolve_target ~cwd:proj ~kind:File_access.Directory (w "/proj/sub") in
  out_s "C1 resolve_target_sub" t_sub.resource;
  let t_out = Tool_read.resolve_target ~cwd:proj ~kind:File_access.Directory (w "/outside") in
  out_b "C1 target_out_ext" (Option.is_some t_out.external_directory);
  (match t_out.external_directory with
   | Some ext ->
       out_s "C1 target_out_res" ext.resource;
       out_s "C1 target_out_save" (Option.value ext.save ~default:"");
       out_b "C1 target_out_hassave" (Option.is_some ext.save)
   | None ->
       out_s "C1 target_out_res" "";
       out_s "C1 target_out_save" "";
       out_b "C1 target_out_hassave" false)

let c2 () =
  let one label command =
    out_raw label (strs_canon (Tool_bash.split_commands command))
  in
  one "C2 plain" "ls -la";
  one "C2 and" "ls && echo hi";
  one "C2 or" "ls || echo hi";
  one "C2 pipe" "ls | grep x";
  one "C2 semi" "a;b";
  one "C2 newline" "a\nb";
  one "C2 squote" "echo 'x;y'";
  one "C2 dquote" "echo \"a|b\"";
  one "C2 empty" "";
  one "C2 semis" ";;";
  one "C2 amp3" "a &&& b";
  one "C2 pipe2" "a | | b";
  one "C2 amp1" "a & b";
  one "C2 unterminated" "echo 'abc";
  one "C2 mixed" "ls; echo x && pwd | wc -l";
  one "C2 spaces" "   ls   ";
  one "C2 quote_and" "echo \"a && b\" ; ls";
  out_s "C2 save_plain" (Tool_bash.save_pattern "ls -la");
  out_s "C2 save_one" (Tool_bash.save_pattern "ls");
  out_s "C2 save_empty" (Tool_bash.save_pattern "");
  out_s "C2 save_lead" (Tool_bash.save_pattern " git status")

let c3 () =
  let nm label path = out_s label (Tool_bash.shell_name path) in
  nm "C3 name_bash" "/bin/bash";
  nm "C3 name_plain" "bash";
  nm "C3 name_fish_upper" "/usr/bin/FISH";
  nm "C3 name_pwsh" "pwsh";
  nm "C3 name_exe" "/opt/pwsh.exe";
  nm "C3 name_win" "C:\\tools\\pwsh.exe";
  nm "C3 name_trail" "/a/b/";
  nm "C3 name_empty" "";
  nm "C3 name_custom" "custom-shell";
  nm "C3 name_dash" "/usr/bin/dash";
  let ar label shell =
    out_raw label (strs_canon (Array.to_list (Tool_bash.shell_args shell "echo hi")))
  in
  ar "C3 args_bash" "/bin/bash";
  ar "C3 args_zsh" "/bin/zsh";
  ar "C3 args_sh" "/bin/sh";
  ar "C3 args_pwsh" "pwsh";
  ar "C3 args_cmd" "cmd";
  ar "C3 args_fish" "/usr/bin/fish";
  ar "C3 args_dash" "/usr/bin/dash";
  Shell_select.reset ();
  out_s "C3 select_sh" (Tool_bash.select_shell ());
  Shell_select.reset ();
  Shell_select.shell_env_ref := Some "/bin/fish";
  Shell_select.execs_ref := "/bin/fish" :: !Shell_select.execs_ref;
  Shell_select.files_ref := "/bin/fish" :: !Shell_select.files_ref;
  out_s "C3 select_fish_deny" (Tool_bash.select_shell ());
  Shell_select.reset ();
  Shell_select.shell_env_ref := None;
  out_s "C3 select_unset" (Tool_bash.select_shell ());
  Shell_select.reset ();
  Shell_select.shell_env_ref := Some "customsh";
  Shell_select.path_env_ref := Some "/opt/bin:/usr/bin";
  Shell_select.execs_ref := "/opt/bin/customsh" :: !Shell_select.execs_ref;
  out_s "C3 select_custom" (Tool_bash.select_shell ());
  Shell_select.reset ();
  Shell_select.shell_env_ref := Some "/nonexistent/sh";
  out_s "C3 select_missing" (Tool_bash.select_shell ());
  Shell_select.reset ();
  Shell_select.shell_env_ref := Some "/bin/nu";
  Shell_select.execs_ref := "/bin/nu" :: !Shell_select.execs_ref;
  Shell_select.files_ref := "/bin/nu" :: !Shell_select.files_ref;
  out_s "C3 select_nu_deny" (Tool_bash.select_shell ());
  Shell_select.reset ();
  Shell_select.shell_env_ref := Some "";
  out_s "C3 select_empty" (Tool_bash.select_shell ());
  Shell_select.reset ();
  Shell_select.shell_env_ref := Some "/bin/bash";
  out_s "C3 select_bash" (Tool_bash.select_shell ());
  Shell_select.reset ();
  Shell_select.shell_env_ref := None;
  Shell_select.path_env_ref := Some "/nonexistent-bin";
  out_s "C3 select_fallback_sh" (Tool_bash.select_shell ());
  Shell_select.reset ()

let c4 () =
  let home = w "/home" in
  spawn_child [ "envchild"; "E1" ]
    [ "PATH=/usr/bin:/bin"; "HOME=" ^ home; "FOO=bar" ];
  spawn_child [ "envchild"; "E2" ] [ "PATH=/usr/bin:/bin"; "HOME=" ^ home ];
  spawn_child [ "envchild"; "E3" ]
    [ "AI_AGENT=preset"; "PATH=/usr/bin:/bin"; "HOME=" ^ home ];
  spawn_child [ "envchild"; "E4" ]
    [ "A=1"; "NOEQUALS"; "A=2"; "B=3"; "HOME=" ^ home; "PATH=/usr/bin:/bin" ];
  spawn_child [ "envchild"; "E5" ]
    [ "Path=/x/y"; "HOME=" ^ home; "OPENCODE_RIPGREP_PATH=" ^ w "/fakerg" ];
  spawn_child [ "envchild"; "E6" ]
    [ "PATH=" ^ w "/emptybin"; "HOME=" ^ w "/home6" ];
  spawn_child [ "envchild"; "E7" ]
    [ "PATH=" ^ w "/emptybin"; "HOME=" ^ w "/home7" ];
  spawn_child [ "envchild"; "E8" ]
    [ "PATH=" ^ w "/emptybin"; "HOME=" ^ w "/home8"; "OPENCODE_RIPGREP_PATH=" ];
  spawn_child [ "envchild"; "E9" ]
    [ "PATH="; "HOME=" ^ home; "OPENCODE_RIPGREP_PATH=" ^ w "/fakerg" ];
  spawn_child [ "envchild"; "E10" ]
    [
      "PATH=" ^ w "/pathbin";
      "HOME=" ^ home;
      "OPENCODE_RIPGREP_PATH=" ^ w "/fakerg";
    ];
  spawn_child [ "envchild"; "E11" ] [ "HOME=" ^ home ];
  spawn_child [ "envchild"; "E12a" ]
    [ "PATH=/usr/bin:/bin"; "HOME=" ^ home; "OPENCODE_SESSION_ID=old" ];
  spawn_child [ "envchild"; "E12b" ]
    [ "PATH=/usr/bin:/bin"; "HOME=" ^ home; "OPENCODE_SESSION_ID=old" ];
  spawn_child [ "envchild"; "E13" ]
    [
      "PATH=" ^ w "/emptybin";
      "HOME=" ^ home;
      "OPENCODE_RIPGREP_PATH=/nonexistent/rg";
    ]

let c5 () =
  let one label bytes = out_s label (Tool_bash.utf8_lossy (bytes_of bytes)) in
  one "C5 ascii" [ 97 ];
  one "C5 valid2" [ 195; 169 ];
  one "C5 valid3" [ 226; 130; 172 ];
  one "C5 valid4" [ 240; 159; 152; 128 ];
  one "C5 stray" [ 128 ];
  one "C5 overlong_c0" [ 192; 128 ];
  one "C5 trunc_c2" [ 194 ];
  one "C5 trunc_e2" [ 226; 130 ];
  one "C5 bad_cont" [ 226; 40 ];
  one "C5 surrogate" [ 237; 160; 128 ];
  one "C5 too_big" [ 244; 144; 128; 128 ];
  one "C5 mixed_ff" [ 97; 255; 98 ];
  one "C5 e0_low" [ 224; 128; 128 ];
  one "C5 trunc_f0" [ 240; 159; 152 ];
  one "C5 c2_ascii" [ 194; 65 ];
  one "C5 f5" [ 245; 128; 128; 128 ];
  one "C5 ed_max" [ 237; 159; 191 ];
  one "C5 f4_max" [ 244; 143; 191; 191 ];
  one "C5 strays3" [ 128; 128; 128 ];
  one "C5 e2_bad3" [ 226; 130; 65 ]

let c6 () =
  let sz label n = out_s label (Tool_bash.format_size n) in
  sz "C6 size_0" 0;
  sz "C6 size_1" 1;
  sz "C6 size_2" 2;
  sz "C6 size_100" 100;
  sz "C6 size_1023" 1023;
  sz "C6 size_1024" 1024;
  sz "C6 size_1025" 1025;
  sz "C6 size_1536" 1536;
  sz "C6 size_2560" 2560;
  sz "C6 size_512k" 524288;
  sz "C6 size_kb_edge1" 1048063;
  sz "C6 size_kb_edge2" 1048575;
  sz "C6 size_1mb_exact" 1048576;
  sz "C6 size_mb_over" 1048577;
  sz "C6 size_1_25mb" 1310720;
  sz "C6 size_1_5mb" 1572864;
  sz "C6 size_2_25mb" 2359296;
  sz "C6 size_1024mb" 1073741824;
  sz "C6 size_neg" (-5);
  out_i "C6 lines_empty" (Tool_bash.line_count "");
  out_i "C6 lines_a" (Tool_bash.line_count "a");
  out_i "C6 lines_a_nl" (Tool_bash.line_count "a\n");
  out_i "C6 lines_ab" (Tool_bash.line_count "a\nb");
  out_i "C6 lines_nl" (Tool_bash.line_count "\n");
  out_i "C6 lines_nl2" (Tool_bash.line_count "\n\n");
  out_i "C6 lines_a_nl2" (Tool_bash.line_count "a\n\n");
  out_i "C6 nl_count" (Tool_bash.count_newlines "a\nb\nc")

let c7 () =
  let one label bytes cut running =
    match Tool_bash.split_character bytes cut running with
    | Some (start, finish) ->
        pline
          [
            label;
            " found=true start=";
            string_of_int start;
            " has_end=";
            (match finish with Some _ -> "true" | None -> "false");
            " finish=";
            (match finish with Some f -> string_of_int f | None -> "0");
          ]
    | None ->
        pline [ label; " found=false start=0 has_end=false finish=0" ]
  in
  let s1 = bytes_of [ 97; 98; 195; 169; 99; 100 ] in
  one "C7 e_cut3" s1 3 false;
  one "C7 e_cut4" s1 4 false;
  one "C7 e_cut2" s1 2 false;
  one "C7 e_cut0" s1 0 false;
  one "C7 e_cut6" s1 6 false;
  one "C7 e_cut5" s1 5 false;
  let s2 = bytes_of [ 97; 98; 226; 130 ] in
  one "C7 trunc_run" s2 4 true;
  one "C7 trunc_norun" s2 4 false;
  one "C7 invalid_slice" (bytes_of [ 97; 98; 195; 40 ]) 3 false;
  let s4 = bytes_of [ 97; 240; 159; 152; 128; 98 ] in
  one "C7 emoji_cut3" s4 3 false;
  one "C7 emoji_cut5" s4 5 false;
  one "C7 emoji_cut2" s4 2 false;
  one "C7 cont_run" (bytes_of [ 128; 128; 128; 128; 128; 120 ]) 5 false;
  let s6 = bytes_of [ 97; 98; 226; 130; 172 ] in
  one "C7 euro_cut3" s6 3 false;
  one "C7 euro_cut4" s6 4 false;
  one "C7 trunc_invalid_run" (bytes_of [ 97; 226; 40 ]) 3 true

let c8 () =
  let one label max_lines max_bytes text =
    let text', truncated =
      Tool_bash.truncate_output ~max_lines ~max_bytes
        ~full_output_path:"/tmp/sh_x.out" text
    in
    pline
      [
        label;
        " trunc=";
        (if truncated then "true" else "false");
        " text=";
        canon (norm text');
      ]
  in
  let dml = Tool_bash.max_lines and dmb = Tool_bash.max_bytes in
  one "C8 hello" dml dmb "hello";
  one "C8 empty" dml dmb "";
  one "C8 exact_bytes" dml dmb (rep_str "a" 51200);
  one "C8 over_bytes" dml dmb (rep_str "a" 51201);
  one "C8 exact_lines" dml dmb (rep_str "x\n" 2000);
  one "C8 over_lines" dml dmb (rep_str "x\n" 2001);
  one "C8 small_lines" 4 20 "l1\nl2\nl3\nl4\nl5\nl6\n";
  one "C8 crlf" 100 10 "aaaa\r\nbbbb\r\ncccc";
  one "C8 cr_split" 100 11 "abcde\r\nfghij";
  one "C8 multibyte" 100 21 (rep_str (bytes_of [ 195; 169 ]) 30);
  one "C8 invalid" 100 20 (rep_str (bytes_of [ 255 ]) 100 ^ "\nend");
  one "C8 line_end_half" 100 20 ("abcdefg\n" ^ rep_str "x" 50);
  one "C8 line_end_low" 100 20 ("abc\n" ^ rep_str "x" 50);
  one "C8 range_note" 4 1000 "1\n2\n3\n4\n5\n6\n7\n8\n9\n10\n";
  one "C8 zero_limits" 0 0 "abc\ndef\n";
  one "C8 one_line_long" 2 40 ("0123456789\n" ^ rep_str "a" 100);
  one "C8 no_trail" 3 1000 "a\nb\nc\nd";
  one "C8 trail" 3 1000 "a\nb\nc\nd\n";
  one "C8 bytes_only" 1000 10 "0123456789ABCDEF";
  one "C8 emoji_cut" 100 25 (rep_str (bytes_of [ 240; 159; 152; 128 ]) 20);
  one "C8 many_lines_small" 6 30 (rep_str "line\n" 20);
  one "C8 single_nl" 0 100 "\n";
  one "C8 crlf_lines" 2 100 "a\r\nb\r\nc\r\nd\r\n";
  one "C8 exact_small" 2 4 "a\nb\n";
  one "C8 over_small1" 2 3 "a\nb\n"

let c9 () =
  let one label content_opt =
    let path = w "/tmp/c9file.out" in
    (match content_opt with
     | Some content -> write_file path content 0o644
     | None -> (try Sys.remove path with Sys_error _ -> ()));
    let text, truncated =
      Tool_bash.truncate_file ~full_output_path:"/tmp/sh_x.out" path
    in
    pline
      [
        label;
        " trunc=";
        (if truncated then "true" else "false");
        " text=";
        canon (norm text);
      ]
  in
  one "C9 missing" None;
  one "C9 empty" (Some "");
  one "C9 small" (Some "hello\n");
  one "C9 big" (Some (rep_str "a" 60000));
  one "C9 lines" (Some (rep_str "line\n" 3000));
  one "C9 invalid" (Some (bytes_of [ 97; 255; 98; 10 ]));
  one "C9 exact" (Some (rep_str "b" 51200));
  write_file (w "/tmp/c9file.out") "1\n2\n3\n4\n" 0o644;
  let text, truncated =
    Tool_bash.truncate_file ~max_lines:2 ~max_bytes:100
      ~full_output_path:"/tmp/sh_x.out" (w "/tmp/c9file.out")
  in
  pline
    [
      "C9 small_limits trunc=";
      (if truncated then "true" else "false");
      " text=";
      canon (norm text);
    ]

let c10 () =
  let codes =
    [
      Sys.sighup; Sys.sigint; Sys.sigquit; Sys.sigill; Sys.sigtrap; Sys.sigabrt;
      Sys.sigbus; Sys.sigfpe; Sys.sigkill; Sys.sigusr1; Sys.sigsegv; Sys.sigusr2;
      Sys.sigpipe; Sys.sigalrm; Sys.sigterm; Sys.sigchld; Sys.sigcont;
      Sys.sigstop; Sys.sigtstp; Sys.sigttin; Sys.sigttou; Sys.sigurg;
      Sys.sigxcpu; Sys.sigxfsz; Sys.sigvtalrm; Sys.sigprof; Sys.sigpoll;
      Sys.sigsys;
    ]
  in
  List.iteri
    (fun i code ->
      pline [ "C10 sig"; string_of_int i; " "; Tool_bash.signal_name code ])
    codes;
  out_s "C10 pos1" (Tool_bash.signal_name 1);
  out_s "C10 pos9" (Tool_bash.signal_name 9);
  out_s "C10 pos16" (Tool_bash.signal_name 16);
  out_s "C10 pos29" (Tool_bash.signal_name 29);
  out_s "C10 pos31" (Tool_bash.signal_name 31);
  out_s "C10 pos32" (Tool_bash.signal_name 32);
  out_s "C10 pos64" (Tool_bash.signal_name 64);
  out_s "C10 pos99" (Tool_bash.signal_name 99);
  out_s "C10 neg99" (Tool_bash.signal_name (-99));
  out_s "C10 neg30" (Tool_bash.signal_name (-30));
  out_s "C10 zero" (Tool_bash.signal_name 0)

let mk_out status exit_code signal output timeout : Tool_bash.output =
  {
    status;
    exit_code;
    signal;
    truncated = false;
    full_output_path = None;
    shell_id = None;
    pid = None;
    wall_time_seconds = 0.0;
    output;
    timeout;
  }

let c12 () =
  let one label out timeout_ms wait_flag killed =
    let content =
      Tool_bash.to_model_content ~wait:wait_flag ?killed out timeout_ms
    in
    out_raw label (strs_canon content);
    out_opt_s label (Tool_bash.notice ?killed out timeout_ms)
  in
  one "C12 ok_hi" (mk_out Completed (Some 0) None "hi" false) 120000 false None;
  one "C12 ok_empty" (mk_out Completed (Some 0) None "" false) 120000 false None;
  one "C12 exit3_empty" (mk_out Completed (Some 3) None "" false) 120000 false None;
  one "C12 exit3_out" (mk_out Completed (Some 3) None "oops\n" false) 120000 false None;
  one "C12 sigterm" (mk_out Completed None (Some "SIGTERM") "" false) 120000 false None;
  one "C12 sigfoo" (mk_out Completed None (Some "SIGFOO") "x" false) 120000 false None;
  one "C12 none_none" (mk_out Completed None None "" false) 120000 false None;
  one "C12 timeout_kill" (mk_out Completed None (Some "SIGKILL") "partial" true) 1500 false None;
  one "C12 timeout_zero" (mk_out Completed None (Some "SIGTERM") "" true) 0 false None;
  one "C12 timeout_60s" (mk_out Completed (Some 3) None "" true) 60000 false None;
  one "C12 timeout_frac" (mk_out Completed None None "" true) 50 false None;
  one "C12 killed" (mk_out Completed None (Some "SIGTERM") "out" true) 5000 false (Some "custom killed text");
  one "C12 running" (mk_out Running None None "bg text" false) 0 false None;
  one "C12 running_wait" (mk_out Running None None "bg text" false) 0 true None;
  one "C12 exit255" (mk_out Completed (Some 255) None "" false) 120000 false None;
  out_s "C12 no_output_0" (Tool_bash.no_output (Some 0));
  out_s "C12 no_output_1" (Tool_bash.no_output (Some 1));
  out_s "C12 no_output_none" (Tool_bash.no_output None)

let c13 () =
  let one label command timeout output full capped =
    out_s label
      (Tool_bash.timed_out_message ~command ~timeout ~output
         ~full_output_path:full ~capped)
  in
  one "C13 basic" "sleep 5" 100 "" None false;
  one "C13 secs2" "sleep 5" 2500 "partial\n" None false;
  one "C13 capped" "sleep 5" 100 "" None true;
  one "C13 capped_max" "sleep 5" 7200000 "" None true;
  one "C13 capped_below" "sleep 5" 7199999 "x" None true;
  one "C13 full_path" "sleep 5" 100 "out" (Some "/tmp/sh_x.out") false;
  one "C13 out_no_nl" "sleep 5" 100 "partial" None false;
  one "C13 out_multi" "sleep 5" 100 "a\nb\n" None false;
  one "C13 long_cmd" (rep_str "a" 100) 100 "" None false;
  one "C13 trim_cmd" "  \n  sleep 5  \n echo x" 100 "" None false;
  one "C13 eacute50" (rep_str (bytes_of [ 195; 169 ]) 50) 100 "" None false;
  one "C13 clef41" (rep_str (bytes_of [ 240; 157; 132; 158 ]) 41) 100 "" None false;
  one "C13 clef100" (rep_str (bytes_of [ 240; 157; 132; 158 ]) 100) 100 "" None false;
  one "C13 invalid_line" (bytes_of [ 97; 255 ] ^ rep_str "b" 90) 100 "" None false;
  one "C13 empty_cmd" "" 100 "" None false;
  one "C13 exact80" (rep_str "a" 80) 100 "" None false;
  one "C13 exact81" (rep_str "a" 81) 100 "" None false

let c14 () =
  let mk_input command : Tool_bash.input =
    { command; workdir = None; timeout = None; background = None }
  in
  let one label command =
    let input = mk_input command in
    let r = Tool_bash.permission_requests_result ~cwd:proj input in
    pr label r;
    (match r with
     | Error _ ->
         prf label (Tool_bash.permission_requests ~cwd:proj input)
     | Ok _ -> ())
  in
  let deny label command =
    let input = mk_input command in
    let r =
      Tool_bash.permission_requests_result ~has_shell_deny:true ~cwd:proj
        input
    in
    pr label r;
    (match r with
     | Error _ ->
         prf label
           (Tool_bash.permission_requests ~has_shell_deny:true ~cwd:proj input)
     | Ok _ -> ())
  in
  let wd label command workdir =
    let input = { (mk_input command) with workdir = Some workdir } in
    pr label (Tool_bash.permission_requests_result ~cwd:proj input)
  in
  one "C14 P1" "ls -la";
  one "C14 P2" "git status";
  one "C14 P3" "git remote -v";
  one "C14 P4" "aws s3 ls";
  one "C14 P5" "docker compose up";
  one "C14 P6" "npm run build";
  one "C14 P7" "cd sub";
  one "C14 P8" "cd /etc";
  one "C14 P9" "cd sub && ls";
  one "C14 P10" "cd /etc && ls";
  one "C14 P11" "cd ..";
  one "C14 P12" "cd ../outside";
  one "C14 P13" "cd -";
  one "C14 P14" "cd";
  one "C14 P15" "cd -- sub";
  one "C14 P16" "cd -P sub";
  one "C14 P17" "export X=1";
  one "C14 P18" "export X=1; ls";
  one "C14 P19" "X=1 ls -la";
  one "C14 P20" "echo $(rm -rf x)";
  one "C14 P21" "echo `ls`";
  one "C14 P22" "ls | grep x";
  one "C14 P23" "ls > out.txt";
  one "C14 P24" "> out.txt";
  one "C14 P25" "ls 2>err.txt";
  one "C14 P26" "ls >&2";
  one "C14 P27" "echo hi >> /tmp/log";
  one "C14 P28" "cat <<EOF\nhello\nEOF";
  one "C14 P29" "cat <<'EOF'\n$(ls)\nEOF";
  one "C14 P30" "cat <<EOF\n$(ls)\nEOF";
  one "C14 P31" "alias ll='ls -l'";
  deny "C14 P31d" "alias ll='ls -l'";
  one "C14 P32" "compgen -F foo";
  one "C14 P33" "set -k";
  one "C14 P34" "builtin alias x=y";
  one "C14 P35" "command -v ls";
  one "C14 P36" "if ls; then echo ok; fi";
  one "C14 P37" "for i in 1 2; do echo $i; done";
  one "C14 P38" "while ls; do sleep 1; done";
  one "C14 P39" "case $x in a) ls;; b) echo b;; esac";
  one "C14 P40" "(cd /etc; ls)";
  one "C14 P41" "{ ls; echo x; }";
  one "C14 P42" "f() { ls; }; f";
  one "C14 P43" "function f { ls; }; f";
  one "C14 P44" "! ls";
  one "C14 P45" "((x = 1 + 2))";
  one "C14 P46" "[[ -f x ]]";
  one "C14 P47" "[[ $(ls) == x ]]";
  one "C14 P48" "diff <(ls a) <(ls b)";
  one "C14 P49" "echo $((1 + $(ls)))";
  one "C14 P50" "echo ${x:-$(ls)}";
  one "C14 P51" "echo 'unterminated";
  one "C14 P52" "echo \"unterminated";
  one "C14 P53" "ls &&";
  one "C14 P54" "ls |";
  one "C14 P55" "if ls; then echo";
  one "C14 P56" "cd $HOME";
  one "C14 P57" "cd ~";
  one "C14 P58" "cd ~/sub";
  one "C14 P59" "cd ~root";
  one "C14 P60" "cd ~nosuchuser42";
  one "C14 P61" "cd ~+";
  one "C14 P62" "cd ~-";
  one "C14 P63" "cd '~'";
  one "C14 P64" "cd \"~/x\"";
  one "C14 P65" "cd .git";
  one "C14 P66" "pushd sub";
  one "C14 P67" "popd";
  one "C14 P68" "builtin cd /etc";
  one "C14 P69" "command cd sub";
  one "C14 P70" "cd sub extra";
  one "C14 P71" "cd sub; cd /etc";
  one "C14 P72" "ls; cd /etc; ls";
  wd "C14 P73" "ls" (w "/outside");
  wd "C14 P74" "ls" (w "/proj/link");
  wd "C14 P75" "ls" (w "/proj/linkin");
  wd "C14 P76" "ls" "sub";
  wd "C14 P77" "ls" "~";
  wd "C14 P78" "ls" (w "/proj/sub/..");
  one "C14 P79" "echo x > /etc/passwd";
  one "C14 P80" "sudo ls";
  one "C14 P81" "env FOO=1 ls";
  one "C14 P82" "FOO=1 BAR=2";
  one "C14 P83" "FOO=1 > out";
  one "C14 P84" "ls # comment\n echo x";
  one "C14 P85" "echo a#b";
  one "C14 P86" "echo $'a\\nb'";
  one "C14 P87" "cd $'~'";
  one "C14 P88a" "cd ./*.txt";
  one "C14 P88b" "cd .hidden";
  one "C14 P88c" "cd */sub";
  one "C14 P89a" "cd {a,b}";
  one "C14 P89b" "cd {a}";
  one "C14 P90" "cd a\\ b";
  one "C14 P91" "echo $(echo $(echo $(ls)))";
  let deep = ref "ls" in
  for _ = 1 to 40 do
    deep := "echo $(" ^ !deep ^ ")"
  done;
  one "C14 P92" !deep;
  one "C14 P93" ("echo " ^ rep_str "a" 70000);
  one "C14 P93b" ("echo " ^ rep_str "a" 65531);
  one "C14 P94" "ls ;; echo";
  one "C14 P95" "case x in (a) ls;; esac";
  one "C14 P96" "for i; do ls; done";
  one "C14 P97" "select opt in a b; do echo $opt; done";
  one "C14 P98" "until ls; do sleep 1; done";
  one "C14 P99" "time ls";
  one "C14 P100" "coproc ls";
  one "C14 P101" "ls & echo x";
  one "C14 P102" "echo $(ls) > out";
  one "C14 P103" "git -C /etc status";
  one "C14 P104" "cd /etc; cd /var";
  one "C14 P105" "cd /etc; cd /etc";
  one "C14 P106" "";
  one "C14 P107" "   ";
  one "C14 P108" "# comment only";
  one "C14 P109" "ls\n\n\necho";
  one "C14 P110" "echo \"a;b\"";
  one "C14 P111" "cd /etc && cd sub";
  deny "C14 P112" "ls";
  one "C14 P113" "echo $((x++))";
  one "C14 P114" "((x++))";
  one "C14 P115" "ls > >(cat)";
  one "C14 P116" "cat <<-EOF\n\tbody\n\tEOF";
  one "C14 P117" "cat <<EOF";
  one "C14 P118" "cat <<EOF\nbody";
  one "C14 P119" "echo hi >";
  one "C14 P120" "ls <";
  one "C14 P121" "echo \\";
  one "C14 P122" "echo $(ls";
  one "C14 P123" "echo ${x";
  one "C14 P124" "echo `ls";
  one "C14 P125" "cd \"sub dir\"";
  one "C14 P126" "cd 'sub'";
  one "C14 P127" "cd sub/";
  one "C14 P128" "cd ./sub/../sub";
  one "C14 P129" "cd /";
  one "C14 P130" "cd ''";
  wd "C14 P131" "ls" (w "/proj/linkdangle");
  one "C14 P132" "cd /etc; ls; cd /var; pwd";
  one "C14 P133" "echo $x";
  one "C14 P134" "echo \"$HOME\"";
  one "C14 P135" "ls 2>&1 | tee log";
  one "C14 P136" "cmd < in.txt > out.txt";
  one "C14 P137" "x=$(ls); echo $x";
  one "C14 P138" "declare -r X=1; ls";
  one "C14 P139" "local x=1";
  one "C14 P140" "typeset x=1; echo hi";
  one "C14 P141" "readonly Y=2";
  one "C14 P142" "export -p";
  one "C14 P143" "cd sub && cd /etc && ls";
  one "C14 P144" "echo one; echo two; echo three";
  one "C14 P145" "FOO=$(ls) bar";
  one "C14 P146" "echo $'\\x41\\x42'";
  one "C14 P147" "echo $'\\x4'";
  one "C14 P148" "echo $'a\\'b'";
  one "C14 P149" "ls |& cat";
  one "C14 P150" "ls >&-";
  one "C14 P151" "exec 3<file; cat <&3";
  one "C14 P152" "echo hi 1>&2";
  one "C14 P153" "cd $'\\x7e'";
  one "C14 P154" "a=1 b=2 cmd arg";
  one "C14 P155" "! ! ls";
  one "C14 P156" "time -p ls";
  one "C14 P157" "command -p ls";
  one "C14 P158" "builtin ls";
  one "C14 P159" "set keyword";
  one "C14 P160" "compgen -C foo bar"

(* ---- C15 execute ---- *)

let auth_script : string option list ref = ref []
let auth_log : Tool_bash.permission_request list ref = ref []
let cancel_deadline : float option ref = ref None
let intr_log : (string * string) list ref = ref []

let authorize (request : Tool_bash.permission_request) =
  auth_log := request :: !auth_log;
  match !auth_script with
  | [] -> Ok ()
  | None :: rest ->
      auth_script := rest;
      Ok ()
  | Some message :: rest ->
      auth_script := rest;
      Error message

let cancelled () =
  match !cancel_deadline with
  | None -> false
  | Some t -> Unix.gettimeofday () >= t

let on_interrupted payload =
  let render = function
    | Message.Bool b -> if b then "true" else "false"
    | Message.String s -> s
    | _ -> "?"
  in
  intr_log := List.map (fun (k, v) -> (k, render v)) payload

let compute_timeout_ms ~persistent ~subagent_join ~automation ~codemode
    ~codemode_timeout (input : Tool_bash.input) =
  let persistent = subagent_join && persistent in
  let background =
    persistent
    || ((not codemode)
       && (match input.background with Some b -> b | None -> false))
  in
  let stops = background || codemode || automation in
  if persistent then 0
  else if codemode && codemode_timeout then begin
    let base =
      match input.timeout with
      | Some t when t > 0 -> t
      | _ -> Tool_bash.codemode_timeout_ms
    in
    min base Tool_bash.codemode_max_timeout_ms
  end
  else if stops then match input.timeout with Some t -> t | None -> 0
  else begin
    let base =
      match input.timeout with
      | Some t when t > 0 -> t
      | _ -> Tool_bash.default_timeout_ms
    in
    min base Tool_bash.max_timeout_ms
  end

let run_execute label ?(session_id = Some "sess-main") ?(extra_env = [])
    ?(shell = Some "/bin/sh") ?(has_shell_deny = false) ?(persistent = false)
    ?(subagent_join = false) ?(automation = false) ?(codemode = false)
    ?(codemode_timeout = false) ?(wait_flag = false) ?max_lines ?max_bytes
    (input : Tool_bash.input) =
  clean_tmp ();
  auth_log := [];
  intr_log := [];
  Background_jobs.log_ref := [];
  Background_jobs.last_poll := None;
  Background_jobs.last_cancel := None;
  Background_jobs.last_notice_metadata := None;
  Shell_select.reset ();
  let result =
    try
      match
        Tool_bash.execute ~authorize ~cwd:proj ?session_id ~extra_env ?shell
          ~has_shell_deny ~persistent ~subagent_join ~automation ~codemode
          ~codemode_timeout ~wait:wait_flag ?max_lines ?max_bytes
          ~on_interrupted ~cancelled input
      with
      | Ok output -> Ex_ok output
      | Error message -> Ex_err message
    with
    | Unix.Unix_error (e, fn, arg) ->
        let kind =
          match e with
          | Unix.ENOENT -> "ENOENT"
          | Unix.EACCES -> "EACCES"
          | Unix.ENOTDIR -> "ENOTDIR"
          | Unix.EPERM -> "EPERM"
          | _ -> "OTHER"
        in
        Ex_raise (kind, fn, arg)
    | Failure message -> Ex_raise ("Failure", message, "")
    | Sys_error message -> Ex_raise ("Sys_error", message, "")
  in
  let timeout_ms =
    compute_timeout_ms ~persistent ~subagent_join ~automation ~codemode
      ~codemode_timeout input
  in
  ex label result timeout_ms wait_flag (List.rev !auth_log)
    (List.rev !Background_jobs.log_ref)
    !intr_log (count_tmp ());
  result

let current_meta () =
  match !Background_jobs.last_notice_metadata with
  | Some r -> !r
  | None -> []

let drive_poll label =
  let started = Unix.gettimeofday () in
  let rec loop tries =
    match !Background_jobs.last_poll with
    | None -> poll_line label false "-" "" [] 0.0
    | Some poll -> (
        match poll () with
        | Some (status, text) ->
            let status_text =
              match status with
              | Background_jobs.Completed -> "completed"
              | Background_jobs.Running -> "running"
              | Background_jobs.Error_status -> "error"
              | Background_jobs.Cancelled -> "cancelled"
            in
            poll_line label true status_text text (current_meta ())
              (Unix.gettimeofday () -. started)
        | None ->
            if tries >= 400 then
              poll_line label false "-" "" (current_meta ())
                (Unix.gettimeofday () -. started)
            else begin
              Thread.delay 0.02;
              loop (tries + 1)
            end)
  in
  loop 0

let poll_once_unsettled label =
  (match !Background_jobs.last_poll with
   | Some poll -> ignore (poll ())
   | None -> ());
  poll_line label false "-" "" (current_meta ()) 0.0

let mk_input command : Tool_bash.input =
  { command; workdir = None; timeout = None; background = None }

let c15 () =
  auth_script := [];
  cancel_deadline := None;
  ignore (run_execute "C15 X1" (mk_input "echo hello"));
  ignore (run_execute "C15 X2" (mk_input "exit 3"));
  ignore (run_execute "C15 X3" (mk_input "true"));
  ignore (run_execute "C15 X4" (mk_input "false"));
  ignore (run_execute "C15 X5" (mk_input "echo err >&2; echo out"));
  ignore (run_execute "C15 X6" (mk_input "kill -TERM $$"));
  ignore (run_execute "C15 X7" (mk_input "kill -SEGV $$"));
  ignore
    (run_execute "C15 X8"
       { (mk_input "ls") with workdir = Some (w "/nope") });
  ignore
    (run_execute "C15 X9"
       { (mk_input "ls") with workdir = Some (w "/proj/file.txt") });
  ignore
    (run_execute "C15 X10" { (mk_input "pwd") with workdir = Some "sub" });
  auth_script := [ None; Some "Permission denied: shell" ];
  ignore
    (run_execute "C15 X11"
       { (mk_input "ls") with workdir = Some (w "/outside") });
  auth_script := [ Some "no external" ];
  ignore
    (run_execute "C15 X12"
       { (mk_input "ls") with workdir = Some (w "/outside") });
  auth_script := [];
  ignore (run_execute "C15 X13" ~has_shell_deny:true (mk_input "alias x=y"));
  cancel_deadline := Some 0.0;
  ignore (run_execute "C15 X14" (mk_input "echo hi"));
  cancel_deadline := None;
  ignore
    (run_execute "C15 X15"
       { (mk_input "sleep 0.3; echo done") with timeout = Some 50 });
  drive_poll "C15 X15poll";
  ignore
    (run_execute "C15 X16"
       { (mk_input "echo bg; sleep 0.2") with background = Some true });
  drive_poll "C15 X16poll";
  ignore
    (run_execute "C15 X17"
       {
         (mk_input "sleep 5") with
         background = Some true;
         timeout = Some 50;
       });
  poll_once_unsettled "C15 X17pollA";
  drive_poll "C15 X17poll";
  ignore
    (run_execute "C15 X18"
       { (mk_input "sleep 5") with background = Some true });
  (match !Background_jobs.last_cancel with
   | Some cancel -> cancel ()
   | None -> ());
  drive_poll "C15 X18poll";
  ignore
    (run_execute "C15 X19" ~codemode:true ~codemode_timeout:true
       { (mk_input "sleep 5; echo late") with timeout = Some 100 });
  ignore
    (run_execute "C15 X20" ~codemode:true
       { (mk_input "echo early; sleep 5") with timeout = Some 100 });
  ignore
    (run_execute "C15 X21" ~automation:true
       { (mk_input "sleep 5") with timeout = Some 1500 });
  cancel_deadline := Some (Unix.gettimeofday () +. 0.1);
  ignore (run_execute "C15 X22" (mk_input "echo partial; sleep 5"));
  cancel_deadline := Some (Unix.gettimeofday () +. 0.1);
  ignore (run_execute "C15 X23" (mk_input "sleep 5"));
  cancel_deadline := None;
  Background_jobs.flip_after := 0.06;
  ignore (run_execute "C15 X24" (mk_input "sleep 0.3; echo done2"));
  Background_jobs.flip_after := -1.0;
  drive_poll "C15 X24poll";
  ignore
    (run_execute "C15 X25"
       (mk_input "head -c 60000 /dev/zero | tr '\\0' 'a'"));
  ignore
    (run_execute "C15 X26" ~shell:(Some "/nonexistent/sh")
       (mk_input "echo hi"));
  ignore
    (run_execute "C15 X27" ~shell:(Some (w "/notexec")) (mk_input "echo hi"));
  ignore
    (run_execute "C15 X28" ~persistent:true ~subagent_join:true
       { (mk_input "echo pers") with timeout = Some 50 });
  drive_poll "C15 X28poll";
  ignore (run_execute "C15 X29" ~persistent:true (mk_input "echo fg"));
  ignore
    (run_execute "C15 X30" ~persistent:true ~subagent_join:true
       ~automation:true (mk_input "echo hi"));
  ignore
    (run_execute "C15 X31" ~session_id:(Some "sess-42")
       ~extra_env:[ ("TERM", "custom") ]
       (mk_input
          "printf '%s|%s|%s|%s' \"$TERM\" \"$OPENCODE\" \"$OPENCODE_SESSION_ID\" \"$AGENT\""));
  ignore
    (run_execute "C15 X32" ~codemode:true
       { (mk_input "echo cm") with background = Some true });
  ignore
    (run_execute "C15 X33" ~max_bytes:100
       (mk_input "head -c 200 /dev/zero | tr '\\0' 'a'; echo"));
  let x34 =
    run_execute "C15 X34"
      { (mk_input "echo ech") with background = Some true }
  in
  (match x34 with
   | Ex_ok o -> (
       match o.pid with
       | Some pid ->
           Thread.delay 0.2;
           (try ignore (Unix.waitpid [] pid) with Unix.Unix_error _ -> ());
           (match !Background_jobs.last_poll with
            | Some poll -> (
                match poll () with
                | Some (_status, text) ->
                    poll_line "C15 X34poll" true "completed" text
                      (current_meta ()) 0.0
                | None ->
                    poll_line "C15 X34poll" false "-" "" (current_meta ())
                      0.0)
            | None ->
                poll_line "C15 X34poll" false "-" "" [] 0.0)
       | None -> poll_line "C15 X34poll" false "-" "" [] 0.0)
   | _ -> poll_line "C15 X34poll" false "-" "" [] 0.0);
  ignore
    (Thread.create
       (fun () ->
         Thread.delay 0.1;
         clean_tmp ())
       ());
  ignore (run_execute "C15 X35" (mk_input "sleep 0.4; echo hi"));
  ignore
    (run_execute "C15 X36"
       {
         (mk_input "trap 'exit 3' TERM; sleep 5") with
         background = Some true;
         timeout = Some 50;
       });
  poll_once_unsettled "C15 X36pollA";
  drive_poll "C15 X36poll";
  ignore
    (run_execute "C15 X37"
       {
         (mk_input "trap '' TERM; sleep 5") with
         background = Some true;
         timeout = Some 50;
       });
  poll_once_unsettled "C15 X37pollA";
  drive_poll "C15 X37poll";
  ignore
    (run_execute "C15 X38" ~session_id:None
       { (mk_input "echo nosess") with background = Some true });
  out_b "C15 X38 job_active" (!Background_jobs.last_poll <> None);
  ignore
    (run_execute "C15 X39"
       {
         (mk_input "sleep 0.2; echo neg") with
         background = Some true;
         timeout = Some (-5);
       });
  drive_poll "C15 X39poll";
  ignore
    (run_execute "C15 X40" { (mk_input "echo zero") with timeout = Some 0 });
  ignore (run_execute "C15 X41" ~shell:None (mk_input "echo via-select"));
  ignore
    (run_execute "C15 X42" { (mk_input "pwd") with workdir = Some "~" });
  ignore
    (run_execute "C15 X43"
       { (mk_input "sleep 2; echo slow") with timeout = Some 1500 });
  drive_poll "C15 X43poll";
  ignore
    (run_execute "C15 X44" ~codemode:true ~codemode_timeout:true
       {
         (mk_input "head -c 60000 /dev/zero | tr '\\0' 'b'; sleep 5") with
         timeout = Some 200;
       });
  auth_script := [ None; Some "denied shell" ];
  ignore (run_execute "C15 X45" (mk_input "alias x=y"));
  auth_script := [];
  ignore (run_execute "C15 X46" (mk_input "exit 255"));
  ignore (run_execute "C15 X47" (mk_input "kill -ABRT $$"));
  ignore (run_execute "C15 X48" (mk_input "printf 'a\\377b\\n'"));
  ignore
    (run_execute "C15 X49" ~max_lines:2 (mk_input "printf '1\n2\n3\n4\n'"));
  ignore
    (run_execute "C15 X50" ~wait_flag:true
       { (mk_input "echo waited") with background = Some true });
  let old_chld = Sys.signal Sys.sigchld Sys.Signal_ignore in
  ignore (run_execute "C15 X51" (mk_input "echo echfg"));
  Sys.set_signal Sys.sigchld old_chld;
  ignore
    (run_execute "C15 X52" ~max_bytes:50
       {
         (mk_input "head -c 500 /dev/zero | tr '\\0' 'c'") with
         background = Some true;
       });
  drive_poll "C15 X52poll";
  ignore
    (run_execute "C15 X54"
       (mk_input "head -c 51200 /dev/zero | tr '\\0' 'd'"));
  ignore
    (run_execute "C15 X55"
       { (mk_input "pwd") with workdir = Some "../outside" })

let () =
  if Array.length Sys.argv > 2 then begin
    match Sys.argv.(2) with
    | "envchild" -> env_child Sys.argv.(3)
    | "resolve-nohome" -> resolve_nohome_child ()
    | _ -> ()
  end
  else begin
    Unix.chdir work;
    setup ();
    Shell_select.reset ();
    c11 ();
    c0 ();
    c1 ();
    c2 ();
    c3 ();
    c4 ();
    c5 ();
    c6 ();
    c7 ();
    c8 ();
    c9 ();
    c10 ();
    c12 ();
    c13 ();
    c14 ();
    c15 ();
    print_endline "HARNESS DONE"
  end
