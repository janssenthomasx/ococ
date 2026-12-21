(* AK2 cli differential oracle driver.

   Parent mode: for each case, build the FIX tree, then fork +
   exec this binary with --case <id> and exactly the case
   environment (fresh process per case, so module refs and
   env presence are exact). Child mode: chdir into the FIX
   cwd, dup2 scripted stdin/stdout/stderr files, run the
   case body against the real lib/cli.ml, and write the
   canonical result block to the result file.

   Canonical block:
     == <id>
     code <n>
     <detail lines from the case body, verbatim>
     stdout <esc>
     stderr <esc>
     clog <esc>            (Cliscript log lines joined by \n)
     fs-begin
     d <relpath>
     f <relpath> <len> <esc content>
     l <relpath> -> <target>
     fs-end
     .. <id>
   esc is OCaml %S quoting; the FIX prefix is normalized to
   $FIX in stdout/stderr/clog/file contents/targets. *)

let fix_root = try Sys.getenv "CLI_FIX" with Not_found -> "/tmp/clifix"
let io_root = fix_root ^ "-io"


let esc s = Printf.sprintf "%S" s

let normalize_ts s =
  let needle = "\"timestamp\":" in
  let nl = String.length needle in
  let buf = Buffer.create (String.length s) in
  let i = ref 0 in
  while !i < String.length s do
    if !i + nl <= String.length s && String.sub s !i nl = needle then begin
      Buffer.add_string buf needle;
      Buffer.add_char buf '0';
      i := !i + nl;
      while !i < String.length s && s.[!i] >= '0' && s.[!i] <= '9' do incr i done
    end else begin
      Buffer.add_char buf s.[!i];
      incr i
    end
  done;
  Buffer.contents buf

let normalize_debug s =
  let needle = "opencode-debug-" in
  let nl = String.length needle in
  let buf = Buffer.create (String.length s) in
  let i = ref 0 in
  while !i < String.length s do
    if !i + nl <= String.length s && String.sub s !i nl = needle then begin
      Buffer.add_string buf needle;
      Buffer.add_string buf "TS.log";
      i := !i + nl;
      while !i + 4 <= String.length s && String.sub s !i 4 <> ".log" do incr i done;
      i := !i + 4
    end else begin
      Buffer.add_char buf s.[!i];
      incr i
    end
  done;
  Buffer.contents buf

let normalize s =
  let s = normalize_debug (normalize_ts s) in
  let fl = String.length fix_root in
  let buf = Buffer.create (String.length s) in
  let i = ref 0 in
  while !i < String.length s do
    if !i + fl <= String.length s && String.sub s !i fl = fix_root then begin
      Buffer.add_string buf "$FIX";
      i := !i + fl
    end
    else begin
      Buffer.add_char buf s.[!i];
      incr i
    end
  done;
  Buffer.contents buf

let read_file path =
  try
    let ic = open_in_bin path in
    let len = in_channel_length ic in
    let s = really_input_string ic len in
    close_in ic;
    s
  with _ -> ""

let write_file path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let rec mkdir_p path =
  if path = "" || path = "/" || path = "." then ()
  else if Sys.file_exists path then ()
  else begin
    mkdir_p (Filename.dirname path);
    try Unix.mkdir path 0o755 with Unix.Unix_error _ -> ()
  end

let rec rm_rf path =
  if Sys.file_exists path then
    match (Unix.lstat path).Unix.st_kind with
    | Unix.S_DIR ->
        Array.iter (fun name -> rm_rf (Filename.concat path name)) (Sys.readdir path);
        Unix.rmdir path
    | _ -> Unix.unlink path

let fs_dump () =
  let lines = ref [] in
  let rec walk rel =
    let abs = if rel = "" then fix_root else Filename.concat fix_root rel in
    match (Unix.lstat abs).Unix.st_kind with
    | Unix.S_DIR ->
        if rel <> "" then lines := ("d " ^ rel) :: !lines;
        let names = Sys.readdir abs |> Array.to_list |> List.sort String.compare in
        List.iter (fun n -> walk (if rel = "" then n else rel ^ "/" ^ n)) names
    | Unix.S_LNK ->
        lines := ("l " ^ rel ^ " -> " ^ normalize (Unix.readlink abs)) :: !lines
    | _ ->
        let is_db =
          Filename.check_suffix rel ".db" || Filename.check_suffix rel ".db-wal"
          || Filename.check_suffix rel ".db-shm"
        in
        let is_cache =
          let prefix = "home/.cache/opencode/" in
          String.length rel >= String.length prefix
          && String.sub rel 0 (String.length prefix) = prefix
        in
        let base = Filename.basename rel in
        let is_debug_log =
          String.length base > 15
          && String.sub base 0 15 = "opencode-debug-"
          && Filename.check_suffix base ".log"
        in
        let rel =
          if is_debug_log then
            Filename.concat (Filename.dirname rel) "opencode-debug-TS.log"
          else rel
        in
        if is_db then lines := ("f " ^ rel ^ " db") :: !lines
        else if is_cache then lines := ("f " ^ rel ^ " cache") :: !lines
        else if is_debug_log then lines := ("f " ^ rel ^ " debuglog") :: !lines
        else begin
          let content = read_file abs in
          lines :=
            Printf.sprintf "f %s %d %s" rel (String.length content)
              (esc (normalize content))
            :: !lines
        end
  in
  (try walk "" with _ -> ());
  List.rev !lines

let run_case id =
  let setup = List.assoc id Oracle_cases.setups in
  let body = List.assoc id Oracle_cases.bodies in
  Cliscript.reset ();
  Cliscript.fix_root := fix_root;
  Oracle_cases.detail_lines := [];
  let cwd = Filename.concat fix_root setup.Oracle_cases.cwd_sub in
  mkdir_p cwd;
  Unix.chdir cwd;
  (* result channel opened before dup2 *)
  let result_fd =
    Unix.openfile (Filename.concat io_root "result")
      [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644
  in
  let stdin_fd = Unix.openfile (Filename.concat io_root "stdin") [ Unix.O_RDONLY ] 0 in
  let stdout_fd =
    Unix.openfile (Filename.concat io_root "stdout")
      [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644
  in
  let stderr_fd =
    Unix.openfile (Filename.concat io_root "stderr")
      [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644
  in
  Unix.dup2 stdin_fd Unix.stdin;
  Unix.dup2 stdout_fd Unix.stdout;
  Unix.dup2 stderr_fd Unix.stderr;
  let code =
    try body ()
    with
    | Cli.Cli_exit n -> n
    | exn ->
        Oracle_cases.d ("exn " ^ Printexc.to_string exn);
        -1
  in
  flush stdout;
  flush stderr;
  let out = read_file (Filename.concat io_root "stdout") in
  let err = read_file (Filename.concat io_root "stderr") in
  let clog = Cliscript.drain_log () in
  let buf = Buffer.create 4096 in
  Buffer.add_string buf ("== " ^ id ^ "\n");
  Buffer.add_string buf (Printf.sprintf "code %d\n" code);
  List.iter (fun l -> Buffer.add_string buf (l ^ "\n")) !Oracle_cases.detail_lines;
  Buffer.add_string buf ("stdout " ^ esc (normalize out) ^ "\n");
  Buffer.add_string buf ("stderr " ^ esc (normalize err) ^ "\n");
  Buffer.add_string buf ("clog " ^ esc (normalize (String.concat "\n" clog)) ^ "\n");
  Buffer.add_string buf "fs-begin\n";
  List.iter (fun l -> Buffer.add_string buf (l ^ "\n")) (fs_dump ());
  Buffer.add_string buf "fs-end\n";
  Buffer.add_string buf (".. " ^ id ^ "\n");
  let text = Buffer.contents buf in
  ignore (Unix.write result_fd (Bytes.of_string text) 0 (String.length text));
  Unix.close result_fd;
  0

let setup_case id =
  let setup = List.assoc id Oracle_cases.setups in
  rm_rf fix_root;
  rm_rf io_root;
  mkdir_p fix_root;
  mkdir_p io_root;
  List.iter (fun d -> mkdir_p (Filename.concat fix_root d)) setup.Oracle_cases.dirs;
  List.iter
    (fun (path, content) ->
      let abs = Filename.concat fix_root path in
      mkdir_p (Filename.dirname abs);
      write_file abs content;
      if String.length path >= 6 && String.sub path 0 6 = "tools/" then
        Unix.chmod abs 0o755)
    setup.Oracle_cases.files;
  List.iter
    (fun (path, target) ->
      let abs = Filename.concat fix_root path in
      mkdir_p (Filename.dirname abs);
      Unix.symlink target abs)
    setup.Oracle_cases.links;
  write_file (Filename.concat io_root "stdin") setup.Oracle_cases.stdin;
  write_file (Filename.concat io_root "result") "";
  let base_env =
    [ ("PATH", "/usr/bin:/bin");
      ("HOME", Filename.concat fix_root "home");
      ("TMPDIR", Filename.concat fix_root "tmp") ]
  in
  let env =
    List.fold_left
      (fun acc (k, v) -> (k, v) :: List.remove_assoc k acc)
      base_env setup.Oracle_cases.env
  in
  let env =
    ("CLI_CASE", id) :: ("CLI_RESULT", Filename.concat io_root "result")
    :: ("CLI_FIX", fix_root) :: env
  in
  Array.of_list (List.map (fun (k, v) -> k ^ "=" ^ v) env)

let parent () =
  List.iter
    (fun (id, _) ->
      let env = setup_case id in
      (match Unix.fork () with
       | 0 ->
           (try
              Unix.execve Sys.executable_name
                [| Sys.executable_name; "--case"; id |] env
            with _ -> ());
           exit 127
       | pid ->
           let _, status = Unix.waitpid [] pid in
           let result = read_file (Filename.concat io_root "result") in
           if result = "" then begin
             let st =
               match status with
               | Unix.WEXITED n -> "exit " ^ string_of_int n
               | Unix.WSIGNALED n -> "signal " ^ string_of_int n
               | Unix.WSTOPPED n -> "stopped " ^ string_of_int n
             in
             Printf.printf "== %s\ncode -99\ndetail CRASH %s\n.. %s\n" id st id
           end
           else print_string result);
      flush stdout)
    Oracle_cases.bodies;
  0

let () =
  let argv = Sys.argv in
  if Array.length argv >= 3 && argv.(1) = "--case" then exit (run_case argv.(2))
  else exit (parent ())
