(* Fake `git` for the worktree differential oracle.
   Installed first on PATH as `git`. Reads scripted rules
   from $FAKE_GIT_SCENARIO (tab-separated lines:
   key, code, stdout, stderr, mkdir, rmdir; backslash
   escapes \n \t \\), appends "cwd|args" to $FAKE_GIT_LOG,
   performs mkdir/rmdir side effects, prints the scripted
   streams and exits with the scripted code. Unmatched
   calls exit 1 with a not-a-repository stderr. *)

let unescape s =
  let buf = Buffer.create (String.length s) in
  let i = ref 0 in
  while !i < String.length s do
    if s.[!i] = '\\' && !i + 1 < String.length s then (
      (match s.[!i + 1] with
       | 'n' -> Buffer.add_char buf '\n'
       | 't' -> Buffer.add_char buf '\t'
       | '\\' -> Buffer.add_char buf '\\'
       | c -> Buffer.add_char buf c);
      i := !i + 2)
    else (
      Buffer.add_char buf s.[!i];
      incr i)
  done;
  Buffer.contents buf

let read_lines path =
  try
    let ic = open_in path in
    let rec go acc =
      match input_line ic with
      | line -> go (line :: acc)
      | exception End_of_file ->
          close_in ic;
          List.rev acc
    in
    go []
  with _ -> []

let rec mkdir_p path =
  if path = "" || path = "/" then ()
  else
    let is_dir = try (Unix.stat path).Unix.st_kind = Unix.S_DIR with _ -> false in
    if is_dir then ()
    else (
      mkdir_p (Filename.dirname path);
      try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

let rec remove_recursive path =
  match (try Some (Unix.lstat path) with _ -> None) with
  | None -> ()
  | Some stat ->
      if stat.Unix.st_kind = Unix.S_DIR then (
        Array.iter
          (fun name -> remove_recursive (Filename.concat path name))
          (try Sys.readdir path with _ -> [||]);
        try Unix.rmdir path with _ -> ())
      else try Unix.unlink path with _ -> ()

let () =
  let argv = Sys.argv in
  let args = Array.to_list (Array.sub argv 1 (Array.length argv - 1)) in
  let cwd, rest =
    match args with
    | "-C" :: cwd :: rest -> (cwd, rest)
    | _ -> ("", args)
  in
  let key = cwd ^ "|" ^ String.concat " " rest in
  (match Sys.getenv_opt "FAKE_GIT_LOG" with
   | Some log ->
       let oc = open_out_gen [ Open_append; Open_creat ] 0o644 log in
       output_string oc (key ^ "\n");
       close_out oc
   | None -> ());
  let scenario =
    match Sys.getenv_opt "FAKE_GIT_SCENARIO" with
    | Some path -> read_lines path
    | None -> []
  in
  let matched =
    List.find_map
      (fun line ->
        match String.split_on_char '\t' line with
        | [ k; code; stdout; stderr; mkdir; rmdir ] when k = key ->
            Some
              ( int_of_string code,
                unescape stdout,
                unescape stderr,
                unescape mkdir,
                unescape rmdir )
        | _ -> None)
      scenario
  in
  match matched with
  | Some (code, out_text, err_text, mkdir, rmdir) ->
      if mkdir <> "" then mkdir_p mkdir;
      if rmdir <> "" then remove_recursive rmdir;
      output_string stdout out_text;
      flush stdout;
      output_string stderr err_text;
      flush stderr;
      exit code
  | None ->
      output_string stderr "fatal: not a git repository\n";
      flush stderr;
      exit 1
