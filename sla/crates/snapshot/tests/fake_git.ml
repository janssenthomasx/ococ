(* Fake `git` for the snapshot differential oracle.
   Installed first on PATH as `git`. Reads scripted rules
   from $FAKE_GIT_SCENARIO (tab-separated lines: key, code,
   stdout, stderr, effects; backslash escapes \\ \n \t \r
   \0 \xHH), appends the escaped call key to $FAKE_GIT_LOG,
   performs the scripted filesystem side effects, prints
   the scripted streams and exits with the scripted code
   (a negative code kills itself with that signal).
   Unmatched calls exit 1 with a fixed stderr.

   The call key is cwd|env|argv|stdin where env is the
   GIT_INDEX_FILE value with the temp index name
   index.opencode-<ms>-<n> normalized to
   index.opencode-TS-N, or "-" when unset; argv is joined
   with spaces; stdin is the raw stdin text. The SLA
   harness builds the identical key for its rule table.

   Effects are \x01-separated, each kind\x02path\x02content
   with kind 0=write 1=mkdir-p 2=remove-recursive
   3=append; the path "$GIT_INDEX_FILE" substitutes the
   call's index env value (skipped when unset). *)

let unescape s =
  let buf = Buffer.create (String.length s) in
  let hex c =
    if c >= '0' && c <= '9' then Char.code c - 48
    else if c >= 'a' && c <= 'f' then Char.code c - 87
    else Char.code c - 55
  in
  let i = ref 0 in
  while !i < String.length s do
    if s.[!i] = '\\' && !i + 1 < String.length s then (
      (match s.[!i + 1] with
       | 'n' -> Buffer.add_char buf '\n'
       | 't' -> Buffer.add_char buf '\t'
       | 'r' -> Buffer.add_char buf '\r'
       | '0' -> Buffer.add_char buf '\x00'
       | '\\' -> Buffer.add_char buf '\\'
       | 'x' when !i + 3 < String.length s ->
           Buffer.add_char buf
             (Char.chr (hex s.[!i + 2] * 16 + hex s.[!i + 3]));
           i := !i + 2
       | c -> Buffer.add_char buf c);
      i := !i + 2)
    else (
      Buffer.add_char buf s.[!i];
      incr i)
  done;
  Buffer.contents buf

let escape s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\t' -> Buffer.add_string buf "\\t"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\x00' -> Buffer.add_string buf "\\0"
      | c when Char.code c < 32 || Char.code c > 126 ->
          Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let read_lines path =
  try
    let ic = open_in_bin path in
    let rec go acc =
      match input_line ic with
      | line -> go (line :: acc)
      | exception End_of_file ->
          close_in ic;
          List.rev acc
    in
    go []
  with _ -> []

let read_stdin () =
  let buf = Buffer.create 4096 in
  let chunk = Bytes.create 8192 in
  let rec loop () =
    match Unix.read Unix.stdin chunk 0 (Bytes.length chunk) with
    | 0 -> ()
    | n ->
        Buffer.add_subbytes buf chunk 0 n;
        loop ()
  in
  (try loop () with Unix.Unix_error _ -> ());
  Buffer.contents buf

let normalize_index text =
  let needle = "index.opencode-" in
  let n = String.length text and m = String.length needle in
  let buf = Buffer.create n in
  let is_digit c = c >= '0' && c <= '9' in
  let i = ref 0 in
  while !i < n do
    if !i + m <= n && String.sub text !i m = needle then (
      let j = ref (!i + m) in
      while !j < n && is_digit text.[!j] do
        incr j
      done;
      if !j > !i + m && !j < n && text.[!j] = '-' then (
        let k = ref (!j + 1) in
        while !k < n && is_digit text.[!k] do
          incr k
        done;
        if !k > !j + 1 then (
          Buffer.add_string buf "index.opencode-TS-N";
          i := !k)
        else (
          Buffer.add_char buf text.[!i];
          incr i))
      else (
        Buffer.add_char buf text.[!i];
        incr i))
    else (
      Buffer.add_char buf text.[!i];
      incr i)
  done;
  Buffer.contents buf

let rec mkdir_p path =
  if path = "" || path = "/" then ()
  else
    let is_dir =
      try (Unix.stat path).Unix.st_kind = Unix.S_DIR with _ -> false
    in
    if is_dir then ()
    else (
      mkdir_p (Filename.dirname path);
      try Unix.mkdir path 0o755 with Unix.Unix_error _ -> ())

let rec remove_recursive path =
  match (try Some (Unix.lstat path) with _ -> None) with
  | None -> ()
  | Some stat ->
      if stat.Unix.st_kind = Unix.S_DIR then (
        Array.iter
          (fun name ->
            if name <> "." && name <> ".." then
              remove_recursive (Filename.concat path name))
          (try Sys.readdir path with _ -> [||]);
        try Unix.rmdir path with _ -> ())
      else try Unix.unlink path with _ -> ()

let write_file path content =
  mkdir_p (Filename.dirname path);
  try
    let oc = open_out_bin path in
    output_string oc content;
    close_out oc
  with Sys_error _ -> ()

let append_file path content =
  try
    let oc = open_out_gen [ Open_append; Open_binary ] 0o644 path in
    output_string oc content;
    close_out oc
  with Sys_error _ -> ()

let apply_effect env_index effect =
  match String.split_on_char '\x02' effect with
  | [ kind; path; content ] ->
      let path =
        if path = "$GIT_INDEX_FILE" then env_index else Some path
      in
      (match path with
       | None -> ()
       | Some path -> (
           match kind with
           | "0" -> write_file path content
           | "1" -> mkdir_p path
           | "2" -> remove_recursive path
           | "3" -> append_file path content
           | _ -> ()))
  | _ -> ()

let () =
  let argv = Sys.argv in
  let args = Array.to_list (Array.sub argv 1 (Array.length argv - 1)) in
  let stdin_text = read_stdin () in
  let env_index = Sys.getenv_opt "GIT_INDEX_FILE" in
  let env_part =
    match env_index with
    | Some value -> normalize_index value
    | None -> "-"
  in
  let key =
    Unix.getcwd () ^ "|" ^ env_part ^ "|" ^ String.concat " " args
    ^ "|" ^ stdin_text
  in
  (match Sys.getenv_opt "FAKE_GIT_LOG" with
   | Some log ->
       let oc = open_out_gen [ Open_append; Open_creat ] 0o644 log in
       output_string oc (escape key ^ "\n");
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
        | [ k; code; stdout; stderr; effects ]
          when unescape k = key ->
            Some
              ( int_of_string code,
                unescape stdout,
                unescape stderr,
                unescape effects )
        | _ -> None)
      scenario
  in
  match matched with
  | Some (code, out_text, err_text, effects) ->
      if effects <> "" then
        List.iter (apply_effect env_index)
          (String.split_on_char '\x01' effects);
      output_string stdout out_text;
      flush stdout;
      output_string stderr err_text;
      flush stderr;
      if code < 0 then (
        Unix.kill (Unix.getpid ()) (-code);
        exit 1)
      else exit code
  | None ->
      output_string stderr "fatal: unmatched fake git\n";
      flush stderr;
      exit 1
