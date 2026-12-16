open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let write path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let allow _ = true

let () =
  assert (Tool_read.name = "read");
  assert (Tool_read.id = "opencode.tool.read");
  assert (Tool_read.max_read_lines = 2000);
  assert (Tool_read.max_read_bytes = 50 * 1024);
  let dir = Filename.temp_file "tool_read" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  Unix.mkdir (dir ^ "/sub") 0o755;
  write (dir ^ "/a.txt") "one\ntwo\nthree\n";
  write (dir ^ "/sub/b.txt") "nested\n";
  write (dir ^ "/bin.dat") "a\000b";
  let read path offset limit =
    Tool_read.execute ~cwd:dir ~authorize:allow { path; offset; limit }
  in
  (* Whole file keeps content and model lines are numbered. *)
  (match read "a.txt" None None with
   | Ok { output = Tool_read.Text { content; line_count; offset; next; _ }; _ } ->
       assert (content = "one\ntwo\nthree\n");
       assert (line_count = 3 && offset = 1 && next = None)
   | _ -> assert false);
  (match read "a.txt" (Some 2) (Some 1) with
   | Ok ({ output; _ } as result) ->
       assert (result.truncated);
       let model =
         Tool_read.to_model_content ~path:"a.txt" ~offset:(Some 2) output
       in
       assert (contains model "Read file a.txt, lines 2-2");
       assert (contains model "2: two");
       assert (contains model "[Output truncated. Continue reading with offset: 3]")
   | _ -> assert false);
  (* Negative offset reads from the end; past-end offset returns the tail. *)
  (match read "a.txt" (Some (-1)) None with
   | Ok { output = Tool_read.Text { content; offset; _ }; _ } ->
       assert (content = "three" && offset = 3)
   | _ -> assert false);
  (match read "a.txt" (Some 99) None with
   | Ok { output; _ } ->
       let model =
         Tool_read.to_model_content ~path:"a.txt" ~offset:(Some 99) output
       in
       assert (contains model "offset 99 is past the end; the file has 3 lines")
   | _ -> assert false);
  (* Limit zero is the original's exact error. *)
  (match read "a.txt" None (Some 0) with
   | Error message -> assert (message = "Limit must be a positive integer")
   | Ok _ -> assert false);
  (* Directory entries: directories first with a trailing slash. *)
  (match read "." None None with
   | Ok { output = Tool_read.Directory { entries; next }; _ } ->
       assert (next = None);
       assert (List.hd entries = "sub/");
       assert (List.mem "a.txt" entries)
   | _ -> assert false);
  (match read "." (Some (-1)) None with
   | Error message ->
       assert (contains message "A negative offset only works for files")
   | Ok _ -> assert false);
  (* Binary and missing files use the original messages. *)
  (match read "bin.dat" None None with
   | Error message -> assert (message = "Cannot read binary file: bin.dat")
   | Ok _ -> assert false);
  (match read "a.md" None None with
   | Error message ->
       assert (contains message "File not found: a.md");
       assert (contains message "Did you mean one of these?")
   | Ok _ -> assert false);
  (* Permission requests: read inside cwd, external_directory outside. *)
  let inside =
    Tool_read.permission_requests ~cwd:dir
      { path = "a.txt"; offset = None; limit = None }
  in
  assert (List.length inside = 1);
  assert ((List.hd inside).action = "read");
  assert ((List.hd inside).resources = [ "a.txt" ]);
  let outside =
    Tool_read.permission_requests ~cwd:dir
      { path = "/etc/hostname"; offset = None; limit = None }
  in
  assert (List.length outside = 2);
  assert ((List.hd outside).action = "external_directory");
  print_endline "test_tool_read ok"
