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

let read path =
  let ic = open_in_bin path in
  let buf = Buffer.create 256 in
  (try
     while true do
       Buffer.add_channel buf ic 256
     done
   with End_of_file -> ());
  close_in ic;
  Buffer.contents buf

let allow _ = true

let () =
  assert (Tool_edit.Edit.name = "edit");
  assert (Tool_edit.Edit.id = "opencode.tool.edit");
  assert (Tool_edit.Write.name = "write");
  assert (Tool_edit.Write.id = "opencode.tool.write");
  assert (Tool_edit.Patch.name = "patch");
  assert (Tool_edit.Edit.permission_action = "edit");
  let dir = Filename.temp_file "tool_edit" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let edit ?(authorize = allow) ?(allows_read = false) path old_string
      new_string replace_all =
    Tool_edit.Edit.execute ~cwd:dir ~authorize ~allows_read
      { path; old_string; new_string; replace_all }
  in
  (* Exact edit, output text and diff metadata. *)
  write (dir ^ "/hello.txt") "before\nrest\n";
  (match edit "hello.txt" "before" "after" false with
   | Ok result ->
       assert (result.output = "Edited hello.txt (1 replacement)");
       assert (result.replacements = 1);
       assert (result.diff.additions = 1 && result.diff.deletions = 1);
       assert (contains result.diff.patch "Index: hello.txt");
       assert (contains result.diff.patch "-before\n+after\n")
   | Error message -> failwith message);
  assert (read (dir ^ "/hello.txt") = "after\nrest\n");
  (* No-op, empty, missing and ambiguous errors use original wording. *)
  (match edit "hello.txt" "same" "same" false with
   | Error message ->
       assert (
         message = "No changes to apply: oldString and newString are identical.")
   | Ok _ -> assert false);
  (match edit "hello.txt" "" "after" false with
   | Error message ->
       assert (
         message
         = "oldString must not be empty. Use write to create or overwrite a file.")
   | Ok _ -> assert false);
  (match edit "missing.ts" "a" "b" false with
   | Error message -> assert (message = "File not found: missing.ts")
   | Ok _ -> assert false);
  Unix.mkdir (dir ^ "/src") 0o755;
  (match edit "src" "a" "b" false with
   | Error message ->
       assert (message = "Path is a directory, not a file: src")
   | Ok _ -> assert false);
  write (dir ^ "/matches.txt") "same same";
  (match edit "matches.txt" "same" "after" false with
   | Error message -> assert (contains message "Found 2 matches for oldString")
   | Ok _ -> assert false);
  (match edit "matches.txt" "missing" "after" false with
   | Error message ->
       assert (
         message
         = "Could not find oldString in matches.txt. It must match exactly, including whitespace and indentation.")
   | Ok _ -> assert false);
  (* replaceAll replaces every occurrence. *)
  write (dir ^ "/all.txt") "same same same";
  (match edit "all.txt" "same" "after" true with
   | Ok result -> assert (result.output = "Edited all.txt (3 replacements)")
   | Error message -> failwith message);
  assert (read (dir ^ "/all.txt") = "after after after");
  (* Unicode typography tier only after exact matching fails. *)
  write (dir ^ "/unicode.txt")
    "exact - match\ncurly \xE2\x80\x9Cquotes\xE2\x80\x9D\n";
  (match edit "unicode.txt" "curly \"quotes\"" "normalized" false with
   | Ok _ -> ()
   | Error message -> failwith message);
  assert (read (dir ^ "/unicode.txt") = "exact - match\nnormalized\n");
  (* Trailing-whitespace tier. *)
  write (dir ^ "/trail.txt") "before  \nmatch  \nnext\t\n";
  (match edit "trail.txt" "match\nnext" "done\nnext" false with
   | Ok _ -> ()
   | Error message -> failwith message);
  assert (contains (read (dir ^ "/trail.txt")) "done");
  (* CRLF file matched through the LF view, endings preserved. *)
  write (dir ^ "/crlf.txt") "one\r\ntwo\r\nthree\r\n";
  (match edit "crlf.txt" "two\nthree" "TWO\nthree" false with
   | Ok _ -> ()
   | Error message -> failwith message);
  assert (read (dir ^ "/crlf.txt") = "one\r\nTWO\r\nthree\r\n");
  (* Miss hint only when reading is allowed. *)
  write (dir ^ "/hint.ts") "const value = computeThing(input)\nreturn value\n";
  (match
     edit ~allows_read:true "hint.ts" "const value = computeThing(other)\nreturn value"
       "const value = computeThing(other)\nreturn value + 1" false
   with
   | Error message ->
       assert (contains message "The closest lines in the file:");
       assert (contains message "2: return value")
   | Ok _ -> assert false);
  (* Permission order: external_directory before edit; denial writes
     nothing and does not disclose match state. *)
  let outside = Filename.temp_file "tool_edit_out" ".txt" in
  write outside "before";
  let seen = ref [] in
  let record request =
    seen := request.Tool_edit.action :: !seen;
    true
  in
  (match
     Tool_edit.Edit.execute ~cwd:dir ~authorize:record
       {
         path = outside;
         old_string = "before";
         new_string = "after";
         replace_all = false;
       }
   with
   | Ok _ -> ()
   | Error message -> failwith message);
  assert (List.rev !seen = [ "external_directory"; "edit" ]);
  write outside "before";
  let deny_edit request = request.Tool_edit.action <> "edit" in
  (match
     Tool_edit.Edit.execute ~cwd:dir ~authorize:deny_edit
       {
         path = outside;
         old_string = "not present";
         new_string = "after";
         replace_all = false;
       }
   with
   | Error message -> assert (message = "Permission denied: edit")
   | Ok _ -> assert false);
  assert (read outside = "before");
  Sys.remove outside;
  (* Invalid UTF-8 is refused with the original explanation. *)
  write (dir ^ "/bad.txt") "ok \xFF\xFE\n";
  (match edit "bad.txt" "ok" "fine" false with
   | Error message ->
       assert (contains message "Unable to edit bad.txt: file is not valid UTF-8")
   | Ok _ -> assert false);
  (* BOM is preserved across edit and write. *)
  write (dir ^ "/bom.txt") "\xEF\xBB\xBFhello\n";
  (match edit "bom.txt" "hello" "world" false with
   | Ok _ -> ()
   | Error message -> failwith message);
  assert (read (dir ^ "/bom.txt") = "\xEF\xBB\xBFworld\n");
  (* Write creates parents, then overwrites. *)
  (match
     Tool_edit.Write.execute ~cwd:dir ~authorize:allow
       { path = "src/new.txt"; content = "new\n" }
   with
   | Ok result ->
       assert (result.output = "Created file successfully: src/new.txt");
       assert (not result.existed);
       assert (result.diff.status = Tool_edit.Added);
       assert (result.diff.additions = 1)
   | Error message -> failwith message);
  (match
     Tool_edit.Write.execute ~cwd:dir ~authorize:allow
       { path = "src/new.txt"; content = "changed\n" }
   with
   | Ok result ->
       assert (result.output = "Wrote file successfully: src/new.txt");
       assert result.existed
   | Error message -> failwith message);
  assert (read (dir ^ "/src/new.txt") = "changed\n");
  (* Whole-file diff for empty before/after. *)
  let diff = Tool_edit.file_diff "a.txt" "" "one\ntwo\n" in
  assert (diff.additions = 2 && diff.deletions = 0);
  assert (contains diff.patch "@@ -0,0 +1,2 @@\n+one\n+two\n");
  let diff = Tool_edit.file_diff "a.txt" "one\ntwo" "" in
  assert (diff.deletions = 2);
  assert (contains diff.patch "\\ No newline at end of file");
  print_endline "test_tool_edit ok"
