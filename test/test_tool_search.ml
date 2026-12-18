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
  assert (Tool_glob.name = "glob");
  assert (Tool_glob.id = "opencode.tool.glob");
  assert (Tool_grep.name = "grep");
  assert (Tool_grep.id = "opencode.tool.grep");
  assert (Tool_glob.default_search_limit = 100);
  let dir = Filename.temp_file "tool_search" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  Unix.mkdir (dir ^ "/src") 0o755;
  Unix.mkdir (dir ^ "/.hidden") 0o755;
  Unix.mkdir (dir ^ "/.git") 0o755;
  write (dir ^ "/src/visible.ts") "needle\nsecond Needle\n";
  write (dir ^ "/.hidden.ts") "needle\n";
  write (dir ^ "/src/.hidden.ts") "needle\n";
  write (dir ^ "/.hidden/nested.ts") "needle\n";
  write (dir ^ "/.git/config.ts") "needle\n";
  write (dir ^ "/other.txt") "haystack\n";
  let glob ?path ?hidden ?limit pattern =
    Tool_glob.execute ~cwd:dir ~authorize:allow
      { pattern; path; hidden; limit }
  in
  let grep ?path ?include_ ?literal ?case_sensitive ?limit pattern =
    Tool_grep.execute ~cwd:dir ~authorize:allow
      { pattern; path; include_; literal; case_sensitive; limit }
  in
  (* Hidden files are excluded before the limit, .git always excluded. *)
  (match glob "**/*.ts" with
   | Ok result ->
       assert (result.count = 1 && not result.truncated);
       assert ((List.hd result.entries).path = "src/visible.ts");
       let model =
         Tool_glob.to_model_content ~cwd:dir result.entries result.truncated
       in
       assert (model = dir ^ "/src/visible.ts")
   | Error message -> failwith message);
  (match glob ~hidden:true ~limit:10 "**/*.ts" with
   | Ok result ->
       let paths = List.map (fun e -> e.Tool_glob.path) result.entries in
       assert (result.count = 4);
       List.iter
         (fun expected -> assert (List.mem expected paths))
         [ ".hidden.ts"; ".hidden/nested.ts"; "src/.hidden.ts"; "src/visible.ts" ]
   | Error message -> failwith message);
  (* Empty result and truncation notice. *)
  (match glob "*.txt" with
   | Ok result -> assert (result.count = 1)
   | Error message -> failwith message);
  (match glob "*.md" with
   | Ok result ->
       assert (result.count = 0);
       assert (
         Tool_glob.to_model_content ~cwd:dir result.entries result.truncated
         = "No files found")
   | Error message -> failwith message);
  (match glob ~hidden:true ~limit:2 "**/*.ts" with
   | Ok result ->
       assert (result.count = 2 && result.truncated);
       let model =
         Tool_glob.to_model_content ~cwd:dir result.entries result.truncated
       in
       assert
         (contains model
            "(Results are truncated: showing first 2 results. Consider using a more specific path or pattern.)")
   | Error message -> failwith message);
  (* Invalid glob, missing path, file path. *)
  (match glob "[" with
   | Error message ->
       assert (contains message "Invalid glob in pattern '[': unclosed character class")
   | Ok _ -> assert false);
  (match glob ~path:"missing" "*" with
   | Error message -> assert (message = "Search path does not exist: missing")
   | Ok _ -> assert false);
  (match glob ~path:"other.txt" "*" with
   | Error message ->
       assert (message = "Search path is not a directory: other.txt")
   | Ok _ -> assert false);
  (* Permission requests: pattern resource, external boundary first. *)
  let requests =
    Tool_glob.permission_requests ~cwd:dir
      { pattern = "**/*.ts"; path = None; hidden = None; limit = None }
  in
  assert (List.length requests = 1);
  assert ((List.hd requests).action = "glob");
  assert ((List.hd requests).resources = [ "**/*.ts" ]);
  assert ((List.hd requests).save = Some [ "*" ]);
  (* Grep over a directory, explicit file, case and literal modes. *)
  (match grep ~path:"src/visible.ts" "needle" with
   | Ok result ->
       assert (result.count = 1 && not result.truncated);
       let m = List.hd result.matches in
       assert (m.entry_path = "src/visible.ts" && m.line = 1);
       assert (m.text = "needle\n");
       assert (contains result.content "Found 1 matches");
       assert (contains result.content (dir ^ "/src/visible.ts:"));
       assert (contains result.content "  Line 1: needle")
   | Error message -> failwith message);
  (match grep ~case_sensitive:false "needle" with
   | Ok result -> assert (result.count >= 2)
   | Error message -> failwith message);
  (match grep ~literal:true "second|needle" with
   | Ok result -> assert (result.count = 0)
   | Error message -> failwith message);
  (match grep ~include_:"*.txt" "needle" with
   | Ok result ->
       assert (result.count = 0);
       assert (result.content = "No matches found")
   | Error message -> failwith message);
  (match grep ~limit:1 "needle" with
   | Ok result ->
       assert (result.count = 1 && result.truncated);
       assert (contains result.content "Found 1 matches");
       assert
         (contains result.content
            "(Results are truncated: showing first 1 results. Consider using a more specific path or pattern.)")
   | Error message -> failwith message);
  (* Grep errors: empty pattern, invalid regex, invalid include glob. *)
  (match grep "" with
   | Error message -> assert (message = "Pattern must not be empty")
   | Ok _ -> assert false);
  (match grep "[" with
   | Error message ->
       assert (contains message "Invalid regex pattern:");
       assert (contains message "unclosed character class")
   | Ok _ -> assert false);
  (match grep ~include_:"[" "needle" with
   | Error message ->
       assert (contains message "Invalid glob in include '[': unclosed character class")
   | Ok _ -> assert false);
  (match grep ~path:"missing" "needle" with
   | Error message -> assert (message = "Search path does not exist: missing")
   | Ok _ -> assert false);
  print_endline "test_tool_search ok"
