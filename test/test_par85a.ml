open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par85a: " ^ name)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let write path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let read_all path =
  let ic = open_in_bin path in
  let buf = Buffer.create 256 in
  (try
     while true do
       Buffer.add_channel buf ic 256
     done
   with End_of_file -> ());
  close_in ic;
  Buffer.contents buf

let mkdir path = Unix.mkdir path 0o755

let () =
  let base = Filename.temp_file "par85a" "" in
  Sys.remove base;
  mkdir base;
  (* repo root with .git, cwd in a subdir: worktree-internal *)
  let repo = base ^ "/repo" in
  mkdir repo;
  mkdir (repo ^ "/.git");
  mkdir (repo ^ "/sub");
  mkdir (repo ^ "/other");
  write (repo ^ "/other/file.txt") "worktree\n";
  write (repo ^ "/sub/local.txt") "local\n";
  let cwd = repo ^ "/sub" in
  let seen = ref [] in
  let record action resources save =
    seen := (action, resources, save) :: !seen;
    true
  in
  let authorize_read (request : Tool_read.permission_request) =
    record request.action request.resources request.save
  in
  (* read inside worktree but outside cwd: no external ask,
     resource relative to cwd *)
  seen := [];
  (match
     Tool_read.execute ~cwd ~authorize:authorize_read
       { path = "../other/file.txt"; offset = None; limit = None }
   with
   | Ok { output = Tool_read.Text { content; _ }; _ } ->
       check "worktree read" (content = "worktree\n")
   | _ -> check "worktree read" false);
  check "worktree no external"
    (List.rev !seen = [ ("read", [ "../other/file.txt" ], [ "*" ]) ]);
  (* external file: boundary is parent dir, save widens to the
     project root of the boundary *)
  let outside = base ^ "/outside" in
  mkdir outside;
  mkdir (outside ^ "/.git");
  mkdir (outside ^ "/deep");
  write (outside ^ "/deep/ext.txt") "ext\n";
  seen := [];
  (match
     Tool_read.execute ~cwd ~authorize:authorize_read
       { path = outside ^ "/deep/ext.txt"; offset = None; limit = None }
   with
   | Ok _ -> ()
   | Error message -> check ("external read: " ^ message) false);
  check "external boundary/save"
    (List.rev !seen
     = [
         ( "external_directory",
           [ outside ^ "/deep/*" ],
           [ outside ^ "/*" ] );
         ("read", [ outside ^ "/deep/ext.txt" ], [ "*" ]);
       ]);
  (* external directory: boundary is the directory itself *)
  let requests =
    Tool_read.permission_requests ~cwd
      { path = outside ^ "/deep"; offset = None; limit = None }
  in
  check "external dir boundary"
    ((List.hd requests).resources = [ outside ^ "/deep/*" ]);
  (* skill:// virtual read: skill assert then read assert *)
  let skill : Tool_read.virtual_skill =
    {
      skill_id = "opencode";
      approval_resources = [ "opencode" ];
      approval_save = [ "opencode" ];
      manifest = "# Skill\nRead `skill://opencode/api.md`\n";
      files = [ ("api.md", "# api\n"); ("api/agent.md", "# agent\n") ];
    }
  in
  let lookup id = if id = "opencode" then Some skill else None in
  seen := [];
  (match
     Tool_read.execute ~cwd ~authorize:authorize_read ~skill_lookup:lookup
       { path = "skill://opencode/api.md"; offset = None; limit = None }
   with
   | Ok { output = Tool_read.Text { content; _ }; path; _ } ->
       check "skill api.md" (content = "# api\n" && path = "skill://opencode/api.md")
   | _ -> check "skill api.md" false);
  check "skill assert order"
    (List.rev !seen
     = [
         ("skill", [ "opencode" ], [ "opencode" ]);
         ("read", [ "skill://opencode/api.md" ], [ "*" ]);
       ]);
  (* skill root listing + subdir listing + manifest + missing *)
  (match
     Tool_read.execute ~cwd ~authorize:authorize_read ~skill_lookup:lookup
       { path = "skill://opencode"; offset = None; limit = None }
   with
   | Ok { output = Tool_read.Directory { entries; _ }; _ } ->
       check "skill root entries"
         (entries = [ "api/"; "api.md"; "SKILL.md" ])
   | _ -> check "skill root entries" false);
  (match
     Tool_read.execute ~cwd ~authorize:authorize_read ~skill_lookup:lookup
       { path = "skill://opencode/api"; offset = None; limit = None }
   with
   | Ok { output = Tool_read.Directory { entries; _ }; _ } ->
       check "skill subdir entries" (entries = [ "agent.md" ])
   | _ -> check "skill subdir entries" false);
  (match
     Tool_read.execute ~cwd ~authorize:authorize_read ~skill_lookup:lookup
       { path = "skill://opencode/SKILL.md"; offset = None; limit = None }
   with
   | Ok { output = Tool_read.Text { content; _ }; _ } ->
       check "skill manifest" (contains content "# Skill")
   | _ -> check "skill manifest" false);
  (match
     Tool_read.execute ~cwd ~authorize:authorize_read ~skill_lookup:lookup
       { path = "skill://opencode/nope.md"; offset = None; limit = None }
   with
   | Error message ->
       check "skill missing" (message = "File not found: skill://opencode/nope.md")
   | Ok _ -> check "skill missing" false);
  (match
     Tool_read.execute ~cwd ~authorize:authorize_read ~skill_lookup:lookup
       { path = "skill://unknown/api.md"; offset = None; limit = None }
   with
   | Error message ->
       check "skill unknown" (message = "File not found: skill://unknown/api.md")
   | Ok _ -> check "skill unknown" false);
  (* alternatePath: NBSP, curly quote, NFD vs NFC unique match *)
  write (cwd ^ "/a\194\160b.txt") "nbsp\n";
  write (cwd ^ "/it\226\128\153s.txt") "quote\n";
  write (cwd ^ "/caf\195\169.txt") "nfc\n";
  let read path =
    Tool_read.execute ~cwd ~authorize:authorize_read
      { path; offset = None; limit = None }
  in
  (match read "a b.txt" with
   | Ok { path; output = Tool_read.Text { content; _ }; _ } ->
       check "alternate nbsp" (content = "nbsp\n" && path = "a\194\160b.txt")
   | _ -> check "alternate nbsp" false);
  (match read "it's.txt" with
   | Ok { output = Tool_read.Text { content; _ }; _ } ->
       check "alternate quote" (content = "quote\n")
   | _ -> check "alternate quote" false);
  (match read "cafe\204\129.txt" with
   | Ok { output = Tool_read.Text { content; _ }; _ } ->
       check "alternate nfd" (content = "nfc\n")
   | _ -> check "alternate nfd" false);
  (* ambiguous canonical matches are not recovered *)
  write (cwd ^ "/x y.txt") "space\n";
  write (cwd ^ "/x\194\160y.txt") "nbsp2\n";
  (match read "x\226\128\175y.txt" with
   | Error message -> check "alternate ambiguous" (contains message "File not found")
   | Ok _ -> check "alternate ambiguous" false);
  (* did-you-mean: typo tier, containment, no ./ prefix *)
  write (cwd ^ "/report.txt") "r\n";
  write (cwd ^ "/configuration.md") "c\n";
  (match read "reprot.txt" with
   | Error message ->
       check "did-you-mean typo"
         (contains message "Did you mean one of these?\nreport.txt")
   | Ok _ -> check "did-you-mean typo" false);
  (match read "config.md" with
   | Error message ->
       check "did-you-mean containment" (contains message "configuration.md")
   | Ok _ -> check "did-you-mean containment" false);
  (* ENOTDIR is missing, EACCES is Unable to read *)
  (match read "local.txt/inner.txt" with
   | Error message ->
       check "read enotdir missing"
         (contains message "File not found: local.txt/inner.txt")
   | Ok _ -> check "read enotdir missing" false);
  if Unix.geteuid () <> 0 then begin
    write (cwd ^ "/secret.txt") "s\n";
    Unix.chmod (cwd ^ "/secret.txt") 0o000;
    (match read "secret.txt" with
     | Error message ->
         check "read eacces" (message = "Unable to read secret.txt")
     | Ok _ -> check "read eacces" false);
    Unix.chmod (cwd ^ "/secret.txt") 0o644
  end;
  (* binary NUL in skipped lines counts; after the page does not *)
  write (cwd ^ "/nul-skip.txt") "a\000b\nsecond\nthird\n";
  (match
     Tool_read.execute ~cwd ~authorize:authorize_read
       { path = "nul-skip.txt"; offset = Some 2; limit = Some 1 }
   with
   | Error message ->
       check "nul skipped" (message = "Cannot read binary file: nul-skip.txt")
   | Ok _ -> check "nul skipped" false);
  write (cwd ^ "/nul-after.txt") "first\nsecond\na\000b\n";
  (match
     Tool_read.execute ~cwd ~authorize:authorize_read
       { path = "nul-after.txt"; offset = Some 1; limit = Some 1 }
   with
   | Ok { output = Tool_read.Text { content; _ }; _ } ->
       check "nul after page" (content = "first")
   | _ -> check "nul after page" false);
  (* codemode oversized line fails with tooLarge wording *)
  write (cwd ^ "/wide.txt") (String.make 60000 'x' ^ "\nafter\n");
  (match
     Tool_read.execute ~cwd ~authorize:authorize_read ~codemode:true
       { path = "wide.txt"; offset = None; limit = None }
   with
   | Error message ->
       check "codemode oversized"
         (message
          = "Line 1 is 59 KB, more than the 50 KB one read returns, so it \
             isn't shown. Continue reading with offset: 2.")
   | Ok _ -> check "codemode oversized" false);
  (* reroot suggestion: path written from the wrong root
     (repo/rooted.txt meant cwd/rooted.txt) *)
  write (cwd ^ "/rooted.txt") "rooted\n";
  (match
     Tool_read.execute ~cwd ~authorize:authorize_read
       ~allows_read:(fun _ -> true)
       { path = repo ^ "/rooted.txt"; offset = None; limit = None }
   with
   | Error message ->
       check "reroot suggestion"
         (contains message ("Did you mean one of these?\n" ^ cwd ^ "/rooted.txt"))
   | Ok _ -> check "reroot suggestion" false);
  (match
     Tool_read.execute ~cwd ~authorize:authorize_read
       ~allows_read:(fun _ -> false)
       { path = repo ^ "/rooted.txt"; offset = None; limit = None }
   with
   | Error message ->
       check "reroot gated" (not (contains message "Did you mean"))
   | Ok _ -> check "reroot gated" false);
  (* discover callback fires with external flag *)
  let discovered = ref [] in
  (match
     Tool_read.execute ~cwd ~authorize:authorize_read
       ~discover:(fun info -> discovered := info :: !discovered)
       { path = "local.txt"; offset = None; limit = None }
   with
   | Ok _ -> ()
   | Error _ -> check "discover read" false);
  check "discover fired"
    (match !discovered with
     | [ info ] ->
         info.absolute = cwd ^ "/local.txt"
         && not info.is_directory && not info.external_
     | _ -> false);
  (* instruction discovery after read *)
  mkdir (repo ^ "/pkg");
  mkdir (repo ^ "/pkg/deep");
  write (repo ^ "/pkg/AGENTS.md") "pkg agents\n";
  write (repo ^ "/pkg/deep/CLAUDE.md") "deep claude\n";
  write (repo ^ "/pkg/deep/code.txt") "code\n";
  let files =
    Instructions.discover_after_read ~cwd:repo ~location:repo
      ~target:(repo ^ "/pkg/deep/code.txt") ~is_directory:false
      ~external_:false ~names:[ "AGENTS.md"; "CLAUDE.md" ]
      ~already_injected:[]
  in
  check "discover agents/claude"
    (List.map (fun (f : Instructions.file) -> f.path) files
     = [ repo ^ "/pkg/deep/CLAUDE.md"; repo ^ "/pkg/AGENTS.md" ]);
  let files =
    Instructions.discover_after_read ~cwd:repo ~location:repo
      ~target:(repo ^ "/pkg/deep/code.txt") ~is_directory:false
      ~external_:false ~names:[ "AGENTS.md"; "CLAUDE.md" ]
      ~already_injected:[ repo ^ "/pkg/deep/CLAUDE.md" ]
  in
  check "discover dedup"
    (List.map (fun (f : Instructions.file) -> f.path) files
     = [ repo ^ "/pkg/AGENTS.md" ]);
  check "discover external skipped"
    (Instructions.discover_after_read ~cwd:repo ~location:repo
       ~target:(repo ^ "/pkg/deep/code.txt") ~is_directory:false
       ~external_:true ~names:[ "AGENTS.md"; "CLAUDE.md" ]
       ~already_injected:[]
     = []);
  (* write/edit external boundary + save; worktree-internal edit *)
  let seen_edit = ref [] in
  let authorize_edit (request : Tool_edit.permission_request) =
    seen_edit := (request.action, request.resources, request.save) :: !seen_edit;
    true
  in
  seen_edit := [];
  (match
     Tool_edit.Write.execute ~cwd ~authorize:authorize_edit
       { path = "../other/written.txt"; content = "w\n" }
   with
   | Ok result ->
       check "write worktree resource" (result.resource = "../other/written.txt")
   | Error message -> check ("write worktree: " ^ message) false);
  check "write worktree no external"
    (List.rev !seen_edit
     = [ ("edit", [ "../other/written.txt" ], [ "*" ]) ]);
  seen_edit := [];
  (match
     Tool_edit.Edit.execute ~cwd ~authorize:authorize_edit ~allows_read:true
       {
         path = outside ^ "/deep/ext.txt";
         old_string = "ext";
         new_string = "EXT";
         replace_all = false;
       }
   with
   | Ok _ -> ()
   | Error message -> check ("edit external: " ^ message) false);
  check "edit external boundary/save"
    (List.rev !seen_edit
     = [
         ( "external_directory",
           [ outside ^ "/deep/*" ],
           [ outside ^ "/*" ] );
         ("edit", [ outside ^ "/deep/ext.txt" ], [ "*" ]);
       ]);
  (* edit ENOTDIR = File not found; write ENOTDIR parent = Unable *)
  (match
     Tool_edit.Edit.execute ~cwd ~authorize:authorize_edit
       {
         path = "local.txt/inner.txt";
         old_string = "a";
         new_string = "b";
         replace_all = false;
       }
   with
   | Error message ->
       check "edit enotdir" (message = "File not found: local.txt/inner.txt")
   | Ok _ -> check "edit enotdir" false);
  (match
     Tool_edit.Write.execute ~cwd ~authorize:authorize_edit
       { path = "local.txt/inner.txt"; content = "x" }
   with
   | Error message ->
       check "write enotdir" (message = "Unable to write local.txt/inner.txt")
   | Ok _ -> check "write enotdir" false);
  (* write diff preview is lossy UTF-8 *)
  write (cwd ^ "/latin.txt") "caf\233\n";
  (match
     Tool_edit.Write.execute ~cwd ~authorize:authorize_edit
       { path = "latin.txt"; content = "new\n" }
   with
   | Ok result ->
       check "write preview lossy"
         (contains result.diff.patch "caf\239\191\189")
   | Error message -> check ("write lossy: " ^ message) false);
  (* patch: external metadata, FIFO other, ENOTDIR delete/update *)
  let patch_seen = ref [] in
  let authorize_patch (request : Tool_edit.permission_request) =
    patch_seen := request :: !patch_seen;
    true
  in
  patch_seen := [];
  let patch_text =
    "*** Begin Patch\n*** Update File: " ^ outside
    ^ "/deep/ext.txt\n@@\n-EXT\n+ext2\n*** End Patch\n"
  in
  (match
     Tool_patch.execute ~cwd ~authorize:authorize_patch { patch_text }
   with
   | Ok _ -> ()
   | Error message -> check ("patch external: " ^ message) false);
  check "patch external metadata"
    (match List.rev !patch_seen with
     | external_ :: _ ->
         external_.action = "external_directory"
         && external_.metadata
            = Some
                [
                  ("filepath", outside ^ "/deep/ext.txt");
                  ("parentDir", outside ^ "/deep");
                ]
         && external_.save = [ outside ^ "/*" ]
     | [] -> false);
  Unix.mkfifo (cwd ^ "/pipe") 0o644;
  (match
     Tool_patch.execute ~cwd ~authorize:authorize_patch
       {
         patch_text =
           "*** Begin Patch\n*** Delete File: pipe\n*** End Patch\n";
       }
   with
   | Error message ->
       check "patch fifo delete"
         (message
          = "patch verification failed: Failed to delete pipe: path is other")
   | Ok _ -> check "patch fifo delete" false);
  (match
     Tool_patch.execute ~cwd ~authorize:authorize_patch
       {
         patch_text =
           "*** Begin Patch\n*** Update File: local.txt/inner.txt\n@@\n-a\n+b\n\
            *** End Patch\n";
       }
   with
   | Error message ->
       check "patch enotdir update"
         (contains message ": file does not exist")
   | Ok _ -> check "patch enotdir update" false);
  (match
     Tool_patch.execute ~cwd ~authorize:authorize_patch
       {
         patch_text =
           "*** Begin Patch\n*** Delete File: local.txt/inner.txt\n*** End \
            Patch\n";
       }
   with
   | Error message ->
       check "patch enotdir delete"
         (message
          = "patch verification failed: Failed to delete \
             local.txt/inner.txt: file does not exist")
   | Ok _ -> check "patch enotdir delete" false);
  (* patch delete force: file vanishing between prepare and apply
     still succeeds (authorize hook deletes it) *)
  write (cwd ^ "/gone.txt") "gone\n";
  let authorize_delete (request : Tool_edit.permission_request) =
    if request.action = "edit" then Sys.remove (cwd ^ "/gone.txt");
    true
  in
  (match
     Tool_patch.execute ~cwd ~authorize:authorize_delete
       {
         patch_text =
           "*** Begin Patch\n*** Delete File: gone.txt\n*** End Patch\n";
       }
   with
   | Ok _ -> ()
   | Error message -> check ("patch delete force: " ^ message) false);
  check "patch delete force gone" (not (Sys.file_exists (cwd ^ "/gone.txt")));
  (* media name: model content path is the input path *)
  write (cwd ^ "/img.png")
    "\137PNG\r\n\026\n\000\000\000\rIHDR\000\000\000\001\000\000\000\001\008\006\000\000\000\031\021\196\137";
  (match read "./img.png" with
   | Ok { output = Tool_read.Media { name; _ }; path; _ } ->
       check "media names" (name = "img.png" && path = "./img.png")
   | _ -> check "media names" false);
  (* codemode catalog read schemas *)
  let read_input = List.assoc "read" Runner_provider.tool_schemas in
  let schema_text json = Tool_loop.json_to_string json in
  check "catalog limit minimum"
    (contains (schema_text read_input) "\"minimum\":0");
  let read_output = List.assoc "read" Runner_provider.tool_output_schemas in
  let output_text = schema_text read_output in
  check "catalog output positive"
    (contains output_text "\"exclusiveMinimum\":0");
  check "catalog next description"
    (contains output_text "The line to continue reading from"
     && contains output_text "The entry to continue reading from");
  check "catalog media name optional"
    (not (contains output_text "\"required\":[\"type\",\"mime\",\"uri\",\"name\"]")
     && contains output_text "\"name\"");
  if Unix.geteuid () <> 0 then begin
    (* folder listing failure: only File not found *)
    mkdir (cwd ^ "/locked");
    Unix.chmod (cwd ^ "/locked") 0o111;
    (match read "locked/missing.txt" with
     | Error message ->
         check "folder list failure"
           (message = "File not found: locked/missing.txt")
     | Ok _ -> check "folder list failure" false);
    Unix.chmod (cwd ^ "/locked") 0o755;
    (* EACCES write/edit/patch classification *)
    write (cwd ^ "/noperm.txt") "x\n";
    Unix.chmod (cwd ^ "/noperm.txt") 0o000;
    (match
       Tool_edit.Edit.execute ~cwd ~authorize:authorize_edit
         {
           path = "noperm.txt";
           old_string = "x";
           new_string = "y";
           replace_all = false;
         }
     with
     | Error message -> check "edit eacces" (message = "Unable to edit noperm.txt")
     | Ok _ -> check "edit eacces" false);
    (match
       Tool_edit.Write.execute ~cwd ~authorize:authorize_edit
         { path = "noperm.txt"; content = "y\n" }
     with
     | Error message ->
         check "write eacces" (message = "Unable to write noperm.txt")
     | Ok _ -> check "write eacces" false);
    (match
       Tool_patch.execute ~cwd ~authorize:authorize_patch
         {
           patch_text =
             "*** Begin Patch\n*** Delete File: noperm.txt\n*** End Patch\n";
         }
     with
     | Error message ->
         check "patch eacces"
           (contains message
              "patch verification failed: Failed to delete noperm.txt: \
               EACCES: permission denied, open '")
     | Ok _ -> check "patch eacces" false);
    Unix.chmod (cwd ^ "/noperm.txt") 0o644
  end;
  (* tool_loop integration: skill:// through skill_resolve *)
  let allow_all =
    Permission.from_rules
      [ [ { Permission.action = "*"; resource = "*"; effect = Permission.Allow } ] ]
  in
  let context =
    Tool_loop.make_context ~cwd ~session_id:"ses_par85a" ~policy:allow_all
      ~skill_resolve:(fun id ->
        if id = "opencode" then
          Ok
            (Some
               {
                 Instructions.id = "opencode";
                 name = "OpenCode";
                 description = None;
                 autoinvoke = None;
                 path = "skill://opencode/SKILL.md";
                 content = "# Skill\n";
                 files = Skill_builtins.opencode_api_files;
                 origin_server = None;
               })
        else Ok None)
      ()
  in
  let settled =
    Tool_loop.execute_call context
      (Tool_loop.call ~id:"c1" ~name:"read"
         (Message.Object
            [ ("path", Message.String "skill://opencode/api.md") ]))
  in
  (match settled.outcome with
   | Tool_loop.Completed { content = [ Message.ToolText { text } ]; _ } ->
       check "tool_loop skill api" (contains text "Read file skill://opencode/api.md")
   | _ -> check "tool_loop skill api" false);
  (* listing/similar units (EACCES paths skip as root) *)
  check "listing unknown"
    (Tool_read.listing (cwd ^ "/local.txt") = Tool_read.Unknown_folder);
  check "listing missing"
    (Tool_read.listing (cwd ^ "/no-such-dir") = Tool_read.Missing_folder);
  check "similar canonical excluded"
    (Tool_read.similar [ "a\194\160b.txt" ] "a b.txt" = []);
  check "similar typo"
    (Tool_read.similar [ "report.txt"; "other.md" ] "reprot.txt"
     = [ "report.txt" ]);
  check "similar containment both ways"
    (Tool_read.similar [ "config.md" ] "configuration.md" = [ "config.md" ]);
  ignore (read_all (cwd ^ "/local.txt"));
  print_endline "test_par85a ok"
