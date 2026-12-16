(* Ported from packages/core/test/patch.test.ts and
   packages/core/test/tool-patch.test.ts in the original tree.
   Each group names its source case. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("FAILED: " ^ name)

let parse_ok input =
  match Tool_patch.parse input with
  | Ok hunks -> hunks
  | Error message -> failwith ("parse failed: " ^ message)

let parse_err input =
  match Tool_patch.parse input with
  | Ok _ -> failwith "parse should have failed"
  | Error message -> message

let contains s sub =
  let n = String.length s and m = String.length sub in
  let rec go i = i + m <= n && (String.sub s i m = sub || go (i + 1)) in
  m = 0 || go 0

let chunk ?context ?(eof = false) old_lines new_lines : Tool_patch.chunk =
  {
    old_lines;
    new_lines;
    change_context = context;
    end_of_file = eof;
  }

let derive_ok path chunks original =
  match Tool_patch.derive path chunks original with
  | Ok result -> result
  | Error message -> failwith ("derive failed: " ^ message)

let () =
  (* patch.test.ts: parses add, update, and delete hunks *)
  check "parse hunks"
    (parse_ok
       "*** Begin Patch\n*** Add File: add.txt\n+added\n*** Update File: \
        update.txt\n@@ section\n-old\n+new\n*** Delete File: delete.txt\n\
        *** End Patch"
     = [
         Tool_patch.Add { path = "add.txt"; contents = "added\n" };
         Tool_patch.Update
           {
             path = "update.txt";
             move_path = None;
             chunks = [ chunk ~context:"section" [ "old" ] [ "new" ] ];
           };
         Tool_patch.Delete { path = "delete.txt" };
       ]);
  (* parses an empty patch *)
  check "empty" (parse_ok "*** Begin Patch\n*** End Patch" = []);
  (* keeps a final empty + line of an added file *)
  check "final empty +"
    (parse_ok "*** Begin Patch\n*** Add File: a.md\n+# Title\n+\n*** End Patch"
     = [ Tool_patch.Add { path = "a.md"; contents = "# Title\n\n" } ]);
  check "blank add"
    (parse_ok "*** Begin Patch\n*** Add File: a.md\n+\n*** End Patch"
     = [ Tool_patch.Add { path = "a.md"; contents = "\n" } ]);
  check "empty add"
    (parse_ok "*** Begin Patch\n*** Add File: a.md\n*** End Patch"
     = [ Tool_patch.Add { path = "a.md"; contents = "" } ]);
  (* ignores a Codex environment preamble *)
  check "env preamble"
    (parse_ok
       "*** Begin Patch\n*** Environment ID: remote\n*** Add File: \
        file.txt\n+content\n*** End Patch"
     = [ Tool_patch.Add { path = "file.txt"; contents = "content\n" } ]);
  (* parses a file move *)
  check "move"
    (parse_ok
       "*** Begin Patch\n*** Update File: old.txt\n*** Move to: new.txt\n@@\n\
        -old\n+new\n*** End Patch"
     = [
         Tool_patch.Update
           {
             path = "old.txt";
             move_path = Some "new.txt";
             chunks = [ chunk [ "old" ] [ "new" ] ];
           };
       ]);
  (* identifies the missing patch boundary *)
  check "boundary first"
    (parse_err "This is not a valid patch"
     = "The first line of the patch must be '*** Begin Patch'");
  check "boundary last"
    (parse_err "*** Begin Patch\n*** Add File: add.txt\n+added"
     = "The last line of the patch must be '*** End Patch'");
  check "boundary extra before"
    (contains
       (parse_err "extra\n*** Begin Patch\n*** End Patch")
       "first line");
  check "boundary extra after"
    (contains
       (parse_err
          "*** Begin Patch\n*** Add File: add.txt\n+added\n*** End Patch\nextra")
       "last line");
  (* allows whitespace after the end marker *)
  check "ws after end"
    (parse_ok
       "*** Begin Patch\n*** Add File: add.txt\n+added\n*** End Patch\n \t\n"
     = [ Tool_patch.Add { path = "add.txt"; contents = "added\n" } ]);
  (* strips a heredoc wrapper / without cat / quoted *)
  List.iter
    (fun wrapper ->
      check ("heredoc " ^ wrapper)
        (parse_ok
           (wrapper
           ^ "\n*** Begin Patch\n*** Add File: add.txt\n+added\n*** End \
              Patch\nEOF")
         = [ Tool_patch.Add { path = "add.txt"; contents = "added\n" } ]))
    [ "cat <<'EOF'"; "<<EOF"; "<<'EOF'"; "<<\"EOF\"" ];
  (* rejects malformed heredoc wrappers *)
  check "heredoc malformed quote"
    (contains
       (parse_err
          "<<\"EOF'\n*** Begin Patch\n*** Add File: add.txt\n+added\n*** End \
           Patch\nEOF")
       "first line");
  check "heredoc missing end"
    (contains
       (parse_err "<<EOF\n*** Begin Patch\n*** Add File: add.txt\n+added\nEOF")
       "last line");
  (* parses a whitespace-padded hunk header / marker whitespace *)
  check "padded header"
    (match
       parse_ok
         "*** Begin Patch\n  *** Update File: foo.txt\n@@\n-old\n+new\n*** \
          End Patch"
     with
     | [ Tool_patch.Update { path = "foo.txt"; _ } ] -> true
     | _ -> false);
  check "marker ws"
    (match
       parse_ok
         " *** Begin Patch\n*** Update File: file.txt\n@@\n-one\n+two\n*** \
          End Patch "
     with
     | [ Tool_patch.Update _ ] -> true
     | _ -> false);
  check "marker inner ws"
    (match
       parse_ok
         "*** Begin Patch \n*** Update File: file.txt\n@@\n-one\n+two\n *** \
          End Patch"
     with
     | [ Tool_patch.Update _ ] -> true
     | _ -> false);
  (* strips one carriage return / preserves an extra one *)
  check "crlf"
    (parse_ok
       "*** Begin Patch\r\n*** Update File: file.txt\r\n@@\r\n-old\r\n+new\r\n\
        *** End Patch\r\n"
     = [
         Tool_patch.Update
           {
             path = "file.txt";
             move_path = None;
             chunks = [ chunk [ "old" ] [ "new" ] ];
           };
       ]);
  check "crlf extra"
    (match
       parse_ok
         "*** Begin Patch\r\n*** Update File: file.txt\r\n@@\r\n-old\r\r\n\
          +new\r\n*** End Patch\r\n"
     with
     | [ Tool_patch.Update { chunks = [ c ]; _ } ] -> c.old_lines = [ "old\r" ]
     | _ -> false);
  (* preserves the end-of-file marker *)
  check "eof marker"
    (parse_ok
       "*** Begin Patch\n*** Update File: file.txt\n@@\n+quux\n*** End of \
        File\n\n*** End Patch"
     = [
         Tool_patch.Update
           {
             path = "file.txt";
             move_path = None;
             chunks = [ chunk ~eof:true [] [ "quux" ] ];
           };
       ]);
  (* allows an end-of-file marker before an explicit/implicit chunk and move *)
  check "eof before chunk"
    (match
       parse_ok
         "*** Begin Patch\n*** Update File: file.txt\n*** End of File\n@@\n\
          -old\n+new\n*** End Patch"
     with
     | [ Tool_patch.Update { chunks = [ c ]; _ } ] ->
         c.old_lines = [ "old" ] && not c.end_of_file
     | _ -> false);
  check "eof before implicit"
    (match
       parse_ok
         "*** Begin Patch\n*** Update File: file.txt\n*** End of File\n-old\n\
          +new\n*** End Patch"
     with
     | [ Tool_patch.Update { chunks = [ c ]; _ } ] -> c.old_lines = [ "old" ]
     | _ -> false);
  check "eof before move"
    (match
       parse_ok
         "*** Begin Patch\n*** Update File: old.txt\n*** End of File\n*** \
          Move to: new.txt\n@@\n-old\n+new\n*** End Patch"
     with
     | [ Tool_patch.Update { move_path = Some "new.txt"; _ } ] -> true
     | _ -> false);
  (* derives fuzzy line updates while preserving BOM *)
  let content, bom =
    derive_ok "update.txt" [ chunk [ "  old   " ] [ "new" ] ] "\xef\xbb\xbfold\n"
  in
  check "derive bom" (content = "new\n" && bom);
  check "join bom" (Tool_patch.join_bom content bom = "\xef\xbb\xbfnew\n");
  (* derives multiple update chunks *)
  check "derive multi"
    (fst
       (derive_ok "update.txt"
          [ chunk [ "line 2" ] [ "LINE 2" ]; chunk [ "line 4" ] [ "LINE 4" ] ]
          "line 1\nline 2\nline 3\nline 4\n")
     = "line 1\nLINE 2\nline 3\nLINE 4\n");
  (* preserves equal-offset insertion order *)
  List.iter
    (fun original ->
      check "insertion order"
        (fst
           (derive_ok "update.txt"
              [ chunk [] [ "first" ]; chunk [] [ "second"; "third" ] ]
              original)
         = original ^ "first\nsecond\nthird\n"))
    [ ""; "original\n" ];
  (* applies a pure-addition chunk after an earlier replacement *)
  check "pure addition after"
    (fst
       (derive_ok "update.txt"
          [
            chunk [] [ "after-context"; "second-line" ];
            chunk [ "line1"; "line2"; "line3" ]
              [ "line1"; "line2-replacement" ];
          ]
          "line1\nline2\nline3\n")
     = "line1\nline2-replacement\nafter-context\nsecond-line\n");
  (* applies a deletion-only update chunk *)
  check "deletion only"
    (fst
       (derive_ok "update.txt"
          [ chunk [ "line1"; "line2"; "line3" ] [ "line1"; "line3" ] ]
          "line1\nline2\nline3\n")
     = "line1\nline3\n");
  (* updates empty files and adds a trailing newline *)
  check "empty file"
    (fst (derive_ok "empty.txt" [ chunk [] [ "First line" ] ] "")
     = "First line\n");
  check "no newline"
    (fst (derive_ok "no-newline.txt" [ chunk [ "old" ] [ "new" ] ] "old")
     = "new\n");
  (* preserves a trailing blank line *)
  check "trailing blank"
    (fst (derive_ok "untouched.txt" [] "a\n\n") = "a\n\n"
    && fst (derive_ok "update.txt" [ chunk [ "a" ] [ "b" ] ] "a\n\n")
       = "b\n\n"
    && fst (derive_ok "multiple.txt" [ chunk [ "a" ] [ "b" ] ] "a\n\n\n")
       = "b\n\n\n");
  (* disambiguates updates with change context *)
  check "change context"
    (fst
       (derive_ok "update.txt"
          [ chunk ~context:"fn b" [ "x=10" ] [ "x=11" ] ]
          "fn a\nx=10\nfn b\nx=10\n")
     = "fn a\nx=10\nfn b\nx=11\n");
  (* matches leading, trailing, and Unicode punctuation differences *)
  check "leading ws"
    (fst (derive_ok "leading.txt" [ chunk [ "line" ] [ "next" ] ] "  line\n")
     = "next\n");
  check "trailing ws"
    (fst (derive_ok "trailing.txt" [ chunk [ "line" ] [ "next" ] ] "line  \n")
     = "next\n");
  check "unicode quotes"
    (fst
       (derive_ok "unicode.txt"
          [ chunk [ "He said \"hello\"" ] [ "He said \"hi\"" ] ]
          "He said \xe2\x80\x9chello\xe2\x80\x9d\n")
     = "He said \"hi\"\n");
  (* matches canonically equivalent context and old lines *)
  check "nfc equivalence"
    (fst
       (derive_ok "coffee.txt"
          [ chunk ~context:"caf\xc3\xa9" [ "the\xcc\x81" ] [ "tea" ] ]
          "cafe\xcc\x81\nth\xc3\xa9\n")
     = "cafe\xcc\x81\ntea\n");
  (* matches Unicode minus signs and spaces *)
  check "unicode minus"
    (fst
       (derive_ok "minus.txt" [ chunk [ "value - 1" ] [ "value - 2" ] ]
          "value \xe2\x88\x92 1\n")
     = "value - 2\n");
  List.iter
    (fun space ->
      check "unicode space"
        (fst
           (derive_ok "spaces.txt"
              [ chunk [ "hello world" ] [ "hello there" ] ]
              ("hello" ^ space ^ "world\n"))
         = "hello there\n"))
    [
      "\xc2\xa0"; "\xe2\x80\x82"; "\xe2\x80\x83"; "\xe2\x80\x84";
      "\xe2\x80\x85"; "\xe2\x80\x86"; "\xe2\x80\x87"; "\xe2\x80\x88";
      "\xe2\x80\x89"; "\xe2\x80\x8a"; "\xe2\x80\xaf"; "\xe2\x81\x9f";
      "\xe3\x80\x80";
    ];
  (* does not normalize ellipses *)
  check "ellipsis"
    (match
       Tool_patch.derive "ellipsis.txt" [ chunk [ "wait..." ] [ "done" ] ]
         "wait\xe2\x80\xa6\n"
     with
     | Error message -> contains message "Failed to find expected lines"
     | Ok _ -> false);
  (* prefers a later exact match over an earlier normalized match *)
  check "exact preferred"
    (fst
       (derive_ok "quotes.txt"
          [ chunk [ "He said \"hello\"" ] [ "He said \"goodbye\"" ] ]
          "He said \xe2\x80\x9chello\xe2\x80\x9d\nmiddle\nHe said \"hello\"\n")
     = "He said \xe2\x80\x9chello\xe2\x80\x9d\nmiddle\nHe said \"goodbye\"\n");
  (* matches EOF-anchored chunks from the end / no non-EOF fallback *)
  check "eof anchored"
    (fst
       (derive_ok "update.txt"
          [ chunk ~eof:true [ "marker"; "end" ] [ "marker changed"; "end" ] ]
          "marker\nmiddle\nmarker\nend\n")
     = "marker\nmiddle\nmarker changed\nend\n");
  check "eof no fallback"
    (match
       Tool_patch.derive "update.txt"
         [ chunk ~eof:true [ "marker"; "end" ] [ "changed"; "end" ] ]
         "marker\nend\nmiddle\n"
     with
     | Error message -> contains message "Failed to find expected lines"
     | Ok _ -> false);
  (* identifies a missing blank line *)
  check "missing blank"
    (match
       Tool_patch.derive "update.txt" [ chunk [ "" ] [ "added" ] ] "content\n"
     with
     | Error message ->
         message = "Failed to find an expected blank line in update.txt"
     | Ok _ -> false);
  (* parses an update without an explicit first chunk header *)
  check "implicit chunk"
    (match
       parse_ok
         "*** Begin Patch\n*** Update File: file.txt\n import foo\n+bar\n*** \
          End Patch"
     with
     | [ Tool_patch.Update { chunks = [ c ]; _ } ] ->
         c.old_lines = [ "import foo" ]
         && c.new_lines = [ "import foo"; "bar" ]
     | _ -> false);
  (* keeps indented update markers as context lines *)
  check "indented markers"
    (match
       parse_ok
         "*** Begin Patch\n*** Update File: a.txt\n@@\n-old a\n+new a\n *** \
          Update File: b.txt\n@@\n-old b\n+new b\n*** End Patch"
     with
     | [ Tool_patch.Update { chunks = [ c1; c2 ]; _ } ] ->
         c1.old_lines = [ "old a"; "*** Update File: b.txt" ]
         && c2.old_lines = [ "old b" ]
     | _ -> false);
  (* keeps indented move and EOF markers as context lines *)
  check "indented move eof"
    (match
       parse_ok
         "*** Begin Patch\n*** Update File: file.txt\n@@\n before\n *** Move \
          to: moved.txt\n *** End of File\n*** End Patch"
     with
     | [ Tool_patch.Update { move_path = None; chunks = [ c ]; _ } ] ->
         c.old_lines
         = [ "before"; "*** Move to: moved.txt"; "*** End of File" ]
     | _ -> false);
  (* preserves update context indentation *)
  check "context indent"
    (match
       parse_ok
         "*** Begin Patch\n*** Update File: file.txt\n@@   section\n-old\n+new\n\
          *** End Patch"
     with
     | [ Tool_patch.Update { chunks = [ c ]; _ } ] ->
         c.change_context = Some "  section"
     | _ -> false);
  (* preserves bare empty update lines as context *)
  check "bare empty context"
    (match
       parse_ok
         "*** Begin Patch\n*** Update File: file.txt\n@@\n context before\n\n \
          context after\n*** End Patch"
     with
     | [ Tool_patch.Update { chunks = [ c ]; _ } ] ->
         c.old_lines = [ "context before"; ""; "context after" ]
     | _ -> false);
  (* rejects invalid add and delete lines *)
  check "invalid add line"
    (parse_err "*** Begin Patch\n*** Add File: file.txt\nbad\n*** End Patch"
     = "Invalid hunk at line 3: Invalid Add File line for 'file.txt': \
        expected a line starting with '+', got 'bad'");
  check "invalid delete line"
    (parse_err "*** Begin Patch\n*** Delete File: file.txt\nbad\n*** End Patch"
     = "Invalid hunk at line 3: Unexpected line after Delete File \
        'file.txt': 'bad'. Delete hunks do not contain body lines");
  check "delete then bad header"
    (contains
       (parse_err
          "*** Begin Patch\n*** Delete File: file.txt\n*** Frobnicate File: \
           next.txt\n*** End Patch")
       "Invalid hunk at line 3: '*** Frobnicate File: next.txt' is not a \
        valid hunk header");
  (* rejects an empty update hunk *)
  check "empty update"
    (parse_err "*** Begin Patch\n*** Update File: file.txt\n*** End Patch"
     = "Invalid hunk at line 2: Update file hunk for path 'file.txt' is empty");
  check "empty update move"
    (contains
       (parse_err
          "*** Begin Patch\n*** Update File: old.txt\n*** Move to: new.txt\n\
           *** Delete File: other.txt\n*** End Patch")
       "Update file hunk for path 'old.txt' is empty");
  check "empty update eof"
    (contains
       (parse_err
          "*** Begin Patch\n*** Update File: file.txt\n*** End of File\n*** \
           End Patch")
       "Update file hunk for path 'file.txt' is empty");
  (* rejects an empty update chunk *)
  check "empty chunk"
    (parse_err "*** Begin Patch\n*** Update File: file.txt\n@@\n*** End Patch"
     = "Invalid hunk at line 4: Update hunk does not contain any lines");
  check "empty chunk eof"
    (contains
       (parse_err
          "*** Begin Patch\n*** Update File: file.txt\n@@\n*** End of File\n\
           *** End Patch")
       "Update hunk does not contain any lines");
  check "double @@"
    (contains
       (parse_err
          "*** Begin Patch\n*** Update File: file.txt\n@@\n@@\n-old\n+new\n*** \
           End Patch")
       "Invalid hunk at line 4: Unexpected line found in update hunk: '@@'");
  check "empty chunk bad line"
    (contains
       (parse_err
          "*** Begin Patch\n*** Update File: file.txt\n@@\nbad\n*** End Patch")
       "Unexpected line found in update hunk: 'bad'");
  (* rejects an invalid update line *)
  check "invalid update line"
    (parse_err
       "*** Begin Patch\n*** Update File: file.txt\n@@\n-old\nbad\n*** End Patch"
     = "Invalid hunk at line 5: Expected update hunk to start with a @@ \
        context marker, got: 'bad'");
  check "@@foo"
    (contains
       (parse_err "*** Begin Patch\n*** Update File: file.txt\n@@foo\n*** End Patch")
       "Unexpected line found in update hunk: '@@foo'");
  (* rejects invalid and pathless hunk headers *)
  check "bad header"
    (contains
       (parse_err "*** Begin Patch\n*** Frobnicate File: foo\n*** End Patch")
       "Invalid hunk at line 2: '*** Frobnicate File: foo' is not a valid \
        hunk header");
  List.iter
    (fun header ->
      check "pathless header"
        (contains
           (parse_err ("*** Begin Patch\n" ^ header ^ "\n*** End Patch"))
           "is not a valid hunk header"))
    [ "*** Add File:"; "*** Add File: "; "*** Delete File: "; "*** Update File: " ];
  check "empty move destination"
    (parse_err
       "*** Begin Patch\n*** Update File: old.txt\n*** Move to: \n@@\n-old\n\
        +new\n*** End Patch"
     = "Invalid hunk at line 3: Move destination for 'old.txt' must not be \
        empty");

  (* ---- tool-patch.test.ts: execute ---- *)
  let dir =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "ocaml-patch-test-%d" (Unix.getpid ()))
  in
  let rec rm_rf path =
    match Unix.lstat path with
    | exception Unix.Unix_error _ -> ()
    | stat ->
        if stat.Unix.st_kind = Unix.S_DIR then (
          Array.iter
            (fun entry -> rm_rf (Filename.concat path entry))
            (Sys.readdir path);
          Unix.rmdir path)
        else Unix.unlink path
  in
  rm_rf dir;
  Unix.mkdir dir 0o755;
  let write rel content =
    let path = Filename.concat dir rel in
    Tool_edit.mkdir_p (Filename.dirname path);
    let oc = open_out_bin path in
    output_string oc content;
    close_out oc
  in
  let read rel = Tool_edit.read_whole (Filename.concat dir rel) in
  let exists rel = Sys.file_exists (Filename.concat dir rel) in
  let requests = ref [] in
  let authorize (request : Tool_edit.permission_request) =
    requests := request :: !requests;
    true
  in
  let run ?format_file patch_text =
    Tool_patch.execute ~cwd:dir ~authorize ?format_file { patch_text }
  in
  let run_ok ?format_file patch_text =
    match run ?format_file patch_text with
    | Ok result -> result
    | Error message -> failwith ("execute failed: " ^ message)
  in
  (* registers and sequentially applies add, update, and delete hunks *)
  write "update.txt" "before\n";
  write "remove.txt" "remove\n";
  requests := [];
  let result =
    run_ok
      "*** Begin Patch\n*** Add File: nested/new.txt\n+created\n*** Update \
       File: update.txt\n@@\n-before\n+after\n*** Delete File: remove.txt\n\
       *** End Patch"
  in
  check "apply output"
    (result.output
     = "Success. Updated the following files:\nA nested/new.txt\nM \
        update.txt\nD remove.txt");
  check "apply files"
    (read "nested/new.txt" = "created\n" && read "update.txt" = "after\n"
    && not (exists "remove.txt"));
  check "apply metadata"
    (match result.files with
     | [ a; m; d ] ->
         a.file = "nested/new.txt" && a.status = Tool_edit.Added
         && a.additions = 1 && a.deletions = 0
         && contains a.patch "+created" && m.file = "update.txt"
         && m.additions = 1 && m.deletions = 1
         && contains m.patch "-before\n+after" && d.file = "remove.txt"
         && d.status = Tool_edit.Deleted && d.deletions = 1
     | _ -> false);
  check "edit permission request"
    (match !requests with
     | [ request ] ->
         request.action = "edit"
         && request.resources = [ "nested/new.txt"; "update.txt"; "remove.txt" ]
         && request.save = [ "*" ]
     | _ -> false);
  (* replaces a file with a directory containing an added file *)
  write "parent" "before\n";
  ignore
    (run_ok
       "*** Begin Patch\n*** Delete File: parent\n*** Add File: \
        parent/child.txt\n+after\n*** End Patch");
  check "file to dir" (read "parent/child.txt" = "after\n");
  (* writes a final empty + line of an added file *)
  ignore
    (run_ok
       "*** Begin Patch\n*** Add File: notes.md\n+# Title\n+\n*** Add File: \
        blank.txt\n+\n*** End Patch");
  check "final empty line"
    (read "notes.md" = "# Title\n\n" && read "blank.txt" = "\n");
  (* counts deleted lines with and without a trailing newline *)
  write "trailing.txt" "remove\n";
  write "unterminated.txt" "remove";
  let result =
    run_ok
      "*** Begin Patch\n*** Delete File: trailing.txt\n*** Delete File: \
       unterminated.txt\n*** End Patch"
  in
  check "delete counts"
    (List.map (fun (f : Tool_edit.file_diff) -> f.deletions) result.files
     = [ 1; 1 ]);
  (* returns file diffs for final formatted content *)
  let format_file path =
    let content = Tool_edit.read_whole path in
    let oc = open_out_bin path in
    output_string oc
      (Tool_edit.replace_all content ~from:"created" ~to_:"FORMATTED");
    close_out oc;
    true
  in
  let result =
    run_ok ~format_file
      "*** Begin Patch\n*** Add File: formatted.txt\n+created\n*** End Patch"
  in
  check "formatted diff"
    (contains (List.hd result.files).patch "+FORMATTED"
    && read "formatted.txt" = "FORMATTED\n");
  (* moves and updates a file / over an existing destination / unchanged *)
  write "old.txt" "before\n";
  let result =
    run_ok
      "*** Begin Patch\n*** Add File: created.txt\n+created\n*** Update \
       File: old.txt\n*** Move to: moved.txt\n@@\n-before\n+after\n*** End \
       Patch"
  in
  check "move output"
    (result.output
     = "Success. Updated the following files:\nA created.txt\nM moved.txt"
    && not (exists "old.txt") && read "moved.txt" = "after\n");
  write "old.txt" "before\n";
  write "nested/moved.txt" "existing\n";
  ignore
    (run_ok
       "*** Begin Patch\n*** Update File: old.txt\n*** Move to: \
        nested/moved.txt\n@@\n-before\n+after\n*** End Patch");
  check "move over existing"
    (not (exists "old.txt") && read "nested/moved.txt" = "after\n");
  write "old.txt" "same\n";
  ignore
    (run_ok
       "*** Begin Patch\n*** Update File: old.txt\n*** Move to: moved.txt\n@@\n\
       \ same\n*** End Patch");
  check "move unchanged" (not (exists "old.txt") && read "moved.txt" = "same\n");
  (* refuses to rewrite a file that is not valid UTF-8 *)
  write "a.txt" "before\n";
  write "Invoice.java" "// Jos\xe9\nint MAX = 10;\n";
  write "Old.java" "// Jos\xe9\nint MAX = 10;\n";
  (match
     run
       "*** Begin Patch\n*** Update File: a.txt\n@@\n-before\n+after\n*** \
        Update File: Invoice.java\n@@\n-int MAX = 10;\n+int MAX = 25;\n*** \
        End Patch"
   with
   | Error message ->
       check "invalid utf8"
         (contains message
            "patch verification failed: Failed to read file to update "
         && contains message ": file is not valid UTF-8.")
   | Ok _ -> check "invalid utf8" false);
  check "invalid utf8 untouched" (read "a.txt" = "before\n");
  ignore (run_ok "*** Begin Patch\n*** Delete File: Old.java\n*** End Patch");
  check "delete invalid utf8 allowed" (not (exists "Old.java"));
  (* renames a file when the move only changes its case *)
  write "same.txt" "before\n";
  ignore
    (run_ok
       "*** Begin Patch\n*** Update File: same.txt\n*** Move to: Same.txt\n@@\n\
        -before\n+after\n*** End Patch");
  check "case rename" (read "Same.txt" = "after\n" && not (exists "same.txt"));
  (* moves into a directory whose name differs only in case *)
  write "Foo/a.txt" "before\n";
  ignore
    (run_ok
       "*** Begin Patch\n*** Update File: Foo/a.txt\n*** Move to: foo/a.txt\n\
        @@\n-before\n+after\n*** End Patch");
  check "case dir move" (read "foo/a.txt" = "after\n");
  (* moves a symlink without deleting its target *)
  write "target.txt" "before\n";
  Unix.symlink (Filename.concat dir "target.txt") (Filename.concat dir "link.txt");
  ignore
    (run_ok
       "*** Begin Patch\n*** Update File: link.txt\n*** Move to: moved2.txt\n\
        @@\n-before\n+after\n*** End Patch");
  check "symlink move"
    (not (exists "link.txt") && read "target.txt" = "before\n"
    && read "moved2.txt" = "after\n");
  (* includes move file info in metadata *)
  write "old/name.txt" "old content\n";
  let result =
    run_ok
      "*** Begin Patch\n*** Update File: old/name.txt\n*** Move to: \
       renamed/dir/name.txt\n@@\n-old content\n+new content\n*** End Patch"
  in
  check "move metadata"
    (match result.files with
     | [ file ] ->
         file.file = "renamed/dir/name.txt"
         && file.status = Tool_edit.Modified
         && contains file.patch
              ("Index: " ^ Filename.concat dir "old/name.txt")
     | _ -> false);
  (* inserts lines with an insert-only hunk *)
  write "insert-only.txt" "alpha\nomega\n";
  ignore
    (run_ok
       "*** Begin Patch\n*** Update File: insert-only.txt\n@@\n alpha\n+beta\n\
       \ omega\n*** End Patch");
  check "insert only" (read "insert-only.txt" = "alpha\nbeta\nomega\n");
  (* rejects deleting a directory *)
  Unix.mkdir (Filename.concat dir "dir") 0o755;
  check "delete directory"
    (match run "*** Begin Patch\n*** Delete File: dir\n*** End Patch" with
     | Error _ -> exists "dir"
     | Ok _ -> false);
  (* rejects a missing second chunk context *)
  write "two-chunks.txt" "a\nb\nc\nd\n";
  check "missing second context"
    (match
       run
         "*** Begin Patch\n*** Update File: two-chunks.txt\n@@\n-b\n+B\n\n-d\n\
          +D\n*** End Patch"
     with
     | Error _ -> read "two-chunks.txt" = "a\nb\nc\nd\n"
     | Ok _ -> false);
  (* requires patchText *)
  check "requires patchText" (run "" = Error "patchText is required");
  (* rejects invalid patch format *)
  check "invalid format"
    (run "invalid patch"
     = Error
         "patch verification failed: The first line of the patch must be \
          '*** Begin Patch'");
  check "invalid format last"
    (run "*** Begin Patch\n*** Add File: foo\n+hello"
     = Error
         "patch verification failed: The last line of the patch must be '*** \
          End Patch'");
  (* rejects an empty patch *)
  List.iter
    (fun patch_text ->
      check "empty patch" (run patch_text = Error "patch rejected: empty patch"))
    [
      "*** Begin Patch\n*** End Patch";
      " *** Begin Patch \n *** End Patch ";
      "<<EOF\n*** Begin Patch\n*** End Patch\nEOF";
      "*** Begin Patch\n*** Environment ID: remote\n*** End Patch";
    ];
  (* preserves files across self-moves and multi-hunk moves in one patch *)
  write "self.txt" "before\n";
  write "multi.txt" "a\nb\nc\n";
  ignore
    (run_ok
       "*** Begin Patch\n*** Update File: self.txt\n*** Move to: ./self.txt\n\
        @@\n-before\n+after\n*** Update File: multi.txt\n@@\n-a\n+A\n*** \
        Update File: multi.txt\n*** Move to: multi-moved.txt\n@@\n-b\n+B\n*** \
        Update File: multi-moved.txt\n@@\n-c\n+C\n*** End Patch");
  check "self and multi move"
    (read "self.txt" = "after\n" && not (exists "multi.txt")
    && read "multi-moved.txt" = "A\nB\nC\n");
  (* does not invent a first-line diff for BOM files *)
  write "example.cs" "\xef\xbb\xbfusing System;\n\nclass Test {}\n";
  let strip_bom_format path =
    let content = Tool_edit.read_whole path in
    let oc = open_out_bin path in
    output_string oc (snd (Tool_edit.split_bom content));
    close_out oc;
    true
  in
  let result =
    run_ok ~format_file:strip_bom_format
      "*** Begin Patch\n*** Update File: example.cs\n@@\n class Test {}\n\
       +class Next {}\n*** End Patch"
  in
  let patch = (List.hd result.files).patch in
  check "bom diff"
    (contains patch "+class Next {}"
    && not (contains patch "\xef\xbb\xbf")
    && not (contains patch "-using System;")
    && read "example.cs"
       = "\xef\xbb\xbfusing System;\n\nclass Test {}\nclass Next {}\n");
  (* rejects an update with missing context *)
  write "unchanged.txt" "line1\nline2\n";
  check "missing context"
    (run
       "*** Begin Patch\n*** Update File: unchanged.txt\n@@\n-missing\n\
        +changed\n*** End Patch"
     = Error
         "patch verification failed: Failed to find expected lines in \
          unchanged.txt:\nmissing"
    && read "unchanged.txt" = "line1\nline2\n");
  (* rejects an update when the target file is missing *)
  check "missing update target"
    (match
       run "*** Begin Patch\n*** Update File: missing.txt\n@@\n-old\n+new\n*** End Patch"
     with
     | Error message ->
         contains message
           ("patch verification failed: Failed to read file to update "
           ^ Filename.concat dir "missing.txt" ^ ": ")
     | Ok _ -> false);
  (* identifies a directory used as an update target *)
  Unix.mkdir (Filename.concat dir "nested-dir") 0o755;
  check "directory update target"
    (run
       "*** Begin Patch\n*** Update File: nested-dir\n@@\n-old\n+new\n*** End \
        Patch"
     = Error
         ("patch verification failed: Failed to read file to update "
         ^ Filename.concat dir "nested-dir" ^ ": path is a directory"));
  (* identifies a missing delete target *)
  check "missing delete target"
    (run "*** Begin Patch\n*** Delete File: missing.txt\n*** End Patch"
     = Error
         "patch verification failed: Failed to delete missing.txt: file does \
          not exist");
  (* approves an external_path directory before reading, edit afterward;
     does not inspect an external_path file when denied *)
  let outside = dir ^ "-outside" in
  rm_rf outside;
  Unix.mkdir outside 0o755;
  let external_path = Filename.concat outside "external_path.txt" in
  let oc = open_out_bin external_path in
  output_string oc "before\n";
  close_out oc;
  requests := [];
  ignore
    (run_ok
       ("*** Begin Patch\n*** Update File: " ^ external_path
      ^ "\n@@\n-before\n+after\n*** End Patch"));
  check "external_path order"
    (List.map
       (fun (r : Tool_edit.permission_request) -> r.action)
       (List.rev !requests)
     = [ "external_directory"; "edit" ]);
  let deny_external (request : Tool_edit.permission_request) =
    request.action <> "external_directory"
  in
  check "external_path denied"
    (match
       Tool_patch.execute ~cwd:dir ~authorize:deny_external
         {
           patch_text =
             "*** Begin Patch\n*** Update File: " ^ external_path
             ^ "\n@@\n-after\n+changed\n*** End Patch";
         }
     with
     | Error _ -> Tool_edit.read_whole external_path = "after\n"
     | Ok _ -> false);
  (* preserves edit permission rejection *)
  write "denied.txt" "before\n";
  check "edit denied"
    (match
       Tool_patch.execute ~cwd:dir
         ~authorize:(fun (r : Tool_edit.permission_request) ->
           r.action <> "edit")
         {
           patch_text =
             "*** Begin Patch\n*** Update File: denied.txt\n@@\n-before\n+after\n\
              *** End Patch";
         }
     with
     | Error _ -> read "denied.txt" = "before\n"
     | Ok _ -> false);
  (* rejects invalid later update before applying an earlier add *)
  check "atomic prepare"
    (match
       run
         "*** Begin Patch\n*** Add File: early.txt\n+early\n*** Update File: \
          unchanged.txt\n@@\n-missing\n+changed\n*** End Patch"
     with
     | Error _ -> not (exists "early.txt")
     | Ok _ -> false);
  (* adds files by overwriting existing targets *)
  write "overwrite.txt" "existing\n";
  ignore
    (run_ok
       "*** Begin Patch\n*** Add File: overwrite.txt\n+replacement\n*** End \
        Patch");
  check "add overwrites" (read "overwrite.txt" = "replacement\n");
  (* tool_loop registration and dispatch *)
  check "registered" (List.mem "patch" Tool_loop.names);
  let context =
    Tool_loop.make_context ~cwd:dir ~session_id:"ses_test"
      ~policy:
        (Permission.from_rules
           [ [ { Permission.action = "*"; resource = "*"; effect = Permission.Allow } ] ])
      ()
  in
  let settled =
    Tool_loop.execute_call context
      (Tool_loop.call ~id:"call-1" ~name:"patch"
         (Message.Object
            [
              ( "patchText",
                Message.String
                  "*** Begin Patch\n*** Add File: via-loop.txt\n+loop\n*** \
                   End Patch" );
            ]))
  in
  check "tool_loop dispatch"
    (match settled.outcome with
     | Tool_loop.Completed { output = Some (Message.Object []); _ } ->
         read "via-loop.txt" = "loop\n"
     | _ -> false);
  rm_rf dir;
  rm_rf outside;
  print_endline "test_tool_patch ok"
