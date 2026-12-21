let esc s = String.concat "" (List.init (String.length s) (fun i -> match s.[i] with '\\' -> "\\\\" | '\n' -> "\\n" | '\r' -> "\\r" | c when Char.code c < 32 || Char.code c >= 127 -> Printf.sprintf "\\x%02x" (Char.code c) | c -> String.make 1 c))
let () =
  let d = Codemode_exec.diagnostic "ParseError" "bad" in
  Printf.printf "diagnostic %s %s %d\n" d.kind d.message (List.length d.suggestions);
  Printf.printf "diff-limits %d %d\n" Codemode_exec.diff_max_files Codemode_exec.diff_max_patch_bytes;
  let collector = Codemode_exec.make_diff_collector () in
  Codemode_exec.record_diff collector { Codemode_exec.file="a.txt"; status="modified"; additions=Some 3; deletions=Some 1; patch=Some "diff" };
  Printf.printf "diff %d %s\n" (List.length (Codemode_exec.diff_files collector)) (esc (Codemode.json_compact (Codemode_exec.diff_entry_json (List.hd (Codemode_exec.diff_files collector)))));
  Printf.printf "limits %s %s\n" (try Codemode_exec.validate_limits Codemode_exec.no_limits; "ok" with Invalid_argument e -> e) (try Codemode_exec.validate_limits { Codemode_exec.timeout_ms=Some (-1); max_tool_calls=None; max_output_bytes=None }; "ok" with Invalid_argument e -> e);
  let e1 = Codemode_exec.entry ~path:"read" ~description:"Read a file" () in
  let e2 = Codemode_exec.entry ~path:"shell" ~description:"Run shell command" () in
  let e3 = Codemode_exec.entry ~path:"opencode.session.create" ~description:"Create session" () in
  Printf.printf "entry %s %s %b\n" e1.path e1.signature e1.freeform;
  Printf.printf "snapshot %s %s %d\n" Codemode_exec.snapshot_build Codemode_exec.run_state_format Codemode_exec.snapshot_max_bytes;
  Printf.printf "search-limit %d %.4g %.4g\n" Codemode_exec.default_search_limit Codemode_exec.k1 Codemode_exec.length_normalization;
  Printf.printf "ascii %b %b\n" (Codemode_exec.is_ascii "hello") (Codemode_exec.is_ascii "héllo");
  Printf.printf "split %s\n" (String.concat "," (Codemode_exec.split_words "readFile_now please"));
  Printf.printf "stem %s %s %s\n" (Codemode_exec.stem "running") (Codemode_exec.stem "files") (Codemode_exec.stem "read");
  Printf.printf "search-words %s\n" (String.concat "," (Codemode_exec.search_words "reading files"));
  Printf.printf "search %s\n" (esc (Codemode.json_compact (Codemode_exec.search [e1; e2; e3] (Message.String "read file"))));
  Printf.printf "disjunction %s %s\n" (Codemode_exec.disjunction ["a";"b";"c"]) (Codemode_exec.disjunction ["a"]);
  let unknown = Codemode_exec.unknown_tool [e1; e2] "reed" in
  Printf.printf "unknown %s %s\n" unknown.kind (esc unknown.message);
  Printf.printf "call-error %s %b\n" (Codemode_exec.call_error "oops").message (Codemode_exec.call_error ~limit:true "cap").limit;
  let schema = Message.Object [("type", Message.String "object"); ("properties", Message.Object [("name", Message.Object [("type", Message.String "string")])]); ("required", Message.Array [Message.String "name"])] in
  let output = match Codemode_exec.compile_output schema with Ok o -> o | Error e -> failwith e in
  Printf.printf "check-output %s %s\n" (match Codemode_exec.check_output output (Message.Object [("name", Message.String "x")]) with Ok v -> Codemode.json_compact v | Error e -> "error:"^e) (match Codemode_exec.check_output output (Message.Object []) with Ok v -> Codemode.json_compact v | Error e -> "error:"^esc e);
  Printf.printf "tool-display %s %s\n" (Codemode_exec.tool_display "read") (Codemode_exec.tool_display "opencode.session.create");
  Printf.printf "catalog %s\n" (esc (Codemode_exec.catalog_text [e1; e2; e3]));
  let def = Codemode_exec.definition () in
  Printf.printf "definition %s %s %s\n" def.name def.id def.permission_action;
  Printf.printf "input-schema %s\n" (esc (Codemode.json_compact (Codemode_exec.input_schema ())));
  let entries = Codemode_exec.registry_entries () in
  Printf.printf "registry %d %s\n" (List.length entries) (String.concat "," (List.map (fun (e:Codemode_exec.tool_entry) -> e.path) entries));
  let handler : Codemode_exec.handler = { call_tool=(fun path _input -> Ok (Message.String ("called:"^path))); agents=None } in
  let host = Codemode_exec.spawn ~entries:[e1; e2] ~handler () in
  Printf.printf "compile %s %s\n" (match Codemode_exec.compile host "let x = 1" with Ok () -> "ok" | Error d -> d.kind ^ ":" ^ esc d.message) (match Codemode_exec.compile host "const x = 1;" with Ok () -> "ok" | Error d -> d.kind);
  let outcome = Codemode_exec.execute host ~session_id:"ses_1" "let x = 1" in
  Printf.printf "execute %s\n" (match outcome with Codemode_exec.Success s -> "success:" ^ Codemode.json_compact s.value | Codemode_exec.Failure f -> "failure:" ^ f.error.kind ^ ":" ^ esc f.error.message);
  Printf.printf "format %s\n" (esc (Codemode_exec.format_outcome outcome));
  ()
