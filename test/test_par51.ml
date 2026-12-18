(* par51 codemode deep sweep: path extension, repl error-commit +
   SQLite persistence, fetch body validation, Bun.glob pattern,
   Bun.write data whitelist. *)
open Ocaml_opencode_lib

module CE = Codemode_exec
module CP = Codemode_path

let check name condition =
  if not condition then failwith ("par51: " ^ name)

let handler =
  {
    CE.call_tool = (fun _ _ -> Ok Message.Null);
    agents = None;
  }

let value_of = function
  | CE.Success { value; _ } -> value
  | CE.Failure { error; _ } -> failwith ("expected success: " ^ error.message)

let failure_of = function
  | CE.Failure { error; _ } -> error.message
  | CE.Success { value; _ } ->
      failwith ("expected failure, got " ^ Codemode.json_compact value)

let contains haystack needle =
  let rec go i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || go (i + 1))
  in
  needle = "" || go 0

let temp_dir prefix =
  let path = Filename.temp_file prefix "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  path

let full_repl =
  { Codemode.full = true; agents = false; repl = true; subagent = false }

let () =
  (* ---- path pure functions (Node vectors) ---- *)
  let posix = CP.Posix and win32 = CP.Win32 in
  check "join empty" (CP.join posix [] = ".");
  check "join abs" (CP.join posix [ "/a/"; "/b" ] = "/a/b");
  check "join dotdot" (CP.join posix [ "a/"; "../b" ] = "b");
  check "normalize empty" (CP.normalize posix "" = ".");
  check "normalize root clamp" (CP.normalize posix "/a/../../b/" = "/b/");
  check "normalize rel keep" (CP.normalize posix "a/../../b" = "../b");
  check "normalize dots" (CP.normalize posix "./a//b/" = "a/b/");
  check "win normalize" (CP.normalize win32 "C:/a/../b/" = "C:\\b\\");
  check "win join" (CP.join win32 [ "C:\\a"; "\\b" ] = "C:\\a\\b");
  check "resolve base" (CP.resolve posix ~base:"/repo" [ "a"; "b" ] = "/repo/a/b");
  check "resolve reset" (CP.resolve posix ~base:"/repo" [ "/x"; "/y" ] = "/y");
  check "posix flavour root" (CP.resolve posix ~base:"/" [ "a" ] = "/a");
  check "win flavour root" (CP.resolve win32 ~base:"\\" [ "a" ] = "\\a");
  check "win drive rel" (CP.resolve win32 ~base:"C:\\proj" [ "C:a" ] = "C:\\proj\\a");
  check "win drive abs" (CP.resolve win32 ~base:"C:\\proj" [ "\\a" ] = "C:\\a");
  check "relative" (CP.relative posix ~base:"/repo" "a" "c" = "../c");
  check "relative same" (CP.relative posix ~base:"/repo" "a" "a" = "");
  check "win relative cross drive"
    (CP.relative win32 ~base:"C:\\" "C:\\a" "D:\\b" = "D:\\b");
  check "isAbsolute" (CP.is_absolute posix "/a" && not (CP.is_absolute posix ""));
  check "win isAbsolute drive rel" (not (CP.is_absolute win32 "C:a"));
  check "dirname" (CP.dirname posix "a" = "." && CP.dirname posix "/a/" = "/");
  check "basename" (CP.basename posix "/a/b/" = "b");
  check "basename suffix" (CP.basename posix ~suffix:".txt" "/a/b.txt" = "b");
  check "extname dotfile" (CP.extname posix ".gitignore" = "");
  check "extname trailing dot" (CP.extname posix "a." = ".");
  check "parse"
    (CP.parse posix "/a/b.txt"
     = Message.Object
         [
           ("root", Message.String "/");
           ("dir", Message.String "/a");
           ("base", Message.String "b.txt");
           ("ext", Message.String ".txt");
           ("name", Message.String "b");
         ]);
  check "format empty" (CP.format posix [] = "");
  check "matchesGlob" (CP.matches_glob posix "/a/b.txt" "**/*.txt");
  check "matchesGlob star no sep"
    (not (CP.matches_glob posix "a/b" "*"));
  check "matchesGlob brace" (CP.matches_glob posix "a.ml" "*.{ml,mli}");

  (* ---- path extension on the OCaml surface ---- *)
  let host = CE.spawn ~entries:[] ~handler () in
  CE.set_directory host "/repo";
  let run code = value_of (CE.execute host ~session_id:"s1" ~mode:full_repl code) in
  check "Path.join"
    (run "return Path.join [\"a\"; \"b\"]" = Message.String "a/b");
  check "Path.resolve session dir"
    (run "return Path.resolve [\"a\"]" = Message.String "/repo/a");
  check "Path.relative"
    (run "return Path.relative (\"a\", \"c\")" = Message.String "../c");
  check "Path.sep" (run "return Path.sep" = Message.String "/");
  check "Path.win32.sep" (run "return Path.win32.sep" = Message.String "\\");
  check "Path.win32.join"
    (run "return Path.win32.join [\"a/b\"; \"c\"]" = Message.String "a\\b\\c");
  check "Path.posix.resolve root"
    (run "return Path.posix.resolve [\"a\"]" = Message.String "/a");
  check "path gated off without full"
    (contains
       (failure_of
          (CE.execute host ~session_id:"s1"
             ~mode:{ full_repl with full = false }
             "return Path.join [\"a\"]"))
       "unbound value Path");

  (* ---- repl: runtime error keeps bindings, parse error does not ---- *)
  ignore
    (failure_of
       (CE.execute host ~session_id:"s1" ~mode:full_repl
          "let kept = 41 in return kept.field.deep"));
  check "error cell binding kept"
    (run "let _r = kept + 1 in return _r" = Message.Int 42);
  ignore
    (failure_of
       (CE.execute host ~session_id:"s1" ~mode:full_repl
          "let lost = = 1 in return lost"));
  check "parse error binding absent"
    (contains (failure_of (CE.execute host ~session_id:"s1" ~mode:full_repl
                            "let _r = lost in return _r"))
       "unbound");
  (* input bindings seed only, never persist *)
  ignore
    (value_of
       (CE.execute host ~session_id:"s1" ~mode:full_repl
          ~bindings:(Message.Object [ ("seeded", Message.Int 3) ])
          "let _r = seeded in return _r"));
  check "seed not persisted"
    (contains (failure_of (CE.execute host ~session_id:"s1" ~mode:full_repl
                            "let _r = seeded in return _r"))
       "unbound");

  (* ---- repl SQLite persistence across hosts ---- *)
  let dir = temp_dir "par51" in
  let db_path = Filename.concat dir "test.db" in
  (match Sqlite_store.open_store db_path with
   | Error e -> failwith (Sqlite_store.error_to_string e)
   | Ok db ->
       (* FK target row *)
       (match
          Sqlite_store.exec db
            "INSERT OR IGNORE INTO project (id, worktree, sandboxes, time_created, time_updated) VALUES ('global', '/repo', '[]', 0, 0); INSERT OR IGNORE INTO session_v2 (id, project_id, slug, directory, title, version, time_created, time_updated) VALUES ('ses_par51', 'global', 's', '/repo', 't', '2.5.1', 0, 0);"
        with
        | Ok _ -> ()
        | Error e -> failwith (Sqlite_store.error_to_string e));
       let host_a = CE.spawn ~entries:[] ~handler () in
       CE.set_repl_db host_a db ~agents:false;
       ignore
         (value_of
            (CE.execute host_a ~session_id:"ses_par51" ~mode:full_repl
               "let answer = 42 in let f = fun x -> x + 1 in return answer"));
       let host_b = CE.spawn ~entries:[] ~handler () in
       CE.set_repl_db host_b db ~agents:false;
       check "bindings survive host restart"
         (value_of
            (CE.execute host_b ~session_id:"ses_par51" ~mode:full_repl
               "let _r = answer in return _r")
          = Message.Int 42);
       check "closure restored as lostNative"
         (contains
            (failure_of
               (CE.execute host_b ~session_id:"ses_par51" ~mode:full_repl
                  "let _r = f 1 in return _r"))
            "cannot be called");
       (* user data that looks like the marker round-trips as data *)
       ignore
         (value_of
            (CE.execute host_b ~session_id:"ses_par51" ~mode:full_repl
               "let marker = {|{\"$lostNative\":true}|} in return 1"));
       let host_c = CE.spawn ~entries:[] ~handler () in
       CE.set_repl_db host_c db ~agents:false;
       check "marker-shaped data is data"
         (value_of
            (CE.execute host_c ~session_id:"ses_par51" ~mode:full_repl
               "let _r = marker.[\"$lostNative\"] in return _r")
          = Message.Bool true);
       (* mode mismatch discards the row *)
       let host_d = CE.spawn ~entries:[] ~handler () in
       CE.set_repl_db host_d db ~agents:true;
       check "agents profile mismatch discards"
         (contains
            (failure_of
               (CE.execute host_d ~session_id:"ses_par51" ~mode:full_repl
                  "let _r = answer in return _r"))
            "unbound");
       CE.drop_session host_c ~session_id:"ses_par51";
       let host_e = CE.spawn ~entries:[] ~handler () in
       CE.set_repl_db host_e db ~agents:false;
       check "drop_session deletes persisted row"
         (contains
            (failure_of
               (CE.execute host_e ~session_id:"ses_par51" ~mode:full_repl
                  "let _r = answer in return _r"))
            "unbound"));

  (* ---- fetch validation (before any network/permission) ---- *)
  check "fetch object body rejected"
    (contains
       (failure_of
          (CE.execute host ~session_id:"s1" ~mode:full_repl
             "return fetch { url = \"https://example.com\"; method = \"POST\"; body = { a = 1 } }"))
       "A fetch body must be a string");
  check "fetch GET body rejected"
    (contains
       (failure_of
          (CE.execute host ~session_id:"s1" ~mode:full_repl
             "return fetch { url = \"https://example.com\"; body = \"x\" }"))
       "cannot have body");
  check "fetch bad redirect rejected"
    (contains
       (failure_of
          (CE.execute host ~session_id:"s1" ~mode:full_repl
             "return fetch { url = \"https://example.com\"; redirect = \"sometimes\" }"))
       "redirect");

  (* ---- Bun.glob pattern + Bun.write data ---- *)
  let gdir = temp_dir "par51glob" in
  let write name content =
    let oc = open_out (Filename.concat gdir name) in
    output_string oc content;
    close_out oc
  in
  write "a.ml" "x";
  write "b.txt" "y";
  Unix.mkdir (Filename.concat gdir "sub") 0o755;
  write "sub/c.ml" "z";
  let glob =
    run
      (Printf.sprintf
         "return Bun.glob { pattern = \"**/*.ml\"; cwd = \"%s\" }" gdir)
  in
  (match glob with
   | Message.Array items ->
       let paths =
         List.filter_map
           (function Message.String s -> Some s | _ -> None)
           items
       in
       check "glob pattern matches files only"
         (List.sort compare paths = [ "a.ml"; "sub/c.ml" ])
   | _ -> failwith "glob did not return an array");
  check "glob unknown option"
    (contains
       (failure_of
          (CE.execute host ~session_id:"s1" ~mode:full_repl
             (Printf.sprintf
                "return Bun.glob { pattern = \"*\"; cwd = \"%s\"; follow = true }"
                gdir)))
       "does not support the \"follow\" option");
  check "write object data rejected, no truncation"
    (let target = Filename.concat gdir "keep.txt" in
     write "keep.txt" "original";
     let message =
       failure_of
         (CE.execute host ~session_id:"s1" ~mode:full_repl
            (Printf.sprintf
               "return Bun.write { path = \"%s\"; data = { a = 1 } }" target))
     in
     contains message "Bun.write expects"
     && (let ic = open_in target in
         let content = really_input_string ic (in_channel_length ic) in
         close_in ic;
         content = "original"));
  check "write number data converts"
    (let target = Filename.concat gdir "num.txt" in
     ignore
       (run
          (Printf.sprintf "return Bun.write { path = \"%s\"; data = 42 }"
             target));
     let ic = open_in target in
     let content = really_input_string ic (in_channel_length ic) in
     close_in ic;
     content = "42");
  print_endline "test_par51 ok"
