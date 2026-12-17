open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("test_ut_core21: " ^ name)

let contains haystack needle =
  let len = String.length needle in
  let rec go i =
    i + len <= String.length haystack
    && (String.sub haystack i len = needle || go (i + 1))
  in
  go 0

let temp_dir () =
  let dir = Filename.temp_file "ut-core21" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let write_file path content =
  let rec mkdirs dir =
    if dir <> "/" && dir <> "." && not (Sys.file_exists dir) then begin
      mkdirs (Filename.dirname dir);
      Unix.mkdir dir 0o755
    end
  in
  mkdirs (Filename.dirname path);
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

(* ---------- file-mutation.test.ts (lock semantics) ---------- *)

let () =
  let dir = temp_dir () in
  let target = Filename.concat dir "shared.txt" in
  (* serializes concurrent writes to the same absolute target *)
  let first_started = ref false in
  let release_first = ref false in
  let second_started = ref false in
  let mutex = Mutex.create () in
  let cond = Condition.create () in
  let first =
    Thread.create
      (fun () ->
        File_mutation.with_path target (fun () ->
            Mutex.lock mutex;
            first_started := true;
            Condition.broadcast cond;
            while not !release_first do
              Condition.wait cond mutex
            done;
            Mutex.unlock mutex;
            write_file target "first"))
      ()
  in
  Mutex.lock mutex;
  while not !first_started do
    Condition.wait cond mutex
  done;
  Mutex.unlock mutex;
  let second =
    Thread.create
      (fun () ->
        (* different spelling of the same file shares the lock *)
        File_mutation.with_path
          (Filename.concat dir "./sub/../shared.txt")
          (fun () ->
            second_started := true;
            write_file target "second"))
      ()
  in
  Thread.delay 0.2;
  check "same target serialized" (not !second_started);
  Mutex.lock mutex;
  release_first := true;
  Condition.broadcast cond;
  Mutex.unlock mutex;
  Thread.join first;
  Thread.join second;
  check "second write wins after release" !second_started;
  let ic = open_in_bin target in
  let content = really_input_string ic (in_channel_length ic) in
  close_in ic;
  check "final content second" (content = "second");
  (* distinct targets proceed independently + re-entry counted *)
  let other = Filename.concat dir "other.txt" in
  let done_other = ref false in
  File_mutation.with_path target (fun () ->
      File_mutation.with_path target (fun () ->
          let thread =
            Thread.create
              (fun () ->
                File_mutation.with_path other (fun () ->
                    done_other := true))
              ()
          in
          Thread.join thread));
  check "distinct target independent, reentry ok" !done_other;
  (* multi-path lock sorted, no deadlock with reversed order *)
  let a = Filename.concat dir "a.txt" in
  let b = Filename.concat dir "b.txt" in
  let t1 =
    Thread.create
      (fun () -> File_mutation.with_lock [ a; b ] (fun () -> Thread.delay 0.05))
      ()
  in
  let t2 =
    Thread.create (fun () -> File_mutation.with_lock [ b; a ] (fun () -> ())) ()
  in
  Thread.join t1;
  Thread.join t2;
  check "multi-path reversed order no deadlock" true

(* ---------- ripgrep.test.ts ---------- *)

let allow _ = true

let () =
  let dir = temp_dir () in
  List.iter
    (fun file ->
      write_file (Filename.concat dir file) "needle\n")
    [ "src/visible.ts"; ".hidden.ts"; "src/.hidden.ts";
      ".hidden/nested.ts"; ".git/config.ts" ];
  let glob hidden limit =
    match
      Tool_glob.execute ~cwd:dir ~authorize:allow
        { Tool_glob.pattern = "**/*.ts"; path = None; hidden; limit }
    with
    | Ok result ->
        List.sort String.compare
          (List.map (fun (e : Tool_glob.entry) -> e.path) result.entries)
    | Error message -> failwith message
  in
  check "glob hidden default"
    (glob None (Some 1) = [ "src/visible.ts" ]);
  check "glob hidden false" (glob (Some false) (Some 1) = [ "src/visible.ts" ]);
  check "glob hidden true"
    (glob (Some true) (Some 10)
    = [ ".hidden.ts"; ".hidden/nested.ts"; "src/.hidden.ts"; "src/visible.ts" ]);
  (* greps files with include filtering *)
  write_file (Filename.concat dir "src/skip.txt") "needle\n";
  (match
     Tool_grep.execute ~cwd:dir ~authorize:allow
       {
         Tool_grep.pattern = "needle";
         path = None;
         include_ = Some "*.ts";
         literal = None;
         case_sensitive = None;
         limit = Some 10;
       }
   with
   | Ok result ->
       check "grep include count" (result.count >= 1);
       check "grep include only ts"
         (List.for_all
            (fun (m : Tool_grep.match_) ->
              Filename.check_suffix m.entry_path ".ts")
            result.matches);
       check "grep submatch text"
         (List.exists
            (fun (m : Tool_grep.match_) ->
              List.exists
                (fun (s : Tool_grep.submatch) -> s.text = "needle")
                m.submatches)
            result.matches)
   | Error message -> failwith message);
  (* never includes git metadata *)
  write_file (Filename.concat dir ".opencode/config") "needle\n";
  write_file (Filename.concat dir ".git/config") "needle\n";
  (match
     Tool_grep.execute ~cwd:dir ~authorize:allow
       {
         Tool_grep.pattern = "needle";
         path = None;
         include_ = Some "config";
         literal = None;
         case_sensitive = None;
         limit = Some 10;
       }
   with
   | Ok result ->
       let paths =
         List.map (fun (m : Tool_grep.match_) -> m.entry_path) result.matches
       in
       check "grep includes .opencode/config"
         (List.exists (fun p -> contains p ".opencode/config") paths);
       check "grep excludes .git/config"
         (not (List.exists (fun p -> contains p ".git/config") paths))
   | Error message -> failwith message);
  (* bounded preview for oversized lines *)
  let dir2 = temp_dir () in
  write_file (Filename.concat dir2 "generated.ts")
    ("Cloudflare" ^ String.make (70 * 1024) 'x' ^ "\n");
  (match
     Tool_grep.execute ~cwd:dir2 ~authorize:allow
       {
         Tool_grep.pattern = "Cloudflare";
         path = None;
         include_ = None;
         literal = None;
         case_sensitive = None;
         limit = Some 10;
       }
   with
   | Ok result -> (
       match result.matches with
       | [ m ] ->
           check "oversized preview"
             (m.text = "Cloudflare" ^ String.make 1990 'x' ^ "...");
           check "oversized submatch"
             (m.submatches
             = [ { Tool_grep.text = "Cloudflare"; start = 0; end_ = 10 } ])
       | _ -> check "oversized one match" false)
   | Error message -> failwith message)

(* ---------- reference guidance wiring shape ---------- *)

let () =
  let dir = temp_dir () in
  let entries =
    [
      Config_load.Document
        {
          path = Some (Filename.concat dir "opencode.json");
          info =
            {
              Config.empty with
              extra =
                [
                  ( "references",
                    Json.Object
                      [
                        ( "docs",
                          Json.Object
                            [
                              ("path", Json.String "./docs");
                              ( "description",
                                Json.String "Use for product documentation" );
                            ] );
                        ( "bare",
                          Json.Object
                            [ ("path", Json.String "./bare") ] );
                      ] );
                ];
            };
        };
    ]
  in
  let infos =
    Server_seed.references ~directory:dir ~home:dir ~repos:dir entries
  in
  check "references listed" (List.length infos = 2);
  let summaries =
    infos
    |> List.filter_map (fun item ->
           match
             ( Option.bind (Json.find "name" item) Json.as_string,
               Option.bind (Json.find "path" item) Json.as_string )
           with
           | Some name, Some path ->
               Some
                 {
                   Reference.name;
                   path;
                   description =
                     Option.bind (Json.find "description" item)
                       Json.as_string;
                   hidden = None;
                   source =
                     Reference.Local
                       { path; description = None; hidden = None };
                 }
           | _ -> None)
    |> Instructions.reference_summaries
  in
  check "only described reference in guidance" (List.length summaries = 1);
  let text = Instructions.render_reference_summaries summaries in
  check "guidance name" (contains text "<name>docs</name>");
  check "guidance resolved path"
    (contains text ("<path>" ^ Filename.concat dir "docs" ^ "</path>"));
  print_endline "test_ut_core21 ok"
