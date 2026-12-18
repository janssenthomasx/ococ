(* par40: git/worktree/snapshot/revert parity vs core vcs.ts,
   plugin/vcs/git.ts, snapshot.ts, git.ts tree ops, session/revert.ts. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("assert failed: " ^ name)

let sh command =
  match Unix.system command with
  | Unix.WEXITED 0 -> ()
  | _ -> failwith ("command failed: " ^ command)

let write path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let read path =
  let ic = open_in_bin path in
  let text = really_input_string ic (in_channel_length ic) in
  close_in ic;
  text

let temp_dir () =
  let dir =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "par40-%d-%d" (Unix.getpid ())
         (Random.int 1_000_000))
  in
  Unix.mkdir dir 0o755;
  dir

let contains haystack needle =
  let n = String.length haystack and m = String.length needle in
  let rec go i =
    i + m <= n && (String.sub haystack i m = needle || go (i + 1))
  in
  m = 0 || go 0

let () =
  Random.init 40;
  let tmp = temp_dir () in
  let repo = Filename.concat tmp "repo" in
  Unix.mkdir repo 0o755;
  sh (Printf.sprintf "git init -q %s" (Filename.quote repo));
  sh
    (Printf.sprintf
       "git -C %s config user.email a@b.c && git -C %s config user.name t"
       (Filename.quote repo) (Filename.quote repo));
  write (Filename.concat repo ".gitignore") "ignored.txt\n";
  write (Filename.concat repo "a.txt") "one\n\n\n";
  write (Filename.concat repo "run.sh") "#!/bin/sh\necho hi\n";
  Unix.chmod (Filename.concat repo "run.sh") 0o755;
  Unix.symlink "a.txt" (Filename.concat repo "link.txt");
  Unix.mkdir (Filename.concat repo "sub") 0o755;
  write (Filename.concat repo "sub/b.txt") "sub\n";
  sh (Printf.sprintf "git -C %s add . && git -C %s commit -qm init"
        (Filename.quote repo) (Filename.quote repo));
  let data = Filename.concat tmp "data" in
  Unix.mkdir data 0o755;
  let snapshot =
    Snapshot.create ~directory:repo ~project_directory:repo ~data
      ~project_id:"proj" ~vcs_git:true ()
  in
  let tree1 = Option.get (Snapshot.capture snapshot) in
  (* ignored + oversized untracked are not captured *)
  write (Filename.concat repo "ignored.txt") "secret\n";
  write (Filename.concat repo "big.bin")
    (String.make (2 * 1024 * 1024 + 1) 'x');
  write (Filename.concat repo "a.txt") "two\n";
  write (Filename.concat repo "new.txt") "new";
  let tree2 = Option.get (Snapshot.capture snapshot) in
  check "tree changes" (tree1 <> tree2);
  (match Snapshot.files snapshot ~from:tree1 ~to_:tree2 with
  | Ok files ->
      check "files a" (List.mem "a.txt" files);
      check "files new" (List.mem "new.txt" files);
      check "files ignored excluded" (not (List.mem "ignored.txt" files));
      check "files oversized excluded" (not (List.mem "big.bin" files))
  | Error e -> failwith e.message);
  (* diff: paths=[] is empty, context honoured, binary patch empty *)
  (match Snapshot.diff snapshot ~from:tree1 ~to_:tree2 ~paths:[] () with
  | Ok [] -> ()
  | _ -> failwith "diff paths=[] not empty");
  (match Snapshot.diff snapshot ~from:tree1 ~to_:tree2 () with
  | Ok diffs ->
      let a =
        List.find (fun (d : Tool_edit.file_diff) -> d.file = "a.txt") diffs
      in
      check "diff patch" (contains a.patch "-one" && contains a.patch "+two");
      check "diff status" (a.status = Tool_edit.Modified)
  | Error e -> failwith e.message);
  (* restore byte-exact (trailing blank lines), exec bit, symlink,
     absent path removed *)
  write (Filename.concat repo "a.txt") "clobbered";
  Unix.chmod (Filename.concat repo "run.sh") 0o644;
  Sys.remove (Filename.concat repo "link.txt");
  write (Filename.concat repo "link.txt") "not a link";
  (match
     Snapshot.restore snapshot
       [
         ("a.txt", tree1);
         ("run.sh", tree1);
         ("link.txt", tree1);
         ("new.txt", tree1);
       ]
   with
  | Ok () -> ()
  | Error e -> failwith e.message);
  check "restore bytes" (read (Filename.concat repo "a.txt") = "one\n\n\n");
  check "restore exec"
    ((Unix.stat (Filename.concat repo "run.sh")).Unix.st_perm land 0o111 <> 0);
  check "restore symlink"
    ((Unix.lstat (Filename.concat repo "link.txt")).Unix.st_kind
    = Unix.S_LNK);
  check "restore absent removed"
    (not (Sys.file_exists (Filename.concat repo "new.txt")));
  (* restore escape + disabled *)
  (match Snapshot.restore snapshot [ ("../evil.txt", tree1) ] with
  | Error e -> check "escape message" (contains e.message "escapes")
  | Ok () -> failwith "escape not rejected");
  let disabled =
    Snapshot.create ~directory:repo ~project_directory:repo ~data
      ~project_id:"proj" ~vcs_git:false ()
  in
  (match Snapshot.restore disabled [ ("a.txt", tree1) ] with
  | Error e -> check "disabled message" (e.message = "Snapshots are disabled")
  | Ok () -> failwith "disabled restore not rejected");
  check "disabled capture" (Snapshot.capture disabled = None);
  (* subdirectory location: scope + root-relative paths *)
  let sub_snapshot =
    Snapshot.create ~directory:(Filename.concat repo "sub")
      ~project_directory:(Filename.concat repo "sub") ~data
      ~project_id:"proj" ~vcs_git:true ()
  in
  let sub_tree1 = Option.get (Snapshot.capture sub_snapshot) in
  write (Filename.concat repo "sub/b.txt") "sub2\n";
  let sub_tree2 = Option.get (Snapshot.capture sub_snapshot) in
  (match Snapshot.files sub_snapshot ~from:sub_tree1 ~to_:sub_tree2 with
  | Ok files -> check "subdir root-relative" (files = [ "sub/b.txt" ])
  | Error e -> failwith e.message);
  (* revert plan: assistant snapshot start/files after boundary *)
  let store = Session_store.create_store () in
  let session =
    Session.create ~title:"t" ~agent:"build" "ses_par40"
  in
  ignore (Session_store.put store session);
  let user id =
    Message.User
      {
        base = { (Message.base ()) with id };
        text = id;
        files = None;
        agents = None;
        skills = None;
      }
  in
  ignore (Session.add_message session (user "msg_a"));
  (* agent edits a.txt after msg_a; assistant records start=tree1 *)
  write (Filename.concat repo "a.txt") "agent edit\n";
  let assistant =
    Message.Assistant
      {
        base = Message.base ();
        agent = "build";
        model = { Message.id = "m"; providerID = "p"; variant = None };
        credentialID = None;
        content = [ Message.Text { text = "done"; native = None } ];
        finish = Some "stop";
        rawFinish = None;
        cost = None;
        tokens = None;
        error = None;
        time_first_token = None;
        time_streamed = None;
        snapshot =
          Some
            {
              Message.start = Some tree1;
              end_ = Some tree2;
              files = Some [ "a.txt" ];
            };
        native = None;
        retry = None;
        time_completed = Some (Message.now_ms ());
      }
  in
  ignore (Session.add_message session assistant);
  let deep = Session_deep.make_state () in
  Session_deep.attach_snapshot deep snapshot;
  (match
     Session_deep.stage_revert deep store ~session_id:"ses_par40"
       ~message_id:"msg_a" ()
   with
  | Ok revert ->
      check "revert restores file"
        (read (Filename.concat repo "a.txt") = "one\n\n\n");
      check "revert files listed" (revert.files <> [])
  | Error _ -> failwith "stage_revert failed");
  (* clear restores the pre-revert (original) state *)
  (match Session_deep.clear_revert deep store ~session_id:"ses_par40" with
  | Ok () ->
      check "clear restores original"
        (read (Filename.concat repo "a.txt") = "agent edit\n")
  | Error _ -> failwith "clear_revert failed");
  (* files=false stages without touching files *)
  (match
     Session_deep.stage_revert deep store ~session_id:"ses_par40"
       ~message_id:"msg_a" ~files:false ()
   with
  | Ok revert ->
      check "files=false untouched"
        (read (Filename.concat repo "a.txt") = "agent edit\n");
      check "files=false empty" (revert.files = [])
  | Error _ -> failwith "stage_revert files=false failed");
  (* vcs routes: committed before first commit is [], working lists
     untracked with a real patch, status sorted *)
  let fresh = Filename.concat tmp "fresh" in
  Unix.mkdir fresh 0o755;
  sh (Printf.sprintf "git init -q %s" (Filename.quote fresh));
  write (Filename.concat fresh "z.txt") "z\n";
  write (Filename.concat fresh "a.txt") "a";
  let state = Server_gap.make_state ~directory:fresh () in
  let call path =
    let request =
      match
        Http_server.parse_request
          (Printf.sprintf "GET %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: 0\r\n\r\n" path)
      with
      | Ok request -> request
      | Error message -> failwith message
    in
    Http_server.handle ~handler:(Server_gap.handler state) request
  in
  let committed = call "/api/vcs/diff?mode=committed" in
  check "committed no-head status" (committed.status = 200);
  check "committed no-head empty" (contains committed.body "\"data\":[]");
  let working = call "/api/vcs/diff?mode=working" in
  check "working status" (working.status = 200);
  check "working untracked patch"
    (contains working.body "new file mode" && contains working.body "a.txt");
  check "working no-newline marker"
    (contains working.body "No newline at end of file");
  let status = call "/api/vcs/status" in
  let a_pos =
    let rec go i =
      if i + 5 <= String.length status.body
         && String.sub status.body i 5 = "a.txt"
      then i
      else go (i + 1)
    in
    go 0
  in
  let z_pos =
    let rec go i =
      if i + 5 <= String.length status.body
         && String.sub status.body i 5 = "z.txt"
      then i
      else go (i + 1)
    in
    go 0
  in
  check "status sorted" (a_pos < z_pos);
  print_endline "test_par40 ok"
