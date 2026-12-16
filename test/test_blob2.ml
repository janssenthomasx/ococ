(* gap11-blob: blob write-side externalize (session/blob.ts),
   env-secret set/remove entry (/secret masked prompt), and
   wait/cancel coverage for shell/image/video background jobs. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("blob2: " ^ name)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let temp_dir label =
  let dir = Filename.temp_file label "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let png_b64 =
  "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8Xw8AAwMCAO+ip1sAAAAASUVORK5CYII="

let file ?name ~mime data =
  Message.Object
    ([ ("data", Message.String data); ("mime", Message.String mime) ]
    @ match name with
      | Some name -> [ ("name", Message.String name) ]
      | None -> [])

let user_with files =
  Message.User
    {
      base = Message.base ();
      text = "look";
      files = Some files;
      agents = None;
      skills = None;
    }

let () =
  (* --- split: media externalizes, text/plain stays inline --- *)
  let message =
    user_with
      [
        file ~name:"a.txt" ~mime:"text/plain"
          (Ai_core.Media.base64_encode "hello");
        file ~name:"pic.png" ~mime:"image/png" png_b64;
        file ~mime:"application/x-directory"
          (Ai_core.Media.base64_encode "/tmp");
      ]
  in
  let stored, blobs = Session_blob.split message in
  check "one blob staged" (List.length blobs = 1);
  let blob = List.hd blobs in
  check "hash is sha256 of bytes"
    (blob.hash = Session_blob.hash_of_bytes blob.bytes
    && String.length blob.hash = 64);
  (match stored with
   | Message.User m -> (
       match m.files with
       | Some [ text; pic; dir ] ->
           check "text/plain inline"
             (match text with
              | Message.Object fields -> List.mem_assoc "data" fields
              | _ -> false);
           check "png ref"
             (match pic with
              | Message.Object fields ->
                  List.assoc_opt "uri" fields
                  = Some (Message.String ("media:" ^ blob.hash))
                  && not (List.mem_assoc "data" fields)
              | _ -> false);
           check "directory inline"
             (match dir with
              | Message.Object fields -> List.mem_assoc "data" fields
              | _ -> false)
       | _ -> check "files shape" false)
   | _ -> check "stored user" false);
  check "refs_of" (Session_blob.refs_of stored = [ (blob.hash, "image/png", Some "pic.png") ]);
  (* existing refs pass through, split is idempotent *)
  let stored2, blobs2 = Session_blob.split stored in
  check "idempotent" (blobs2 = [] && stored2 = stored);
  (* disabled externalize is identity *)
  (match Session_blob.externalize ~enabled:false ~blob_dir:"/nonexistent" message with
   | Ok (same, []) -> check "disabled identity" (same = message)
   | _ -> check "disabled identity" false);
  (* --- sqlite write side: save externalizes + refs, delete releases --- *)
  let dir = temp_dir "blob2" in
  let db =
    match Sqlite_store.open_store (Filename.concat dir "opencode.db") with
    | Ok db -> db
    | Error e -> failwith (Sqlite_store.error_to_string e)
  in
  let blob_dir = Filename.concat dir "blobs" in
  Sqlite_store.set_media_blob db ~enabled:true ~blob_dir:(Some blob_dir);
  ignore
    (Sqlite_store.exec db
       "INSERT INTO project (id, worktree, sandboxes, time_created, \
        time_updated) VALUES ('proj_blob2', '/tmp', '[]', 0, 0);");
  let session = Session.create "ses_blob2" in
  ignore (Session.add_message session message);
  (match Sqlite_store.save_session db ~location:{ Sqlite_store.project_id = "proj_blob2"; directory = dir; slug = "blob2"; version = "2.5.1"; workspace_id = None; path = None } session with
   | Ok _ -> ()
   | Error e -> failwith (Sqlite_store.error_to_string e));
  let blob_path = Filename.concat blob_dir blob.hash in
  check "blob file staged" (Sys.file_exists blob_path);
  check "blob file bytes"
    (let ic = open_in_bin blob_path in
     let data = really_input_string ic (in_channel_length ic) in
     close_in ic;
     data = blob.bytes);
  let count table =
    match Sqlite_store.query db [ "COUNT(*)" ] ("FROM " ^ table) with
    | Ok [ [ Some n ] ] -> int_of_string n
    | _ -> -1
  in
  check "blob_v2 row" (count "blob_v2" = 1);
  check "blob_ref_v2 row" (count "blob_ref_v2" = 1);
  (* stored history carries the ref, not inline data *)
  (match Sqlite_store.get_session db "ses_blob2" with
   | Ok (Some loaded) ->
       let refs =
         Session.history loaded |> List.concat_map Session_blob.refs_of
       in
       check "stored ref"
         (refs = [ (blob.hash, "image/png", Some "pic.png") ])
   | _ -> check "reload session" false);
  (* re-save same history: refs stay single *)
  (match Sqlite_store.save_session db ~location:{ Sqlite_store.project_id = "proj_blob2"; directory = dir; slug = "blob2"; version = "2.5.1"; workspace_id = None; path = None } session with
   | Ok _ -> ()
   | Error e -> failwith (Sqlite_store.error_to_string e));
  check "resave refs single" (count "blob_ref_v2" = 1 && count "blob_v2" = 1);
  (* remove session releases rows and file *)
  (match Sqlite_store.remove_session db "ses_blob2" with
   | Ok () -> ()
   | Error e -> failwith (Sqlite_store.error_to_string e));
  check "released rows" (count "blob_v2" = 0 && count "blob_ref_v2" = 0);
  check "released file" (not (Sys.file_exists blob_path));
  (* --- env-secret entry: /secret masked prompt --- *)
  let session = Session.create_new () in
  let state = Tui_wiring.create_state ~width:120 ~height:30 ~directory:dir ~data:Tui_wiring.empty_data session in
  let state, action = Tui_app.submit_prompt state "/secret MY_KEY typed-value-discarded" in
  check "secret opens panel" (action = Tui_app.Continue);
  let rendered =
    Tui_app.render_lines ~color:false ~width:120 ~height:30 state
    |> String.concat "\n"
  in
  check "name shown" (contains rendered "MY_KEY");
  check "discarded value not echoed" (not (contains rendered "typed-value"));
  check "no user message stored" (Session.history session = []);
  let state = ref state in
  String.iter
    (fun c ->
      let next, _ = Tui_app.step_term_event !state (`Key (`ASCII c, [])) in
      state := next)
    "s3cr3t-value";
  let rendered =
    Tui_app.render_lines ~color:false ~width:120 ~height:30 !state
    |> String.concat "\n"
  in
  check "value masked" (not (contains rendered "s3cr3t"));
  let _state, action =
    Tui_app.step_term_event !state (`Key (`ASCII 'M', [ `Ctrl ]))
  in
  check "secret submit action"
    (action = Tui_app.Secret_submit ("MY_KEY", "s3cr3t-value"));
  let _state, action =
    Tui_app.submit_prompt
      (Tui_wiring.create_state ~width:120 ~height:30 ~directory:dir ~data:Tui_wiring.empty_data
         (Session.create_new ()))
      "/secret remove MY_KEY"
  in
  check "secret remove action" (action = Tui_app.Secret_remove "MY_KEY");
  (* validation wording (env-secret.ts) *)
  check "reserved rejected"
    (Cli.env_secret_validate "PATH" "x"
     = Error "Environment variable name is reserved: PATH");
  check "empty value rejected"
    (Cli.env_secret_validate "MY_KEY" "" = Error "Secret value is invalid");
  (* --- wait/cancel: shell/image/video jobs --- *)
  Background_jobs.clear ();
  let sid = "ses_jobs" in
  let shell =
    Background_jobs.register ~session_id:sid ~kind:Background_jobs.Shell
      ~command:"sleep 5" ()
  in
  let image =
    Background_jobs.register ~session_id:sid ~kind:Background_jobs.Image
      ~path:"/tmp/out.png" ()
  in
  let video =
    Background_jobs.register ~session_id:sid ~kind:Background_jobs.Video
      ~path:"/tmp/out.mp4" ()
  in
  check "three jobs listed" (List.length (Background_jobs.list sid) = 3);
  Background_jobs.settle image Background_jobs.Completed "/tmp/out.png";
  check "image claimable"
    (List.map (fun (j : Background_jobs.job) -> j.id)
       (Background_jobs.claimable sid)
     = [ image.id ]);
  Background_jobs.claim image;
  check "claimed not reclaimable" (Background_jobs.claimable sid = []);
  check "cancel shell"
    (Background_jobs.cancel sid shell.id = Background_jobs.Cancelled_now);
  check "quiet cancelled not claimable"
    (Background_jobs.claimable sid = []);
  check "cancel finished"
    (Background_jobs.cancel sid image.id
     = Background_jobs.Already_finished);
  check "cancel missing"
    (Background_jobs.cancel sid "nope" = Background_jobs.Missing);
  Background_jobs.settle_by_id video.id Background_jobs.Error_status "boom";
  check "video error claimable"
    (List.length (Background_jobs.claimable sid) = 1);
  (* real background shell registers and settles *)
  Background_jobs.clear ();
  (match
     Tool_bash.execute ~authorize:(fun _ -> Ok ()) ~cwd:dir
       ~session_id:sid
       {
         Tool_bash.command = "echo hi-from-bg";
         timeout = None;
         workdir = None;
         background = Some true;
       }
   with
   | Ok output ->
       check "shell running" (output.status = Tool_bash.Running);
       let jobs = Background_jobs.list sid in
       check "shell job registered" (List.length jobs = 1);
       let rec wait n =
         let jobs = Background_jobs.list sid in
         match jobs with
         | [ job ] when job.status = Background_jobs.Completed ->
             check "shell body" (contains job.body "hi-from-bg")
         | _ when n > 0 ->
             Unix.sleepf 0.05;
             wait (n - 1)
         | _ -> check "shell settles" false
       in
       wait 40
   | Error e -> failwith e);
  print_endline "blob2 ok"
