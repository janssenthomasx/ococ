open Ocaml_opencode_lib

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let temp_dir () =
  let dir = Filename.temp_file "par24" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let write path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let () =
  let dir = temp_dir () in
  (* --- video paste: rich media gate, file: uri, [Video N] --- *)
  let mp4 = Filename.concat dir "clip.mp4" in
  write mp4 "fake-video-bytes";
  assert_true "video rejected without rich media"
    (Prompt_attach.resolve_pasted mp4 = None);
  (match Prompt_attach.resolve_pasted ~video:true mp4 with
   | Some [ Prompt_attach.File_data { uri; filename; path } ] ->
       assert_true "video filename" (filename = "clip.mp4");
       assert_true "video file uri"
         (String.length uri > 7 && String.sub uri 0 7 = "file://");
       assert_true "video path" (path = mp4);
       assert_true "video label"
         (Prompt_attach.label_for [] uri = Some "[Video 1]")
   | _ -> assert_true "video resolves" false);
  (* submit reads kept video back to data: *)
  let chip : Tui_input.file_chip =
    {
      uri = Prompt_attach.file_url_of_path mp4;
      name = Some "clip.mp4";
      path = Some mp4;
      label = "[Video 1]";
      start = 0;
      stop = 9;
    }
  in
  (match Prompt_attach.files_json [ chip ] with
   | Some [ Message.Object fields ] -> (
       match List.assoc_opt "uri" fields with
       | Some (Message.String uri) ->
           assert_true "kept read back"
             (String.sub uri 0 22 = "data:video/mp4;base64,")
       | _ -> assert_true "kept uri" false)
   | _ -> assert_true "files_json" false);
  (* unreadable kept file is left out *)
  assert_true "unreadable kept dropped"
    (Prompt_attach.files_json
       [ { chip with path = Some (Filename.concat dir "gone.mp4") } ]
     = None);
  (* oversized video detection (sparse file over 20MB) *)
  let big = Filename.concat dir "big.mov" in
  let fd = Unix.openfile big [ Unix.O_WRONLY; Unix.O_CREAT ] 0o644 in
  ignore (Unix.lseek fd (21 * 1024 * 1024) Unix.SEEK_SET);
  ignore (Unix.write fd (Bytes.of_string "x") 0 1);
  Unix.close fd;
  assert_true "oversized stays text"
    (Prompt_attach.resolve_pasted ~video:true big = None);
  assert_true "oversized named"
    (Prompt_attach.oversized_video big = Some big);
  assert_true "small not oversized"
    (Prompt_attach.oversized_video mp4 = None);

  (* --- mentions + prompt-media persistence --- *)
  let state_dir = Filename.concat dir "state" in
  Unix.mkdir state_dir 0o755;
  let entry : Tui_input.history_entry =
    {
      text = "@src/main.ml @explore @skill1 [Image 1]";
      mode = Tui_input.Normal;
      pasted = [];
      mentions =
        [
          {
            kind = Tui_input.File;
            name = "src/main.ml";
            start = 0;
            stop = 12;
            text = "@src/main.ml";
          };
          {
            kind = Tui_input.Agent;
            name = "explore";
            start = 13;
            stop = 21;
            text = "@explore";
          };
          {
            kind = Tui_input.Skill;
            name = "skill1";
            start = 22;
            stop = 29;
            text = "@skill1";
          };
        ];
      files =
        [
          {
            uri = "data:image/png;base64,aGVsbG8=";
            name = Some "clipboard";
            path = None;
            label = "[Image 1]";
            start = 30;
            stop = 39;
          };
        ];
    }
  in
  let entries = Prompt_attach.append_history state_dir [] entry in
  assert_true "appended" (List.length entries = 1);
  let history_text =
    let ic = open_in_bin (Prompt_attach.history_path state_dir) in
    let data = really_input_string ic (in_channel_length ic) in
    close_in ic;
    data
  in
  assert_true "agents persisted" (contains history_text "\"agents\"");
  assert_true "skills persisted" (contains history_text "\"skills\"");
  assert_true "file mention persisted"
    (contains history_text "@src/main.ml");
  assert_true "image bytes not in history"
    (not (contains history_text "aGVsbG8="));
  assert_true "prompt-media uri in history"
    (contains history_text "prompt-media");
  let media_dir = Prompt_attach.prompt_media_directory state_dir in
  let media = Sys.readdir media_dir in
  assert_true "kept media written" (Array.length media = 1);
  assert_true "kept media png ext"
    (Filename.check_suffix media.(0) ".png");
  let loaded = Prompt_attach.load_history state_dir in
  (match loaded with
   | [ restored ] ->
       assert_true "mentions restored"
         (List.length restored.mentions = 3);
       assert_true "agent restored"
         (List.exists
            (fun (m : Tui_input.mention) ->
              m.kind = Tui_input.Agent && m.name = "explore")
            restored.mentions);
       assert_true "skill restored"
         (List.exists
            (fun (m : Tui_input.mention) ->
              m.kind = Tui_input.Skill && m.name = "skill1")
            restored.mentions);
       assert_true "file mention restored"
         (List.exists
            (fun (m : Tui_input.mention) ->
              m.kind = Tui_input.File && m.name = "src/main.ml")
            restored.mentions);
       assert_true "chip restored as file"
         (List.length restored.files = 1)
   | _ -> assert_true "history loads" false);
  (* prune: unreferenced old kept file deleted, referenced kept *)
  let orphan = Filename.concat media_dir "orphan.mp4" in
  write orphan "x";
  Unix.utimes orphan (Unix.gettimeofday () -. 90000.) (Unix.gettimeofday () -. 90000.);
  Prompt_attach.prune_prompt_media state_dir;
  assert_true "orphan pruned" (not (Sys.file_exists orphan));
  assert_true "referenced kept"
    (Sys.file_exists (Filename.concat media_dir media.(0)));
  assert_true "kept extension"
    (Prompt_attach.kept_extension "video/quicktime" = ".mov"
    && Prompt_attach.kept_extension "video/x-weird+type" = ".x-weird+type");

  (* --- log trim hourly --- *)
  assert_true "trim interval 1h"
    (Logging.log_trim_interval_seconds = 3600.);
  assert_true "trim due"
    (Logging.trim_due ~last:0. ~now:3600.
    && not (Logging.trim_due ~last:0. ~now:3599.));

  (* --- serve config defect 500 shape --- *)
  let store = Session_store.create_store () in
  let ctx =
    Server_handlers.make_context ~directory:dir
      ~config_defect:"/cfg: Is a directory" store
  in
  let request_of method_ path =
    match
      Http_server.parse_request
        (Printf.sprintf "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: 0\r\n\r\n"
           method_ path)
    with
    | Ok request -> request
    | Error message -> failwith message
  in
  let response =
    Http_server.handle ~handler:(Server_handlers.handler ctx)
      (request_of "GET" "/api/session")
  in
  assert_true "defect 500" (response.status = 500);
  assert_true "defect tag" (contains response.body "\"_tag\":\"UnknownError\"");
  assert_true "defect message"
    (contains response.body
       "Server failed to handle the request. Check server logs for details.");
  assert_true "defect ref" (contains response.body "\"ref\":\"err_");
  let response =
    Http_server.handle ~handler:(Server_handlers.handler ctx)
      (request_of "GET" "/api/info")
  in
  assert_true "server.info still answers" (response.status <> 500);

  (* --- mini first screen splash stages --- *)
  let label, metadata =
    Mini.entry_splash_layout ~width:80 ~version:"2.5.1"
      ~detail:"/home/user/project" ~mono:false
  in
  assert_true "splash full"
    (label ^ metadata = "▪ oc mini v2.5.1 · /home/user/project");
  let label, metadata =
    Mini.entry_splash_layout ~width:30 ~version:"2.5.1"
      ~detail:"/home/user/project" ~mono:false
  in
  assert_true "splash staged"
    (label ^ metadata = "▪ oc mini v2.5.1 · …/project");
  let label, metadata =
    Mini.entry_splash_layout ~width:20 ~version:"2.5.1"
      ~detail:"/home/user/project" ~mono:false
  in
  assert_true "splash leaf before version"
    (label ^ metadata = "▪ oc mini · project");
  let label, metadata =
    Mini.entry_splash_layout ~width:8 ~version:"2.5.1"
      ~detail:"/home/user/project" ~mono:false
  in
  assert_true "splash narrow label" (label = "oc mini" && metadata = "");
  let label, metadata =
    Mini.entry_splash_layout ~width:80 ~version:"2.5.1"
      ~detail:"/home/user/project" ~mono:true
  in
  assert_true "splash mono"
    (label ^ metadata = "[O] oc mini v2.5.1 - /home/user/project");
  (* exit splash: logo rows + Session/Continue *)
  let session = Session.create "ses_par24" in
  let state =
    Mini.create
      ~options:
        {
          Mini.default_options with
          mono = true;
          directory = dir;
          version = "2.5.1";
        }
      session
  in
  let lines = Mini.exit_splash_lines ~width:80 state in
  assert_true "exit splash rows" (List.length lines = 2);
  assert_true "exit session row" (contains (List.nth lines 1) "Session");
  let state =
    Mini.create
      ~options:
        { Mini.default_options with directory = dir; version = "2.5.1" }
      session
  in
  let lines = Mini.exit_splash_lines ~width:80 state in
  assert_true "exit logo rows" (List.length lines = 4);
  assert_true "exit continue row"
    (contains (List.nth lines 2) "Continue"
    && contains (List.nth lines 2) "opencode mini -s ses_par24");
  assert_true "splash title collapse"
    (Mini.splash_title "  a \n b\t c " false = "a b c"
    && Mini.splash_title "   " false = "Untitled session");
  print_endline "test_par24 ok"
