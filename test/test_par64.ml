open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("par64: " ^ name)

let () =
  (* media aspect regex / model ref / url_type *)
  check "aspect ok" (Tool_media.valid_aspect "16:9");
  check "aspect decimal" (Tool_media.valid_aspect "1.5:1");
  check "aspect sign" (not (Tool_media.valid_aspect "-16:9"));
  check "aspect exp" (not (Tool_media.valid_aspect "1e1:9"));
  check "aspect dot" (not (Tool_media.valid_aspect ".5:1"));
  check "ref hash provider" (Tool_media.parse_ref "a#b/m" = None);
  check "ref hash variant" (Tool_media.parse_ref "p/m#v#w" = None);
  check "url_type query ext"
    (Tool_media.Video.url_type "https://x/a?b=.mp4" = Some "video/mp4");
  (* namespace clip UTF-16 / machine path / models terms / rename *)
  let cjk = String.concat "" (List.init 41 (fun _ -> "\xe6\xb1\x89")) in
  check "clip cjk not clipped" (Tool_namespace.clip cjk = cjk);
  check "machine https" (Tool_namespace.machine_of_path "https://x/f" = None);
  check "machine upper" (Tool_namespace.machine_of_path "GPU:~/f" = None);
  check "machine single" (Tool_namespace.machine_of_path "g:~/f" = None);
  check "machine relative" (Tool_namespace.machine_of_path "gpu:relative" = None);
  check "machine ok" (Tool_namespace.machine_of_path "gpu:~/f" = Some "gpu");
  check "rename nbsp"
    (Tool_namespace.rename_title
       (Message.Object [ ("title", Message.String "\xc2\xa0") ])
     = Error "Session title must not be empty");
  check "artifact files type"
    (match
       Tool_namespace.artifact_source
         (Message.Object [ ("files", Message.String "x") ])
     with
     | Error _ -> true
     | Ok _ -> false);
  let entries =
    [
      {
        Tool_namespace.provider_id = "Zeta";
        provider_name = "Zeta";
        id = "gpt-5";
        name = "GPT 5";
        released = 1;
        family = None;
      };
      {
        Tool_namespace.provider_id = "alpha";
        provider_name = "alpha";
        id = "gpt-5";
        name = "GPT 5";
        released = 1;
        family = None;
      };
    ]
  in
  let page, total, _ =
    Tool_namespace.models_search ~own:None ~query:(Some "gpt\t5")
      ~provider:None ~all:true ~limit:10 ~offset:0 entries
  in
  check "models tab terms" (total = 2);
  check "models locale sort"
    ((List.hd page).Tool_namespace.provider_id = "alpha");
  (* tool_output truncated:false exempt *)
  let dir = Filename.temp_file "par64" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o700;
  let t = Tool_output.create ~data:dir () in
  let big = String.make (60 * 1024) 'x' in
  let result =
    Tool_output.truncate t
      { content = [ Text big ]; metadata = [ ("truncated", Json.Bool false) ] }
  in
  check "truncated false exempt"
    (result.content = [ Tool_output.Text big ]);
  (* background cancel finished = missing *)
  Background_jobs.clear ();
  let job =
    Background_jobs.register ~session_id:"ses_par64" ~kind:Shell ()
  in
  Background_jobs.settle job Completed "done";
  check "cancel finished missing"
    (Background_jobs.cancel "ses_par64" job.id = Background_jobs.Missing);
  check "job times" (job.completed_at <> None);
  (* classify validation *)
  check "classify level label"
    (match
       Tool_cd_classify.Classify.decode
         (Message.Object
            [
              ("input", Message.String "x");
              ( "questions",
                Message.Array
                  [
                    Message.Object
                      [
                        ("type", Message.String "score");
                        ("name", Message.String "s");
                        ("instructions", Message.String "i");
                        ("levels", Message.Array [ Message.Object [] ]);
                      ];
                  ] );
            ])
     with
     | Error _ -> true
     | Ok _ -> false);
  check "classify model type"
    (match
       Tool_cd_classify.Classify.decode
         (Message.Object
            [
              ("input", Message.String "x");
              ( "questions",
                Message.Array
                  [
                    Message.Object
                      [
                        ("type", Message.String "predicate");
                        ("name", Message.String "s");
                        ("instructions", Message.String "i");
                      ];
                  ] );
              ("model", Message.Int 123);
            ])
     with
     | Error _ -> true
     | Ok _ -> false);
  (* read offset 0 / BOM / directory symlink *)
  let root = Filename.concat dir "root" in
  Unix.mkdir root 0o700;
  let file = Filename.concat root "a.txt" in
  let oc = open_out_bin file in
  output_string oc "\xef\xbb\xbffirst\nsecond\n";
  close_out oc;
  Unix.mkdir (Filename.concat root "sub") 0o700;
  Unix.symlink "sub" (Filename.concat root "link");
  Unix.symlink "nope" (Filename.concat root "dangling");
  let authorize _ = true in
  (match
     Tool_read.execute ~cwd:root ~authorize
       { path = "a.txt"; offset = Some 0; limit = None }
   with
   | Ok { output = Text { offset; content; _ }; _ } ->
       check "read offset0" (offset = 1);
       check "read bom stripped" (content = "first\nsecond\n" || content = "first\nsecond")
   | _ -> failwith "par64: read a.txt");
  (match
     Tool_read.execute ~cwd:root ~authorize
       { path = "."; offset = Some 0; limit = None }
   with
   | Ok { output = Directory { entries; _ }; _ } ->
       check "dir symlink kept" (List.mem "link" entries);
       check "dir dangling kept" (List.mem "dangling" entries);
       check "dir link no slash" (not (List.mem "link/" entries))
   | _ -> failwith "par64: read dir");
  (* shell fractional timeout notice *)
  let output : Tool_bash.output =
    {
      status = Completed;
      exit_code = Some 124;
      signal = None;
      truncated = false;
      full_output_path = None;
      shell_id = None;
      pid = None;
      wall_time_seconds = 1.5;
      output = "";
      timeout = true;
    }
  in
  check "shell 1.5 seconds"
    (match Tool_bash.notice output 1500 with
     | Some text ->
         String.length text > 0
         && (let needle = "1.5 seconds" in
             let rec go i =
               i + String.length needle <= String.length text
               && (String.sub text i (String.length needle) = needle
                  || go (i + 1))
             in
             go 0)
     | None -> false);
  print_endline "test_par64 ok"
