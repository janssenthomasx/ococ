open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let write path content =
  Tool_edit.mkdir_p (Filename.dirname path);
  let channel = open_out_bin path in
  output_string channel content;
  close_out channel

let read path = Tool_edit.read_whole path

let temp_dir label =
  let dir = Filename.temp_file label "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let append_command suffix =
  [
    "/bin/sh";
    "-c";
    "printf %s \"$1\" >> \"$2\"";
    "sh";
    suffix;
    "$FILE";
  ]

let config_of text =
  match Config.parse_text text with
  | Ok (config, _) -> config
  | Error error -> failwith error.Json.message

let formatter_of ~directory ?worktree ?bin ?getenv ?npm_which configured =
  Formatter.create ~directory ?worktree ?bin ?getenv ?npm_which ?configured ()

let () =
  (* --- config decode + document merge (formatter.test.ts layers) --- *)
  let layered layers expected =
    let configs =
      List.map
        (function
          | None -> Config.empty
          | Some text -> config_of ("{\"formatter\":" ^ text ^ "}"))
        layers
    in
    let merged = Config.merge configs in
    let dir = temp_dir "formatter_layers" in
    let formatter = formatter_of ~directory:dir merged.Config.formatter in
    List.iter
      (fun (name, want) ->
        let path = Filename.concat dir name in
        write path "";
        let formatted = Formatter.file formatter path in
        check
          ("layered " ^ name)
          (match want with
           | None -> (not formatted) && read path = ""
           | Some text -> formatted && read path = text))
      expected
  in
  let append_json suffix =
    Printf.sprintf
      "[\"/bin/sh\",\"-c\",\"printf %%s \\\"$1\\\" >> \\\"$2\\\"\",\"sh\",\"%s\",\"$FILE\"]"
      suffix
  in
  let markdown =
    Printf.sprintf "{\"command\":%s,\"extensions\":[\".md\"]}"
      (append_json "md")
  in
  let project =
    Printf.sprintf "{\"command\":%s,\"extensions\":[\".project\"]}"
      (append_json "project")
  in
  layered
    [ Some ("{\"markdown\":" ^ markdown ^ "}"); None;
      Some ("{\"project\":" ^ project ^ "}") ]
    [ ("test.md", Some "md"); ("test.project", Some "project") ];
  layered
    [
      Some
        (Printf.sprintf
           "{\"markdown\":{\"command\":%s,\"extensions\":[\".md\",\".project\"]}}"
           (append_json "A"));
      Some
        (Printf.sprintf
           "{\"markdown\":{\"command\":%s,\"extensions\":[\".project\"]}}"
           (append_json "B"));
    ]
    [ ("test.md", None); ("test.project", Some "B") ];
  layered
    [
      Some
        (Printf.sprintf
           "{\"markdown\":{\"command\":[\"/bin/sh\",\"-c\",\"printf %%s \\\"$FIRST$SECOND\\\" >> \\\"$1\\\"\",\"sh\",\"$FILE\"],\"extensions\":[\".md\"],\"environment\":{\"FIRST\":\"global\",\"SECOND\":\"global\"}}}");
      Some "{\"markdown\":{\"environment\":{\"SECOND\":\"project\"}}}";
    ]
    [ ("test.md", Some "globalproject") ];
  layered
    [
      Some
        ("{\"markdown\":{\"command\":" ^ append_json "md"
       ^ ",\"extensions\":[\".md\"],\"disabled\":true}}");
      Some
        ("{\"markdown\":{\"command\":" ^ append_json "override"
       ^ "},\"project\":" ^ project ^ "}");
    ]
    [ ("test.md", None); ("test.project", Some "project") ];
  layered
    [
      Some
        ("{\"markdown\":{\"command\":" ^ append_json "md"
       ^ ",\"extensions\":[\".md\"],\"disabled\":true}}");
      Some "{\"markdown\":{\"disabled\":false}}";
    ]
    [ ("test.md", Some "md") ];
  layered
    [ Some ("{\"markdown\":" ^ markdown ^ "}"); Some "{}" ]
    [ ("test.md", Some "md") ];
  layered
    [
      Some ("{\"markdown\":" ^ markdown ^ "}");
      Some "true";
      Some ("{\"project\":" ^ project ^ "}");
    ]
    [ ("test.md", None); ("test.project", Some "project") ];
  layered
    [
      Some ("{\"markdown\":" ^ markdown ^ "}");
      Some "false";
      Some ("{\"project\":" ^ project ^ "}");
    ]
    [ ("test.md", None); ("test.project", Some "project") ];

  (* Invalid entries drop; all-invalid map omitted; empty map kept. *)
  let invalid =
    config_of "{\"formatter\":{\"prettier\":{\"command\":[1]}}}"
  in
  check "all-invalid omitted" (invalid.Config.formatter = None);
  let empty = config_of "{\"formatter\":{}}" in
  check "empty kept"
    (empty.Config.formatter = Some (Config.Formatter_entries []));

  (* --- extension matching (path.extname) --- *)
  let dir = temp_dir "formatter_ext" in
  List.iter
    (fun (file, extension, matches) ->
      let configured =
        Some
          (Config.Formatter_entries
             [
               ( "matching",
                 {
                   Config.disabled = None;
                   command = Some [ "/bin/true"; "$FILE" ];
                   environment = None;
                   extensions = Some [ extension ];
                 } );
             ])
      in
      let formatter = formatter_of ~directory:dir configured in
      check
        ("extension " ^ file ^ " " ^ extension)
        (Formatter.file formatter (Filename.concat dir file) = matches))
    [
      ("test.match", ".match", true);
      ("test.other", ".match", false);
      ("test.MATCH", ".match", false);
      (".match", ".match", false);
      (".match", "", true);
      ("README", "", true);
      ("test.part.match", ".part.match", false);
    ];

  (* Unconfigured / false: no formatters at all, built-ins included. *)
  let unconfigured = formatter_of ~directory:dir None in
  check "unconfigured empty" (Formatter.formatters unconfigured = []);
  let disabled =
    formatter_of ~directory:dir (Some (Config.Formatter_bool false))
  in
  check "false empty" (Formatter.formatters disabled = []);
  check "non-local skipped"
    (not
       (Formatter.file
          (formatter_of ~directory:dir
             (Some
                (Config.Formatter_entries
                   [
                     ( "x",
                       {
                         Config.disabled = None;
                         command = Some [ "/bin/true" ];
                         environment = None;
                         extensions = Some [ ".md" ];
                       } );
                   ])))
          ~local:false (Filename.concat dir "a.md")));

  (* First success stops; failure and spawn failure fall through;
     $FILE replaces only its first occurrence in an argument. *)
  let entry command extensions =
    {
      Config.disabled = None;
      command = Some command;
      environment = None;
      extensions = Some extensions;
    }
  in
  let seq_dir = temp_dir "formatter_seq" in
  let seq =
    formatter_of ~directory:seq_dir
      (Some
         (Config.Formatter_entries
            [
              ("first", entry (append_command "A") [ ".seq" ]);
              ("second", entry (append_command "B") [ ".seq" ]);
            ]))
  in
  write (Filename.concat seq_dir "test.seq") "x";
  check "first wins"
    (Formatter.file seq (Filename.concat seq_dir "test.seq")
    && read (Filename.concat seq_dir "test.seq") = "xA");
  let fallback =
    formatter_of ~directory:seq_dir
      (Some
         (Config.Formatter_entries
            [
              ("missing", entry [ "/nonexistent/fmt"; "$FILE" ] [ ".fb" ]);
              ("failing", entry [ "/bin/false"; "$FILE" ] [ ".fb" ]);
              ("empty", entry [] [ ".fb" ]);
              ("second", entry (append_command "B") [ ".fb" ]);
            ]))
  in
  write (Filename.concat seq_dir "test.fb") "x";
  check "fallback"
    (Formatter.file fallback (Filename.concat seq_dir "test.fb")
    && read (Filename.concat seq_dir "test.fb") = "xB");
  let dollar =
    formatter_of ~directory:seq_dir
      (Some
         (Config.Formatter_entries
            [
              ( "dollar",
                entry
                  [
                    "/bin/sh";
                    "-c";
                    "printf %s \"$1\" >> \"$2\"";
                    "sh";
                    "$FILE-$FILE";
                    "$FILE";
                  ]
                  [ ".dollar" ] );
            ]))
  in
  let dollar_path = Filename.concat seq_dir "test.dollar" in
  write dollar_path "";
  check "dollar first only"
    (Formatter.file dollar dollar_path
    && read dollar_path = dollar_path ^ "-$FILE");

  (* Command cache: success cached, false re-probed, reload clears. *)
  let probes = ref 0 in
  let suffix = ref "A" in
  let cached = formatter_of ~directory:seq_dir (Some (Config.Formatter_bool false)) in
  Formatter.transform cached (fun editor ->
      let current = !suffix in
      editor.set
        (Formatter.make_info ~name:"reload" ~extensions:[ ".reload" ]
           ~enabled:(fun () ->
             incr probes;
             Some (append_command current))
           ()));
  let reload_path = Filename.concat seq_dir "test.reload" in
  write reload_path "x";
  check "cache first" (Formatter.file cached reload_path);
  check "cache second" (Formatter.file cached reload_path);
  check "success cached" (!probes = 1 && read reload_path = "xAA");
  suffix := "B";
  Formatter.reload cached;
  check "reload reprobes"
    (Formatter.file cached reload_path && read reload_path = "xAAB");
  let false_probes = ref 0 in
  let uncached =
    formatter_of ~directory:seq_dir (Some (Config.Formatter_bool false))
  in
  Formatter.transform uncached (fun editor ->
      editor.set
        (Formatter.make_info ~name:"never" ~extensions:[ ".never" ]
           ~enabled:(fun () ->
             incr false_probes;
             None)
           ()));
  check "false not cached"
    (not (Formatter.file uncached (Filename.concat seq_dir "a.never"))
    && not (Formatter.file uncached (Filename.concat seq_dir "a.never"))
    && !false_probes = 2);

  (* --- built-in table --- *)
  let bin_dir = temp_dir "formatter_bin" in
  let fake_bin name body =
    let path = Filename.concat bin_dir name in
    write path ("#!/bin/sh\n" ^ body ^ "\n");
    Unix.chmod path 0o755;
    path
  in
  let append_bin name suffix =
    fake_bin name
      (Printf.sprintf "for last; do :; done; printf %%s %s >> \"$last\""
         suffix)
  in
  List.iter
    (fun name -> ignore (append_bin name name))
    [
      "gofmt"; "mix"; "zig"; "clang-format"; "ktlint"; "rubocop";
      "standardrb"; "htmlbeautifier"; "dart"; "ocamlformat"; "terraform";
      "latexindent"; "gleam"; "shfmt"; "nixfmt"; "rustfmt"; "ormolu";
      "cljfmt"; "dfmt";
    ];
  ignore
    (fake_bin "ruff"
       "for last; do :; done; printf %s ruff >> \"$last\"");
  ignore
    (fake_bin "air"
       "if [ \"$1\" = \"--help\" ]; then echo 'air - R language formatter'; else for last; do :; done; printf %s air >> \"$last\"; fi");
  ignore
    (fake_bin "uv"
       "if [ \"$2\" = \"--help\" ]; then exit 0; fi; for last; do :; done; printf %s uv >> \"$last\"");
  let project_dir = temp_dir "formatter_project" in
  let sub_dir = Filename.concat project_dir "src/deep" in
  Tool_edit.mkdir_p sub_dir;
  write (Filename.concat project_dir "package.json")
    "{\"devDependencies\":{\"prettier\":\"1\",\"oxfmt\":\"1\"}}";
  write (Filename.concat project_dir "biome.json") "{}";
  write (Filename.concat project_dir ".clang-format") "---\n";
  write (Filename.concat project_dir "pyproject.toml") "[tool.ruff]\n";
  write (Filename.concat project_dir ".ocamlformat") "profile=default\n";
  write (Filename.concat project_dir "composer.json")
    "{\"require-dev\":{\"laravel/pint\":\"1\"}}";
  Tool_edit.mkdir_p (Filename.concat sub_dir "vendor/bin");
  let pint_path = Filename.concat sub_dir "vendor/bin/pint" in
  write pint_path
    "#!/bin/sh\nfor last; do :; done; printf %s pint >> \"$last\"\n";
  Unix.chmod pint_path 0o755;
  let npm_which package =
    Some (append_bin ("npm-" ^ package) package)
  in
  let getenv = function "PATH" -> Some bin_dir | _ -> None in
  let builtins =
    formatter_of ~directory:sub_dir ~worktree:project_dir ~bin:"" ~getenv
      ~npm_which (Some (Config.Formatter_bool true))
  in
  check "builtin order"
    (List.map
       (fun (info : Formatter.info) -> info.name)
       (Formatter.formatters builtins)
    = [
        "gofmt"; "mix"; "oxfmt"; "prettier"; "biome"; "zig"; "clang-format";
        "ktlint"; "ruff"; "air"; "uv"; "rubocop"; "standardrb";
        "htmlbeautifier"; "dart"; "ocamlformat"; "terraform"; "latexindent";
        "gleam"; "shfmt"; "nixfmt"; "rustfmt"; "pint"; "ormolu"; "cljfmt";
        "dfmt";
      ]);
  let format_in name =
    let path = Filename.concat sub_dir name in
    write path "";
    check ("builtin formats " ^ name) (Formatter.file builtins path);
    read path
  in
  check "gofmt" (format_in "a.go" = "gofmt");
  check "oxfmt before prettier" (format_in "a.ts" = "oxfmt");
  check "prettier web" (format_in "a.md" = "prettier");
  check "clang" (format_in "a.c" = "clang-format");
  check "ruff before uv" (format_in "a.py" = "ruff");
  check "air" (format_in "a.R" = "air");
  check "ocamlformat" (format_in "a.ml" = "ocamlformat");
  check "pint relative" (format_in "a.php" = "pint");
  check "rustfmt" (format_in "a.rs" = "rustfmt");

  (* Overrides: disable a built-in, replace its command, extend its
     environment; a custom entry without a command never runs. *)
  let overridden =
    formatter_of ~directory:sub_dir ~worktree:project_dir ~bin:"" ~getenv
      ~npm_which
      (Some
         (Config.Formatter_entries
            [
              ( "gofmt",
                {
                  Config.disabled = Some true;
                  command = None;
                  environment = None;
                  extensions = None;
                } );
              ( "rustfmt",
                {
                  Config.disabled = None;
                  command =
                    Some
                      [
                        "/bin/sh";
                        "-c";
                        "printf %s \"$MARK\" >> \"$1\"";
                        "sh";
                        "$FILE";
                      ];
                  environment = Some [ ("MARK", "custom") ];
                  extensions = None;
                } );
              ( "ghost",
                {
                  Config.disabled = None;
                  command = None;
                  environment = None;
                  extensions = Some [ ".ghost" ];
                } );
            ]))
  in
  let go_path = Filename.concat sub_dir "b.go" in
  write go_path "";
  check "builtin disabled" (not (Formatter.file overridden go_path));
  let rs_path = Filename.concat sub_dir "b.rs" in
  write rs_path "";
  check "builtin override"
    (Formatter.file overridden rs_path && read rs_path = "custom");
  check "custom without command"
    (not
       (Formatter.file overridden (Filename.concat sub_dir "b.ghost")));

  (* --- edit / write / patch through Tool_loop --- *)
  let tool_dir = temp_dir "formatter_tools" in
  let tool_formatter =
    formatter_of ~directory:tool_dir
      (Some
         (Config.Formatter_entries
            [
              ( "append",
                entry (append_command "formatted\n") [ ".md" ] );
            ]))
  in
  let context =
    Tool_loop.make_context ~cwd:tool_dir ~session_id:"ses_formatter"
      ~policy:
        (Permission.from_rules
           [
             [
               {
                 Permission.action = "edit";
                 resource = "*";
                 effect = Permission.Allow;
               };
               {
                 Permission.action = "read";
                 resource = "*";
                 effect = Permission.Allow;
               };
             ];
           ])
      ~formatter:tool_formatter ()
  in
  let call name input =
    Tool_loop.execute_call context
      (Tool_loop.call ~id:("call-" ^ name) ~name input)
  in
  let object_ fields = Message.Object fields in
  (match
     call "write"
       (object_
          [
            ("path", Message.String "notes.md");
            ("content", Message.String "one\n");
          ])
   with
   | { Tool_loop.outcome = Tool_loop.Completed _; _ } -> ()
   | _ -> failwith "write did not complete");
  check "write formatted"
    (read (Filename.concat tool_dir "notes.md") = "one\nformatted\n");
  (match
     call "edit"
       (object_
          [
            ("path", Message.String "notes.md");
            ("oldString", Message.String "one");
            ("newString", Message.String "two");
          ])
   with
   | { Tool_loop.outcome = Tool_loop.Completed { metadata; _ }; _ } ->
       let patch =
         match metadata with
         | Some [ ("files", Message.Array [ Message.Object fields ]) ] -> (
             match List.assoc_opt "patch" fields with
             | Some (Message.String patch) -> patch
             | _ -> "")
         | _ -> ""
       in
       check "edit diff final" (contains patch "+two" && contains patch "+formatted")
   | _ -> failwith "edit did not complete");
  check "edit formatted"
    (read (Filename.concat tool_dir "notes.md")
    = "two\nformatted\nformatted\n");
  (match
     call "patch"
       (object_
          [
            ( "patchText",
              Message.String
                "*** Begin Patch\n*** Update File: notes.md\n@@\n-two\n+three\n*** End Patch"
            );
          ])
   with
   | { Tool_loop.outcome = Tool_loop.Completed _; _ } -> ()
   | _ -> failwith "patch did not complete");
  check "patch formatted"
    (read (Filename.concat tool_dir "notes.md")
    = "three\nformatted\nformatted\nformatted\n");

  (* BOM sync: formatter strips the BOM, commit restores it. *)
  let bom_dir = temp_dir "formatter_bom" in
  let bom_formatter =
    formatter_of ~directory:bom_dir
      (Some
         (Config.Formatter_entries
            [
              ( "strip",
                entry
                  [
                    "/bin/sh";
                    "-c";
                    "printf 'clean\\n' > \"$1\"";
                    "sh";
                    "$FILE";
                  ]
                  [ ".txt" ] );
            ]))
  in
  (match
     Tool_edit.Write.execute ~cwd:bom_dir ~authorize:(fun _ -> true)
       ~format_file:(Formatter.file bom_formatter)
       { Tool_edit.Write.path = "bom.txt"; content = "\xEF\xBB\xBFdirty\n" }
   with
   | Ok _ -> ()
   | Error message -> failwith message);
  check "bom restored"
    (read (Filename.concat bom_dir "bom.txt") = "\xEF\xBB\xBFclean\n");

  print_endline "test_formatter ok"
