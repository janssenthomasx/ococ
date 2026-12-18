open Ocaml_opencode_lib

(* Ported from opencode core unit tests (read-only plain text):
   session-usage.test.ts, instructions/builtins.test.ts,
   file-access-path.test.ts, tool-model-policy.test.ts
   (modelTools pure cases). *)

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let eq_float name expected actual =
  if Float.abs (expected -. actual) > 1e-9 then
    failwith
      (Printf.sprintf "%s: expected %g got %g" name expected actual)

let () =
  (* session-usage.test.ts *)
  let costs =
    [
      {
        Session_usage.tier_context_size = None;
        input = 1.;
        output = 2.;
        cache_read = 0.;
        cache_write = 0.;
      };
    ]
  in
  let usage_ttl ttl_30m ttl_12h =
    {
      Session_usage.empty_usage with
      native =
        [
          ( "gateway",
            Message.Object
              [
                ( "prompt_tokens_details",
                  Message.Object
                    [
                      ( "cache_write_tokens_details",
                        Message.Object
                          [
                            ("ttl_30m_tokens", Message.Int ttl_30m);
                            ("ttl_12h_tokens", Message.Int ttl_12h);
                          ] );
                    ] );
              ] );
        ];
    }
  in
  check "cacheTTL mixed prefix shorter wins"
    (Session_usage.cache_ttl (usage_ttl 1_000 20_000) "gateway"
    = Some "30m");
  check "cacheTTL zero writes ignored"
    (Session_usage.cache_ttl (usage_ttl 0 0) "gateway" = None);
  let priced =
    Session_usage.record
      {
        Session_usage.empty_usage with
        non_cached_input_tokens = Some 1_000_000.;
      }
      costs
  in
  eq_float "catalog pricing" 1. priced.cost;
  let zero =
    Session_usage.record
      {
        Session_usage.empty_usage with
        non_cached_input_tokens = Some 1_000_000.;
        cost_usd = Some 0.;
        cost_source = Some "provider";
      }
      costs
  in
  eq_float "reported zero cost kept" 0. zero.cost;
  eq_float "zero tokens input" 1_000_000. zero.tokens.input;
  eq_float "zero tokens output" 0. zero.tokens.output;
  let tiered =
    [
      {
        Session_usage.tier_context_size = None;
        input = 3.;
        output = 15.;
        cache_read = 0.3;
        cache_write = 3.75;
      };
      {
        Session_usage.tier_context_size = Some 200_000.;
        input = 6.;
        output = 22.5;
        cache_read = 0.6;
        cache_write = 7.5;
      };
    ]
  in
  let fallback =
    Session_usage.record
      {
        Session_usage.empty_usage with
        non_cached_input_tokens = Some 40_000.;
        cache_read_input_tokens = Some 200_000.;
        output_tokens = Some 1_000.;
        context_tokens = Some 120_000.;
      }
      tiered
  in
  eq_float "fallback input scaled" 20_000. fallback.tokens.input;
  eq_float "fallback cache scaled" 100_000. fallback.tokens.cache_read;
  eq_float "fallback output" 1_000. fallback.tokens.output;
  eq_float "fallback billed cost" 0.195 fallback.cost;
  let google =
    Session_usage.record
      {
        Session_usage.empty_usage with
        non_cached_input_tokens = Some 10_000.;
        cache_read_input_tokens = Some 50_000.;
        output_tokens = Some 1_000.;
        context_tokens = Some 250_000.;
      }
      tiered
  in
  eq_float "google input padded" 200_000. google.tokens.input;
  eq_float "google cache kept" 50_000. google.tokens.cache_read;
  eq_float "google tier cost" 0.1125 google.cost;
  let long_context =
    Session_usage.record
      {
        Session_usage.empty_usage with
        non_cached_input_tokens = Some 40_000.;
        cache_read_input_tokens = Some 200_000.;
        output_tokens = Some 1_000.;
      }
      tiered
  in
  eq_float "long context input" 40_000. long_context.tokens.input;
  eq_float "long context tier cost" 0.3825 long_context.cost;

  (* instructions/builtins.test.ts *)
  let temporary = Filename.get_temp_dir_name () in
  let local =
    {
      Instruction_builtins.directory = "/repo/packages/core";
      project_directory = "/repo";
      git = true;
      platform = "linux";
      temporary;
    }
  in
  (* 2026-06-03T12:00:00.000Z *)
  let timestamp = 1780488000. in
  let entries = Instruction_builtins.load ~now:timestamp local in
  let expected =
    String.concat "\n"
      [
        "Today's date: "
        ^ Instruction_builtins.date_string timestamp;
        "";
        "Here is some useful information about the environment you \
         are running in:";
        "<env>";
        "  Working directory: /repo/packages/core";
        "  Workspace root folder: /repo";
        "  Is directory a git repo: yes";
        "  Platform: linux";
        Printf.sprintf
          "  Prefer %s over generic system temporary directories \
           such as /tmp; it is pre-created and approved for \
           external access."
          temporary;
        "</env>";
      ]
  in
  check "builtins initial"
    (Instruction_builtins.render_initial entries = expected);
  let next_day =
    Instruction_builtins.load ~now:(timestamp +. 86400.) local
  in
  let changed, text =
    Instruction_builtins.render_update ~previous:entries next_day
  in
  check "builtins date update changed" changed;
  check "builtins date update text"
    (text
    = "Today's date is now: "
      ^ Instruction_builtins.date_string (timestamp +. 86400.));
  let same_day =
    Instruction_builtins.load ~now:(timestamp +. 3600.) local
  in
  let changed, _ =
    Instruction_builtins.render_update ~previous:entries same_day
  in
  check "builtins same day unchanged" (not changed);

  (* file-access-path.test.ts *)
  let tmp = Filename.temp_file "ut-core10" "" in
  Sys.remove tmp;
  Unix.mkdir tmp 0o755;
  let write path content =
    let oc = open_out path in
    output_string oc content;
    close_out oc
  in
  let context_of ?(project = tmp) ?(home = "/home/tester") directory =
    {
      File_access.directory;
      project_directory = project;
      home;
      environment_id = "local";
      type_following =
        (fun path ->
          try
            let stat = Unix.stat path in
            Some
              (if stat.Unix.st_kind = Unix.S_DIR then
                 File_access.Directory
               else File_access.File)
          with Unix.Unix_error _ -> None);
      exists = Sys.file_exists;
      ready = true;
    }
  in
  write (tmp ^ "/hello.txt") "hello";
  let target = File_access.resolve (context_of tmp) "hello.txt" in
  check "relative existing absolute" (target.absolute = tmp ^ "/hello.txt");
  check "relative existing resource" (target.resource = "hello.txt");
  check "relative existing internal" (target.external_directory = None);
  Unix.mkdir (tmp ^ "/src") 0o755;
  let target =
    File_access.resolve (context_of tmp) "src/new.txt"
  in
  check "prospective absolute" (target.absolute = tmp ^ "/src/new.txt");
  check "prospective resource" (target.resource = "src/new.txt");
  let target = File_access.resolve (context_of tmp) "../outside.txt" in
  let root = Filename.dirname tmp in
  check "escape absolute" (target.absolute = root ^ "/outside.txt");
  check "escape resource" (target.resource = root ^ "/outside.txt");
  (match target.external_directory with
  | Some ext ->
      check "escape boundary directory" (ext.directory = root);
      check "escape boundary resource" (ext.resource = root ^ "/*")
  | None -> failwith "escape boundary missing");
  let active = tmp ^ "/packages/opencode" in
  Unix.mkdir (tmp ^ "/packages") 0o755;
  Unix.mkdir active 0o755;
  let target =
    File_access.resolve
      (context_of ~project:tmp active)
      "../../README.md"
  in
  check "worktree absolute" (target.absolute = tmp ^ "/README.md");
  check "worktree resource" (target.resource = "../../README.md");
  check "worktree internal" (target.external_directory = None);
  let target =
    File_access.resolve (context_of ~project:"/" tmp) "../outside.txt"
  in
  check "root sentinel external" (target.external_directory <> None);
  (* external symlink prospective + in-location symlink *)
  let outside = Filename.temp_file "ut-core10-out" "" in
  Sys.remove outside;
  Unix.mkdir outside 0o755;
  Unix.symlink outside (tmp ^ "/escape");
  let target =
    File_access.resolve (context_of tmp) "escape/new.txt"
  in
  check "symlink prospective absolute"
    (target.absolute = tmp ^ "/escape/new.txt");
  check "symlink prospective resource"
    (target.resource = tmp ^ "/escape/new.txt");
  (* audit S3: symlink escaping the project is external *)
  check "symlink prospective external" (target.external_directory <> None);
  Unix.mkdir (tmp ^ "/actual") 0o755;
  Unix.symlink (tmp ^ "/actual") (tmp ^ "/linked");
  let target =
    File_access.resolve (context_of tmp) "linked/new.txt"
  in
  check "linked absolute" (target.absolute = tmp ^ "/linked/new.txt");
  check "linked resource" (target.resource = "linked/new.txt");
  let target =
    File_access.resolve (context_of tmp) (tmp ^ "/new.txt")
  in
  check "absolute internal resource" (target.resource = "new.txt");
  check "absolute internal" (target.external_directory = None);
  let target =
    File_access.resolve (context_of tmp) (outside ^ "/new.txt")
  in
  check "absolute external resource"
    (target.resource = outside ^ "/new.txt");
  (match target.external_directory with
  | Some ext ->
      check "absolute external boundary" (ext.directory = outside);
      check "absolute external boundary resource"
        (ext.resource = outside ^ "/*")
  | None -> failwith "absolute external boundary missing");
  write (outside ^ "/existing.txt") "existing";
  let target =
    File_access.resolve (context_of tmp) (outside ^ "/existing.txt")
  in
  (match target.external_directory with
  | Some ext ->
      check "existing external boundary" (ext.directory = outside)
  | None -> failwith "existing external boundary missing");
  let target =
    File_access.resolve (context_of tmp) ~kind:File_access.File outside
  in
  (match target.external_directory with
  | Some ext ->
      check "explicit file kind boundary"
        (ext.directory = Filename.dirname outside)
  | None -> failwith "explicit file kind boundary missing");
  let nested = outside ^ "/new/nested/file.txt" in
  let target = File_access.resolve (context_of tmp) nested in
  (match target.external_directory with
  | Some ext ->
      check "prospective descendant parent"
        (ext.directory = Filename.dirname nested)
  | None -> failwith "prospective descendant boundary missing");
  Unix.mkdir (outside ^ "/.git") 0o755;
  Unix.mkdir (outside ^ "/src") 0o755;
  let target =
    File_access.resolve (context_of tmp) (outside ^ "/src")
  in
  (match target.external_directory with
  | Some ext ->
      check "repo boundary directory"
        (ext.directory = outside ^ "/src");
      check "repo save" (ext.save = Some (outside ^ "/*"))
  | None -> failwith "repo boundary missing");
  (* memory-driver case: probes answer for paths the host lacks *)
  let memory =
    {
      File_access.directory = "/project";
      project_directory = "/project";
      home = "/home/tester";
      environment_id = "local";
      type_following =
        (fun path ->
          if
            List.mem path
              [ "/remote/repo/src"; "/remote/repo/linked" ]
          then Some File_access.Directory
          else None);
      exists =
        (fun path -> path = "/remote/repo/.git");
      ready = true;
    }
  in
  List.iter
    (fun (path, directory) ->
      let target = File_access.resolve memory path in
      match target.external_directory with
      | Some ext ->
          check ("memory boundary " ^ path)
            (ext.directory = directory);
          check ("memory save " ^ path)
            (ext.save = Some "/remote/repo/*")
      | None -> failwith ("memory boundary missing " ^ path))
    [
      ("/remote/repo/src", "/remote/repo/src");
      ("/remote/repo/linked", "/remote/repo/linked");
      ("/remote/repo/src/new.txt", "/remote/repo/src");
    ];
  (* tilde expansion *)
  check "tilde alone"
    (File_access.resolve_path ~home:"/Users/aiden" "/project" "~"
    = "/Users/aiden");
  check "tilde slash"
    (File_access.resolve_path ~home:"/Users/aiden" "/project"
       "~/notes.md"
    = "/Users/aiden/notes.md");
  check "tilde draft not expanded"
    (File_access.resolve_path ~home:"/Users/aiden" "/project"
       "~draft.md"
    = "/project/~draft.md");
  check "tilde backslash posix"
    (File_access.resolve_path ~home:"/Users/aiden" "/project"
       "~\\notes.md"
    = "/project/~\\notes.md");
  List.iter
    (fun input ->
      check ("windows drive posix " ^ input)
        (File_access.resolve_path ~home:"/home/tester" "/project" input
        = File_access.normalize_absolute input))
    [
      "/c/Users/aiden/notes.md";
      "/C:/Users/aiden/notes.md";
      "/cygdrive/c/Users/aiden/notes.md";
      "/mnt/c/Users/aiden/notes.md";
    ];
  let home = Sys.getenv "HOME" in
  let target =
    File_access.resolve (context_of ~home tmp) "~/notes.md"
  in
  check "tilde external absolute" (target.absolute = home ^ "/notes.md");
  (match target.external_directory with
  | Some ext ->
      check "tilde external boundary" (ext.directory = home)
  | None -> failwith "tilde external boundary missing");
  let target =
    File_access.resolve (context_of ~project:home ~home home) "~/notes.md"
  in
  check "tilde in home resource" (target.resource = "notes.md");
  check "tilde in home internal" (target.external_directory = None);

  (* tool-model-policy.test.ts modelTools *)
  let sorted list = List.sort String.compare list in
  let policy ?model ~websearch ~full () =
    let result =
      Tool_model_policy.model_tools ?model ~websearch
        ~full_codemode:full ()
    in
    (sorted result.direct, sorted result.hidden)
  in
  let model id model_id = { Tool_model_policy.id; model_id } in
  List.iter
    (fun m ->
      check "gpt5 full policy"
        (policy ~model:m ~websearch:true ~full:true ()
        = ([], [ "edit"; "glob"; "grep"; "webfetch"; "write" ])))
    [ model "gpt-5" "gpt-5"; model "dep" "gpt-6" ];
  List.iter
    (fun m ->
      check "gpt4/oss full policy"
        (policy ~model:m ~websearch:true ~full:true ()
        = ([], [ "glob"; "grep"; "patch"; "webfetch" ])))
    [
      model "gpt-4.1" "gpt-4.1";
      model "openai/gpt-oss-120b" "openai/gpt-oss-120b";
      model "gpt-dep" "gpt-4o";
    ];
  List.iter
    (fun m ->
      check "non-gpt full policy"
        (policy ~model:m ~websearch:true ~full:true ()
        = ([], [ "glob"; "grep"; "patch"; "webfetch" ])))
    [
      model "custom-sonnet" "custom-sonnet";
      model "opus" "opus";
      model "deepseek-reasoner" "deepseek-reasoner";
      model "glm-5.3" "glm-5.3";
      model "gemini-4-neon" "gemini-4-neon";
    ];
  check "gpt5 not full"
    (policy ~model:(model "gpt-5" "gpt-5") ~websearch:true ~full:false
       ()
    = ([], [ "edit"; "write" ]));
  check "opus no websearch not full"
    (policy ~model:(model "opus" "opus") ~websearch:false ~full:false
       ()
    = ([], [ "patch"; "websearch" ]));
  check "absent model full websearch"
    (policy ~websearch:true ~full:true ()
    = ([], [ "glob"; "grep"; "webfetch" ]));
  check "absent model full no websearch"
    (policy ~websearch:false ~full:true ()
    = ([], [ "glob"; "grep"; "webfetch"; "websearch" ]));
  print_endline "test_ut_core10 ok"
