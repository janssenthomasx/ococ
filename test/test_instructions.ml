open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("test_instructions: " ^ name)

let write path text =
  let channel = open_out_bin path in
  output_string channel text;
  close_out channel

let mkdir path = try Unix.mkdir path 0o755 with Unix.Unix_error _ -> ()

let paths_of (files : Instructions.file list) =
  List.map (fun (f : Instructions.file) -> f.path) files

let () =
  let root = Filename.temp_file "instructions" "" in
  Sys.remove root;
  mkdir root;
  let home = root ^ "/home" in
  let config_dir = root ^ "/config" in
  let project = root ^ "/project" in
  let nested = project ^ "/src/deep" in
  List.iter mkdir
    [ home; config_dir; project; project ^ "/src"; nested; home ^ "/.claude" ];
  write (config_dir ^ "/AGENTS.md") "global rules";
  write (home ^ "/.claude/CLAUDE.md") "claude global";
  write (project ^ "/AGENTS.md") "project rules";
  write (project ^ "/CLAUDE.md") "project claude shadowed";
  write (project ^ "/src/CLAUDE.md") "src claude";
  write (nested ^ "/AGENTS.md") "deep rules";
  write (project ^ "/extra.md") "extra";
  mkdir (project ^ "/docs");
  write (project ^ "/docs/guide.md") "guide";
  let paths =
    {
      (Global_paths.of_env (fun _ -> None)) with
      Global_paths.home;
      config = config_dir;
    }
  in
  (* order: global, project nearest-to-farthest, configured; CLAUDE.md only
     where no AGENTS.md exists in that directory *)
  (match
     Instructions.load ~paths ~start:nested ~root:project
       ~configured:[ "extra.md"; "docs/*.md"; "https://example.com/rules.md" ]
       ~fetch_remote:(fun url ->
         if url = "https://example.com/rules.md" then Some "remote rules"
         else None)
       ()
   with
  | Error _ -> check "load ok" false
  | Ok files ->
      check "load order"
        (paths_of files
        = [
            config_dir ^ "/AGENTS.md";
            nested ^ "/AGENTS.md";
            project ^ "/src/CLAUDE.md";
            project ^ "/AGENTS.md";
            project ^ "/extra.md";
            project ^ "/docs/guide.md";
            "https://example.com/rules.md";
          ]);
      check "render"
        (Instructions.render [ List.hd files ]
        = "Instructions from: " ^ config_dir ^ "/AGENTS.md\nglobal rules"));
  (* global CLAUDE.md stands in when global AGENTS.md is missing *)
  Sys.remove (config_dir ^ "/AGENTS.md");
  (match Instructions.load ~paths ~start:project ~root:project () with
  | Ok files ->
      check "global claude fallback"
        (List.hd (paths_of files) = home ^ "/.claude/CLAUDE.md")
  | Error _ -> check "global claude fallback" false);
  (* claude disabled: no CLAUDE.md anywhere *)
  (match
     Instructions.load
       ~options:{ Instructions.default_options with claude = false }
       ~paths ~start:nested ~root:project ()
   with
  | Ok files ->
      check "claude disabled"
        (paths_of files = [ nested ^ "/AGENTS.md"; project ^ "/AGENTS.md" ])
  | Error _ -> check "claude disabled" false);
  (* render_update wording *)
  let before = [ { Instructions.path = "/a/AGENTS.md"; content = "one" } ] in
  let after =
    [
      { Instructions.path = "/a/AGENTS.md"; content = "two" };
      { Instructions.path = "/b/AGENTS.md"; content = "new" };
    ]
  in
  (match Instructions.render_update before after with
  | Some text ->
      check "render_update added"
        (String.length text > 0
        && Instructions.render_update after [] = Some "The instructions from /a/AGENTS.md no longer apply.\n\nThe instructions from /b/AGENTS.md no longer apply.")
  | None -> check "render_update" false);
  check "render_update none" (Instructions.render_update before before = None);
  (* --- skills --- *)
  let skills_root = project ^ "/.opencode/skills" in
  List.iter mkdir
    [
      project ^ "/.opencode";
      skills_root;
      skills_root ^ "/alpha";
      skills_root ^ "/alpha/references";
      skills_root ^ "/beta";
      skills_root ^ "/.hidden";
      skills_root ^ "/node_modules";
      skills_root ^ "/node_modules/gamma";
    ];
  write (skills_root ^ "/alpha/SKILL.md")
    "---\nname: Alpha Skill\ndescription: Does alpha things\n---\nAlpha body.\n";
  write (skills_root ^ "/alpha/references/FORMS.md") "forms";
  write (skills_root ^ "/beta/SKILL.md")
    "---\ndescription: Beta things\ndisable-model-invocation: true\n---\nBeta body.\n";
  write (skills_root ^ "/loose.md")
    "---\ndescription: Loose skill\nmetadata:\n  opencode/autoinvoke: false\n---\nLoose body.\n";
  write (skills_root ^ "/.hidden/SKILL.md") "---\ndescription: hidden\n---\nx";
  write (skills_root ^ "/node_modules/gamma/SKILL.md")
    "---\ndescription: gamma\n---\nx";
  let skills = Instructions.load_skill_directory skills_root in
  check "skill ids"
    (List.map (fun s -> s.Instructions.id) skills = [ "alpha"; "beta"; "loose" ]);
  let alpha = List.nth skills 0 in
  check "skill name" (alpha.name = "Alpha Skill");
  check "skill description" (alpha.description = Some "Does alpha things");
  check "skill content" (alpha.content = "Alpha body.\n");
  let beta = List.nth skills 1 in
  check "beta name defaults to id" (beta.name = "beta");
  check "beta autoinvoke off" (beta.autoinvoke = Some false);
  let loose = List.nth skills 2 in
  check "loose autoinvoke metadata" (loose.autoinvoke = Some false);
  (* guidance lists only described, autoinvokable skills, sorted by id *)
  let guidance = Instructions.render_guidance skills in
  check "guidance alpha"
    (let needle = "<id>alpha</id>" in
     let rec contains index =
       index + String.length needle <= String.length guidance
       && (String.sub guidance index (String.length needle) = needle
          || contains (index + 1))
     in
     contains 0);
  check "guidance excludes beta"
    (not
       (let needle = "<id>beta</id>" in
        let rec contains index =
          index + String.length needle <= String.length guidance
          && (String.sub guidance index (String.length needle) = needle
             || contains (index + 1))
        in
        contains 0));
  check "guidance empty"
    (Instructions.render_guidance []
    = "Skills provide specialized instructions and workflows for specific tasks.\n\
       Use the skill tool to load a skill when a task matches its description.\n\
       The user may also invoke a skill directly. When that happens, its instructions appear in the conversation as a <skill_content> block, the same shape the skill tool returns. A skill that is already present this way does not need to be invoked again.\n\
       No skills are currently available.");
  (* sources resolution *)
  let sources =
    Instructions.resolve_sources
      ~config_directories:[ project ^ "/.opencode" ]
      ~configured:[ "~/my-skills"; "local/skills"; "https://example.com/skills" ]
      ~home ~location:project
  in
  check "source keys"
    (List.map Instructions.source_key sources
    = [
        "directory:" ^ project ^ "/.opencode/skill";
        "directory:" ^ project ^ "/.opencode/skills";
        "directory:" ^ home ^ "/my-skills";
        "directory:" ^ project ^ "/local/skills";
        "url:https://example.com/skills";
      ]);
  (* skill tool shape *)
  check "tool identity"
    (Instructions.tool_name = "skill"
    && Instructions.tool_id = "opencode.tool.skill"
    && not Instructions.tool_codemode);
  (match
     Instructions.execute_tool ~skills
       ~authorize:(fun ~action ~resources ~save ->
         check "tool permission"
           (action = "skill" && resources = [ "alpha" ] && save = [ "alpha" ]);
         Ok ())
       "alpha"
   with
  | Error message -> check ("tool ok: " ^ message) false
  | Ok output ->
      check "tool directory" (output.directory = skills_root ^ "/alpha");
      check "tool metadata" (output.metadata_name = "Alpha Skill");
      check "tool content head"
        (String.sub output.content 0 30 = "<skill_content name=\"Alpha Ski"));
  (match
     Instructions.execute_tool ~skills ~authorize:(fun ~action:_ ~resources:_ ~save:_ -> Ok ()) "nope"
   with
  | Error message -> check "tool missing" (message = "Unable to load skill nope")
  | Ok _ -> check "tool missing" false);
  (* frontmatter rejection and address parsing *)
  (match
     Instructions.parse_skill_file ~directory:skills_root
       ~filepath:(skills_root ^ "/x/SKILL.md")
       "---\nname: 42\n---\nbody"
   with
  | Instructions.Skipped_frontmatter -> ()
  | _ -> check "frontmatter type" false);
  (match Instructions.parse_address "skill://alpha/references/FORMS.md" with
  | Some address ->
      check "address"
        (address.address_id = "alpha"
        && address.file = Some "references/FORMS.md"
        && address.address_uri = "skill://alpha/references/FORMS.md")
  | None -> check "address" false);
  check "address unsafe" (Instructions.parse_address "skill://alpha/../etc" = None);
  print_endline "test_instructions ok"
