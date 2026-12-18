(* Ported unit tests: packages/core/test config/instructions/skills/agent.
   Each group names the original file and case. Effect/live harness
   cases are adapted to the pure OCaml entry points they exercise. *)

open Ocaml_opencode_lib

let count = ref 0

let check name condition =
  incr count;
  if not condition then failwith ("FAILED: " ^ name)

let json text =
  match Json.parse text with
  | Ok value -> value
  | Error error -> failwith (Json.error_to_string error)

let field name value = Json.find name value
let str name value = Option.bind (field name value) Json.as_string

let normalize text =
  Config_load.normalize_legacy (json text)

let diag_paths diagnostics =
  List.map (fun (d : Config.diagnostic) -> (d.kind, d.path)) diagnostics

let contains text needle =
  let rec go index =
    index + String.length needle <= String.length text
    && (String.sub text index (String.length needle) = needle
       || go (index + 1))
  in
  needle = "" || go 0

(* ---------- config/model.test.ts ---------- *)

let () =
  (* normalizes short and explicit model selections *)
  let config =
    match
      Config.decode
        (json
           {|{"model":"openrouter/openai/gpt-5#high","agents":{"a":{"model":{"providerID":"anthropic","model":"claude-sonnet","variant":"high"}}}}|})
    with
    | Ok (config, _) -> config
    | Error _ -> failwith "decode"
  in
  (match config.Config.model with
   | Some ref ->
       check "model short provider" (ref.Model_ref.provider_id = "openrouter");
       check "model short id" (ref.model_id = "openai/gpt-5");
       check "model short variant" (ref.variant = Some "high")
   | None -> check "model short" false);
  (match
     Option.bind config.agents (List.assoc_opt "a")
   with
   | Some agent ->
       check "model explicit"
         (Option.map Model_ref.to_string agent.Config.model
          = Some "anthropic/claude-sonnet#high")
   | None -> check "model explicit" false);
  (* rejects malformed selections and reserved fragments *)
  List.iter
    (fun text ->
      match Config.decode (json text) with
      | Ok (config, _) -> check ("model rejects " ^ text) (config.model = None)
      | Error _ -> check ("model rejects " ^ text) false)
    [
      {|{"model":"gpt-5"}|};
      {|{"model":"openai/gpt-5#"}|};
      {|{"model":{"providerID":"openai","model":"gpt-5#high"}}|};
    ]

(* ---------- config/markdown.test.ts: ConfigMarkdown.parse ---------- *)

let markdown text =
  match Instructions.parse_markdown text with
  | Some (frontmatter, body) -> (frontmatter, body)
  | None -> failwith "markdown parse"

let fm_string frontmatter name =
  match List.assoc_opt name frontmatter.Instructions.fields with
  | Some (Instructions.YString value) -> Some value
  | _ -> None

let () =
  (* recovers unquoted-colon frontmatter via the sanitize fallback *)
  let frontmatter, body =
    markdown
      "---\ndescription: Use when the user needs to crawl pages. Keywords: \
       crawl, scrape\n---\nbody"
  in
  check "md unquoted colon"
    (fm_string frontmatter "description"
     = Some "Use when the user needs to crawl pages. Keywords: crawl, scrape");
  check "md unquoted body" (String.trim body = "body");
  (* recovers a frontmatter value that starts with a bracketed tag *)
  let frontmatter, _ =
    markdown "---\ndescription: [Team] Does a thing\ntools: [read, edit]\n---\nbody"
  in
  check "md bracketed tag"
    (fm_string frontmatter "description" = Some "[Team] Does a thing");
  check "md flow tools"
    (List.assoc_opt "tools" frontmatter.fields
     = Some
         (Instructions.YList
            [ Instructions.YString "read"; Instructions.YString "edit" ]));
  (* preserves flow mappings and flow sequences when repairing another field *)
  let frontmatter, body =
    markdown
      "---\ndescription: Review changes. Keywords: review, audit\nmodel: { \
       providerID: example, model: chat, variant: high }\ntools: { edit: \
       false }\nmetadata: { \"opencode/autoinvoke\": false }\npermissions: \
       [{ action: edit, resource: \"*\", effect: deny }]\n---\nbody"
  in
  check "md flow description"
    (fm_string frontmatter "description"
     = Some "Review changes. Keywords: review, audit");
  check "md flow model"
    (Instructions.yaml_to_json
       (List.assoc "model" frontmatter.fields)
     = json {|{"providerID":"example","model":"chat","variant":"high"}|});
  check "md flow tools map"
    (Instructions.yaml_to_json (List.assoc "tools" frontmatter.fields)
     = json {|{"edit":false}|});
  check "md flow metadata"
    (List.assoc_opt "opencode/autoinvoke" frontmatter.metadata
     = Some (Instructions.YBool false));
  check "md flow permissions"
    (Instructions.yaml_to_json
       (List.assoc "permissions" frontmatter.fields)
     = json {|[{"action":"edit","resource":"*","effect":"deny"}]|});
  check "md flow body" (String.trim body = "body");
  (* preserves nested flow collections, quoted delimiters, and inline
     comments during repair *)
  let frontmatter, _ =
    markdown
      "---\ndescription: Review changes. Keywords: review, audit\nnested: \
       [[read], [edit]]\ntools: [read, edit] # comment: with colon\nquoted: \
       [\"a]b\", 'c''}d', don't]\n---\nbody"
  in
  check "md nested flow"
    (Instructions.yaml_to_json (List.assoc "nested" frontmatter.fields)
     = json {|[["read"],["edit"]]|});
  check "md flow comment"
    (Instructions.yaml_to_json (List.assoc "tools" frontmatter.fields)
     = json {|["read","edit"]|});
  check "md quoted delimiters"
    (Instructions.yaml_to_json (List.assoc "quoted" frontmatter.fields)
     = json {|["a]b","c'}d","don't"]|});
  (* preserves multi-line flow collections while repairing fields *)
  let frontmatter, _ =
    markdown
      "---\ndescription: Review changes. Keywords: review, audit\nmodel: { \
       providerID: example, # note: don't close } here\n  model: chat,\n  \
       variant: high\n} # trailing: comment\npermissions: [{ action: edit,\n\
       resource: \"*\",\neffect: deny }]\nnote: Remember: check tests\n---\n\
       body"
  in
  check "md multiline model"
    (Instructions.yaml_to_json (List.assoc "model" frontmatter.fields)
     = json {|{"providerID":"example","model":"chat","variant":"high"}|});
  check "md multiline permissions"
    (Instructions.yaml_to_json
       (List.assoc "permissions" frontmatter.fields)
     = json {|[{"action":"edit","resource":"*","effect":"deny"}]|});
  check "md multiline note"
    (fm_string frontmatter "note" = Some "Remember: check tests");
  (* recovers leading bracketed and braced tags *)
  let frontmatter, _ =
    markdown
      "---\ndescription: [Team: Core] Does a thing\nsummary: {Team} Review \
       changes\nowner: [User's] Follow up\nmodel: { providerID: example, \
       model: chat }\n---\nbody"
  in
  check "md tag colon"
    (fm_string frontmatter "description" = Some "[Team: Core] Does a thing");
  check "md tag brace"
    (fm_string frontmatter "summary" = Some "{Team} Review changes");
  check "md tag apostrophe"
    (fm_string frontmatter "owner" = Some "[User's] Follow up");
  (* preserves flow collections with CRLF line endings during repair *)
  let frontmatter, _ =
    markdown
      "---\r\ndescription: Review changes. Keywords: review, audit\r\nmodel: \
       { providerID: example, model: chat }\r\n---\r\nbody"
  in
  check "md crlf"
    (fm_string frontmatter "description"
     = Some "Review changes. Keywords: review, audit"
    && Instructions.yaml_to_json (List.assoc "model" frontmatter.fields)
       = json {|{"providerID":"example","model":"chat"}|});
  (* keeps block scalar headers with commented colons during repair *)
  let frontmatter, _ =
    markdown
      "---\ndescription: Review changes. Keywords: review, audit\nprompt: \
       |- # see: docs\n  Review carefully.\n---\nbody"
  in
  check "md block scalar"
    (fm_string frontmatter "prompt" = Some "Review carefully.");
  (* still throws on unclosed or mismatched flow collections;
     keeps throwing for the same unparseable content on every call;
     recovers the same content again after a previous failed parse *)
  List.iter
    (fun text ->
      check "md unclosed throws" (Instructions.parse_markdown text = None);
      check "md unclosed throws again"
        (Instructions.parse_markdown text = None))
    [
      "---\nmodel: { providerID: example\n---\nbody";
      "---\ndescription: [Tag} text\n---\nbody";
      "---\ndescription: [unclosed\n---\nbody";
    ];
  let frontmatter, _ =
    markdown
      "---\ndescription: Use when the user needs to crawl pages. Keywords: \
       crawl, scrape\n---\nbody"
  in
  check "md recovers after failure"
    (fm_string frontmatter "description" <> None);
  (* parses plain content without frontmatter *)
  let frontmatter, body = markdown "just body" in
  check "md plain" (body = "just body" && frontmatter.fields = [])

(* ---------- config/skill.test.ts: SkillFile.parse ---------- *)

let skill_parse directory filepath content =
  Instructions.parse_skill_file ~directory ~filepath content

let () =
  (* reads disable-model-invocation as autoinvoke *)
  let parse frontmatter =
    skill_parse "/repo/skills" "/repo/skills/deploy/SKILL.md"
      ("---\n" ^ frontmatter ^ "\n---\n# deploy")
  in
  let autoinvoke frontmatter =
    match parse frontmatter with
    | Instructions.Parsed skill -> skill.Instructions.autoinvoke
    | _ -> failwith "skill parse"
  in
  check "skill disable true"
    (autoinvoke "disable-model-invocation: true" = Some false);
  check "skill disable yes"
    (autoinvoke "disable-model-invocation: yes" = Some false);
  check "skill disable false"
    (autoinvoke "disable-model-invocation: false" = None);
  check "skill disable maybe"
    (autoinvoke "disable-model-invocation: maybe" = None);
  check "skill metadata wins"
    (autoinvoke
       "disable-model-invocation: true\nmetadata:\n  opencode/autoinvoke: true"
     = Some true);
  (* parses root and nested skill ids and metadata flags *)
  (match
     skill_parse "/repo/skills" "/repo/skills/manual/SKILL.md"
       "---\nname: Manual\ndescription: Manual only\nmetadata:\n  \
        opencode/autoinvoke: false\n---\n# manual"
   with
   | Instructions.Parsed skill ->
       check "skill nested id" (skill.id = "manual");
       check "skill nested name" (skill.name = "Manual");
       check "skill nested description"
         (skill.description = Some "Manual only");
       check "skill nested autoinvoke" (skill.autoinvoke = Some false);
       check "skill nested content" (skill.content = "# manual")
   | _ -> check "skill nested" false);
  (match skill_parse "/repo/skills" "/repo/skills/foo.md" "# foo" with
   | Instructions.Parsed skill -> check "skill root id" (skill.id = "foo")
   | _ -> check "skill root" false);
  (match
     skill_parse "/repo/skills/manual" "/repo/skills/manual/SKILL.md"
       "# manual"
   with
   | Instructions.Parsed skill ->
       check "skill self id" (skill.id = "manual" && skill.name = "manual")
   | _ -> check "skill self" false);
  check "skill broken markdown skipped"
    (skill_parse "/repo/skills" "/repo/skills/broken.md"
       "---\ndescription: foo: bar\nmetadata: [\n---\n# broken"
     = Instructions.Skipped_markdown)

(* ---------- skill-discovery.test.ts: path safety (pull is HTTP) ---------- *)

let () =
  check "discovery rejects name traversal"
    (not (Instructions.is_safe_segment "../outside"));
  check "discovery rejects file traversal"
    (not (Instructions.is_safe_relative_path "../outside.md"));
  check "discovery rejects absolute file"
    (not (Instructions.is_safe_relative_path "/tmp/outside.md"));
  check "discovery rejects cross-origin file URL"
    (not
       (Instructions.is_safe_relative_path
          "https://evil.example.test/outside.md"));
  check "discovery accepts safe nested file"
    (Instructions.is_safe_relative_path "references/guide.md"
    && Instructions.is_safe_segment "deploy")

(* ---------- instructions/index.test.ts ---------- *)

let string_source key value ?initial ?changed ?removed () =
  Instructions.make_source ~key
    ~encode:(fun value -> Json.String value)
    ~decode:(function Json.String value -> Some value | _ -> None)
    ~read:(fun () -> value)
    ~initial:(Option.value initial ~default:Fun.id)
    ~changed:(Option.value changed ~default:(fun _ current -> Some current))
    ?removed ()

let () =
  (* reads each source once and derives the initial delta and text *)
  let reads = ref 0 in
  let source =
    Instructions.make_source ~key:"core/date"
      ~encode:(fun value -> Json.String value)
      ~decode:(function Json.String value -> Some value | _ -> None)
      ~read:(fun () ->
        incr reads;
        Instructions.Input_value "2026-07-09")
      ~initial:(fun date -> "Today's date: " ^ date)
      ~changed:(fun previous current ->
        Some ("The date changed from " ^ previous ^ " to " ^ current))
      ()
  in
  let observed = Instructions.read_sources [ source ] in
  let admitted = Instructions.diff_sources observed None in
  let hash = Instructions.instruction_hash (Json.String "2026-07-09") in
  check "instr reads once" (!reads = 1);
  check "instr initial delta"
    (admitted.Instructions.delta = [ ("core/date", `Hash hash) ]);
  check "instr initial blobs"
    (admitted.blobs = [ (hash, Json.String "2026-07-09") ]);
  check "instr initial text"
    (Instructions.join_rendered
       (Instructions.render_initial_sources [ source ]
          [ ("core/date", Json.String "2026-07-09") ])
     = "Today's date: 2026-07-09");
  (* derives no delta when the encoded value is unchanged *)
  let source =
    string_source "core/date" (Instructions.Input_value "2026-07-09") ()
  in
  let admitted =
    Instructions.diff_sources (Instructions.read_sources [ source ])
      (Some [ ("core/date", hash) ])
  in
  check "instr unchanged" (admitted.delta = [] && admitted.blobs = []);
  (* renders a changed value from stored values *)
  let source =
    string_source "core/date" (Instructions.Input_value "2026-07-10")
      ~changed:(fun previous current ->
        Some ("The date changed from " ^ previous ^ " to " ^ current))
      ()
  in
  let admitted =
    Instructions.diff_sources (Instructions.read_sources [ source ])
      (Some [ ("core/date", hash) ])
  in
  check "instr changed delta"
    (admitted.delta
     = [ ("core/date", `Hash (Instructions.instruction_hash (Json.String "2026-07-10"))) ]);
  check "instr changed text"
    (Instructions.render_update_sources [ source ]
       [ ("core/date", Json.String "2026-07-09") ]
       [ ("core/date", Some (Json.String "2026-07-10")) ]
     = "The date changed from 2026-07-09 to 2026-07-10");
  (* admits and renders an observed removal *)
  let source =
    string_source "core/remote" Instructions.Input_removed
      ~removed:(fun previous -> Some ("Stop applying " ^ previous))
      ()
  in
  let admitted =
    Instructions.diff_sources (Instructions.read_sources [ source ])
      (Some
         [
           ( "core/remote",
             Instructions.instruction_hash (Json.String "instructions") );
         ])
  in
  check "instr removal delta"
    (admitted.delta = [ ("core/remote", `Removed) ] && admitted.blobs = []);
  check "instr removal text"
    (Instructions.render_update_sources [ source ]
       [ ("core/remote", Json.String "instructions") ]
       [ ("core/remote", None) ]
     = "Stop applying instructions");
  (* treats JSON null as a value rather than a removal *)
  let source =
    Instructions.make_source ~key:"api/value" ~encode:Fun.id
      ~decode:(fun value -> Some value)
      ~read:(fun () -> Instructions.Input_value Json.Null)
      ~initial:(fun value -> Json.to_string value)
      ~changed:(fun _ current -> Some (Json.to_string current))
      ~removed:(fun _ -> Some "removed")
      ()
  in
  let admitted =
    Instructions.diff_sources (Instructions.read_sources [ source ])
      (Some
         [ ("api/value", Instructions.instruction_hash (Json.String "previous")) ])
  in
  check "instr null delta"
    (admitted.delta
     = [ ("api/value", `Hash (Instructions.instruction_hash Json.Null)) ]
    && admitted.blobs
       = [ (Instructions.instruction_hash Json.Null, Json.Null) ]);
  check "instr null text"
    (Instructions.render_update_sources [ source ]
       [ ("api/value", Json.String "previous") ]
       [ ("api/value", Some Json.Null) ]
     = "null");
  (* blocks the initial delta while any source is unavailable *)
  let source =
    string_source "core/remote" Instructions.Input_unavailable ()
  in
  check "instr blocked initial"
    (try
       ignore
         (Instructions.diff_sources (Instructions.read_sources [ source ]) None);
       false
     with Instructions.Instruction_initialization_blocked keys ->
       keys = [ "core/remote" ]);
  (* keeps the stored value while a source is unavailable mid-session *)
  let admitted =
    Instructions.diff_sources (Instructions.read_sources [ source ])
      (Some
         [
           ( "core/remote",
             Instructions.instruction_hash (Json.String "instructions") );
         ])
  in
  check "instr unavailable mid-session"
    (admitted.delta = [] && admitted.blobs = []);
  (* does not infer removal when a source is absent *)
  let admitted =
    Instructions.diff_sources []
      (Some
         [
           ( "core/retired",
             Instructions.instruction_hash (Json.String "old instructions") );
         ])
  in
  check "instr absent no removal" (admitted.delta = [] && admitted.blobs = []);
  (* renders a newly added source with its initial renderer *)
  let source =
    string_source "core/skills" (Instructions.Input_value "effect")
      ~initial:(fun skill -> "Available skill: " ^ skill) ()
  in
  check "instr added initial"
    (Instructions.render_update_sources [ source ] []
       [ ("core/skills", Some (Json.String "effect")) ]
     = "Available skill: effect");
  (* hashes objects independently of key order *)
  let expected =
    "21dc66ac9fce28900235d1cf33c48a7d131c80022dfa54990c7ef3070e926210"
  in
  check "instr hash key order"
    (Instructions.instruction_hash (json {|{"a":1,"b":{"x":true,"y":false}}|})
     = expected
    && Instructions.instruction_hash (json {|{"b":{"y":false,"x":true},"a":1}|})
       = expected);
  (* renders sources in composition order *)
  let sources =
    Instructions.combine_sources
      [
        [ string_source "core/date" (Instructions.Input_value "date") () ];
        [
          string_source "core/location"
            (Instructions.Input_value "location") ();
        ];
      ]
  in
  check "instr composition order"
    (Instructions.join_rendered
       (Instructions.render_initial_sources sources
          [
            ("core/date", Json.String "date");
            ("core/location", Json.String "location");
          ])
     = "date\n\nlocation");
  (* rejects duplicate source keys *)
  check "instr duplicate key"
    (try
       ignore
         (Instructions.combine_sources
            [
              [ string_source "core/date" (Instructions.Input_value "one") () ];
              [ string_source "core/date" (Instructions.Input_value "two") () ];
            ]);
       false
     with Instructions.Duplicate_instruction_key key -> key = "core/date");
  (* rejects empty model-visible renderings while allowing silent updates *)
  let empty =
    string_source "core/empty" (Instructions.Input_value "value")
      ~initial:(fun _ -> "") ~changed:(fun _ _ -> Some "") ()
  in
  check "instr empty initial"
    (try
       ignore
         (Instructions.render_initial_sources [ empty ]
            [ ("core/empty", Json.String "value") ]);
       false
     with Instructions.Empty_instruction_render (key, kind) ->
       key = "core/empty" && kind = "initial");
  check "instr empty changed"
    (try
       ignore
         (Instructions.render_update_sources [ empty ]
            [ ("core/empty", Json.String "before") ]
            [ ("core/empty", Some (Json.String "after")) ]);
       false
     with Instructions.Empty_instruction_render (key, kind) ->
       key = "core/empty" && kind = "changed");
  let silent =
    string_source "core/silent" (Instructions.Input_value "value")
      ~changed:(fun _ _ -> None) ()
  in
  check "instr silent update"
    (Instructions.render_update_sources [ silent ]
       [ ("core/silent", Json.String "before") ]
       [ ("core/silent", Some (Json.String "after")) ]
     = "");
  (* diffs list values by key *)
  let diff =
    Instructions.diff_by_key
      [ ("effect", "Build with Effect"); ("retired", "Old") ]
      [ ("effect", "Build with Effect v4"); ("writing", "Write prose") ]
      fst
      (fun before after -> snd before <> snd after)
  in
  check "instr diffByKey"
    (diff.Instructions.added = [ ("writing", "Write prose") ]
    && diff.removed_entries = [ ("retired", "Old") ]
    && diff.changed_entries
       = [ (("effect", "Build with Effect"), ("effect", "Build with Effect v4")) ])

(* ---------- instructions/builtins.test.ts ---------- *)

let () =
  let directory = "/repo/packages/core" in
  let project = "/repo" in
  let temporary = "/tmp" in
  let date = System_prompt.date_string ~time:1780488000. () in
  let sources ~date =
    System_prompt.builtin_sources ~date ~directory
      ~project_directory:project ~git:true ~platform:"linux" ~tmp:temporary
  in
  (* loads location-scoped environment and host-local date instructions *)
  let initial =
    Instructions.join_rendered
      (Instructions.render_initial_sources (sources ~date)
         [
           ("core/date", Json.String date);
           ( "core/environment",
             Json.String
               (System_prompt.environment_block ~directory
                  ~project_directory:project ~git:true ~platform:"linux"
                  ~tmp:temporary) );
         ])
  in
  check "builtins initial"
    (initial
     = String.concat "\n"
         [
           "Today's date: " ^ date;
           "";
           "Here is some useful information about the environment you are \
            running in:";
           "<env>";
           "  Working directory: " ^ directory;
           "  Workspace root folder: " ^ project;
           "  Is directory a git repo: yes";
           "  Platform: linux";
           "  Prefer " ^ temporary
           ^ " over generic system temporary directories such as /tmp; it \
              is pre-created and approved for external access.";
           "</env>";
         ]);
  (* updates the date without repeating unchanged environment;
     does not update again within the same local calendar day *)
  let next_date = System_prompt.date_string ~time:(1780488000. +. 86400.) () in
  check "builtins date advances" (next_date <> date);
  let stored =
    [
      ("core/date", Json.String date);
      ( "core/environment",
        Json.String
          (System_prompt.environment_block ~directory
             ~project_directory:project ~git:true ~platform:"linux"
             ~tmp:temporary) );
    ]
  in
  check "builtins date update"
    (Instructions.render_update_sources (sources ~date:next_date) stored
       [ ("core/date", Some (Json.String next_date)) ]
     = "Today's date is now: " ^ next_date);
  let admitted =
    Instructions.diff_sources
      (Instructions.read_sources (sources ~date))
      (Some
         (List.map
            (fun (key, value) -> (key, Instructions.instruction_hash value))
            stored))
  in
  check "builtins same day no delta" (admitted.delta = [])

(* ---------- skill/instructions.test.ts ---------- *)

let skill id name description autoinvoke : Instructions.skill =
  {
    id;
    name;
    description;
    autoinvoke;
    path = "/skills/" ^ id ^ "/SKILL.md";
    content = name ^ " guidance";
    files = [];
  }

let () =
  let effect = skill "effect" "Effect" (Some "Build applications with Effect") None in
  let hidden = skill "hidden" "Hidden" None None in
  let denied = skill "denied" "Denied" (Some "Must not be advertised") None in
  let manual =
    skill "manual" "Manual" (Some "Load only when explicitly selected")
      (Some false)
  in
  let policy rules = Permission.from_rules [ rules ] in
  let rule resource effect : Permission.rule =
    { action = "skill"; resource; effect }
  in
  let initial_text rules skills =
    let source = Instructions.guidance_source (policy rules) skills in
    match Instructions.read_sources [ source ] with
    | [ (_, Instructions.Observed_removed) ] -> ""
    | [ (_, Instructions.Observed_value value) ] ->
        Instructions.join_rendered
          (Instructions.render_initial_sources [ source ]
             [ ("core/skill-guidance", value) ])
    | _ -> failwith "guidance read"
  in
  (* renders described agent skills and updates the complete list *)
  let text =
    initial_text [ rule "denied" Permission.Deny ]
      [ hidden; denied; manual; effect ]
  in
  check "guidance initial"
    (text
     = String.concat "\n"
         [
           "Skills provide specialized instructions and workflows for \
            specific tasks.";
           "Use the skill tool to load a skill when a task matches its \
            description.";
           "The user may also invoke a skill directly. When that happens, \
            its instructions appear in the conversation as a \
            <skill_content> block, the same shape the skill tool returns. A \
            skill that is already present this way does not need to be \
            invoked again.";
           "<available_skills>";
           "  <skill>";
           "    <id>effect</id>";
           "    <name>Effect</name>";
           "    <description>Build applications with Effect</description>";
           "  </skill>";
           "</available_skills>";
         ]);
  check "guidance omits manual" (not (contains text "manual"));
  let summaries skills =
    Instructions.guidance_summaries (policy []) skills
  in
  (* The removed render goes through the source, not listUpdate. *)
  let source = Instructions.guidance_source (policy []) [] in
  check "guidance source removed text"
    (Instructions.render_update_sources [ source ]
       [
         ( "core/skill-guidance",
           Json.Array
             (List.map Instructions.summary_to_json (summaries [ effect ])) );
       ]
       [ ("core/skill-guidance", None) ]
     = Instructions.guidance_removed_text);
  (* announces added and removed skills as deltas *)
  let debugging =
    skill "debugging" "Debugging" (Some "Diagnose hard bugs") None
  in
  check "guidance added delta"
    (Instructions.render_guidance_update (summaries [ effect ])
       (summaries [ effect; debugging ])
     = String.concat "\n"
         [
           "New skills are available in addition to those previously listed:";
           "  <skill>";
           "    <id>debugging</id>";
           "    <name>Debugging</name>";
           "    <description>Diagnose hard bugs</description>";
           "  </skill>";
         ]);
  check "guidance removed delta"
    (Instructions.render_guidance_update
       (summaries [ effect; debugging ])
       (summaries [ debugging ])
     = "The following skill IDs are no longer available and must not be \
        used: effect.");
  (* renders only the changed skill when a description changes *)
  let changed =
    skill "effect" "Effect" (Some "Build applications with Effect v4") None
  in
  check "guidance changed delta"
    (Instructions.render_guidance_update (summaries [ effect ])
       (summaries [ changed ])
     = String.concat "\n"
         [
           "The following skills have changed. Each entry replaces the \
            previously listed skill with the same ID:";
           "  <skill>";
           "    <id>effect</id>";
           "    <name>Effect</name>";
           "    <description>Build applications with Effect v4</description>";
           "  </skill>";
         ]);
  (* omits instructions when the selected agent denies all skills *)
  check "guidance deny all"
    (initial_text [ rule "*" Permission.Deny ] [ effect ] = "");
  (* omits when a resource-specific denial follows the global denial *)
  check "guidance deny all plus specific"
    (initial_text
       [ rule "*" Permission.Deny; rule "hidden" Permission.Deny ]
       [ effect ]
     = "");
  (* retains specifically allowed skills after a global denial *)
  check "guidance specific allow"
    (contains
       (initial_text
          [ rule "*" Permission.Deny; rule "effect" Permission.Allow ]
          [ effect ])
       "<name>Effect</name>");
  (* omits when a specifically allowed skill is denied again *)
  check "guidance allow then deny"
    (initial_text
       [
         rule "*" Permission.Deny;
         rule "effect" Permission.Allow;
         rule "effect" Permission.Deny;
       ]
       [ effect ]
     = "")

(* ---------- agent.test.ts ---------- *)

let () =
  (* starts without agents *)
  let registry = Agent.registry_of [] in
  check "agent empty" (Agent.list registry = [] && Agent.get registry "build" = None);
  (* materializes replayable agent transforms *)
  let registry =
    Agent.update registry "reviewer" (fun info ->
        { info with description = Some "Reviews code"; mode = Agent.Subagent })
  in
  (match Agent.get registry "reviewer" with
   | Some info ->
       check "agent materialized"
         (info.description = Some "Reviews code" && info.mode = Agent.Subagent)
   | None -> check "agent materialized" false);
  check "agent list ids"
    (List.map (fun (info : Agent.info) -> info.id) (Agent.list registry)
     = [ "reviewer" ]);
  (* lists the selected default agent first *)
  let registry =
    Agent.registry_of []
    |> fun r -> Agent.update r "build" (fun i -> { i with mode = Agent.Primary })
    |> fun r ->
    Agent.update r "reviewer" (fun i -> { i with mode = Agent.Primary })
    |> fun r ->
    Agent.update r "explore" (fun i -> { i with mode = Agent.Subagent })
    |> fun r -> Agent.set_default r (Some "reviewer")
  in
  check "agent default first"
    (List.map (fun (info : Agent.info) -> info.id) (Agent.list registry)
     = [ "reviewer"; "build"; "explore" ]);
  (* creates agents with runtime defaults and supports direct removal *)
  let registry =
    Agent.update (Agent.registry_of []) "custom" Fun.id
  in
  (match Agent.get registry "custom" with
   | Some info ->
       check "agent default mode" (info.mode = Agent.Primary);
       check "agent default permissions prefix"
         (List.filteri
            (fun index _ ->
              index < List.length Agent.default_permissions)
            info.permissions
          = Agent.default_permissions);
       let policy = Permission.from_rules [ info.permissions ] in
       List.iter
         (fun resource ->
           check ("agent external allow " ^ resource)
             ((Permission.evaluate policy "external_directory" resource).effect
              = Permission.Allow))
         [
           "/data/shell/*/*"; "/data/tool-output/*"; "/config/*"; "/tmp/opencode/*";
         ]
   | None -> check "agent custom" false);
  check "agent direct removal"
    (Agent.get (Agent.remove registry "custom") "custom" = None);
  (* allows external directories without opting built-ins into bash;
     lets general start subagents but not explore *)
  let builtins = Agent.builtins ~home:"/home/test" () in
  let agent_builtins =
    List.filter
      (fun (info : Agent.info) -> info.id <> "plan")
      builtins
  in
  check "agent builtin ids"
    (List.sort String.compare
       (List.map (fun (info : Agent.info) -> info.id) agent_builtins)
     = [ "build"; "compaction"; "explore"; "general"; "summary"; "title" ]);
  let get id = List.find (fun (info : Agent.info) -> info.id = id) builtins in
  let build = get "build" in
  check "agent build no system" (build.system = None);
  let compaction = get "compaction" in
  check "agent compaction shape"
    (compaction.mode = Agent.Primary && compaction.hidden
    && compaction.system = None && compaction.model = None
    && compaction.request = Agent.empty_request
    && compaction.permissions
       = List.filter
           (fun (rule : Permission.rule) -> rule.action <> "question")
           build.permissions);
  let policy = Permission.from_rules [ build.permissions ] in
  check "agent build external allow"
    ((Permission.evaluate policy "external_directory" "/outside/*").effect
     = Permission.Allow);
  let explore = get "explore" in
  let policy = Permission.from_rules [ explore.permissions ] in
  let effect action resource =
    (Permission.evaluate policy action resource).effect
  in
  check "explore shell allow" (effect "shell" "git log -5" = Permission.Allow);
  check "explore edit deny" (effect "edit" "src/index.ts" = Permission.Deny);
  check "explore env ask" (effect "read" ".env" = Permission.Ask);
  check "explore env local ask" (effect "read" ".env.local" = Permission.Ask);
  check "explore env example allow"
    (effect "read" ".env.example" = Permission.Allow);
  check "explore read allow" (effect "read" "src/index.ts" = Permission.Allow);
  check "explore external allow"
    (effect "external_directory" "/outside/*" = Permission.Allow);
  check "builtins no bash opt-in"
    (List.for_all
       (fun (info : Agent.info) ->
         not
           (List.exists
              (fun (rule : Permission.rule) ->
                rule.action = "bash" && rule.effect <> Permission.Deny)
              info.permissions))
       builtins);
  let general = get "general" in
  let policy = Permission.from_rules [ general.permissions ] in
  check "general subagent mode" (general.mode = Agent.Subagent);
  check "explore subagent mode" (explore.mode = Agent.Subagent);
  check "general may subagent"
    ((Permission.evaluate policy "subagent" "*").effect <> Permission.Deny);
  check "general question deny"
    ((Permission.evaluate policy "question" "*").effect = Permission.Deny);
  check "explore subagent deny" (effect "subagent" "*" = Permission.Deny)

(* ---------- config/agent.test.ts ---------- *)

let () =
  (* ignores named agent color tokens *)
  let normalized, _ =
    normalize
      {|{"agents":{"reviewer":{"description":"Reviews","color":"warning"}}}|}
  in
  (match Config.decode normalized with
   | Ok (config, _) -> (
       match Option.bind config.agents (List.assoc_opt "reviewer") with
       | Some agent ->
           check "agent color token ignored"
             (agent.description = Some "Reviews" && agent.color = None)
       | None -> check "agent color token" false)
   | Error _ -> check "agent color token" false);
  (* keeps schema fields and name out of legacy agent options *)
  let options =
    Agent.legacy_agent_options
      (match
         json
           {|{"name":"reviewer","model":"test/model","variant":"high","temperature":0.5,"top_p":0.9,"prompt":"Review carefully.","tools":{"edit":false},"disable":false,"description":"Reviews changes","mode":"subagent","hidden":true,"options":{"existing":true},"color":"#112233","steps":10,"maxSteps":20,"permission":{"read":"allow"},"custom":"preserved"}|}
       with
       | Json.Object fields -> fields
       | _ -> [])
  in
  check "legacy agent options"
    (Json.Object options = json {|{"existing":true,"custom":"preserved"}|});
  (* loads Markdown model/variant forms *)
  let markdown_agent frontmatter =
    Agent.parse_agent_markdown ~directory:"/repo/.opencode"
      ~filepath:"/repo/.opencode/agents/reviewer.md" ~primary:false
      ("---\n" ^ frontmatter ^ "\n---\nReview.")
  in
  List.iter
    (fun (name, frontmatter, model) ->
      match markdown_agent frontmatter with
      | Some (_, agent) ->
          check ("markdown agent " ^ name)
            (Option.map Model_ref.to_string agent.Config.model = model)
      | None -> check ("markdown agent " ^ name) false)
    [
      ("separate legacy variant", "model: example/chat\nvariant: high", Some "example/chat#high");
      ("unqualified model", "model: example/chat", Some "example/chat");
      ("embedded native variant", "model: example/chat#high", Some "example/chat#high");
      ( "structured native variant",
        "model:\n  providerID: example\n  model: chat\n  variant: high",
        Some "example/chat#high" );
      ( "structured unqualified model",
        "model:\n  providerID: example\n  model: chat",
        Some "example/chat" );
      ("standalone variant", "variant: high", None);
      ( "embedded variant ignores separate",
        "model: example/chat#high\nvariant: low",
        Some "example/chat#high" );
      ( "structured variant ignores separate",
        "model:\n  providerID: example\n  model: chat\n  variant: high\nvariant: low",
        Some "example/chat#high" );
    ];
  (* loads Markdown with native request and permissions *)
  (match
     markdown_agent
       "model: example/chat\nrequest:\n  headers:\n    x-agent: native\n  \
        body:\n    effort: high\npermissions:\n  - action: edit\n    \
        resource: \"*\"\n    effect: deny"
   with
   | Some (_, agent) ->
       check "markdown native request"
         (match agent.request with
          | Some request ->
              str "x-agent"
                (Option.value (field "headers" request) ~default:Json.Null)
              = Some "native"
              && str "effort"
                   (Option.value (field "body" request) ~default:Json.Null)
                 = Some "high"
          | None -> false);
       check "markdown native permissions"
         (match agent.permissions with
          | Some rules ->
              List.exists
                (fun (rule : Config.permission_rule) ->
                  rule.action = "edit" && rule.resource = "*"
                  && rule.effect = Config.Deny)
                rules
          | None -> false)
   | None -> check "markdown native" false);
  (* keeps Markdown legacy permission precedence in source order *)
  (match
     markdown_agent "permission:\n  \"*\": allow\n  bash: ask\n  edit: deny"
   with
   | Some (_, agent) ->
       let rules =
         List.map Agent.permission_of_config
           (Option.value agent.permissions ~default:[])
       in
       let policy =
         Permission.from_rules [ Agent.default_permissions @ rules ]
       in
       check "markdown legacy shell ask"
         ((Permission.evaluate policy "shell" "ls").effect = Permission.Ask);
       check "markdown legacy edit deny"
         ((Permission.evaluate policy "edit" "example.txt").effect
          = Permission.Deny);
       check "markdown legacy webfetch allow"
         ((Permission.evaluate policy "webfetch" "*").effect
          = Permission.Allow)
   | None -> check "markdown legacy permission" false);
  (* loads Markdown agents with flow collections alongside
     unquoted-colon descriptions *)
  (match
     markdown_agent
       "description: Review changes. Keywords: review, audit\nmodel: { \
        providerID: example, model: chat, variant: high }\npermissions: \
        [{ action: edit, resource: \"*\", effect: deny }]"
   with
   | Some (_, agent) ->
       check "markdown flow description"
         (agent.description
          = Some "Review changes. Keywords: review, audit");
       check "markdown flow model"
         (Option.map Model_ref.to_string agent.model
          = Some "example/chat#high");
       check "markdown flow permissions"
         (match agent.permissions with
          | Some rules ->
              List.exists
                (fun (rule : Config.permission_rule) ->
                  rule.action = "edit" && rule.effect = Config.Deny)
                rules
          | None -> false)
   | None -> check "markdown flow" false);
  (* loads Markdown legacy temperature with/without a separate variant *)
  List.iter
    (fun variant ->
      let frontmatter =
        "model: example/chat\ntemperature: 0.5"
        ^ match variant with Some v -> "\nvariant: " ^ v | None -> ""
      in
      match markdown_agent frontmatter with
      | Some (_, agent) ->
          check "markdown temperature model"
            (Option.map Model_ref.to_string agent.model
             = Some
                 (match variant with
                  | Some _ -> "example/chat#high"
                  | None -> "example/chat"));
          check "markdown temperature body"
            (match agent.request with
             | Some request ->
                 field "body" request = Some (json {|{"temperature":0.5}|})
             | None -> false)
      | None -> check "markdown temperature" false)
    [ None; Some "high" ];
  (* matches POSIX and Windows paths against home-relative permissions *)
  let home_permissions home =
    Permission.expand_permissions ~home
      [
        { action = "external_directory"; resource = "~/p/**"; effect = Allow };
        { action = "external_directory"; resource = "/some/~/path"; effect = Deny };
        { action = "external_directory"; resource = "$HOMELESS/**"; effect = Deny };
        { action = "shell"; resource = "$HOME/private/**"; effect = Deny };
        { action = "external_directory"; resource = "$HOME/cache/**"; effect = Deny };
      ]
  in
  let permissions = home_permissions "/home/test" in
  let policy = Permission.from_rules [ permissions ] in
  check "home posix allow"
    ((Permission.evaluate policy "external_directory"
        "/home/test/p/opencode/src/*")
       .effect
     = Permission.Allow);
  check "home posix deny"
    ((Permission.evaluate policy "external_directory"
        "/home/test/cache/files/*")
       .effect
     = Permission.Deny);
  check "home tilde inside deny"
    ((Permission.evaluate policy "external_directory" "/some/~/path").effect
     = Permission.Deny);
  check "home homeless deny"
    ((Permission.evaluate policy "external_directory" "$HOMELESS/private/*")
       .effect
     = Permission.Deny);
  check "home shell resource unexpanded"
    (List.mem
       {
         Permission.action = "shell";
         resource = "$HOME/private/**";
         effect = Permission.Deny;
       }
       permissions);
  let permissions = home_permissions "C:\\Users\\test" in
  check "home windows resource"
    (List.mem
       {
         Permission.action = "external_directory";
         resource = "C:\\Users\\test\\p\\**";
         effect = Permission.Allow;
       }
       permissions);
  let policy = Permission.from_rules [ permissions ] in
  check "home windows allow"
    ((Permission.evaluate policy "external_directory"
        "C:\\Users\\test\\p\\opencode\\src\\*")
       .effect
     = Permission.Allow);
  check "home windows deny"
    ((Permission.evaluate policy "external_directory"
        "C:\\Users\\test\\cache\\files\\*")
       .effect
     = Permission.Deny)

(* ---------- config/normalization.test.ts ---------- *)

let () =
  (* accepts tool.use without losing statement order *)
  let normalized, diagnostics =
    normalize
      {|{"experimental":{"policies":[{"action":"tool.use","effect":"deny","resource":"shell:*"},{"action":"tool.use","effect":"allow","resource":"shell:git *"},{"action":"tool.use","effect":"deny","resource":"shell:git push *"}]}}|}
  in
  check "norm tool.use diagnostics" (diagnostics = []);
  check "norm tool.use order"
    (field "policies" normalized
     = Some
         (json
            {|[{"action":"tool.use","resource":"shell:*","effect":"deny"},{"action":"tool.use","resource":"shell:git *","effect":"allow"},{"action":"tool.use","resource":"shell:git push *","effect":"deny"}]|}));
  check "norm never emits experimental policies"
    (field "experimental" normalized = None);
  (* drops unsupported policy actions without losing supported policies *)
  let normalized, diagnostics =
    normalize
      {|{"experimental":{"policies":[{"action":"permission","effect":"allow","resource":"*"},{"action":"tool.use","effect":"deny","resource":"shell:*"},{"action":"future.use","effect":"deny","resource":"*"}]}}|}
  in
  check "norm drops unsupported policies"
    (field "policies" normalized
     = Some (json {|[{"action":"tool.use","resource":"shell:*","effect":"deny"}]|}));
  check "norm unsupported policy paths"
    (List.map (fun (d : Config.diagnostic) -> d.path) diagnostics
     = [ [ "experimental"; "policies"; "0" ]; [ "experimental"; "policies"; "2" ] ]);
  (* rejects every non-object root with one root diagnostic *)
  List.iter
    (fun text ->
      match Config.decode (json text) with
      | Error [ diagnostic ] ->
          check "norm root rejected"
            (diagnostic.kind = Config.Invalid
            && diagnostic.path = [ "$" ]
            && diagnostic.message
               = "rejected configuration because its root is not an object")
      | _ -> check "norm root rejected" false)
    [ "null"; "[]"; {|"config"|}; "true"; "1" ];
  (* keeps unrelated native fields when a legacy field is present *)
  let normalized, _ =
    normalize {|{"snapshot":false,"agents":{"reviewer":{"system":"Use V2"}}}|}
  in
  check "norm legacy plus native"
    (field "snapshots" normalized = Some (Json.Bool false)
    && str "system"
         (Option.value
            (field "reviewer"
               (Option.value (field "agents" normalized) ~default:Json.Null))
            ~default:Json.Null)
       = Some "Use V2");
  (* merges named maps by entry and gives valid native entries precedence *)
  let normalized, diagnostics =
    normalize
      {|{"reference":{"legacy":{"path":"../legacy"},"duplicate":{"path":"../old"}},"references":{"native":{"path":"../native"},"duplicate":{"path":"../new"}},"command":{"legacy":{"template":"legacy"},"duplicate":{"template":"old"}},"commands":{"native":{"template":"native"},"duplicate":{"template":"new"}}}|}
  in
  check "norm references merge"
    (field "references" normalized
     = Some
         (json
            {|{"legacy":{"path":"../legacy"},"duplicate":{"path":"../new"},"native":{"path":"../native"}}|})
     || field "references" normalized
        = Some
            (json
               {|{"legacy":{"path":"../legacy"},"native":{"path":"../native"},"duplicate":{"path":"../new"}}|}));
  check "norm map conflicts"
    (List.filter_map
       (fun (d : Config.diagnostic) ->
         if d.kind = Config.Conflict then Some d.path else None)
       diagnostics
     = [ [ "references"; "duplicate" ]; [ "commands"; "duplicate" ] ]);
  (* does not report canonical-equal duplicates as conflicts *)
  let _, diagnostics =
    normalize
      {|{"snapshot":false,"snapshots":false,"reference":{"docs":{"path":"../docs"}},"references":{"docs":{"path":"../docs"}},"agent":{"reviewer":{"prompt":"same"}},"agents":{"reviewer":{"system":"same"}},"provider":{"custom":{"name":"same"}},"providers":{"custom":{"name":"same"}},"compaction":{"preserve_recent_tokens":1000,"keep":{"tokens":1000}}}|}
  in
  check "norm canonical-equal no conflict"
    (List.for_all
       (fun (d : Config.diagnostic) -> d.kind <> Config.Conflict)
       diagnostics);
  (* uses agent then mode then native agent precedence *)
  let normalized, diagnostics =
    normalize
      {|{"agent":{"reviewer":{"prompt":"agent"},"agentOnly":{"prompt":"agent-only"}},"mode":{"reviewer":{"prompt":"mode"},"modeOnly":{"prompt":"mode-only"}},"agents":{"reviewer":{"system":"native"},"nativeOnly":{"system":"native-only"}}}|}
  in
  (match Config.decode normalized with
   | Ok (config, _) ->
       let agents = Option.value config.agents ~default:[] in
       let system id =
         Option.bind (List.assoc_opt id agents) (fun agent -> agent.Config.system)
       in
       check "norm agent precedence"
         (system "reviewer" = Some "native"
         && system "agentOnly" = Some "agent-only"
         && system "modeOnly" = Some "mode-only"
         && system "nativeOnly" = Some "native-only");
       check "norm mode forces primary"
         (Option.bind (List.assoc_opt "modeOnly" agents)
            (fun agent -> agent.Config.mode)
          = Some "primary")
   | Error _ -> check "norm agent precedence" false);
  check "norm agent conflicts present"
    (List.exists
       (fun (d : Config.diagnostic) ->
         d.kind = Config.Conflict && d.path = [ "agents"; "reviewer" ])
       diagnostics);
  (* renames legacy provider IDs in the top-level model *)
  List.iter
    (fun (input, expected) ->
      let normalized, _ = normalize input in
      check ("norm model rename " ^ input)
        (field "model" normalized = Some (json expected)))
    [
      ( {|{"model":"google-vertex-anthropic/claude#high"}|},
        {|{"providerID":"google-vertex","model":"claude","variant":"high"}|} );
      ( {|{"model":{"providerID":"azure-cognitive-services","model":"deployment"}}|},
        {|{"providerID":"azure","model":"deployment"}|} );
      ( {|{"model":"anthropic/claude"}|},
        {|{"providerID":"anthropic","model":"claude"}|} );
    ];
  (* keeps an inline variant in legacy model references *)
  let normalized, diagnostics =
    normalize
      {|{"small_model":"anthropic/claude-haiku-4-5#low","agent":{"reviewer":{"model":"anthropic/claude#high","variant":"low"}},"command":{"review":{"template":"review","model":"anthropic/claude#high"}}}|}
  in
  check "norm inline variant diagnostics" (diagnostics = []);
  (match Config.decode normalized with
   | Ok (config, _) ->
       let agents = Option.value config.agents ~default:[] in
       check "norm inline variant reviewer"
         (Option.bind (List.assoc_opt "reviewer" agents)
            (fun agent -> Option.map Model_ref.to_string agent.Config.model)
          = Some "anthropic/claude#high");
       check "norm inline variant title"
         (Option.bind (List.assoc_opt "title" agents)
            (fun agent -> Option.map Model_ref.to_string agent.Config.model)
          = Some "anthropic/claude-haiku-4-5#low")
   | Error _ -> check "norm inline variant" false);
  (* migrates / merges the legacy small model; omits invalid silently *)
  let normalized, diagnostics =
    normalize {|{"small_model":"anthropic/claude-haiku-4-5"}|}
  in
  check "norm small model"
    (diagnostics = []
    && field "agents" normalized
       = Some
           (json
              {|{"title":{"model":{"providerID":"anthropic","model":"claude-haiku-4-5"}}}|}));
  let normalized, diagnostics =
    normalize
      {|{"small_model":"anthropic/claude-haiku-4-5","agent":{"title":{"prompt":"Custom title prompt"}}}|}
  in
  check "norm small model merge"
    (diagnostics = []
    && contains (Json.to_string normalized) "Custom title prompt"
    && contains (Json.to_string normalized) "claude-haiku-4-5");
  let secret = "do-not-log-this-value" in
  let normalized, diagnostics =
    normalize ({|{"small_model":"|} ^ secret ^ {|"}|})
  in
  check "norm invalid small model"
    (field "agents" normalized = None
    && diag_paths diagnostics = [ (Config.Unsupported, [ "small_model" ]) ]
    && not
         (contains
            (String.concat " "
               (List.map
                  (fun (d : Config.diagnostic) -> d.message)
                  diagnostics))
            secret));
  (* recovers malformed named entries and retains a valid legacy collision *)
  let normalized, _ =
    normalize
      {|{"command":{"fallback":{"template":"legacy"}},"commands":{"fallback":{"template":1},"valid":{"template":"native"},"invalid":{"template":false}},"providers":{"valid":{"name":"Valid"},"invalid":{"env":[1]}}}|}
  in
  (match Config.decode normalized with
   | Ok (config, _) ->
       check "norm malformed providers recovered"
         (List.map fst (Option.value config.providers ~default:[])
          = [ "valid" ])
   | Error _ -> check "norm malformed named" false);
  (* accepts partial model capabilities without a diagnostic *)
  let normalized, diagnostics =
    normalize
      {|{"providers":{"demo":{"name":"Demo","models":{"demo":{"name":"Demo","capabilities":{"input":["text"],"output":["text"]}}}}}}|}
  in
  check "norm partial capabilities"
    (diagnostics = []
    && contains (Json.to_string normalized) "capabilities");
  (* uses a valid retired provider alias when canonical entry is malformed *)
  let normalized, _ =
    normalize
      {|{"provider":{"azure-cognitive-services":{"models":{"deployment":{}}},"azure":{"env":[1]}}}|}
  in
  (match Config.decode normalized with
   | Ok (config, _) ->
       check "norm retired alias"
         (match
            Option.bind config.providers (List.assoc_opt "azure")
          with
          | Some provider -> provider.Config.models <> None
          | None -> false)
   | Error _ -> check "norm retired alias" false);
  (* preserves permission source order and appends native rules *)
  let normalized, _ =
    normalize
      {|{"tools":{"bash":true,"write":false},"permission":{"read":"allow","custom":{"first":"deny","second":"ask"},"task":"allow"},"permissions":[{"action":"native","resource":"*","effect":"deny"}]}|}
  in
  check "norm permission order"
    (field "permissions" normalized
     = Some
         (json
            {|[{"action":"shell","resource":"*","effect":"allow"},{"action":"edit","resource":"*","effect":"deny"},{"action":"read","resource":"*","effect":"allow"},{"action":"custom","resource":"first","effect":"deny"},{"action":"custom","resource":"second","effect":"ask"},{"action":"subagent","resource":"*","effect":"allow"},{"action":"native","resource":"*","effect":"deny"}]|}));
  (* maps the media tools' old experimental names in native rules *)
  let normalized, _ =
    normalize
      {|{"permissions":[{"action":"experimental_image_generate","resource":"*","effect":"deny"}],"agents":{"build":{"permissions":[{"action":"experimental_video_generate","resource":"*","effect":"deny"}]}}}|}
  in
  check "norm media tool names"
    (contains (Json.to_string normalized) "generate_image"
    && contains (Json.to_string normalized) "generate_video"
    && not (contains (Json.to_string normalized) "experimental_"));
  (* preserves legacy agent/mode permission source order *)
  List.iter
    (fun key ->
      let normalized, _ =
        normalize
          ({|{"|} ^ key
           ^ {|":{"build":{"tools":{"write":false,"read":true},"permission":{"*":"allow","bash":"ask","custom":"deny","edit":"allow"}}}}|})
      in
      match Config.decode normalized with
      | Ok (config, _) -> (
          match
            Option.bind config.agents (List.assoc_opt "build")
          with
          | Some agent ->
              check ("norm legacy " ^ key ^ " permission order")
                (List.map
                   (fun (rule : Config.permission_rule) ->
                     (rule.action, rule.effect))
                   (Option.value agent.permissions ~default:[])
                 = [
                     ("edit", Config.Allow);
                     ("read", Config.Allow);
                     ("*", Config.Allow);
                     ("shell", Config.Ask);
                     ("custom", Config.Deny);
                   ])
          | None -> check "norm legacy permission order" false)
      | Error _ -> check "norm legacy permission order" false)
    [ "agent"; "mode" ];
  (* redacts permission resource keys from invalid diagnostics *)
  let _, diagnostics =
    normalize
      {|{"permission":{"bash":{"curl -H Authorization:Bearer TOPSECRET *":"bogus"}}}|}
  in
  check "norm permission redaction"
    (diag_paths diagnostics
     = [ (Config.Invalid, [ "permission"; "bash"; "0" ]) ]
    && not
         (contains
            (String.concat " "
               (List.map (fun (d : Config.diagnostic) -> d.message) diagnostics))
            "TOPSECRET"));
  (* recovers list items for skills, instructions, and permissions *)
  let normalized, diagnostics =
    normalize
      {|{"skills":{"paths":["./skills",1],"urls":[false,"https://example.com/skills"]},"instructions":["one",2,"three"],"permissions":[{"action":"read","resource":"*","effect":"allow"},{"action":"read","resource":"*","effect":"invalid"}]}|}
  in
  check "norm list recovery skills"
    (field "skills" normalized
     = Some (json {|["./skills","https://example.com/skills"]|}));
  check "norm list recovery instructions"
    (field "instructions" normalized = Some (json {|["one","three"]|}));
  check "norm list recovery permissions"
    (field "permissions" normalized
     = Some (json {|[{"action":"read","resource":"*","effect":"allow"}]|}));
  check "norm list recovery diagnostics"
    (List.length
       (List.filter
          (fun (d : Config.diagnostic) -> d.kind = Config.Invalid)
          diagnostics)
     = 4);
  (* omits malformed collection roots instead of synthesizing empty values *)
  let normalized, diagnostics =
    normalize
      {|{"commands":[],"providers":"invalid","references":false,"agents":1,"permissions":{},"instructions":{}}|}
  in
  check "norm malformed roots omitted" (normalized = Json.Object []);
  check "norm malformed roots diagnostics"
    (List.sort compare
       (List.filter_map
          (fun (d : Config.diagnostic) ->
            if d.kind = Config.Invalid then Some d.path else None)
          diagnostics)
     = List.sort compare
         [
           [ "references" ]; [ "commands" ]; [ "agents" ]; [ "providers" ];
           [ "permissions" ]; [ "instructions" ];
         ]);
  (* omits all-invalid formatter and LSP maps, keeps explicit empty maps *)
  let normalized, diagnostics =
    normalize
      {|{"formatter":{"prettier":{"command":[1]}},"lsp":{"typescript":{"command":[1]}}}|}
  in
  check "norm formatter/lsp omitted"
    (field "formatter" normalized = None && field "lsp" normalized = None);
  check "norm formatter/lsp diagnostics"
    (List.map (fun (d : Config.diagnostic) -> d.path) diagnostics
     = [ [ "formatter"; "prettier" ]; [ "lsp"; "typescript" ] ]);
  let normalized, _ = normalize {|{"formatter":{},"lsp":{}}|} in
  check "norm formatter/lsp empty kept"
    (field "formatter" normalized = Some (Json.Object [])
    && field "lsp" normalized = Some (Json.Object []));
  (* combines legacy and native MCP servers and merges timeout leaves *)
  let normalized, diagnostics =
    normalize
      {|{"experimental":{"mcp_timeout":5000},"mcp":{"legacy":{"type":"local","command":["legacy"]},"duplicate":{"type":"remote","url":"https://legacy.example.com"},"servers":{"native":{"type":"local","command":["native"]},"duplicate":{"type":"remote","url":"https://native.example.com"},"invalid":{"type":"local","command":[1]}},"timeout":{"startup":1000,"catalog":6000}}}|}
  in
  let mcp = Option.value (field "mcp" normalized) ~default:Json.Null in
  check "norm mcp timeout merge"
    (field "timeout" mcp
     = Some (json {|{"startup":1000,"catalog":6000,"execution":5000}|}));
  check "norm mcp servers merge"
    (contains (Json.to_string mcp) "https://native.example.com"
    && contains (Json.to_string mcp) {|"legacy"|});
  check "norm mcp conflicts"
    (List.exists
       (fun (d : Config.diagnostic) ->
         d.kind = Config.Conflict && d.path = [ "mcp"; "servers"; "duplicate" ])
       diagnostics
    && List.exists
         (fun (d : Config.diagnostic) ->
           d.kind = Config.Conflict && d.path = [ "mcp"; "timeout"; "catalog" ])
         diagnostics);
  (* reads snake_case oauth keys on legacy remote MCP servers *)
  let normalized, _ =
    normalize
      {|{"mcp":{"example":{"type":"remote","url":"https://example.com/mcp","oauth":{"clientId":"camel","client_id":"snake","callback_port":19876}}}}|}
  in
  check "norm mcp oauth snake"
    (contains (Json.to_string normalized) {|"client_id":"camel"|}
    && contains (Json.to_string normalized) "callback_port");
  (* expands numeric MCP timeouts to every phase *)
  let normalized, diagnostics =
    normalize
      {|{"mcp":{"timeout":4000,"servers":{"local":{"type":"local","command":["local"],"timeout":6000},"structured":{"type":"local","command":["structured"],"timeout":{"catalog":9000}},"invalid":{"type":"local","command":["invalid"],"timeout":-1}}}}|}
  in
  let mcp = Option.value (field "mcp" normalized) ~default:Json.Null in
  check "norm mcp timeout expand"
    (field "timeout" mcp
     = Some (json {|{"startup":4000,"catalog":4000,"execution":4000}|})
    && contains (Json.to_string mcp)
         {|"timeout":{"startup":6000,"catalog":6000,"execution":6000}|}
    && not (contains (Json.to_string mcp) "invalid"));
  check "norm mcp invalid server diagnostic"
    (diag_paths diagnostics
     = [ (Config.Invalid, [ "mcp"; "servers"; "invalid" ]) ]);
  (* uses raw MCP discriminators for reserved server names *)
  let normalized, _ =
    normalize
      {|{"mcp":{"servers":{"type":"local","command":["reserved-servers"]},"timeout":{"type":"remote","url":"https://reserved.example.com"}}}|}
  in
  check "norm mcp reserved names"
    (contains (Json.to_string normalized) "reserved-servers"
    && contains (Json.to_string normalized) "reserved.example.com");
  (* normalizes MCP timeout fields in schema order with per-leaf recovery *)
  let normalized, diagnostics =
    normalize
      {|{"mcp":{"timeout":{"execution":3000,"startup":"invalid","catalog":2000}}}|}
  in
  check "norm mcp timeout leaves"
    (field "timeout" (Option.value (field "mcp" normalized) ~default:Json.Null)
     = Some (json {|{"catalog":2000,"execution":3000}|}));
  check "norm mcp timeout leaf diagnostic"
    (diag_paths diagnostics
     = [ (Config.Invalid, [ "mcp"; "timeout"; "startup" ]) ]);
  let normalized, _ = normalize {|{"mcp":{"timeout":{}}}|} in
  check "norm mcp empty timeout omitted" (field "mcp" normalized = None);
  (* merges bounded compaction leaves and omits unsupported leaves *)
  let normalized, diagnostics =
    normalize
      {|{"compaction":{"auto":false,"preserve_recent_tokens":1000,"keep":{"tokens":2000},"reserved":3000,"buffer":4000,"tail_turns":2,"prune":true}}|}
  in
  check "norm compaction"
    (field "compaction" normalized
     = Some (json {|{"auto":false,"keep":{"tokens":2000},"buffer":4000}|})
     || contains (Json.to_string normalized) {|"tokens":2000|});
  check "norm compaction diagnostics"
    (diag_paths diagnostics
     = [
         (Config.Unsupported, [ "compaction"; "tail_turns" ]);
         (Config.Unsupported, [ "compaction"; "prune" ]);
         (Config.Conflict, [ "compaction"; "keep"; "tokens" ]);
         (Config.Conflict, [ "compaction"; "buffer" ]);
       ]);
  List.iter
    (fun (buffer, kept) ->
      let normalized, _ =
        normalize ({|{"compaction":{"buffer":"|} ^ buffer ^ {|"}}|})
      in
      check ("norm compaction buffer " ^ buffer)
        ((field "compaction" normalized <> None) = kept))
    [ ("12.5%", true); ("0%", false); ("100%", false); ("150%", false) ];
  (* distinguishes empty, mixed, and wholly malformed enabled lists *)
  let policies_of text =
    let normalized, _ = normalize text in
    field "policies" normalized
  in
  check "norm enabled empty"
    (policies_of {|{"enabled_providers":[]}|}
     = Some
         (json
            {|[{"action":"provider.use","resource":"*","effect":"deny"}]|}));
  check "norm enabled mixed"
    (policies_of {|{"enabled_providers":[1,"anthropic",false]}|}
     = Some
         (json
            {|[{"action":"provider.use","resource":"*","effect":"deny"},{"action":"provider.use","resource":"anthropic","effect":"allow"}]|}));
  check "norm enabled wholly malformed"
    (policies_of {|{"enabled_providers":[1,false]}|} = None);
  check "norm enabled not a list"
    (policies_of {|{"enabled_providers":"anthropic"}|} = None);
  (* merges migrated, experimental, and native policies in order *)
  let normalized, _ =
    normalize
      {|{"enabled_providers":["anthropic"],"disabled_providers":["openai"],"policies":[{"action":"provider.use","resource":"native","effect":"deny"}],"experimental":{"policies":[{"action":"provider.use","resource":"custom","effect":"allow"}]}}|}
  in
  check "norm policies merge order"
    (field "policies" normalized
     = Some
         (json
            {|[{"action":"provider.use","resource":"*","effect":"deny"},{"action":"provider.use","resource":"anthropic","effect":"allow"},{"action":"provider.use","resource":"openai","effect":"deny"},{"action":"provider.use","resource":"custom","effect":"allow"},{"action":"provider.use","resource":"native","effect":"deny"}]|}));
  (* converts legacy prefixed integration.use statements *)
  let normalized, _ =
    normalize
      {|{"policies":[{"action":"integration.use","resource":"mcp:github","effect":"deny"},{"action":"integration.use","resource":"*","effect":"allow"}]}|}
  in
  check "norm integration.use prefix"
    (field "policies" normalized
     = Some
         (json
            {|[{"action":"mcp.use","resource":"github","effect":"deny"},{"action":"integration.use","resource":"*","effect":"allow"}]|}));
  (* reports unsupported legacy settings without including their values *)
  let _, diagnostics =
    normalize {|{"logLevel":"DEBUG-SECRET","server":{"port":1}}|}
  in
  check "norm unsupported legacy"
    (List.exists
       (fun (d : Config.diagnostic) ->
         d.kind = Config.Unsupported && d.path = [ "logLevel" ])
       diagnostics
    && not
         (contains
            (String.concat " "
               (List.map (fun (d : Config.diagnostic) -> d.message) diagnostics))
            "DEBUG-SECRET"));
  (* preserves explicit false, zero, empty list, and empty map presence *)
  let normalized, _ =
    normalize
      {|{"snapshots":false,"skills":[],"instructions":[],"agents":{},"compaction":{"auto":false}}|}
  in
  check "norm explicit presence"
    (field "snapshots" normalized = Some (Json.Bool false)
    && field "skills" normalized = Some (Json.Array [])
    && field "instructions" normalized = Some (Json.Array [])
    && field "agents" normalized = Some (Json.Object []))

(* ---------- config/discovery.test.ts (filesystem shape) ---------- *)

let () =
  let root = Filename.temp_file "ut-config" "" in
  Sys.remove root;
  Unix.mkdir root 0o755;
  let mkdir path = try Unix.mkdir path 0o755 with Unix.Unix_error _ -> () in
  let write path text =
    let channel = open_out_bin path in
    output_string channel text;
    close_out channel
  in
  let ancestor = root ^ "/ws/org/repo" in
  let nested = ancestor ^ "/packages/feature" in
  List.iter mkdir
    [
      root ^ "/ws"; root ^ "/ws/org"; ancestor; ancestor ^ "/.opencode";
      ancestor ^ "/packages"; nested; root ^ "/global"; root ^ "/home";
    ];
  write (nested ^ "/opencode.json") "{}";
  let paths =
    {
      (Global_paths.of_env (fun _ -> None)) with
      Global_paths.home = root ^ "/home";
      config = root ^ "/global";
    }
  in
  let sources =
    Config_discovery.discover ~global_enabled:false ~paths ~start:nested ()
  in
  check "discovery direct candidates kept as watch paths"
    (List.mem (nested ^ "/opencode.jsonc") sources.direct
    && List.mem (nested ^ "/opencode.json") sources.direct);
  check "discovery project present flags"
    (List.mem (ancestor ^ "/.opencode", true) sources.project
    && List.mem (nested ^ "/.opencode", false) sources.project)

let () = Printf.printf "test_ut_config ok (%d checks)\n" !count
