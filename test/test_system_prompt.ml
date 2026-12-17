(* System prompt assembly audit assertions: baseline + tool
   guidance, provider prompt optimization, built-in initial
   instructions, and agent.system precedence. *)

open Ocaml_opencode_lib

let contains haystack needle = System_prompt.contains haystack needle

let () =
  let tools = Tool_loop.names in
  assert
    (tools
    = [ "read"; "glob"; "grep"; "edit"; "write"; "patch"; "shell";
        "question"; "subagent"; "todowrite"; "webfetch"; "websearch";
        "skill"; "wait"; "cancel"; "request_secret"; "generate_image";
        "generate_video" ]
      @ List.map Tool_namespace.effective_name Tool_namespace.definitions);
  let baseline = System_prompt.make tools in
  (* Baseline prompt verbatim head/tail, placeholder substituted. *)
  assert (
    String.length baseline > 1000
    && contains baseline
         "You are an AI agent running in OpenCode, a coding agent \
          harness.");
  assert (not (contains baseline "${OPENCODE_TOOL_GUIDANCE}"));
  assert (contains baseline "Prefer dedicated tools over shell commands");
  assert (contains baseline "Use the write tool to create files");
  assert (contains baseline "Use the edit tool for targeted changes");
  (* question is advertised by the registry, so its guidance line
     appears. *)
  assert (contains baseline "use the `question` tool");
  (* Guidance follows the advertised tool set. *)
  let bare = System_prompt.make [] in
  assert (not (contains bare "Prefer dedicated tools"));
  assert (contains bare System_prompt.parallel_tools_line);
  (* muse-ember: meta-ember prompt inserted after the first line,
     meta prompt appended (both rules fire, in order). *)
  let ember =
    System_prompt.apply_optimize baseline
      ~model_id:"muse-ember-1.1-free" ~name:"Muse Ember 1.1 Free" tools
  in
  let first_line_end = String.index ember '\n' in
  assert (
    String.sub ember 0 first_line_end
    = "You are an AI agent running in OpenCode, a coding agent \
       harness. Help the user accomplish their goals using the tools \
       you have available.");
  assert (contains ember "# Behavior - Scope");
  assert (contains ember "# Harness");
  (* meta append comes after the baseline body. *)
  let meta_at =
    let needle = "# Behavior - Scope" in
    let rec find i =
      if i + String.length needle > String.length ember then -1
      else if String.sub ember i (String.length needle) = needle then i
      else find (i + 1)
    in
    find 0
  in
  assert (meta_at >= 0 && meta_at < String.length ember / 2);
  assert (contains ember "# Behavior - Truthfulness");
  (* claude: anthropic prompt appended. *)
  let claude =
    System_prompt.apply_optimize baseline ~model_id:"claude-sonnet-4-5"
      tools
  in
  assert (contains claude "# Code comments");
  assert (String.length claude > String.length baseline);
  (* gpt: override replaces the baseline entirely. *)
  let gpt =
    System_prompt.apply_optimize baseline ~model_id:"gpt-5.2" tools
  in
  assert (gpt <> baseline && String.length gpt > String.length baseline);
  (* kimi decided by family when present. *)
  let kimi =
    System_prompt.apply_optimize baseline ~model_id:"k3" ~family:"kimi"
      tools
  in
  assert (String.length kimi > String.length baseline);
  let not_kimi =
    System_prompt.apply_optimize baseline ~model_id:"kimiko"
      ~family:"other" tools
  in
  assert (not_kimi = baseline);
  (* Unknown model: baseline unchanged. *)
  assert (
    System_prompt.apply_optimize baseline
      ~model_id:"deepseek-v4.1-flash-free" tools
    = baseline);
  (* Built-in initial instructions: date + environment block. *)
  let builtins =
    System_prompt.builtin_instructions ~directory:"/work/proj"
      ~project_directory:"/work/proj" ~git:true ~tmp:"/tmp/opencode"
  in
  (match builtins with
   | [ date; env ] ->
       assert (contains date "Today's date: ");
       assert (contains env "<env>");
       assert (contains env "  Working directory: /work/proj");
       assert (contains env "  Workspace root folder: /work/proj");
       assert (contains env "  Is directory a git repo: yes");
       assert (contains env "  Platform: ");
       assert (contains env "Prefer /tmp/opencode over generic");
       assert (contains env "</env>")
   | _ -> assert false);
  (* JS toDateString shape for a known local date is exercised via
     length/pattern only (timezone dependent). *)
  let date = System_prompt.date_string () in
  assert (String.length date = 15);
  (* agent.system replaces the baseline; initial instructions are
     the second part. *)
  let agents = Agent.builtins ~home:"/home/test" () in
  let build = List.find (fun (a : Agent.info) -> a.id = "build") agents in
  assert (build.system = None);
  let parts =
    Agent.system_parts ~default_prompt:baseline build
      ~initial_instructions:builtins
  in
  assert (List.length parts = 2 && List.hd parts = baseline);
  let explore =
    List.find (fun (a : Agent.info) -> a.id = "explore") agents
  in
  let parts =
    Agent.system_parts ~default_prompt:baseline explore
      ~initial_instructions:[]
  in
  assert (parts = [ Agent.prompt_explore ]);
  print_endline "test_system_prompt ok"
