(* System prompt assembly aligned with the original v2.5.1
   request body: no ember section, question guidance gated on tool,
   identity/codemode/skills/worktree parts, exact tool wire
   definitions. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let n = String.length needle and h = String.length haystack in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  go 0

let () =
  let tools =
    [ "shell"; "write"; "edit"; "question"; "execute"; "skill" ]
  in
  let optimized =
    System_prompt.apply_optimize (System_prompt.make tools)
      ~model_id:"muse-ember-1.1-free" ~name:"Muse Ember 1.1 Free" tools
  in
  assert (not (contains optimized "# Behavior - Scope"));
  assert (contains optimized "use the `question` tool instead of asking in plain text");
  assert (contains optimized "# Behavior - Truthfulness");
  assert (contains optimized "# Communication");
  let identity =
    System_prompt.identity ~name:"Muse Ember 1.1 Free"
      ~provider_id:"opencode" ~model_id:"muse-ember-1.1-free"
  in
  assert (
    identity
    = "# Your Model\n- Name: Muse Ember 1.1 Free\n- Provider ID: \
       opencode\n- Model ID: muse-ember-1.1-free");
  let catalog =
    System_prompt.codemode_catalog
      [
        {
          System_prompt.path = "automation.create";
          description = "Create.";
          signature = "tools.automation.create(): Promise<void>";
          pinned = false;
          namespace_description =
            [ "Schedule recurring or one-off jobs (cron jobs)." ];
        };
        {
          System_prompt.path = "opencode.worktree_list";
          description = "List a repository's worktrees.";
          signature =
            "tools.opencode.worktree_list(): Promise<{ directory: \
             string }>";
          pinned = true;
          namespace_description =
            [ "Tools for managing OpenCode itself." ];
        };
      ]
  in
  assert (contains catalog "# Code Mode");
  assert (contains catalog "## Code Mode tools (call only inside `execute`)");
  assert (contains catalog "- automation (1 tool, none shown) // Schedule");
  assert (contains catalog "- opencode (1 tool, 1 shown) // Tools");
  assert (contains catalog "  - tools.opencode.worktree_list()");
  assert (contains System_prompt.skills_guidance "<available_skills>");
  assert (contains System_prompt.skills_guidance "<id>opencode</id>");
  assert (contains System_prompt.skills_guidance "<id>report</id>");
  assert (contains System_prompt.worktree_hint "tools.opencode.session.move");
  (* exact tool wire definitions *)
  assert (List.length Tool_wire.overrides = 11);
  let edit =
    List.find (fun (name, _, _) -> name = "edit") Tool_wire.overrides
  in
  let _, _, schema = edit in
  assert (contains (Provider_openai.json_to_string schema) "Exact text to find and replace");
  let execute =
    List.find (fun (name, _, _) -> name = "execute") Tool_wire.overrides
  in
  let _, description, _ = execute in
  assert (not (contains description "sessionID"));
  print_endline "test_sysprompt2 ok"
