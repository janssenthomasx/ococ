(* par38: system prompt / tools catalog / agent definitions deep
   sweep vs the original (session/system-prompt.ts,
   plugin/optimize.ts, plugin/agent.ts, plugin/plan.ts,
   codemode/catalog.ts pinned set, instructions/builtins.ts). *)

open Ocaml_opencode_lib

let contains = System_prompt.contains

let () =
  let tools = Tool_loop.names in
  let baseline = System_prompt.make tools in
  (* astra version regex word boundary: gpt-6.3-astrafoo is not a
     versioned astra id, so it falls back to the plain astra
     prompt, not the 6.3 one. *)
  let astra_63 =
    System_prompt.apply_optimize baseline ~model_id:"gpt-6.3-astra" tools
  in
  let astra_foo =
    System_prompt.apply_optimize baseline ~model_id:"gpt-6.3-astrafoo" tools
  in
  assert (astra_63 <> astra_foo);
  assert (contains astra_63 "share a workspace");
  assert (not (contains astra_foo "share a workspace"));
  (* kimi: an empty family string is falsy in JS, so the id/name
     check decides. *)
  let kimi_empty_family =
    System_prompt.apply_optimize baseline ~model_id:"kimi-k3" ~family:""
      tools
  in
  assert (String.length kimi_empty_family > String.length baseline);
  let not_kimi_empty_family =
    System_prompt.apply_optimize baseline ~model_id:"kimiko" ~family:"other"
      tools
  in
  assert (not_kimi_empty_family = baseline);
  (* explore agent description matches plugin/agent.ts. *)
  let agents = Agent.builtins ~home:"/home/test" () in
  let explore = List.find (fun (a : Agent.info) -> a.id = "explore") agents in
  assert (
    explore.description
    = Some
        "Read-only search agent for broad searches, when an answer \
         means looking across many files, directories, or naming \
         conventions and you only need the conclusion, not the file \
         contents. It works from excerpts rather than whole files, \
         so it finds code but doesn't review or audit it.");
  (* full_codemode pinned set: read/edit/write/patch/shell/
     websearch list with signatures in the catalog. *)
  let pinned_names =
    Tool_loop.registry
    |> List.filter (fun (d : Tool_loop.definition) -> d.pinned)
    |> List.map (fun (d : Tool_loop.definition) -> d.name)
  in
  List.iter
    (fun name -> assert (List.mem name pinned_names))
    [ "read"; "edit"; "write"; "patch"; "shell"; "websearch" ];
  (* codemode description overrides reach catalog entries. *)
  let entries =
    Codemode_exec.registry_entries
      ~mode:{ Codemode.plain_mode with full = true }
      ()
  in
  let entry path =
    List.find (fun (e : Codemode_exec.tool_entry) -> e.path = path) entries
  in
  assert ((entry "read").pinned);
  assert (contains (entry "read").description "attached to the execute result");
  assert (contains (entry "edit").description "must differ");
  assert (contains (entry "write").description "Prefer `edit`");
  assert (contains (entry "patch").description "*** Begin Patch");
  assert (contains (entry "shell").description "Commands run until they exit.");
  assert (
    not
      (contains (entry "shell").description "move to the background"));
  assert ((entry "websearch").pinned);
  (* project_directory: first .git/.hg ancestor, else the
     directory itself. *)
  let tmp = Filename.temp_file "par38" "" in
  Sys.remove tmp;
  Unix.mkdir tmp 0o755;
  let sub = Filename.concat tmp "a/b" in
  Unix.mkdir (Filename.concat tmp "a") 0o755;
  Unix.mkdir sub 0o755;
  assert (System_prompt.project_directory sub = sub);
  Unix.mkdir (Filename.concat tmp ".git") 0o755;
  assert (System_prompt.project_directory sub = tmp);
  assert (System_prompt.project_directory tmp = tmp);
  print_endline "test_par38 ok"
