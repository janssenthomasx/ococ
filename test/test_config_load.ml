open Ocaml_opencode_lib

let write path text =
  let channel = open_out_bin path in
  output_string channel text;
  close_out channel

let mkdir path = try Unix.mkdir path 0o755 with Unix.Unix_error _ -> ()

let () =
  let root = Filename.temp_file "config-load" "" in
  Sys.remove root;
  mkdir root;
  let home = root ^ "/home" in
  let global_dir = root ^ "/global" in
  let project = root ^ "/project" in
  let nested = project ^ "/nested" in
  List.iter mkdir [ home; global_dir; project; nested ];
  mkdir (project ^ "/.opencode");
  write (root ^ "/secret.txt") "  s3cret\n";
  write (global_dir ^ "/opencode.json")
    {|{"username": "global", "model": "anthropic/claude", "instructions": ["a"]}|};
  write (global_dir ^ "/opencode.jsonc")
    {|{ // jsonc wins inside a directory
        "username": "global-jsonc", }|};
  write (project ^ "/opencode.json")
    (Printf.sprintf
       {|{"username": "{env:CFG_USER}", "shell": "{file:../secret.txt}",
          "instructions": ["a", "b"]}|});
  write (project ^ "/.opencode/opencode.json") {|{"username": "project-dir"}|};
  write (nested ^ "/opencode.jsonc") {|{"timezone": "Asia/Shanghai"}|};
  let paths =
    {
      (Global_paths.of_env (fun _ -> None)) with
      Global_paths.home;
      config = global_dir;
    }
  in
  let sources = Config_discovery.discover ~paths ~start:nested () in
  let getenv = function "CFG_USER" -> Some "env-user" | _ -> None in
  let loaded = Config_load.load ~getenv ~paths ~sources ~start:nested () in
  (* direct files far-to-near, then .opencode directory above them *)
  assert (loaded.config.Config.username = Some "project-dir");
  assert (loaded.config.shell = Some "s3cret");
  assert (loaded.config.timezone = Some "Asia/Shanghai");
  assert (loaded.config.instructions = Some [ "a"; "b" ]);
  (match loaded.config.model with
   | Some model -> assert (Model_ref.to_string model = "anthropic/claude")
   | None -> assert false);
  assert (List.mem (root ^ "/secret.txt") loaded.references);
  (* content outranks project but not managed settings *)
  let loaded =
    Config_load.load ~getenv ~content:{|{"username": "content"}|} ~paths
      ~sources ~start:nested ()
  in
  assert (loaded.config.username = Some "content");
  (* malformed document is rejected with a diagnostic, others load *)
  write (nested ^ "/opencode.json") {|{"username": }|};
  let loaded = Config_load.load ~getenv ~paths ~sources ~start:nested () in
  assert (loaded.config.username = Some "project-dir");
  assert
    (List.exists
       (fun (found : Config_load.sourced_diagnostic) ->
         found.diagnostic.Config.message
         = "rejected malformed JSON or JSONC document")
       loaded.diagnostics);
  Sys.remove (nested ^ "/opencode.json");
  (* {file:} in a comment line is left alone; missing file is empty *)
  let text, references =
    Config_load.substitute ~home ~dir:project
      "// {file:../secret.txt}\n{\"a\": \"{file:missing.txt}\"}"
  in
  assert (String.length text > 0);
  assert (references = [ project ^ "/missing.txt" ]);
  (* legacy migration *)
  let info, diagnostics, _ =
    Config_load.parse_document ~home ~dir:project ~source:"legacy"
      {|{"snapshot": false, "autoupdate": "notify", "autoshare": true,
         "logLevel": "DEBUG", "small_model": "openai/gpt-5-mini",
         "tools": {"bash": false, "write": true},
         "permission": {"edit": {"src/**": "ask"}},
         "plugin": ["plug-a", ["plug-b", {"x": 1}]],
         "skills": {"paths": ["p1"], "urls": ["u1"]}}|}
  in
  (match info with
   | Some info ->
       assert (info.Config.snapshots = Some false);
       assert (info.update = Some "notify");
       assert (info.share = Some "auto");
       assert (info.skills = Some [ "p1"; "u1" ]);
       (match info.permissions with
        | Some rules ->
            assert (
              List.map
                (fun (rule : Config.permission_rule) ->
                  (rule.action, rule.resource, rule.effect))
                rules
              = [
                  ("shell", "*", Config.Deny);
                  ("edit", "*", Config.Allow);
                  ("edit", "src/**", Config.Ask);
                ])
        | None -> assert false);
       (match info.agents with
        | Some agents -> (
            match List.assoc_opt "title" agents with
            | Some agent ->
                assert (
                  Option.map Model_ref.to_string agent.Config.model
                  = Some "openai/gpt-5-mini")
            | None -> assert false)
        | None -> assert false);
       (match info.plugins with
        | Some [ Json.String "plug-a"; Json.Object fields ] ->
            assert (List.assoc_opt "package" fields = Some (Json.String "plug-b"))
        | _ -> assert false)
   | None -> assert false);
  assert
    (List.exists
       (fun (found : Config_load.sourced_diagnostic) ->
         found.diagnostic.Config.kind = Config.Unsupported
         && found.diagnostic.path = [ "logLevel" ])
       diagnostics);
  print_endline "test_config_load ok"
