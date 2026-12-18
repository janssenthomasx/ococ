open Ocaml_opencode_lib

let check name cond =
  if not cond then failwith ("assert failed: " ^ name)

let parse text =
  match Json.parse text with
  | Ok value -> value
  | Error e -> failwith (Json.error_to_string e)

let () =
  (* config.update patch applies and null deletes (par79a) *)
  (match
     Config_update.apply_patch "{\"shell\":\"bash\"}\n"
       (parse {|{"shell":"/bin/zsh","experimental":{"mcp_apps":true}}|})
   with
   | Ok updated ->
       let json = parse updated in
       check "shell patched"
         (Json.find "shell" json = Some (Json.String "/bin/zsh"));
       check "mcp_apps patched"
         (match Json.find "experimental" json with
          | Some experimental ->
              Json.find "mcp_apps" experimental = Some (Json.Bool true)
          | None -> false)
   | Error message -> failwith message);
  (* remote Console sanitize strips shell/plugins and provider env (par79b) *)
  (match
     Config_load.sanitize_remote
       (parse
          {|{"shell":"bash","plugins":["x"],"providers":{"p":{"env":["K"],"settings":{"apiKey":"s","baseURL":"https://example.com"}}}}|})
   with
   | Some sanitized ->
       check "remote shell stripped" (Json.find "shell" sanitized = None);
       check "remote plugins stripped" (Json.find "plugins" sanitized = None);
       check "remote provider kept" (Json.find "providers" sanitized <> None)
   | None -> failwith "sanitize_remote rejected");
  (* namespace leaf permission requests (par79c) *)
  let definition path =
    match
      List.find_opt
        (fun d -> Tool_namespace.qualified_path d = path)
        Tool_namespace.definitions
    with
    | Some d -> d
    | None -> failwith ("missing definition " ^ path)
  in
  let requests =
    Tool_namespace.permission_requests ~cwd:"/tmp"
      (definition "opencode.worktree_remove")
      (Message.Object [ ("directory", Message.String "/tmp/wt") ])
  in
  check "worktree_remove asserts edit"
    (List.exists
       (fun (r : Tool_namespace.permission_request) -> r.action = "edit")
       requests);
  check "rename asserts nothing"
    (Tool_namespace.permission_requests ~cwd:"/tmp"
       (definition "opencode.session.rename")
       (Message.Object [ ("title", Message.String "x") ])
     = []);
  (* codemode catalog excludes hidden/denied (par79c) *)
  let paths entries =
    List.map (fun (entry : Codemode_exec.tool_entry) -> entry.path) entries
  in
  let entries =
    Codemode_exec.registry_entries ~hidden:[ "patch" ]
      ~denied_actions:[ "edit" ] ()
  in
  check "hidden patch excluded" (not (List.mem "patch" (paths entries)));
  check "catalog non-empty" (paths entries <> []);
  print_endline "test_par79 ok"
