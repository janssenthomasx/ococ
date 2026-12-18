open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par63: " ^ name)

let parse text =
  match Json.parse text with Ok value -> value | Error _ -> failwith text

let normalize text = fst (Config_load.normalize_legacy (parse text))

let field name = function
  | Json.Object fields -> List.assoc_opt name fields
  | _ -> None

let () =
  (* enabled_providers all-invalid: no deny-all policy *)
  let doc = normalize {|{"enabled_providers":[123]}|} in
  check "enabled invalid no policies" (field "policies" doc = None);
  let doc = normalize {|{"enabled_providers":[]}|} in
  check "enabled empty denies all"
    (match field "policies" doc with
     | Some (Json.Array [ _ ]) -> true
     | _ -> false);
  let doc = normalize {|{"enabled_providers":["openai"]}|} in
  check "enabled one deny+allow"
    (match field "policies" doc with
     | Some (Json.Array [ _; _ ]) -> true
     | _ -> false);
  (* legacy map order preserved *)
  let doc =
    normalize {|{"command":{"a":{"template":"x"},"b":{"template":"y"}}}|}
  in
  check "legacy command order"
    (match field "commands" doc with
     | Some (Json.Object fields) -> List.map fst fields = [ "a"; "b" ]
     | _ -> false);
  (* native variant ignored, legacy variant merged *)
  let doc =
    normalize {|{"agents":{"build":{"model":"a/b","variant":"high"}}}|}
  in
  check "native variant ignored"
    (match field "agents" doc with
     | Some agents -> (
         match field "build" agents with
         | Some build -> (
             match field "model" build with
             | Some model -> field "variant" model = None
             | None -> false)
         | None -> false)
     | None -> false);
  let doc =
    normalize {|{"agent":{"build":{"model":"a/b","variant":"high"}}}|}
  in
  check "legacy variant merged"
    (match field "agents" doc with
     | Some agents -> (
         match field "build" agents with
         | Some build -> (
             match field "model" build with
             | Some model -> field "variant" model = Some (Json.String "high")
             | None -> false)
         | None -> false)
     | None -> false);
  (* legacy provider model migration *)
  let doc =
    normalize
      {|{"provider":{"x":{"npm":"@ai-sdk/openai-compatible","models":{"m":{"id":"real-id","tool_call":true,"cost":{"input":1,"output":2,"cache_read":0.1},"status":"deprecated","limit":{"context":1000.7},"variants":{"high":{"disabled":true,"reasoningEffort":"high","custom":1}}}}}}}|}
  in
  let provider =
    match field "providers" doc with
    | Some providers -> field "x" providers
    | None -> None
  in
  check "provider package aisdk"
    (Option.bind provider (field "package")
     = Some (Json.String "aisdk:@ai-sdk/openai-compatible"));
  let model =
    Option.bind provider (fun p ->
        Option.bind (field "models" p) (field "m"))
  in
  check "modelID migrated"
    (Option.bind model (field "modelID") = Some (Json.String "real-id"));
  check "deprecated disabled"
    (Option.bind model (field "disabled") = Some (Json.Bool true));
  check "capabilities tools"
    (match Option.bind model (field "capabilities") with
     | Some caps -> field "tools" caps = Some (Json.Bool true)
     | None -> false);
  check "cost cache read"
    (match Option.bind model (field "cost") with
     | Some (Json.Array (first :: _)) -> (
         match field "cache" first with
         | Some cache -> field "read" cache = Some (Json.Number "0.1")
         | None -> false)
     | _ -> false);
  check "limit truncated"
    (match Option.bind model (field "limit") with
     | Some limit -> field "context" limit = Some (Json.Number "1000")
     | None -> false);
  check "variants array stripped"
    (match Option.bind model (field "variants") with
     | Some (Json.Array [ variant ]) ->
         field "id" variant = Some (Json.String "high")
         && field "disabled" variant = None
     | _ -> false);
  (* {env:} empty name stays literal *)
  check "env empty literal"
    (Config.substitute_env ~getenv:(fun _ -> Some "x") "{env:}" = "{env:}");
  (* session permissions enter policy after agent rules *)
  let policy =
    Permission.policy_for
      [ { Permission.action = "*"; resource = "*"; effect = Permission.Allow } ]
      (Some
         (parse
            {|[{"action":"shell","resource":"*","effect":"deny"}]|}))
  in
  check "session deny wins"
    ((Permission.evaluate policy "shell" "ls").effect = Permission.Deny);
  check "session rules malformed dropped"
    (Permission.rules_of_json (Some (parse {|[{"action":1}]|})) = []);
  (* general has no subagent deny; browser deny after config *)
  let registry =
    Agent.apply_config ~home:"/home/u"
      (Agent.registry_of (Agent.builtins ~home:"/home/u" ()))
      (match
         Config.decode
           (normalize
              {|{"agents":{"custom":{"description":"c"}},"permission":{"browser":"allow"}}|})
       with
       | Ok (config, _) -> config
       | Error _ -> failwith "decode")
  in
  let general = Option.get (Agent.get registry "general") in
  check "general subagent not denied"
    ((Permission.evaluate
        (Permission.from_rules [ general.Agent.permissions ])
        "subagent" "explore")
       .effect
     <> Permission.Deny);
  let custom = Option.get (Agent.get registry "custom") in
  check "custom agent browser denied"
    ((Permission.evaluate
        (Permission.from_rules [ custom.Agent.permissions ])
        "browser" "*")
       .effect
     = Permission.Deny);
  let build = Option.get (Agent.get registry "build") in
  check "config cannot reopen browser"
    ((Permission.evaluate
        (Permission.from_rules [ build.Agent.permissions ])
        "browser" "*")
       .effect
     = Permission.Deny);
  (* multi-document permissions append *)
  let decode text =
    match Config.decode (normalize text) with
    | Ok (config, _) -> config
    | Error _ -> failwith "decode"
  in
  let registry =
    Agent.apply_documents ~home:"/home/u"
      (Agent.registry_of (Agent.builtins ~home:"/home/u" ()))
      [
        decode {|{"agents":{"build":{"permissions":[{"action":"edit","resource":"*","effect":"deny"}]}}}|};
        decode {|{"agents":{"build":{"permissions":[{"action":"edit","resource":"src/**","effect":"allow"}]}}}|};
      ]
  in
  let build = Option.get (Agent.get registry "build") in
  let policy = Permission.from_rules [ build.Agent.permissions ] in
  check "doc permissions append deny kept"
    ((Permission.evaluate policy "edit" "other.txt").effect
     = Permission.Deny);
  check "doc permissions append allow later"
    ((Permission.evaluate policy "edit" "src/a.txt").effect
     = Permission.Allow);
  (* disabled then redefined rebuilds from default *)
  let registry =
    Agent.apply_documents ~home:"/home/u"
      (Agent.registry_of (Agent.builtins ~home:"/home/u" ()))
      [
        decode {|{"agents":{"explore":{"disabled":true}}}|};
        decode {|{"agents":{"explore":{"description":"x"}}}|};
      ]
  in
  let explore = Option.get (Agent.get registry "explore") in
  check "redefined explore primary" (explore.Agent.mode = Agent.Primary);
  check "redefined explore no system" (explore.Agent.system = None);
  (* agent markdown files load from a config directory *)
  let dir = Filename.temp_file "par63" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  Unix.mkdir (Filename.concat dir "agent") 0o755;
  Unix.mkdir (Filename.concat dir "mode") 0o755;
  let write path text =
    let channel = open_out_bin path in
    output_string channel text;
    close_out channel
  in
  write
    (Filename.concat dir "agent/reviewer.md")
    "---\ndescription: Reviews code\nmode: subagent\n---\nYou review.\n";
  write
    (Filename.concat dir "mode/plan.md")
    "---\ndescription: Custom plan\n---\nPlan body.\n";
  let documents = Agent.documents_of_directory dir in
  check "agent files two documents" (List.length documents = 2);
  let registry =
    Agent.apply_documents ~home:"/home/u"
      (Agent.registry_of (Agent.builtins ~home:"/home/u" ()))
      documents
  in
  let reviewer = Option.get (Agent.get registry "reviewer") in
  check "reviewer subagent" (reviewer.Agent.mode = Agent.Subagent);
  check "reviewer system" (reviewer.Agent.system = Some "You review.");
  let plan = Option.get (Agent.get registry "plan") in
  check "mode file overrides plan description"
    (plan.Agent.description = Some "Custom plan");
  check "mode file primary" (plan.Agent.mode = Agent.Primary);
  (* BOM frontmatter *)
  (match
     Instructions.parse_markdown
       "\xef\xbb\xbf---\nname: foo\ndescription: bar\n---\nbody"
   with
   | Some (frontmatter, _) ->
       check "bom frontmatter"
         (List.assoc_opt "name" frontmatter.Instructions.fields
          = Some (Instructions.YString "foo"))
   | None -> check "bom frontmatter" false);
  (* shell external save is the directory glob, not * *)
  let requests =
    Tool_bash.permission_requests ~cwd:"/tmp/project"
      {
        Tool_bash.command = "cd /etc && ls";
        workdir = None;
        timeout = None;
        background = None;
      }
  in
  check "external save narrowed"
    (List.exists
       (fun (request : Tool_bash.permission_request) ->
         request.action = "external_directory"
         && request.save = Some [ "/etc/*" ])
       requests);
  print_endline "test_par63 ok"
