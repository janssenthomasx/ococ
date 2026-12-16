open Ocaml_opencode_lib

let must_parse text =
  match Json.parse text with
  | Ok value -> value
  | Error error -> failwith (Json.error_to_string error)

let must_config text =
  match Config.parse_text text with
  | Ok (config, _) -> config
  | Error error -> failwith (Json.error_to_string error)

let () =
  (* JSONC: comments and trailing commas, as jsonc-parser allows. *)
  let value =
    must_parse
      {|{
          // line comment
          "a": [1, 2.5e3, true, null,],
          /* block */ "b": "x\né😀",
        }|}
  in
  assert (Json.find "a" value <> None);
  (match Json.find "b" value with
   | Some (Json.String s) -> assert (s = "x\n\195\169\240\159\152\128")
   | _ -> assert false);
  (* Round-trip printing preserves number text. *)
  assert (Json.to_string (must_parse {|{"n":1.50,"s":"a\"b"}|}) = {|{"n":1.50,"s":"a\"b"}|});
  assert (
    Json.to_string_pretty (must_parse {|{"a":[1]}|})
    = "{\n  \"a\": [\n    1\n  ]\n}");
  (* Error position. *)
  (match Json.parse "{\n  \"a\": tru\n}" with
   | Error error ->
       assert (error.Json.line = 2);
       assert (error.Json.column >= 8)
   | Ok _ -> assert false);
  (match Json.parse "[1 2]" with Error _ -> () | Ok _ -> assert false);
  (* Config decode: model short and explicit forms. *)
  let config =
    must_config
      {|{
          "$schema": "https://opencode.ai/config.json",
          "model": "anthropic/claude-sonnet-4#high",
          "default_agent": "build",
          "update": "notify",
          "share": "manual",
          "unknown_field": 123,
          "agents": {
            "build": {"mode": "primary", "color": "red", "steps": 10},
            "review": {"model": {"providerID": "openai", "model": "gpt-5"}}
          },
          "providers": {
            "anthropic": {"env": ["ANTHROPIC_API_KEY"], "headers": {"x-a": "1"}}
          },
          "permissions": [
            {"action": "read", "resource": "*", "effect": "allow"},
            {"action": "bash", "resource": "*", "effect": "bogus"}
          ],
          "experimental": {"mcp_apps": true}
        }|}
  in
  (match config.Config.model with
   | Some ref ->
       assert (ref.Model_ref.provider_id = "anthropic");
       assert (ref.Model_ref.model_id = "claude-sonnet-4");
       assert (ref.Model_ref.variant = Some "high")
   | None -> assert false);
  assert (config.Config.default_agent = Some "build");
  assert (config.Config.update = Some "notify");
  (match List.assoc_opt "build" (Option.value config.Config.agents ~default:[]) with
   | Some agent ->
       assert (agent.Config.mode = Some "primary");
       (* Unsupported color drops the color, not the agent. *)
       assert (agent.Config.color = None);
       assert (agent.Config.steps = Some 10)
   | None -> assert false);
  (match config.Config.permissions with
   | Some [ rule ] -> assert (rule.Config.effect = Config.Allow)
   | _ -> assert false);
  assert (List.assoc_opt "experimental" config.Config.extra <> None);
  (* Invalid scalar drops with the rest intact; root must be object. *)
  let config = must_config {|{"model": "nope", "shell": "/bin/zsh"}|} in
  assert (config.Config.model = None);
  assert (config.Config.shell = Some "/bin/zsh");
  (match Config.parse_text "[1,2]" with
   | Error _ -> ()
   | Ok _ -> assert false);
  (* {env:VAR} substitution, missing variable becomes empty. *)
  let getenv = function "MY_SHELL" -> Some "/bin/fish" | _ -> None in
  (match Config.parse_text ~getenv {|{"shell": "{env:MY_SHELL}", "username": "{env:MISSING}"}|} with
   | Ok (config, _) ->
       assert (config.Config.shell = Some "/bin/fish");
       assert (config.Config.username = Some "")
   | Error error -> failwith (Json.error_to_string error));
  (* Merge: latest scalar wins, lists concatenate, maps overlay. *)
  let low =
    must_config
      {|{"model": "openai/gpt-5", "shell": "/bin/bash",
         "permissions": [{"action": "read", "resource": "*", "effect": "allow"}],
         "instructions": ["a.md", "b.md"],
         "agents": {"build": {"system": "low", "steps": 5}},
         "providers": {"openai": {"env": ["OPENAI_API_KEY"], "name": "Low"}}}|}
  in
  let high =
    must_config
      {|{"shell": "/bin/zsh",
         "permissions": [{"action": "bash", "resource": "*", "effect": "ask"}],
         "instructions": ["b.md", "c.md"],
         "agents": {"build": {"steps": 9}},
         "providers": {"openai": {"env": ["OPENAI_KEY_2"]}}}|}
  in
  let merged = Config.merge [ low; high ] in
  assert (merged.Config.shell = Some "/bin/zsh");
  (match merged.Config.model with
   | Some ref -> assert (ref.Model_ref.provider_id = "openai")
   | None -> assert false);
  (match merged.Config.permissions with
   | Some [ first; second ] ->
       assert (first.Config.action = "read");
       assert (second.Config.action = "bash")
   | _ -> assert false);
  assert (merged.Config.instructions = Some [ "a.md"; "b.md"; "c.md" ]);
  (match List.assoc_opt "build" (Option.value merged.Config.agents ~default:[]) with
   | Some agent ->
       assert (agent.Config.system = Some "low");
       assert (agent.Config.steps = Some 9)
   | None -> assert false);
  (match List.assoc_opt "openai" (Option.value merged.Config.providers ~default:[]) with
   | Some provider ->
       assert (provider.Config.env = Some [ "OPENAI_API_KEY"; "OPENAI_KEY_2" ]);
       assert (provider.Config.name = Some "Low")
   | None -> assert false);
  print_endline "test_config ok"
