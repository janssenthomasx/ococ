(* par86: serve endpoints one by one against the v2.5.1 binary.
   Covers the diffs found by the endpoint sweep: builtin plugin
   ids, agent prompts/permissions, automation description, browser
   skill, catalog compatibility decode, project id, shell realpath,
   and integration form field order. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith name

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let () =
  (* plugin.list: 108 builtin ids in the binary; newer-source ids
     are absent. *)
  check "builtin count" (List.length Plugin.builtin_ids = 108);
  List.iter
    (fun id ->
      check ("absent " ^ id) (not (List.mem id Plugin.builtin_ids)))
    [
      "opencode.provider.bifrost";
      "opencode.provider.kong";
      "opencode.provider.portkey";
      "opencode.provider.openai.persistent-reminders";
      "opencode.tool.wait";
      "opencode.tool.cross-session";
      "opencode.prompt.kimi";
      "opencode.provider.claude-context-caps";
    ];
  (* agent.list: general denies subagent; explore/plan wording. *)
  let agents = Agent.builtins ~home:"/home/test" () in
  let find id = List.find (fun (a : Agent.info) -> a.id = id) agents in
  let general = find "general" in
  check "general subagent deny"
    (List.exists
       (fun (r : Permission.rule) ->
         r.action = "subagent" && r.resource = "*"
         && r.effect = Permission.Deny)
       general.permissions);
  check "explore prompt"
    (contains Agent.prompt_explore
       "Adapt your search approach based on the thoroughness level \
        specified by the caller");
  check "plan prompt"
    (contains
       (Agent.plan_selected ~home:"/home/test")
       "Discuss the plan with the user directly in the conversation. \
        Do not create or update");
  (* skill.list: browser skill ships with the binary text. *)
  check "browser skill" (contains Skill_builtins.browser_md "# In-app browser");
  check "browser description"
    (contains Skill_builtins.browser_description "in-app browser");
  (* model.list: api.compatibility reasoning_field/max_tokens_field/
     media_input decode into model compatibility, not settings. *)
  let catalog_json =
    {|{"acme":{"id":"acme","name":"Acme","env":["ACME_API_KEY"],"models":{"m1":{"id":"m1","type":"chat","name":"M1","release_date":"2026-01-01","modalities":{"input":["text"],"output":["text"]},"capabilities":{"tools":{"supported":true},"reasoning":{"supported":true},"temperature":true},"api":{"chat-completions":{"sdk":{"opencodeai":"@opencode/ai/providers/openai-compatible"},"base_url":"https://example.com/v1","compatibility":{"reasoning_field":"reasoning_content","max_tokens_field":"max_tokens","media_input":"assets"}}},"limit":{"context":1000,"output":100},"cost":{"text":{"input":{"price":0,"cache":{"read":0,"write":0}},"output":{"price":0}}}}}}}|}
  in
  let catalog =
    Models_catalog.decode_catalog (Json.parse_exn catalog_json)
  in
  (match catalog with
   | [ snapshot ] -> (
       match snapshot.Models_catalog.models with
       | [ model ] ->
           let json = Json.to_string (Models_catalog.model_to_json model) in
           check "compatibility reasoningField"
             (contains json
                "\"compatibility\":{\"reasoningField\":\"reasoning_content\",\"maxTokensField\":\"max_tokens\"");
           check "compatibility mediaInput"
             (contains json "\"mediaInput\":\"assets\"");
           check "settings clean"
             (not (contains json "\"settings\":{\"reasoningField\""))
       | _ -> failwith "catalog models")
   | _ -> failwith "catalog snapshots");
  (* project.list: non-git directory id is sha1("directory:<dir>"). *)
  check "project id directory"
    (Project_id.resolve "/nonexistent-par86-dir"
     = Project_id.sha1_hex "directory:/nonexistent-par86-dir");
  (* pty.create: shell command is the realpath (/usr/bin/bash). *)
  (match Shell_select.select (Some "/bin/sh") with
   | shell ->
       check "shell realpath"
         (shell = (try Unix.realpath "/bin/sh" with _ -> "/bin/sh")));
  (* integration.list form fields: placeholder, default, options,
     custom order. *)
  let field =
    {
      Auth_login.key = "profile";
      title = Some "Profile";
      hidden = false;
      description = None;
      required = true;
      field_type = "string";
      format = None;
      min_length = Some 1;
      max_length = None;
      pattern = Some "\\S";
      minimum = None;
      maximum = None;
      min_items = None;
      max_items = None;
      options = [];
      option_descriptions = [];
      placeholder = Some "Profile name";
      custom = true;
      default = None;
      url = None;
      when_ = [];
    }
  in
  let json = Json.to_string (Server_seed.form_field_json field) in
  check "form order"
    (contains json
       "\"pattern\":\"\\\\S\",\"placeholder\":\"Profile \
        name\",\"options\":[],\"custom\":true");
  print_endline "par86 ok"
