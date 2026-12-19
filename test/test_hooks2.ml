(* Host-hook tools: skill/wait/cancel/request_secret leaves,
   websearch service + provider parsing, model table gates, and
   dispatch through Tool_loop with host handlers. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let rec go i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || go (i + 1))
  in
  go 0

let allow_all =
  Permission.from_rules
    [ [ { Permission.action = "*"; resource = "*"; effect = Permission.Allow } ] ]

let completed_text settled =
  match settled.Tool_loop.outcome with
  | Tool_loop.Completed { content = [ Message.ToolText { text } ]; _ } -> text
  | _ -> failwith "expected completed text"

let failed_message settled =
  match settled.Tool_loop.outcome with
  | Tool_loop.Failed error -> error.message
  | _ -> failwith "expected failure"

let () =
  (* ---- skill leaf ---- *)
  let dir = Filename.temp_file "skill" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let skill_dir = Filename.concat dir "demo" in
  Unix.mkdir skill_dir 0o755;
  let write path text =
    let channel = open_out_bin path in
    output_string channel text;
    close_out channel
  in
  write (Filename.concat skill_dir "SKILL.md") "# Demo\nDo the thing.\n";
  write (Filename.concat skill_dir "ref.md") "reference";
  Unix.mkdir (Filename.concat skill_dir "node_modules") 0o755;
  write
    (Filename.concat (Filename.concat skill_dir "node_modules") "x.js")
    "ignored";
  let skill : Instructions.skill =
    {
      id = "demo";
      name = "demo";
      description = Some "Demo skill";
      autoinvoke = None;
      path = Filename.concat skill_dir "SKILL.md";
      content = "# Demo\nDo the thing.\n";
      files = [];
    }
  in
  (match
     Tool_hooks.Skill.execute ~authorize:(fun _ -> true)
       ~resolve:(fun id -> Ok (if id = "demo" then Some skill else None))
       { Tool_hooks.Skill.id = "demo" }
   with
  | Ok result ->
      check "skill content shape"
        (contains result.content "<skill_content name=\"demo\">"
        && contains result.content "Base directory for this skill: "
        && contains result.content "ref.md"
        && not (contains result.content "x.js")
        && result.output.directory = skill_dir)
  | Error message -> failwith ("skill execute: " ^ message));
  (match
     Tool_hooks.Skill.execute ~authorize:(fun _ -> true)
       ~resolve:(fun _ -> Ok None) { Tool_hooks.Skill.id = "nope" }
   with
  | Error message -> check "skill missing" (message = "Unable to load skill nope")
  | Ok _ -> check "skill missing" false);

  (* ---- wait leaf ---- *)
  check "wait offered"
    (Tool_hooks.Wait.offered ~full_codemode:true ~codemode_wait:true
       ~subagent_join:false
    && not
         (Tool_hooks.Wait.offered ~full_codemode:true ~codemode_wait:true
            ~subagent_join:true));
  check "format elapsed"
    (Tool_hooks.Wait.format_elapsed 45_000 = "45s"
    && Tool_hooks.Wait.format_elapsed 120_000 = "2m"
    && Tool_hooks.Wait.format_elapsed 150_000 = "2m 30s");
  let no_jobs =
    Tool_hooks.Wait.execute ~session_id:"ses_1" ~cap_ms:1000
      ~now_ms:(fun () -> 10_000) ~jobs:(fun () -> []) ~inbox:(fun () -> [])
      ~cancel_inbox:(fun _ -> false)
      ~collect:(fun _ _ _ _ -> (Tool_hooks.Wait.Job_wake, []))
      ~get:(fun _ -> None) ~save:(fun _ -> None)
  in
  check "wait no jobs" (no_jobs = "No background jobs are currently running.");
  let steer =
    Tool_hooks.Wait.execute ~session_id:"ses_1" ~cap_ms:1000
      ~now_ms:(fun () -> 10_000) ~jobs:(fun () -> [])
      ~inbox:(fun () ->
        [
          {
            Tool_hooks.Wait.id = "msg_1";
            kind = "user";
            delivery = "steer";
            text = "hi";
            metadata = [];
          };
        ])
      ~cancel_inbox:(fun _ -> false)
      ~collect:(fun _ _ _ _ -> (Tool_hooks.Wait.Job_wake, []))
      ~get:(fun _ -> None) ~save:(fun _ -> None)
  in
  check "wait steer"
    (contains steer "Wait ended early because a user message arrived.");
  (* Queued background result is claimed inline and cancelled. *)
  let cancelled = ref [] in
  let claimed =
    Tool_hooks.Wait.execute ~session_id:"ses_1" ~cap_ms:1000
      ~now_ms:(fun () -> 10_000) ~jobs:(fun () -> [])
      ~inbox:(fun () ->
        [
          {
            Tool_hooks.Wait.id = "msg_2";
            kind = "synthetic";
            delivery = "queue";
            text =
              "<background-result kind=\"codemode\" id=\"cm_1\" \
               state=\"completed\">\nresult body\n</background-result>";
            metadata =
              [
                ("jobID", Json.String "cm_1");
                ("state", Json.String "completed");
              ];
          };
        ])
      ~cancel_inbox:(fun id ->
        cancelled := id :: !cancelled;
        true)
      ~collect:(fun _ _ _ _ -> (Tool_hooks.Wait.Job_wake, []))
      ~get:(fun _ -> None) ~save:(fun _ -> None)
  in
  check "wait claimed"
    (!cancelled = [ "msg_2" ]
    && contains claimed "Job cm_1 (completed):\nresult body");
  (* Running job settles during collect; still-running list renders. *)
  let running_job =
    Tool_hooks.Wait.job ~id:"cm_2" ~session_id:"ses_1" ~kind:"codemode"
      ~status:"running" ~started_ms:0 ()
  in
  let waited =
    Tool_hooks.Wait.execute ~session_id:"ses_1" ~cap_ms:1000
      ~now_ms:(fun () -> 65_000)
      ~jobs:(fun () -> [ running_job ])
      ~inbox:(fun () -> [])
      ~cancel_inbox:(fun _ -> false)
      ~collect:(fun claimable _ _ _ ->
        check "wait claimable" (claimable = [ "cm_2" ]);
        ( Tool_hooks.Wait.Job_wake,
          [
            {
              Tool_hooks.Wait.id = "cm_2";
              status = "completed";
              duration_ms = Some 60_000;
              body = Some "done";
              output_length = None;
            };
          ] ))
      ~get:(fun _ -> None) ~save:(fun _ -> None)
  in
  check "wait settled"
    (contains waited "Job cm_2 (completed, took 1m):\ndone"
    && contains waited "Still running:"
    && contains waited "Code Mode script, running for 1m 5s");

  (* ---- cancel leaf ---- *)
  check "cancel lines"
    (Tool_hooks.Cancel.execute
       ~outcome:(function
         | "a" -> Tool_hooks.Cancel.Cancelled
         | "b" -> Tool_hooks.Cancel.Finished
         | _ -> Tool_hooks.Cancel.Missing)
       [ "a"; "b"; "c"; "a" ]
    = "Cancelled a.\nb had already finished.\nNo running background work \
       with id c.");

  (* ---- env-secret leaf + redactor ---- *)
  check "secret name valid"
    (Tool_hooks.Env_secret.valid_name "ELEVENLABS_API_KEY"
    && not (Tool_hooks.Env_secret.valid_name "lower")
    && not (Tool_hooks.Env_secret.valid_name "1ABC"));
  let summaries =
    [
      {
        Tool_hooks.Env_secret.name = "MY_KEY";
        scope = Tool_hooks.Env_secret.Global;
      };
      {
        Tool_hooks.Env_secret.name = "MY_KEY";
        scope = Tool_hooks.Env_secret.Project;
      };
    ]
  in
  (match
     Tool_hooks.Env_secret.execute ~authorize:(fun _ -> true)
       ~list:(fun () -> summaries)
       ~ask:(fun _ -> Tool_hooks.Env_secret.Cancelled None)
       {
         Tool_hooks.Env_secret.name = "MY_KEY";
         reason = None;
         scope = None;
       }
   with
  | Ok result ->
      check "secret already set project wins"
        (result.output.status = "already_set"
        && result.output.scope = Tool_hooks.Env_secret.Project
        && contains result.content "already set (project scope)")
  | Error message -> failwith ("env-secret: " ^ message));
  (match
     Tool_hooks.Env_secret.execute ~authorize:(fun _ -> true)
       ~list:(fun () -> [])
       ~ask:(fun _ ->
         Tool_hooks.Env_secret.Answered { status = "skipped"; scope = None })
       {
         Tool_hooks.Env_secret.name = "NEW_KEY";
         reason = Some "needed";
         scope = None;
       }
   with
  | Error message ->
      check "secret skipped"
        (message = "The user chose not to provide NEW_KEY now.")
  | Ok _ -> check "secret skipped" false);
  let redactor =
    Tool_hooks.Env_secret.create_redactor
      [ ("MY_KEY", "supersecretvalue") ] []
  in
  check "redactor active" redactor.active;
  check "redactor text"
    (redactor.text "key is supersecretvalue ok"
    = "key is [REDACTED:MY_KEY] ok");
  check "redactor base64 variant"
    (contains
       (redactor.text
          ("b64 " ^ Tool_hooks.Env_secret.base64 "supersecretvalue"))
       "[REDACTED:MY_KEY]");

  (* ---- websearch service ---- *)
  let kv = ref None in
  let calls = ref [] in
  let service =
    Tool_hooks.Websearch.make_service ~configured:None
      ~kv_get:(fun () -> !kv)
      ~kv_set:(fun value -> kv := Some value)
      ~kv_remove:(fun () -> kv := None)
      ~execute:(fun provider ~query ->
        calls := provider.id :: !calls;
        if provider.id = "exa" then
          Error
            (Tool_hooks.Websearch.execute_error ~status:429
               ~retry_after:"60" "rate limited")
        else
          Ok
            [
              {
                Tool_web.Websearch.url = "https://example.com";
                title = Some query;
                content = Some "hit";
                published = None;
              };
            ])
      ~now_ms:(fun () -> 1_000_000) ~random:(fun () -> 0.0) ()
  in
  (match Tool_hooks.Websearch.query service ~query:"ocaml" () with
  | Error Tool_web.Websearch.Provider_required ->
      check "websearch provider required" true
  | _ -> check "websearch provider required" false);
  Tool_hooks.Websearch.select service Tool_hooks.Websearch.Random;
  check "websearch kv selection"
    (!kv = Some (Json.String "random"));
  (match Tool_hooks.Websearch.query service ~query:"ocaml" () with
  | Ok response ->
      (* random picks exa first (plugin order), 429 cools it down,
         failover lands on the next provider. *)
      check "websearch failover"
        (response.provider_id <> "exa" && List.mem "exa" !calls)
  | Error _ -> check "websearch failover" false);
  check "websearch config selection"
    (Tool_hooks.Websearch.selection_of_config
       (Json.Object [ ("provider", Json.String "tavily") ])
    = Some (Tool_hooks.Websearch.Provider "tavily")
    && Tool_hooks.Websearch.selection_of_config (Json.Bool false)
       = Some Tool_hooks.Websearch.Disabled);

  (* ---- provider parsing ---- *)
  let exa_results =
    Tool_hooks.Websearch.parse_exa_results
      "Title: Example\nURL: https://example.com\nPublished: \
       2026-01-02T03:04:05.000Z\nHighlights:\nSome highlight\n\n---\n\n\
       Title: N/A\nURL: https://example.org\nText:\nBody text"
  in
  check "exa parse"
    (List.length exa_results = 2
    && (List.nth exa_results 0).title = Some "Example"
    && (List.nth exa_results 0).published <> None
    && (List.nth exa_results 1).title = None
    && (List.nth exa_results 1).content = Some "Body text");
  let transport ~url ~accept:_ ~headers:_ ~body:_ =
    if contains url "tavily" then
      Ok
        ( 200,
          [],
          "{\"results\":[{\"title\":\"T\",\"url\":\"https://t.example\",\
           \"content\":\"C\"}]}" )
    else if contains url "parallel" then
      Ok
        ( 200,
          [],
          "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"content\":[],\
           \"structuredContent\":{\"results\":[{\"url\":\"https://p.example\",\
           \"title\":\"P\",\"publish_date\":\"2026-01-02\",\"excerpts\":[\"one\",\
           \"two\"]}]}}}" )
    else
      Ok
        ( 200,
          [],
          "data: {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"isError\":true,\
           \"content\":[{\"type\":\"text\",\"text\":\"quota exhausted\"}]}}\n\n" )
  in
  let provider id =
    List.find
      (fun (p : Tool_hooks.Websearch.provider) -> p.id = id)
      Tool_hooks.Websearch.providers
  in
  (match
     Tool_hooks.Websearch.execute_provider transport ~user_agent:"opencode"
       ~credential:None (provider "tavily") ~query:"q"
   with
  | Ok [ hit ] ->
      check "tavily parse" (hit.url = "https://t.example" && hit.title = Some "T")
  | _ -> check "tavily parse" false);
  (match
     Tool_hooks.Websearch.execute_provider transport ~user_agent:"opencode"
       ~credential:(Some "key") (provider "parallel") ~query:"q"
   with
  | Ok [ hit ] ->
      check "parallel parse"
        (hit.content = Some "one\n\ntwo" && hit.published <> None)
  | _ -> check "parallel parse" false);
  (match
     Tool_hooks.Websearch.execute_provider transport ~user_agent:"opencode"
       ~credential:None (provider "exa") ~query:"q"
   with
  | Error error ->
      check "mcp tool error"
        (error.mcp_message = Some "quota exhausted")
  | Ok _ -> check "mcp tool error" false);

  (* ---- model table gates ---- *)
  let names tools =
    List.map (fun (tool : Provider_openai.tool) -> tool.name) tools
  in
  let full_mode = { Codemode.plain_mode with full = true } in
  check "plain has skill not wait/cancel/secret"
    (let plain = names (Lazy.force Runner_provider.default_tools) in
     List.mem "skill" plain && not (List.mem "wait" plain)
     && not (List.mem "cancel" plain)
     && not (List.mem "request_secret" plain));
  check "full+wait+env gates"
    (let tools =
       names
         (Runner_provider.model_tools ~mode:full_mode ~wait:true
            ~env_secrets:true ~websearch:true ())
     in
     List.mem "wait" tools && List.mem "cancel" tools
     && List.mem "request_secret" tools && List.mem "skill" tools);
  check "subagent description wait variant"
    (let tools = Runner_provider.model_tools ~wait:true () in
     let subagent =
       List.find (fun (t : Provider_openai.tool) -> t.name = "subagent") tools
     in
     contains subagent.description "call `wait`");

  (* ---- dispatch through Tool_loop ---- *)
  let context =
    Tool_loop.make_context ~cwd:"/tmp" ~session_id:"ses_test"
      ~policy:allow_all
      ~skill_resolve:(fun id ->
        Ok (if id = "demo" then Some skill else None))
      ~wait_handler:(fun () -> Ok "No background jobs are currently running.")
      ~cancel_handler:(fun ids ->
        Ok
          (Tool_hooks.Cancel.execute
             ~outcome:(fun _ -> Tool_hooks.Cancel.Missing)
             ids))
      ~env_secret_handler:(fun input ->
        Tool_hooks.Env_secret.execute ~authorize:(fun _ -> true)
          ~list:(fun () -> summaries)
          ~ask:(fun _ -> Tool_hooks.Env_secret.Cancelled None)
          input)
      ~shell_env:(fun () -> [ ("MY_KEY", "supersecretvalue") ])
      ~redactor:(fun () -> redactor)
      ()
  in
  let run name input =
    Tool_loop.execute_call context (Tool_loop.call ~id:"c1" ~name input)
  in
  check "dispatch skill"
    (contains
       (completed_text
          (run "skill" (Message.Object [ ("id", Message.String "demo") ])))
       "<skill_content");
  check "dispatch skill missing"
    (failed_message
       (run "skill" (Message.Object [ ("id", Message.String "nope") ]))
    = "Unable to load skill nope");
  check "dispatch wait"
    (completed_text (run "wait" (Message.Object []))
    = "No background jobs are currently running.");
  check "dispatch cancel"
    (completed_text
       (run "cancel"
          (Message.Object
             [ ("ids", Message.Array [ Message.String "cm_9" ]) ]))
    = "No running background work with id cm_9.");
  check "dispatch cancel empty ids invalid"
    (contains
       (failed_message
          (run "cancel" (Message.Object [ ("ids", Message.Array []) ])))
       "ids");
  check "dispatch request_secret"
    (contains
       (completed_text
          (run "request_secret"
             (Message.Object [ ("name", Message.String "MY_KEY") ])))
       "already set (project scope)");
  (* Shell injection + scrubbing: the secret reaches the command
     environment but never the settled output. *)
  let shell_text =
    completed_text
      (run "shell"
         (Message.Object
            [ ("command", Message.String "printf %s \"$MY_KEY\"") ]))
  in
  check "shell env injected and scrubbed"
    (contains shell_text "[REDACTED:MY_KEY]"
    && not (contains shell_text "supersecretvalue"));
  print_endline "test_hooks2 ok"
