open Ocaml_opencode_lib

(* Ported unit tests, next core batch: plugin/verbosity.test.ts,
   plugin/plan.test.ts, plugin/internal-flag.test.ts,
   config/overlay.test.ts, repository-cache.test.ts,
   bus-session-routing.test.ts (read-only plain text). *)

let check name condition =
  if not condition then failwith ("test_ut_core24: " ^ name)

let contains needle text =
  let nlen = String.length needle and len = String.length text in
  let rec go i =
    i + nlen <= len && (String.sub text i nlen = needle || go (i + 1))
  in
  go 0

let json text =
  match Json.parse text with Ok value -> value | Error _ -> Json.Object []

(* ---------- plugin/verbosity.test.ts ---------- *)

let () =
  let default ?options:(options : Json.t option)
      ?settings:(settings : Json.t option) ?variant:(variant : Json.t option)
      package model_id =
    Verbosity.default ~package ~model_id ~options ~settings
      ~variant_settings:variant
  in
  let openai = "@opencode/ai/providers/openai" in
  check "gpt-5.5 low" (default openai "gpt-5.5" = Some "low");
  List.iter
    (fun id ->
      check ("low " ^ id) (default openai id = Some "low"))
    [ "gpt-5.6-luna-fast"; "gpt-5.2-codex"; "gpt-5-mini-fast";
      "gpt-6-astra-pro"; "gpt-5"; "gpt-5-nano"; "gpt-5.1" ];
  List.iter
    (fun id ->
      check ("unset " ^ id) (default openai id = None))
    [ "gpt-4o"; "gpt-7"; "gpt-5.7"; "gpt-5.5-chat"; "gpt-5.4-image-2" ];
  check "chat package unset"
    (default "@opencode/ai/providers/openai/chat" "gpt-5.5" = None);
  check "openrouter unset"
    (default "@opencode/ai/providers/openrouter" "gpt-5.5" = None);
  check "configured settings block"
    (default ~settings:(json {|{"textVerbosity":"medium"}|}) openai "gpt-5.5"
     = None);
  check "null settings block"
    (default ~settings:(json {|{"textVerbosity":null}|})
       "@opencode/ai/providers/openai/responses" "gpt-6-astra"
     = None);
  check "variant null blocks"
    (default ~variant:(json {|{"textVerbosity":null}|}) openai "gpt-6-astra"
     = None);
  check "options override blocks"
    (default ~options:(json {|{"textVerbosity":"high"}|}) openai "gpt-5.5"
     = None);
  check "alias responses low"
    (default "@opencode/ai/providers/openai/responses" "gpt-6-astra"
     = Some "low");
  List.iter
    (fun (package, id) ->
      check ("gateway low " ^ package) (default package id = Some "low"))
    [
      ("@opencode/ai/providers/azure/responses", "gpt-5.5");
      ( "@opencode/ai/providers/amazon-bedrock/mantle/responses",
        "openai.gpt-6-sol" );
      ("@opencode/ai/providers/cloudflare-ai-gateway", "openai/gpt-5.6-sol");
      ("@opencode/ai/providers/vercel-ai-gateway", "openai/gpt-6-astra-fast");
    ];
  List.iter
    (fun (package, id) ->
      check ("gateway unset " ^ package) (default package id = None))
    [
      ("@opencode/ai/providers/azure/chat", "gpt-5.5");
      ("@opencode/ai/providers/amazon-bedrock", "global.openai.gpt-6-sol");
      ("@opencode/ai/providers/cloudflare-ai-gateway", "workers-ai/gpt-5.5");
      ("@opencode/ai/providers/vercel-ai-gateway", "anthropic/gpt-5.5");
    ]

(* ---------- plugin/plan.test.ts ---------- *)

let () =
  let home = "/home/plan-test" in
  let plan_directory = Agent.plan_directory ~home in
  check "plan directory" (plan_directory = "/home/plan-test/.opencode/plan");
  let agents = Agent.builtins ~home () in
  let plan = List.find (fun (a : Agent.info) -> a.id = "plan") agents in
  check "plan system unset" (plan.system = None);
  (match plan.instructions with
   | Some (Agent.Selected_unselected { selected; unselected }) ->
       check "selected plan mode" (contains "You are in Plan mode" selected);
       check "selected question tool"
         (contains "use the `question` tool when available" selected);
       check "selected no conversation"
         (not (contains "directly in the conversation" selected));
       check "selected plan files"
         (contains
            "Do not create or update plan files unless the user explicitly \
             asks you to"
            selected);
       check "selected directory" (contains plan_directory selected);
       check "selected no other files"
         (contains "Do not modify any other files" selected);
       check "unselected"
         (contains
            "You are no longer the Plan agent, so you are NO LONGER in Plan \
             mode"
            unselected)
   | _ -> failwith "plan instructions");
  let policy = Permission.from_rules [ plan.permissions ] in
  let evaluate action resource =
    (Permission.evaluate policy action resource).effect
  in
  check "edit in plan dir allow"
    (evaluate "edit" (plan_directory ^ "/work.md") = Permission.Allow);
  check "edit outside deny"
    (evaluate "edit" "/workspace/source.ts" = Permission.Deny);
  check "edit relative deny" (evaluate "edit" "source.ts" = Permission.Deny);
  check "external plan allow"
    (evaluate "external_directory" (plan_directory ^ "/*")
     = Permission.Allow);
  check "external outside allow"
    (evaluate "external_directory" "/outside/*" = Permission.Allow);
  (* blocked mutation rewrite through the tool loop *)
  let plan_cwd =
    Filename.concat "/tmp"
      (Printf.sprintf "oc-plan-%d" (Unix.getpid ()))
  in
  (try Unix.mkdir plan_cwd 0o755 with Unix.Unix_error _ -> ());
  let channel = open_out_bin (Filename.concat plan_cwd "source.ts") in
  output_string channel "a\n";
  close_out channel;
  let context =
    Tool_loop.make_context ~cwd:plan_cwd ~session_id:"ses_plan_test"
      ~policy ~agent_id:"plan" ~home ()
  in
  List.iter
    (fun tool ->
      let call =
        Tool_loop.call ~id:"call_plan_tool" ~name:tool
          (Message.Object
             [
               ("path", Message.String "source.ts");
               ("content", Message.String "x");
               ("oldString", Message.String "a");
               ("newString", Message.String "b");
               ("patchText",
                Message.String
                  "*** Begin Patch\n*** Update File: source.ts\n@@\n-a\n+b\n*** End Patch");
             ])
      in
      let settled = Tool_loop.execute_call context call in
      match settled.outcome with
      | Tool_loop.Failed error ->
          check ("blocked rewrite " ^ tool ^ ": " ^ error.message)
            (contains "outside the Plan directory" error.message
            && contains plan_directory error.message)
      | _ -> failwith ("plan blocked " ^ tool))
    [ "edit"; "write"; "patch" ]

(* ---------- plugin/internal-flag.test.ts ---------- *)

let () =
  let flags channel entries =
    Server_seed.resolve_flags ~getenv:(fun _ -> None) ~channel entries
  in
  let dev = Flag_service.gated_tools_of_flags (flags "dev" []) in
  check "dev artifact registered"
    (List.mem "opencode_artifact_create" dev.registered);
  check "dev shell registered" (List.mem "shell" dev.registered);
  check "dev interrupt registered"
    (List.mem "opencode_session_interrupt" dev.registered);
  check "dev todo off" (not (List.mem "todowrite" dev.registered));
  check "dev shell not direct" (not (List.mem "shell" dev.direct));
  let entry experimental =
    Config_load.Document
      {
        path = None;
        info =
          {
            Config.empty with
            extra = [ ("experimental", experimental) ];
          };
      }
  in
  let initial = flags "latest" [] in
  let unrelated =
    flags "latest"
      [
        Config_load.Document
          {
            path = None;
            info = { Config.empty with shell = Some "/bin/sh" };
          };
      ]
  in
  check "unrelated edit no rebuild"
    (not (Flag_service.gated_snapshot_changed initial unrelated));
  let gated_initial = Flag_service.gated_tools_of_flags initial in
  check "initial todo off"
    (not (List.mem "todowrite" gated_initial.registered));
  check "initial cancel off"
    (not (List.mem "cancel" gated_initial.registered));
  check "initial interrupt on"
    (List.mem "opencode_session_interrupt" gated_initial.registered);
  check "initial websearch direct"
    (List.mem "websearch" gated_initial.direct);
  let enabled =
    flags "latest"
      [
        entry
          (Json.Object
             [
               ("todo", Json.Bool true);
               ("artifacts", Json.Bool true);
               ("full_codemode", Json.Bool true);
             ]);
      ]
  in
  check "flag edit rebuilds"
    (Flag_service.gated_snapshot_changed initial enabled);
  let gated = Flag_service.gated_tools_of_flags enabled in
  check "todo on" (List.mem "todowrite" gated.registered);
  check "artifact on" (List.mem "opencode_artifact_create" gated.registered);
  check "cancel direct" (List.mem "cancel" gated.direct);
  check "websearch hidden full" (not (List.mem "websearch" gated.direct));
  check "clear rebuilds"
    (Flag_service.gated_snapshot_changed enabled initial)

(* ---------- config/overlay.test.ts ---------- *)

let write_file path text =
  let dir = Filename.dirname path in
  let rec mkdir_p dir =
    if dir = "" || dir = "/" || Sys.file_exists dir then ()
    else begin
      mkdir_p (Filename.dirname dir);
      try Unix.mkdir dir 0o755 with Unix.Unix_error _ -> ()
    end
  in
  mkdir_p dir;
  let channel = open_out_bin path in
  output_string channel text;
  close_out channel

let () =
  let root =
    Filename.concat "/tmp"
      (Printf.sprintf "oc-overlay-%d" (Unix.getpid ()))
  in
  let config_dir = Filename.concat root "config" in
  let repo = Filename.concat root "repo" in
  let other = Filename.concat root "other" in
  write_file (Filename.concat config_dir "opencode.json")
    {|{"experimental":{"project_overlay":true}}|};
  let paths : Global_paths.t =
    {
      home = root;
      data = Filename.concat root "data";
      cache = Filename.concat root "cache";
      config = config_dir;
      state = Filename.concat root "state";
      tmp = Filename.concat root "tmp";
      bin = Filename.concat root "bin";
      log = Filename.concat root "log";
      repos = Filename.concat root "repos";
      db = Filename.concat root "db";
    }
  in
  let sources_for start : Config_discovery.sources =
    {
      system = None;
      global = Some config_dir;
      explicit = None;
      direct = [];
      project =
        [
          (Filename.concat start ".opencode", true);
        ];
      claude = [];
      agents = [];
    }
  in
  let overlay_dir start =
    Filename.concat (Filename.concat config_dir "project")
      (Project_id.resolve start)
  in
  write_file
    (Filename.concat repo ".opencode/opencode.json")
    {|{"agents":{"helper":{"description":"from repo"}}}|};
  write_file
    (Filename.concat (overlay_dir repo) "opencode.json")
    {|{"agents":{"helper":{"description":"from overlay"},"mine":{"description":"mine"}}}|};
  let loaded =
    Config_load.load ~getenv:(fun _ -> None) ~paths
      ~sources:(sources_for repo) ~start:repo ()
  in
  let description name =
    Option.bind
      (List.assoc_opt name
         (Option.value loaded.config.agents ~default:[]))
      (fun (agent : Config.agent) -> agent.description)
  in
  check "overlay wins helper" (description "helper" = Some "from overlay");
  check "overlay mine" (description "mine" = Some "mine");
  check "overlay directory entry"
    (List.exists
       (function
         | Config_load.Directory path -> path = overlay_dir repo
         | _ -> false)
       loaded.entries);
  let elsewhere =
    Config_load.load ~getenv:(fun _ -> None) ~paths
      ~sources:(sources_for other) ~start:other ()
  in
  check "overlay project only"
    (not
       (List.exists
          (function
            | Config_load.Directory path -> path = overlay_dir repo
            | _ -> false)
          elsewhere.entries));
  (* project_overlay off in the repo config leaves it alone *)
  write_file
    (Filename.concat repo ".opencode/opencode.json")
    {|{"experimental":{"project_overlay":false},"agents":{"helper":{"description":"from repo"}}}|};
  let off =
    Config_load.load ~getenv:(fun _ -> None) ~paths
      ~sources:(sources_for repo) ~start:repo ()
  in
  check "overlay off"
    (not
       (List.exists
          (function
            | Config_load.Directory path -> path = overlay_dir repo
            | _ -> false)
          off.entries))

(* ---------- repository-cache.test.ts ---------- *)

let () =
  let root =
    Filename.concat "/tmp"
      (Printf.sprintf "oc-repo-cache-%d" (Unix.getpid ()))
  in
  let source = Filename.concat root "source" in
  let remote = Filename.concat root "origin.git" in
  let repos = Filename.concat root "repos" in
  let sh command =
    if Sys.command command <> 0 then failwith ("sh: " ^ command)
  in
  sh (Printf.sprintf "mkdir -p %s %s" source repos);
  sh
    (Printf.sprintf
       "cd %s && git init -q -b main && git config user.email t@t && git \
        config user.name t && printf 'one\\n' > README.md && git add . && \
        git commit -qm one && git clone -q --bare . %s"
       source remote);
  let reference : Repository.reference =
    {
      host = "example.com";
      path = "owner/repo";
      segments = [ "owner"; "repo" ];
      repo = "repo";
      remote;
      label = "owner/repo";
      protocol = None;
    }
  in
  let kv = Hashtbl.create 8 in
  let kv_get key = Hashtbl.find_opt kv key in
  let kv_set key value = Hashtbl.replace kv key value in
  let now = ref 1_700_000_000_000. in
  let ensure ?branch ?refresh () =
    Repository_cache.ensure ~repos ~kv_get ~kv_set ?branch ?refresh
      ~now_ms:(fun () -> !now) reference
  in
  let read path =
    let channel = open_in_bin path in
    let text = really_input_string channel (in_channel_length channel) in
    close_in channel;
    text
  in
  let initial =
    match ensure () with
    | Ok result -> result
    | Error error -> failwith (Repository_cache.error_message error)
  in
  check "cloned" (initial.status = Repository_cache.Cloned);
  check "readme one"
    (read (Filename.concat initial.local_path "README.md") = "one\n");
  sh
    (Printf.sprintf
       "cd %s && printf 'two\\n' > README.md && git commit -qam two && git \
        push -q %s main"
       source remote);
  (match ensure () with
   | Ok result -> check "daily cached" (result.status = Cached)
   | Error _ -> failwith "cached");
  check "still one"
    (read (Filename.concat initial.local_path "README.md") = "one\n");
  (* legacy record with refreshedAt, forced refresh wins *)
  Hashtbl.replace kv
    ("repository-cache:" ^ initial.local_path)
    (Json.Object
       [
         ("attemptedAt", Json.Number (Printf.sprintf "%.0f" !now));
         ("refreshedAt", Json.Number "0");
       ]);
  (match ensure () with
   | Ok result -> check "legacy cached" (result.status = Cached)
   | Error _ -> failwith "legacy");
  (match ensure ~refresh:Repository_cache.Forced () with
   | Ok result -> check "forced refreshed" (result.status = Refreshed)
   | Error _ -> failwith "forced");
  check "now two"
    (read (Filename.concat initial.local_path "README.md") = "two\n");
  (* missing checkout recreates despite recent attempt *)
  sh (Printf.sprintf "rm -rf %s" initial.local_path);
  (match ensure () with
   | Ok result -> check "recloned" (result.status = Cloned)
   | Error _ -> failwith "reclone");
  (* invalid branch typed error *)
  (match ensure ~branch:"../unsafe" () with
   | Error (Repository_cache.Invalid_branch _) -> ()
   | _ -> failwith "invalid branch");
  (* clone failure typed error *)
  let missing =
    {
      reference with
      remote = Filename.concat root "missing.git";
      path = "owner/missing";
      segments = [ "owner"; "missing" ];
    }
  in
  (match
     Repository_cache.ensure ~repos ~kv_get ~kv_set
       ~now_ms:(fun () -> !now) missing
   with
   | Error (Repository_cache.Clone_failed _) -> ()
   | _ -> failwith "clone failure");
  (* origin mismatch replaces *)
  sh
    (Printf.sprintf
       "git -C %s config remote.origin.url https://github.com/other/repo.git \
        && touch %s/stale.txt"
       initial.local_path initial.local_path);
  (match ensure () with
   | Ok result ->
       check "mismatch recloned" (result.status = Cloned);
       check "stale gone"
         (not (Sys.file_exists (Filename.concat result.local_path "stale.txt")))
   | Error _ -> failwith "mismatch")

(* ---------- bus-session-routing.test.ts ---------- *)

let () =
  let open Bus.Routing in
  let a = { directory = "/a"; workspace_id = None } in
  let b = { directory = "/b"; workspace_id = None } in
  let other_workspace = { directory = "/a"; workspace_id = Some "wrk_other" } in
  let loc_json location =
    Json.Object
      ([ ("directory", Json.String location.directory) ]
      @
      match location.workspace_id with
      | Some id -> [ ("workspaceID", Json.String id) ]
      | None -> [])
  in
  let types_of subscriber =
    List.map (fun (event : event) -> event.type_) (received subscriber)
  in
  (* workspace-only move to both owners, no duplicate same-location *)
  let bus = create () in
  seed bus "ses_routing" a;
  let first = subscribe ~scope:a bus in
  let second = subscribe ~scope:other_workspace bus in
  let moved =
    publish ~location:a bus ~type_:"session.moved"
      (Json.Object
         [
           ("sessionID", Json.String "ses_routing");
           ("location", loc_json other_workspace);
         ])
  in
  check "moved location explicit" (moved.location = Some a);
  ignore
    (publish bus ~type_:"session.text.delta"
       (Json.Object [ ("sessionID", Json.String "ses_routing") ]));
  ignore
    (publish bus ~type_:"session.moved"
       (Json.Object
          [
            ("sessionID", Json.String "ses_routing");
            ("location", loc_json other_workspace);
          ]));
  ignore (publish bus ~type_:"test.routing.done" (Json.Object []));
  check "first move+done"
    (types_of first = [ "session.moved"; "test.routing.done" ]);
  check "second move+delta+same+done"
    (types_of second
     = [
         "session.moved";
         "session.text.delta";
         "session.moved";
         "test.routing.done";
       ]);
  (* existing session routing, global + listen see all, no location *)
  let bus = create () in
  seed bus "ses_routing" a;
  let first = subscribe ~scope:a bus in
  let second = subscribe ~scope:b bus in
  let global = subscribe bus in
  let listened = ref [] in
  listen bus (fun event -> listened := event.type_ :: !listened);
  let renamed =
    publish bus ~type_:"session.renamed"
      (Json.Object
         [
           ("sessionID", Json.String "ses_routing");
           ("title", Json.String "first");
         ])
  in
  check "renamed no location" (renamed.location = None);
  ignore
    (publish bus ~type_:"session.text.delta"
       (Json.Object [ ("sessionID", Json.String "ses_routing") ]));
  ignore
    (publish bus ~type_:"test.routing.global"
       (Json.Object [ ("sessionID", Json.String "ses_routing") ]));
  ignore
    (publish ~location:b bus ~type_:"session.execution.succeeded"
       (Json.Object [ ("sessionID", Json.String "ses_routing") ]));
  ignore (publish bus ~type_:"test.routing.done" (Json.Object []));
  check "owner receives"
    (types_of first
     = [
         "session.renamed";
         "session.text.delta";
         "test.routing.global";
         "test.routing.done";
       ]);
  check "other receives broadcast+explicit"
    (types_of second
     = [
         "test.routing.global";
         "session.execution.succeeded";
         "test.routing.done";
       ]);
  check "global receives all" (List.length (received global) = 5);
  check "listen receives all" (List.length !listened = 5);
  (* fork routes through parent; deletion releases ownership *)
  let bus = create () in
  seed bus "ses_parent" a;
  let first = subscribe ~scope:a bus in
  let second = subscribe ~scope:b bus in
  ignore
    (publish bus ~type_:"session.forked"
       (Json.Object
          [
            ("sessionID", Json.String "ses_child");
            ("parentID", Json.String "ses_parent");
          ]));
  ignore
    (publish bus ~type_:"session.execution.succeeded"
       (Json.Object [ ("sessionID", Json.String "ses_child") ]));
  ignore
    (publish bus ~type_:"session.deleted"
       (Json.Object [ ("sessionID", Json.String "ses_child") ]));
  ignore
    (publish bus ~type_:"session.text.delta"
       (Json.Object [ ("sessionID", Json.String "ses_child") ]));
  ignore (publish bus ~type_:"test.routing.done" (Json.Object []));
  check "fork+child+delete to owner, missing broadcast"
    (types_of first
     = [
         "session.forked";
         "session.execution.succeeded";
         "session.deleted";
         "session.text.delta";
         "test.routing.done";
       ]);
  check "other only missing+done"
    (types_of second = [ "session.text.delta"; "test.routing.done" ]);
  (* silent replay updates ownership, published replay routed *)
  let bus = create () in
  seed bus "ses_routing" a;
  let first = subscribe ~scope:a bus in
  let second = subscribe ~scope:b bus in
  ignore
    (replay bus ~id:"evt_replay" ~type_:"session.moved"
       (Json.Object
          [
            ("sessionID", Json.String "ses_routing");
            ("location", loc_json b);
          ]));
  ignore
    (publish bus ~type_:"session.text.delta"
       (Json.Object [ ("sessionID", Json.String "ses_routing") ]));
  ignore (publish bus ~type_:"test.routing.done" (Json.Object []));
  check "silent replay reroutes"
    (types_of first = [ "test.routing.done" ]
    && types_of second = [ "session.text.delta"; "test.routing.done" ]);
  print_endline "test_ut_core24 ok"
