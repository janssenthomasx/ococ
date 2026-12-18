(* par85c: webfetch/websearch/question/todowrite/skill/subagent
   audit fixes against tool/plugin/{websearch,webfetch,question,
   todo,skill,subagent}.ts, websearch.ts, plugin/websearch/*.ts,
   skill.ts and session/to-session-error.ts. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let allow_all =
  Permission.from_rules
    [ [ { Permission.action = "*"; resource = "*"; effect = Permission.Allow } ] ]

let dispatch ?todo_enabled ?(full_codemode = false) ?question_ask
    ?subagent_handler ?websearch_handler ?skill_resolve ?progress name input =
  let context =
    Tool_loop.make_context ~cwd:"/tmp" ~session_id:"ses_test"
      ~message_id:"msg_1" ~policy:allow_all ?todo_enabled ~full_codemode
      ?question_ask ?subagent_handler ?websearch_handler ?skill_resolve
      ?progress ()
  in
  (context, Tool_loop.execute_call context (Tool_loop.call ~id:"call_1" ~name input))

let error_of settled =
  match settled.Tool_loop.outcome with
  | Tool_loop.Failed error -> error
  | _ -> failwith "expected failure"

(* ---------- websearch leaf ---------- *)

let () =
  let module W = Tool_web.Websearch in
  let authorize _ = Ok () in
  let required ?provider_id:_ ~query:(_ : string) () =
    Error W.Provider_required
  in
  let input = { W.query = "ocaml" } in
  (* Cancelled consent, no provider and an invalid choose answer
     all settle with the fallback wording, never "Web search
     cancelled" / bare "Unable to search the web". *)
  List.iter
    (fun select ->
      match
        W.execute_full ~authorize ~search:required ~select_provider:select
          input
      with
      | Error failure ->
          check "consent fallback"
            (failure.message = "Unable to search the web for ocaml"
            && failure.type_ = "unknown" && failure.provider = None)
      | Ok _ -> failwith "consent fallback")
    [
      (fun () -> Ok W.Cancelled);
      (fun () -> Error "Unable to search the web");
    ];
  (match W.execute_full ~authorize ~search:required input with
  | Error failure ->
      check "no provider fallback"
        (failure.message = "Unable to search the web for ocaml")
  | Ok _ -> failwith "no provider");
  (* Already_selected: the lock re-check found a stored selection;
     nothing persists over it and the search runs with it. *)
  let persisted = ref [] in
  let calls = ref 0 in
  let search ?provider_id ~query:(_ : string) () =
    incr calls;
    check "already no provider id" (provider_id = None);
    if !calls = 1 then Error W.Provider_required
    else
      Ok
        {
          W.provider_id = "exa";
          results =
            [
              {
                W.url = "https://example.com";
                title = None;
                content = None;
                published = Some 0.;
              };
            ];
        }
  in
  (match
     W.execute_full ~authorize ~search
       ~select_provider:(fun () -> Ok W.Already_selected)
       ~persist_selection:(fun selection -> persisted := selection :: !persisted)
       input
   with
  | Ok result ->
      check "already no persist" (!persisted = []);
      (* published = 0 stays in the structured output but prints
         no Published line (truthiness in the leaf). *)
      check "published 0 output"
        ((List.hd result.output).published = Some 0.);
      check "published 0 content" (not (contains result.content "Published:"))
  | Error failure -> failwith failure.message);
  (* Request failure: provider error metadata + tool.execution. *)
  let progress = ref [] in
  let search ?provider_id:_ ~query:(_ : string) () =
    progress := "tavily" :: !progress;
    Error (W.Request { provider_id = "tavily"; status = Some 429; mcp_message = None })
  in
  (match W.execute_full ~authorize ~search input
   with
  | Error failure ->
      check "request metadata"
        (failure.provider = Some "tavily"
        && failure.type_ = "tool.execution"
        && failure.message = "Web search rate limited (HTTP 429)");
      check "progress provider" (!progress = [ "tavily" ])
  | Ok _ -> failwith "request failure");
  (* Description year is the current year, direct and wire. *)
  let year = (Unix.localtime (Unix.time ())).Unix.tm_year + 1900 in
  check "description year"
    (contains (W.description ()) ("The current year is " ^ string_of_int year));
  (match
     List.find_opt (fun (name, _, _) -> name = "websearch") Tool_wire.overrides
   with
  | Some (_, description, _) ->
      check "wire year"
        (contains description ("The current year is " ^ string_of_int year))
  | None -> failwith "wire websearch");
  (* Code Mode output schema: only url required. *)
  (match List.assoc_opt "websearch" Runner_provider.tool_output_schemas with
  | Some schema ->
      let text = Tool_loop.json_to_string schema in
      check "output schema optional"
        (contains text "\"required\":[\"url\"]")
  | None -> failwith "output schema")

(* ---------- websearch service progress + provider strictness ---------- *)

let () =
  let module S = Tool_hooks.Websearch in
  (* on_provider fires per attempt, including the failover. *)
  let service =
    S.make_service ~configured:(Some S.Random)
      ~kv_get:(fun () -> None) ~kv_set:(fun _ -> ()) ~kv_remove:(fun () -> ())
      ~providers:(List.filteri (fun i _ -> i < 2) S.providers)
      ~random:(fun () -> 0.)
      ~execute:(fun provider ~query:_ ->
        if provider.id = "exa" then
          Error (S.execute_error ~status:429 "rate limited")
        else Ok [])
      ()
  in
  let seen = ref [] in
  (match
     S.query service ~session_id:"ses_test"
       ~on_provider:(fun id -> seen := !seen @ [ id ])
       ~query:"q" ()
   with
  | Ok response ->
      check "failover provider" (response.provider_id = "firecrawl");
      check "progress attempts" (!seen = [ "exa"; "firecrawl" ])
  | Error _ -> failwith "failover");
  let provider id =
    List.find (fun (p : S.provider) -> p.id = id) S.providers
  in
  let transport_of body ~url:_ ~accept:_ ~headers:_ ~body:_ = Ok (200, [], body) in
  let mcp_body result =
    "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":" ^ result ^ "}"
  in
  (* Tavily: one bad item fails the whole response. *)
  (match
     S.execute_provider
       (transport_of
          "{\"results\":[{\"url\":\"https://a\",\"title\":\"A\",\"content\":\"x\"},{\"url\":\"https://b\",\"title\":\"B\"}]}")
       ~user_agent:"ua" ~credential:None (provider "tavily") ~query:"q"
   with
  | Error _ -> ()
  | Ok _ -> failwith "tavily strict");
  (* Parallel: bad excerpts / missing structuredContent fail whole. *)
  List.iter
    (fun result ->
      match
        S.execute_provider (transport_of (mcp_body result)) ~user_agent:"ua"
          ~credential:None (provider "parallel") ~query:"q"
      with
      | Error _ -> ()
      | Ok _ -> failwith "parallel strict")
    [
      "{\"content\":[],\"structuredContent\":{\"results\":[{\"url\":\"https://a\",\"excerpts\":[1]}]}}";
      "{\"content\":[]}";
      "{\"content\":[{\"type\":\"image\",\"text\":\"x\"}],\"structuredContent\":{\"results\":[]}}";
    ];
  (* Firecrawl / TinyFish: one bad item empties the whole list. *)
  let text_result text =
    mcp_body
      ("{\"content\":[{\"type\":\"text\",\"text\":"
      ^ Json.to_string (Json.String text)
      ^ "}]}")
  in
  (match
     S.execute_provider
       (transport_of
          (text_result
             "{\"data\":{\"web\":[{\"url\":\"https://a\",\"title\":\"A\"},{\"title\":\"B\"}]}}"))
       ~user_agent:"ua" ~credential:None (provider "firecrawl") ~query:"q"
   with
  | Ok [] -> ()
  | _ -> failwith "firecrawl strict");
  (match
     S.execute_provider
       (transport_of
          (text_result
             "{\"results\":[{\"url\":\"https://a\",\"title\":\"A\",\"snippet\":\"s\"},{\"url\":\"https://b\",\"title\":\"B\"}]}"))
       ~user_agent:"ua" ~credential:None (provider "tinyfish") ~query:"q"
   with
  | Ok [] -> ()
  | _ -> failwith "tinyfish strict");
  (* Exa TextOutput / hosted Response schema failures fail whole. *)
  (match
     S.execute_provider
       (transport_of (mcp_body "{\"content\":[{\"type\":\"image\"}]}"))
       ~user_agent:"ua" ~credential:None (provider "exa") ~query:"q"
   with
  | Error _ -> ()
  | Ok _ -> failwith "exa strict");
  (match
     S.execute_hosted
       (transport_of
          "{\"providerID\":\"opencode\",\"results\":[{\"url\":\"https://a\",\"time\":{}},{\"title\":\"B\",\"time\":{}}]}")
       ~credential:
         (Some (Credential.Key { key = "k"; metadata = None }))
       ~query:"q"
   with
  | Error _ -> ()
  | Ok _ -> failwith "hosted strict");
  (* TinyFish notifications/initialized must succeed. *)
  let tinyfish_transport ~url:_ ~accept:_ ~headers:_ ~body =
    match Json.find "method" body with
    | Some (Json.String "initialize") ->
        Ok (200, [ ("mcp-session-id", "sess_1") ], "{}")
    | Some (Json.String "notifications/initialized") -> Ok (500, [], "{}")
    | _ -> Ok (200, [], mcp_body "{\"content\":[]}")
  in
  (match
     S.execute_provider tinyfish_transport ~user_agent:"ua"
       ~credential:(Some "key") (provider "tinyfish") ~query:"q"
   with
  | Error error -> check "tinyfish initialized status" (error.status = Some 500)
  | Ok _ -> failwith "tinyfish initialized")

(* ---------- webfetch ---------- *)

let () =
  let module F = Tool_web.Webfetch in
  check "normalize host/port/dot/space"
    (F.normalize_url "HTTPS://EXAMPLE.COM:443/a/../b c?q=x y#frag"
     = "https://example.com/b%20c?q=x%20y");
  check "normalize tab/newline/unicode"
    (F.normalize_url "https://example.com/a\tb\n/\xc3\xa9"
     = "https://example.com/ab/%C3%A9");
  check "normalize default http port + empty path"
    (F.normalize_url "http://Example.com:80" = "http://example.com/");
  let input =
    { F.url = "https://example.com/x"; format = F.Markdown; timeout = Some 5. }
  in
  let request = F.permission_request input in
  (match request.metadata_json with
  | Some json ->
      check "timeout number metadata"
        (Json.find "timeout" json = Some (Json.Number "5"))
  | None -> failwith "metadata_json");
  let redirect = F.redirect_request input "https://other.example/y" in
  check "redirect metadata timeout"
    (List.assoc_opt "timeout" redirect.metadata = Some "5"
    && List.assoc_opt "url" redirect.metadata
       = Some "https://other.example/y");
  (match redirect.metadata_json with
  | Some json ->
      check "redirect timeout number"
        (Json.find "timeout" json = Some (Json.Number "5"))
  | None -> failwith "redirect metadata_json");
  (* Wire serialization keeps the number. *)
  let permission_request =
    Permission.make_request ~session_id:"ses_test" ~action:"webfetch"
      ~resources:[ input.url ] ~metadata:request.metadata ()
  in
  (match Permission.metadata_json permission_request with
  | Some json ->
      check "permission timeout number"
        (Json.find "timeout" json = Some (Json.Number "5"))
  | None -> failwith "permission metadata");
  (* full_codemode dispatch refuses webfetch. *)
  let _, settled =
    dispatch ~full_codemode:true "webfetch"
      (Message.Object [ ("url", Message.String "https://example.com") ])
  in
  let error = error_of settled in
  check "full codemode webfetch"
    (error.message = "Tool is not available for this request: webfetch");
  (* Plain-cause failure: curated message, type unknown. *)
  let _, settled =
    dispatch "webfetch"
      (Message.Object [ ("url", Message.String "mailto:a@b.c") ])
  in
  let error = error_of settled in
  check "webfetch unknown type"
    (error.type_ = "unknown"
    && error.message = "Unable to fetch mailto:a@b.c")

(* ---------- skill ---------- *)

let () =
  let files =
    List.init 12 (fun i -> (Printf.sprintf "f%02d.md" (11 - i), ""))
    @ [ ("SKILL.md", "") ]
  in
  Instructions.register_origin_version "srv:demo" "sha256:abc";
  let skill : Instructions.skill =
    {
      id = "srv:demo";
      name = "srv:demo";
      description = Some "demo";
      autoinvoke = None;
      path = "skill://srv:demo/SKILL.md";
      content = "body";
      files;
      origin_server = Some "srv";
    }
  in
  let prepared = Tool_hooks.Skill.prepare_files skill in
  check "virtual files sorted take 10"
    (List.length prepared = 10
    && List.hd prepared = "skill://srv:demo/f00.md"
    && List.nth prepared 9 = "skill://srv:demo/f09.md");
  let request = Tool_hooks.Skill.permission_request skill in
  check "approval resources"
    (request.resources = [ "srv:demo"; "srv:demo@sha256:abc" ]);
  check "approval save" (request.save = Some [ "srv:demo@sha256:abc" ]);
  (match
     Tool_hooks.Skill.execute_typed ~authorize:(fun _ -> true)
       ~resolve:(fun _ -> Ok (Some skill))
       { Tool_hooks.Skill.id = "srv:demo" }
   with
  | Ok result ->
      check "mcp prefix"
        (contains result.content
           "This skill comes from MCP server \"srv\", not from this machine.");
      check "virtual directory"
        (result.output.directory = "skill://srv:demo");
      check "virtual file list"
        (contains result.content "<file>skill://srv:demo/f00.md</file>")
  | Error failure -> failwith failure.message);
  (* Load failure (plain cause) is unknown; unknown skill is
     tool.execution. *)
  (match
     Tool_hooks.Skill.execute_typed ~authorize:(fun _ -> true)
       ~resolve:(fun _ -> Error "boom") { Tool_hooks.Skill.id = "x" }
   with
  | Error failure -> check "skill load unknown" (failure.type_ = "unknown")
  | Ok _ -> failwith "skill load");
  (match
     Tool_hooks.Skill.execute_typed ~authorize:(fun _ -> true)
       ~resolve:(fun _ -> Ok None) { Tool_hooks.Skill.id = "x" }
   with
  | Error failure ->
      check "skill missing type" (failure.type_ = "tool.execution")
  | Ok _ -> failwith "skill missing")

(* ---------- todowrite / question / validation ---------- *)

let () =
  let _, settled =
    dispatch ~todo_enabled:false "todowrite"
      (Message.Object [ ("todos", Message.Array []) ])
  in
  check "todo flag off"
    ((error_of settled).message
     = "Tool is not available for this request: todowrite");
  (* Effect issue paths/messages. *)
  let _, settled =
    dispatch ~todo_enabled:true "todowrite"
      (Message.Object
         [
           ( "todos",
             Message.Array
               [
                 Message.Object
                   [
                     ("content", Message.Int 1);
                     ("status", Message.String "doing");
                   ];
               ] );
         ])
  in
  let message = (error_of settled).message in
  check "todo content issue" (contains message "- todos[0].content: Expected string");
  check "todo status issue"
    (contains message
       "- todos[0].status: Expected \"pending\" | \"in_progress\" | \
        \"completed\" | \"cancelled\"");
  let _, settled =
    dispatch "question" (Message.Object [ ("questions", Message.Array []) ])
  in
  check "question empty issue"
    (contains (error_of settled).message
       "- questions: Expected a value with a length of at least 1");
  let _, settled =
    dispatch "question"
      (Message.Object
         [
           ( "questions",
             Message.Array
               [
                 Message.Object
                   [
                     ("question", Message.String "Q?");
                     ( "options",
                       Message.Array
                         [ Message.Object [ ("label", Message.String "A") ] ] );
                     ("multiple", Message.String "yes");
                   ];
               ] );
         ])
  in
  let message = (error_of settled).message in
  check "question header issue"
    (contains message "- questions[0].header: Missing key");
  check "question option issue"
    (contains message "- questions[0].options[0].description: Missing key");
  check "question multiple issue"
    (contains message "- questions[0].multiple: Expected boolean");
  (* Codemode question: form metadata tool.id is the parent
     execute call. *)
  let seen = ref None in
  let context, _ =
    dispatch
      ~question_ask:(fun request ->
        seen := Some request;
        Tool_task.Question.Answered [ ("q0", Tool_task.Question.Single "A") ])
      "question"
      (Message.Object
         [
           ( "questions",
             Message.Array
               [
                 Message.Object
                   [
                     ("question", Message.String "Q?");
                     ("header", Message.String "H");
                     ( "options",
                       Message.Array
                         [
                           Message.Object
                             [
                               ("label", Message.String "A");
                               ("description", Message.String "a");
                             ];
                         ] );
                   ];
               ] );
         ])
  in
  ignore context;
  (match !seen with
  | Some request ->
      check "question direct tool id"
        (contains (Json.to_string request.metadata) "\"id\":\"call_1\"")
  | None -> failwith "question form");
  (* Parent id set (as codemode dispatch does) wins. *)
  let seen = ref None in
  let context =
    Tool_loop.make_context ~cwd:"/tmp" ~session_id:"ses_test"
      ~message_id:"msg_1" ~policy:allow_all ~codemode:true
      ~question_ask:(fun request ->
        seen := Some request;
        Tool_task.Question.Answered [ ("q0", Tool_task.Question.Single "A") ])
      ()
  in
  context.parent_call_id := Some "call_execute";
  ignore
    (Tool_loop.execute_call context
       (Tool_loop.call ~id:"codemode:question" ~name:"question"
          (Message.Object
             [
               ( "questions",
                 Message.Array
                   [
                     Message.Object
                       [
                         ("question", Message.String "Q?");
                         ("header", Message.String "H");
                         ( "options",
                           Message.Array
                             [
                               Message.Object
                                 [
                                   ("label", Message.String "A");
                                   ("description", Message.String "a");
                                 ];
                             ] );
                       ];
                   ] );
             ])));
  (match !seen with
  | Some request ->
      check "question parent tool id"
        (contains (Json.to_string request.metadata) "\"id\":\"call_execute\"")
  | None -> failwith "question parent form")

(* ---------- subagent ---------- *)

let () =
  (* sessionID must start with ses; empty is deleted by the hook. *)
  let _, settled =
    dispatch "subagent"
      (Message.Object
         [
           ("agent", Message.String "explore");
           ("description", Message.String "d");
           ("prompt", Message.String "p");
           ("sessionID", Message.String "placeholder");
         ])
  in
  check "sessionID ses issue"
    (contains (error_of settled).message
       "- sessionID: Expected a string starting with \"ses\"");
  let _, settled = dispatch "subagent" (Message.String "nope") in
  check "subagent non-object"
    (contains (error_of settled).message "- root: Expected an object");
  let _, settled =
    dispatch "subagent"
      (Message.Object
         [
           ("agent", Message.Int 1);
           ("model", Message.Bool true);
           ("sessionID", Message.Int 2);
         ])
  in
  let message = (error_of settled).message in
  check "subagent type issues"
    (contains message "- agent: Expected string"
    && contains message "- description: Missing key"
    && contains message "- prompt: Missing key"
    && contains message "- model: Expected string"
    && contains message "- sessionID: Expected string");
  (* Progress {sessionID, status: running} reaches the surface. *)
  let progress = ref [] in
  let _, settled =
    dispatch
      ~progress:(fun ~id metadata -> progress := (id, metadata) :: !progress)
      ~subagent_handler:(fun (_input, progress) ->
        progress
          [
            ("sessionID", Message.String "ses_child");
            ("status", Message.String "running");
          ];
        Ok ("launched", None, None))
      "subagent"
      (Message.Object
         [
           ("agent", Message.String "explore");
           ("description", Message.String "d");
           ("prompt", Message.String "p");
           ("sessionID", Message.String "");
         ])
  in
  (match settled.outcome with
  | Tool_loop.Completed _ -> ()
  | _ -> failwith "subagent hosted");
  check "subagent progress"
    (!progress
     = [
         ( "call_1",
           [
             ("sessionID", Message.String "ses_child");
             ("status", Message.String "running");
           ] );
       ]);
  (* Switch / create failure wording. *)
  let store = Session_store.create_store () in
  let parent =
    match Session_store.create store ~title:"parent" () with
    | Ok session -> session
    | Error _ -> failwith "parent"
  in
  let child =
    match
      Session_store.create store ~parentID:parent.id ~agent:"explore"
        ~title:"child" ()
    with
    | Ok session -> session
    | Error _ -> failwith "child"
  in
  let agents = Agent.registry_of (Agent.builtins ~home:"/tmp" ()) in
  let input : Tool_task.Subagent.input =
    {
      agent = "general";
      description = "d";
      prompt = "p";
      model = None;
      session_id = Some child.id;
    }
  in
  (match
     Tool_task.Subagent.execute_typed ~store ~agents
       ~authorize:(fun _ -> true) ~parent_session_id:parent.id
       ~switch:(fun _ ~agent_id:_ ~model:_ -> Error "nope")
       input
   with
  | Error failure ->
      check "switch failure"
        (failure.message = "Failed to switch subagent session: " ^ child.id
        && failure.type_ = "unknown")
  | Ok _ -> failwith "switch failure");
  let input = { input with session_id = None } in
  (match
     Tool_task.Subagent.execute_typed ~store ~agents
       ~authorize:(fun _ -> true) ~parent_session_id:parent.id
       ~create_child:(fun () -> Error (`Folder_not_found "no such folder"))
       input
   with
  | Error failure ->
      check "create folder failure" (failure.message = "no such folder")
  | Ok _ -> failwith "create folder");
  (match
     Tool_task.Subagent.execute_typed ~store ~agents
       ~authorize:(fun _ -> true) ~parent_session_id:parent.id
       ~create_child:(fun () -> Error (`Other "boom"))
       input
   with
  | Error failure ->
      check "create failure"
        (failure.message = "Parent session not found: " ^ parent.id)
  | Ok _ -> failwith "create failure");
  (* No-cause failures stay tool.execution. *)
  (match
     Tool_task.Subagent.execute_typed ~store ~agents
       ~authorize:(fun _ -> true) ~parent_session_id:parent.id
       { input with agent = "nope" }
   with
  | Error failure ->
      check "unknown agent type"
        (failure.type_ = "tool.execution"
        && failure.message = "Unknown agent: nope")
  | Ok _ -> failwith "unknown agent")

(* ---------- websearch dispatch: permission metadata, error metadata ---------- *)

let () =
  let asked = ref None in
  let context =
    Tool_loop.make_context ~cwd:"/tmp" ~session_id:"ses_test"
      ~message_id:"msg_1"
      ~policy:
        (Permission.from_rules
           [
             [
               {
                 Permission.action = "websearch";
                 resource = "*";
                 effect = Permission.Ask;
               };
             ];
           ])
      ~ask:(fun request ->
        asked := Some request;
        (Permission.Once, None))
      ~websearch_handler:(fun (_input, progress) ->
        progress [ ("provider", Message.String "exa") ];
        Error
          (Tool_loop.host_failure ~type_:"tool.execution"
             ~metadata:[ ("provider", Message.String "exa") ]
             "Web search rate limited (HTTP 429)"))
      ()
  in
  let progress = ref [] in
  context.progress <-
    Some (fun ~id metadata -> progress := (id, metadata) :: !progress);
  let settled =
    Tool_loop.execute_call context
      (Tool_loop.call ~id:"call_1" ~name:"websearch"
         (Message.Object [ ("query", Message.String "ocaml") ]))
  in
  (match !asked with
  | Some request ->
      check "websearch permission metadata"
        (request.metadata = [ ("query", "ocaml") ]
        && request.resources = [ "ocaml" ] && request.save = Some [ "*" ])
  | None -> failwith "websearch ask");
  check "websearch progress"
    (!progress = [ ("call_1", [ ("provider", Message.String "exa") ]) ]);
  check "websearch error metadata"
    (Tool_loop.error_metadata settled
     = Some [ ("provider", Message.String "exa") ]);
  (match settled.content with
  | Message.Tool { state = Message.Error { metadata; _ }; _ } ->
      check "settled error metadata"
        (metadata = Some [ ("provider", Message.String "exa") ])
  | _ -> failwith "settled content");
  print_endline "test_par85c ok"
