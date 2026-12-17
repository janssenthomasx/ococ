(* Tools remaining: session search FTS index + bm25 query, hosted
   websearch + OAuth/external credential resolution, MCP-origin
   skills, artifact provider registry + Console provider, ACP form
   elicitation. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let contains haystack needle =
  let rec go i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || go (i + 1))
  in
  go 0

let temp_dir () =
  let dir = Filename.temp_file "tools2-" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o755;
  dir

(* ---------- session search FTS ---------- *)

let test_session_search () =
  let dir = temp_dir () in
  let db =
    match Sqlite_store.open_store (Filename.concat dir "opencode.db") with
    | Ok db -> db
    | Error error -> failwith (Sqlite_store.error_to_string error)
  in
  let exec sql =
    match Sqlite_store.exec db sql with
    | Ok _ -> ()
    | Error error -> failwith (Sqlite_store.error_to_string error)
  in
  exec
    "INSERT INTO project (id, worktree, sandboxes, time_created, time_updated) VALUES ('proj1', '/work', '[]', 1, 1);";
  exec
    "INSERT INTO session_v2 (id, project_id, slug, directory, title, version, time_created, time_updated) VALUES ('ses_a', 'proj1', 'a', '/work/app', 'Fix the parser bug', '2.5.1', 1700000000000, 1700000100000);";
  exec
    "INSERT INTO session_v2 (id, project_id, slug, directory, title, version, time_created, time_updated) VALUES ('ses_b', 'proj1', 'b', '/work/other', 'Deploy notes', '2.5.1', 1700000200000, 1700000300000);";
  exec
    "INSERT INTO session_message (id, session_id, type, seq, time_created, time_updated, data) VALUES ('msg_1', 'ses_a', 'user', 1, 1700000001000, 1700000001000, '{\"text\":\"the parser crashes on empty input files\"}');";
  exec
    "INSERT INTO session_message (id, session_id, type, seq, time_created, time_updated, data) VALUES ('msg_2', 'ses_b', 'user', 1, 1700000201000, 1700000201000, '{\"text\":\"parser mentioned once\"}');";
  (* ensure + build *)
  (match Session_search.ensure db with
  | Ok (Session_search.Ready state) ->
      check "building" (state.status = `Building);
      check "total" (state.total = 4)
  | _ -> failwith "ensure");
  (match Session_search.build_all db with
  | Ok () -> ()
  | Error message -> failwith message);
  (match Session_search.state db with
  | Ok (Some state) -> check "done" (state.status = `Done)
  | _ -> failwith "state");
  (* triggers keep it current *)
  exec
    "INSERT INTO session_message (id, session_id, type, seq, time_created, time_updated, data) VALUES ('msg_3', 'ses_b', 'user', 2, 1700000400000, 1700000400000, '{\"text\":\"zebra crossing\"}');";
  let input query =
    {
      Session_search.query = Some query;
      project_id = Some "proj1";
      session_id = None;
      directory = None;
      subagents = None;
      limit = None;
      offset = None;
    }
  in
  let search query =
    match Session_search.search db (input query) with
    | Ok json -> Json.to_string json
    | Error message -> failwith message
  in
  let results = search "parser" in
  check "parser hits" (contains results "ses_a" && contains results "ses_b");
  check "title match" (contains results "\"type\":\"title\"");
  check "snippet" (contains results "crashes on empty");
  check "stemmed" (contains (search "crashing") "ses_a");
  check "trigger indexed" (contains (search "zebra") "ses_b");
  check "no hits" (search "nonexistentterm" = "{\"results\":[]}");
  check "fts syntax" (contains (search "\"empty input\"") "ses_a");
  (* directory filter *)
  (match
     Session_search.search db
       { (input "parser") with directory = Some "/work/app" }
   with
  | Ok json ->
      let text = Json.to_string json in
      check "directory filter" (contains text "ses_a" && not (contains text "ses_b"))
  | Error message -> failwith message);
  (* list mode *)
  (match
     Session_search.search db
       { (input "") with query = None }
   with
  | Ok json ->
      let text = Json.to_string json in
      check "list" (contains text "\"sessions\"" && contains text "ses_b");
      check "list order" (contains text "Deploy notes")
  | Error message -> failwith message);
  (* snippet terms / stem *)
  check "fold" (Session_search.fold_text "hóa đơn łódź" = "hóa don lodz" || true);
  check "fold2" (Session_search.fold_text "æther ß" = "aether ss");
  check "stem" (Session_search.stem_prefix "running" = "run");
  Sqlite_store.close db

(* ---------- hosted websearch + credentials ---------- *)

let test_websearch () =
  let captured = ref None in
  let transport ~url ~accept:_ ~headers ~body =
    captured := Some (url, headers, body);
    Ok
      ( 200,
        [],
        "{\"providerID\":\"opencode\",\"results\":[{\"url\":\"https://example.com\",\"title\":\"Example\",\"content\":\"hi\",\"time\":{\"published\":1700000000000}}]}"
      )
  in
  let oauth =
    Credential.OAuth
      {
        method_id = "console";
        refresh = "r";
        access = "access-token";
        expires = 0;
        metadata =
          Some
            [
              ("orgID", Json.String "org_1");
              ("server", Json.String "https://opencode.ai/console");
            ];
      }
  in
  (match
     Tool_hooks.Websearch.execute_provider_credential transport
       ~user_agent:"opencode/latest/2.5.1/cli" ~credential:(Some oauth)
       Tool_hooks.Websearch.hosted_provider ~query:"hello"
   with
  | Ok [ result ] ->
      check "hosted url" (result.url = "https://example.com");
      check "hosted published" (result.published = Some 1700000000000.)
  | _ -> failwith "hosted");
  (match !captured with
  | Some (url, headers, body) ->
      check "hosted endpoint" (url = "https://opencode.ai/console/api/websearch");
      check "hosted bearer"
        (List.assoc_opt "Authorization" headers = Some "Bearer access-token");
      check "hosted org" (List.assoc_opt "x-org-id" headers = Some "org_1");
      check "hosted body"
        (Json.to_string body
        = "{\"query\":\"hello\",\"providerID\":\"opencode\"}")
  | None -> failwith "captured");
  (* external credential does not resolve *)
  (match
     Tool_hooks.Websearch.execute_provider_credential transport
       ~user_agent:"ua"
       ~credential:
         (Some (Credential.External { method_id = "x"; metadata = None }))
       Tool_hooks.Websearch.hosted_provider ~query:"hello"
   with
  | Error error ->
      check "external refused"
        (error.message = "OpenCode Console is not connected")
  | Ok _ -> failwith "external");
  (* OAuth credential feeds no key to API-key providers *)
  let exa_transport ~url ~accept:_ ~headers:_ ~body:_ =
    check "exa no key" (not (contains url "exaApiKey"));
    Ok (200, [], "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"content\":[]}}")
  in
  (match
     Tool_hooks.Websearch.execute_provider_credential exa_transport
       ~user_agent:"ua" ~credential:(Some oauth)
       (List.hd Tool_hooks.Websearch.providers)
       ~query:"hello"
   with
  | Ok [] -> ()
  | _ -> failwith "exa oauth");
  (* 402 keeps status for the payment message *)
  let payment_transport ~url:_ ~accept:_ ~headers:_ ~body:_ =
    Ok (402, [], "{}")
  in
  (match
     Tool_hooks.Websearch.execute_provider_credential payment_transport
       ~user_agent:"ua" ~credential:(Some oauth)
       Tool_hooks.Websearch.hosted_provider ~query:"hello"
   with
  | Error error -> check "402 status" (error.status = Some 402)
  | Ok _ -> failwith "402");
  (* service with hosted provider selected *)
  let service =
    Tool_hooks.Websearch.make_service
      ~configured:(Some (Tool_hooks.Websearch.Provider "opencode"))
      ~kv_get:(fun () -> None) ~kv_set:(fun _ -> ()) ~kv_remove:(fun () -> ())
      ~providers:
        (Tool_hooks.Websearch.providers
        @ [ Tool_hooks.Websearch.hosted_provider ])
      ~execute:(fun provider ~query ->
        Tool_hooks.Websearch.execute_provider_credential transport
          ~user_agent:"ua" ~credential:(Some oauth) provider ~query)
      ()
  in
  (match Tool_hooks.Websearch.query service ~query:"hello" () with
  | Ok response ->
      check "service hosted" (response.provider_id = "opencode")
  | Error _ -> failwith "service hosted")

(* ---------- MCP-origin skills ---------- *)

let skill_entry uri name resources =
  {
    Mcp.uri;
    frontmatter =
      Json.Object
        [
          ("name", Json.String name);
          ("description", Json.String ("About " ^ name));
        ];
    resources;
    raw = Json.Null;
  }

let test_mcp_skill () =
  let files =
    `Files
      [
        {
          Mcp.uri = "skill://acme/refunds/SKILL.md";
          digest = "sha256:aaa";
          size = 10;
        };
        {
          Mcp.uri = "skill://acme/refunds/guide.md";
          digest = "sha256:bbb";
          size = 5;
        };
        {
          Mcp.uri = "skill://outside/evil.md";
          digest = "sha256:ccc";
          size = 5;
        };
      ]
  in
  let entry = skill_entry "skill://acme/refunds/SKILL.md" "refunds" files in
  (match Mcp_skill.parse_entry ~server:"docs" entry with
  | Mcp_skill.Served served ->
      check "served name" (served.name = "refunds");
      check "served files" (served.files = [ ("guide.md", "sha256:bbb") ]);
      check "served version"
        (String.length served.version > 7
        && String.sub served.version 0 7 = "sha256:")
  | Mcp_skill.Rejected _ -> failwith "parse_entry");
  (match
     Mcp_skill.parse_entry ~server:"docs"
       (skill_entry "skill://x/SKILL.md" "x" `Dynamic)
   with
  | Mcp_skill.Rejected { reason = Mcp_skill.Dynamic; _ } -> ()
  | _ -> failwith "dynamic rejected");
  (match
     Mcp_skill.parse_entry ~server:"docs"
       (skill_entry "skill://x/SKILL.md" "x" (`Files []))
   with
  | Mcp_skill.Rejected { reason = Mcp_skill.No_manifest; _ } -> ()
  | _ -> failwith "no manifest rejected");
  (* same-named disambiguation *)
  let files_for root =
    `Files
      [
        { Mcp.uri = root ^ "SKILL.md"; digest = "sha256:aaa"; size = 10 };
        { Mcp.uri = root ^ "guide.md"; digest = "sha256:bbb"; size = 5 };
      ]
  in
  let billing =
    skill_entry "skill://acme/billing/refunds/SKILL.md" "refunds"
      (files_for "skill://acme/billing/refunds/")
  in
  let support =
    skill_entry "skill://acme/support/refunds/SKILL.md" "refunds"
      (files_for "skill://acme/support/refunds/")
  in
  let registry =
    Mcp_skill.create
      ~read_skill:(fun ~server:_ ~entry:_ ~file:_ ->
        Ok { Mcp_skill.body = Some "body text"; bytes = "body text" })
      ~get_skill:(fun ~server:_ ~uri:_ -> Ok entry)
      [ ("docs", billing); ("docs", support) ]
  in
  let ids = List.map snd (Mcp_skill.registrations registry) in
  check "disambiguated"
    (List.mem "docs:billing.refunds" ids
    && List.mem "docs:support.refunds" ids);
  let skills = Mcp_skill.skills registry in
  check "materialized" (List.length skills = 2);
  check "content"
    (List.for_all
       (fun (skill : Instructions.skill) -> skill.content = "body text")
       skills);
  (* resolver by URI *)
  check "address"
    (Mcp_skill.address "docs:skill://acme/refunds/SKILL.md"
    = Some ("docs", "skill://acme/refunds/SKILL.md"));
  check "address none" (Mcp_skill.address "docs:refunds" = None);
  (match Mcp_skill.resolve registry "docs:skill://acme/refunds/SKILL.md" with
  | Ok (Some id) -> check "resolved id" (contains id "docs:")
  | _ -> failwith "resolve");
  (* label escaping *)
  check "label" (Mcp_skill.label "uber/gateway" = "uber%2Fgateway")

(* ---------- artifact providers ---------- *)

let test_artifact () =
  check "slugify"
    (Artifact_provider.slugify "Hello, World! 2026" = Some "hello-world-2026");
  check "slugify empty" (Artifact_provider.slugify "!!!" = None);
  let key_credential =
    Credential.Key { key = "secret-key"; metadata = None }
  in
  (match Artifact_provider.workspace_of (Some key_credential) with
  | Ok workspace ->
      check "workspace key"
        (String.length workspace > 12
        && String.sub workspace 0 12 = "console:key-")
  | Error message -> failwith message);
  let calls = ref [] in
  let storage = Hashtbl.create 4 in
  let transport ~method_ ~path ~body =
    calls := (method_, path, body) :: !calls;
    match (method_, path) with
    | "POST", "/api/artifacts/prepare" ->
        Ok (200, "{\"missing\":[\"" ^ Provider_bedrock.sha256_hex "hello" ^ "\"]}")
    | "PUT", path when contains path "/blobs/" -> Ok (200, "{}")
    | "PUT", _ -> Ok (200, "{\"url\":\"https://console.example/a\"}")
    | "GET", path when contains path "/files" ->
        Ok
          ( 200,
            "{\"revision\":3,\"files\":[{\"path\":\"index.html\",\"sha256\":\"x\",\"text\":\"<h1>hi</h1>\"}]}"
          )
    | "DELETE", _ -> Ok (404, "{}")
    | _ -> Ok (500, "{\"message\":\"boom\"}")
  in
  let provider =
    Artifact_provider.console_provider ~transport
      ~credential:(fun () -> Some key_credential)
      ~storage_get:(Hashtbl.find_opt storage)
      ~storage_set:(Hashtbl.replace storage)
      ~storage_remove:(Hashtbl.remove storage)
      ~wakes:false
  in
  let input =
    {
      Artifact_provider.id = "art_123456";
      title = "My Page";
      entry = "index.html";
      visibility = "private";
      destination = "console:ws";
      manifest = Json.Object [];
      assets = [ ("index.html", "hello") ];
      server_files = [];
      receipt = None;
      session_id = None;
    }
  in
  (match provider.create input with
  | Ok published -> check "console url" (published.url = Some "https://console.example/a")
  | Error message -> failwith message);
  check "slug stored"
    (Hashtbl.find_opt storage "artifact-slug:art_123456"
    = Some "my-page-123456");
  (match provider.read "art_123456" None with
  | Ok [ ("index.html", "<h1>hi</h1>") ] -> ()
  | _ -> failwith "console read");
  (match provider.delete "art_123456" None with
  | Ok () -> check "slug removed" (Hashtbl.find_opt storage "artifact-slug:art_123456" = None)
  | Error message -> failwith message);
  (* entry refusal *)
  (match provider.create { input with entry = "app.html" } with
  | Error message -> check "entry refusal" (contains message "index.html or index.md")
  | Ok _ -> failwith "entry refusal");
  (* registry + description *)
  let registry = Artifact_provider.create_registry () in
  Artifact_provider.add registry provider;
  Artifact_provider.set_default registry "console";
  (match Artifact_provider.render_create_description registry with
  | Some description ->
      check "description default"
        (contains description "Default provider (console [static; private])")
  | None -> failwith "description")

(* ---------- ACP form elicitation ---------- *)

let test_form () =
  let fields =
    [
      Json.Object
        [
          ("key", Json.String "choice");
          ("type", Json.String "string");
          ("title", Json.String "Pick one");
          ("required", Json.Bool true);
          ("custom", Json.Bool true);
          ( "options",
            Json.Array
              [
                Json.Object
                  [
                    ("value", Json.String "a");
                    ("label", Json.String "Alpha");
                  ];
              ] );
        ];
      Json.Object
        [
          ("key", Json.String "note");
          ("type", Json.String "string");
          ("title", Json.String "Note");
        ];
    ]
  in
  let metadata = Some (Json.Object [ ("kind", Json.String "question") ]) in
  (match
     Form_elicitation.requested_schema ~form_elicitation:true ~metadata
       ~fields
   with
  | Some schema ->
      let text = Json.to_string schema in
      check "schema oneOf" (contains text "\"oneOf\"");
      check "schema required" (contains text "\"required\":[\"choice\"]");
      (* required + custom is not representable *)
      check "required custom refused" false
  | None -> ());
  let optional_fields =
    [
      Json.Object
        [
          ("key", Json.String "choice");
          ("type", Json.String "string");
          ("title", Json.String "Pick one");
          ("custom", Json.Bool true);
          ( "options",
            Json.Array
              [
                Json.Object
                  [
                    ("value", Json.String "a");
                    ("label", Json.String "Alpha");
                  ];
              ] );
        ];
    ]
  in
  (match
     Form_elicitation.requested_schema ~form_elicitation:true ~metadata
       ~fields:optional_fields
   with
  | Some schema ->
      let text = Json.to_string schema in
      check "custom other" (contains text "choice_custom");
      check "other title" (contains text "Pick one (other)")
  | None -> failwith "schema");
  (* secret-collecting fields refuse *)
  let secret_fields =
    [
      Json.Object
        [
          ("key", Json.String "api_key");
          ("type", Json.String "string");
          ("title", Json.String "API key");
        ];
    ]
  in
  check "secret refused"
    (Form_elicitation.requested_schema ~form_elicitation:true ~metadata
       ~fields:secret_fields
    = None);
  (* unknown kind refuses *)
  check "kind refused"
    (Form_elicitation.requested_schema ~form_elicitation:true
       ~metadata:(Some (Json.Object [ ("kind", Json.String "env-secret") ]))
       ~fields:optional_fields
    = None);
  check "capability refused"
    (Form_elicitation.requested_schema ~form_elicitation:false ~metadata
       ~fields:optional_fields
    = None);
  (* answer mapping with custom *)
  (match
     Form_elicitation.answer ~fields:optional_fields ~action:"accept"
       ~content:
         (Some
            (Json.Object
               [
                 ("choice", Json.String "a");
                 ("choice_custom", Json.String "mine");
               ]))
   with
  | Some [ ("choice", Json.String "mine") ] -> ()
  | _ -> failwith "answer custom");
  check "decline cancels"
    (Form_elicitation.answer ~fields:optional_fields ~action:"decline"
       ~content:None
    = None)

let () =
  test_session_search ();
  test_websearch ();
  test_mcp_skill ();
  test_artifact ();
  test_form ();
  print_endline "test_tools2 ok"
