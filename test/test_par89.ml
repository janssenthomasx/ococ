(* par89 (Astra 0.1.33 report, group 64899):
   1. permission.asked / list / get carry metadata.files (the
      FileDiff.Info array) instead of dropping it;
   2. remote run --fork failure errors instead of silently
      continuing the original session;
   3. Code Mode instructions state the real executor language
      (confined OCaml subset), not JavaScript. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par89: " ^ name)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let files_json =
  Message.Array
    [
      Message.Object
        [
          ("file", Message.String "a.txt");
          ("patch", Message.String "@@ -1 +1 @@\n-old\n+new");
          ("additions", Message.Int 1);
          ("deletions", Message.Int 1);
          ("status", Message.String "modified");
        ];
    ]

let expected_files =
  Json.Array
    [
      Json.Object
        [
          ("file", Json.String "a.txt");
          ("patch", Json.String "@@ -1 +1 @@\n-old\n+new");
          ("additions", Json.Number "1");
          ("deletions", Json.Number "1");
          ("status", Json.String "modified");
        ];
    ]

let metadata_of json =
  match Json.find "metadata" json with
  | Some metadata -> metadata
  | None -> failwith "par89: metadata missing"

let () =
  (* 1. files + string metadata both survive, at every
     serialization point *)
  let request =
    Permission.make_request ~id:"per_par89" ~session_id:"ses_par89"
      ~action:"edit" ~resources:[ "a.txt" ]
      ~metadata:[ ("title", "Edit a.txt") ] ~files:files_json ()
  in
  List.iter
    (fun (name, json) ->
      let metadata = metadata_of json in
      check (name ^ " files") (Json.find "files" metadata = Some expected_files);
      check (name ^ " string metadata kept")
        (Json.find "title" metadata = Some (Json.String "Edit a.txt")))
    [
      ("permission.asked", Server_events.permission_request_json request);
      ("permission list/get", Server_handlers.permission_request_json request);
    ];
  (* permission.request.list (server_gap) reads the pending set *)
  check "register pending" (Permission.register_pending request);
  let response = Server_gap.permission_request_list Server_gap.default_state in
  (match Json.parse response.Http_server.body with
  | Ok json -> (
      match Json.find "data" json with
      | Some (Json.Array items) ->
          let mine =
            List.find_opt
              (fun item -> Json.find "id" item = Some (Json.String "per_par89"))
              items
          in
          (match mine with
          | Some item ->
              check "permission.request.list files"
                (Json.find "files" (metadata_of item) = Some expected_files)
          | None -> check "permission.request.list contains request" false)
      | _ -> check "permission.request.list data" false)
  | Error _ -> check "permission.request.list body" false);
  Permission.remove_pending "per_par89";
  (* files alone still produce metadata; neither -> no metadata *)
  let files_only =
    Permission.make_request ~session_id:"ses_par89" ~action:"edit"
      ~resources:[ "a.txt" ] ~files:files_json ()
  in
  check "files-only metadata (asked)"
    (Json.find "files"
       (metadata_of (Server_events.permission_request_json files_only))
     = Some expected_files);
  check "files-only metadata (handlers)"
    (Json.find "files"
       (metadata_of (Server_handlers.permission_request_json files_only))
     = Some expected_files);
  let bare =
    Permission.make_request ~session_id:"ses_par89" ~action:"edit"
      ~resources:[ "a.txt" ] ()
  in
  check "bare request has no metadata (asked)"
    (Json.find "metadata" (Server_events.permission_request_json bare) = None);
  check "bare request has no metadata (handlers)"
    (Json.find "metadata" (Server_handlers.permission_request_json bare)
     = None);
  (* inbound: POST permission create with metadata.files keeps it
     on the pending request, so list/get/asked can carry it back *)
  let store = Session_store.create_store () in
  let session =
    match Session_store.create store () with
    | Ok session -> session
    | Error _ -> failwith "par89: create session"
  in
  let ctx = Server_handlers.make_context ~directory:"/work" store in
  let body =
    {|{"action":"edit","resources":["a.txt"],"metadata":{"title":"Edit a.txt","files":[{"file":"a.txt","patch":"@@ -1 +1 @@","additions":1,"deletions":1,"status":"modified"}]}}|}
  in
  let http_request =
    match
      Http_server.parse_request
        (Printf.sprintf
           "POST /api/session/%s/permission HTTP/1.1\r\nhost: \
            localhost\r\ncontent-length: %d\r\n\r\n%s"
           session.Session.id (String.length body) body)
    with
    | Ok request -> request
    | Error message -> failwith message
  in
  let response =
    Http_server.handle ~handler:(Server_handlers.handler ctx) http_request
  in
  check "permission create ok" (response.Http_server.status < 300);
  let pending =
    List.find_opt
      (fun (r : Permission.request) -> r.session_id = session.Session.id)
      (Permission.pending_requests ())
  in
  (match pending with
  | Some r ->
      check "inbound files kept on request" (r.files <> None);
      let metadata =
        metadata_of (Server_handlers.permission_request_json r)
      in
      (match Json.find "files" metadata with
      | Some (Json.Array [ file ]) ->
          check "inbound files round-trip"
            (Json.find "file" file = Some (Json.String "a.txt"))
      | _ -> check "inbound files round-trip" false);
      check "inbound string metadata kept"
        (Json.find "title" metadata = Some (Json.String "Edit a.txt"));
      Permission.remove_pending r.id
  | None -> check "permission create pending" false);

  (* 3. Code Mode instructions match the OCaml executor *)
  let catalog =
    System_prompt.codemode_catalog
      [
        {
          System_prompt.path = "github.get_issue";
          description = "Get an issue";
          signature = "(input: { id: string })";
          pinned = true;
          namespace_description = [ "GitHub tools" ];
        };
      ]
  in
  check "catalog says OCaml"
    (contains catalog "only work as OCaml inside the `execute`");
  check "catalog no JavaScript claim"
    (not (contains catalog "only work as JavaScript"));
  check "catalog no await call form" (not (contains catalog "await tools."));
  check "catalog OCaml call form"
    (contains catalog "tools.ns.tool_name { field = value }");
  check "catalog search form" (contains catalog "- search \"query\"");
  let header = Codemode.header in
  check "codemode header says OCaml"
    (contains header "only work as OCaml inside `execute`");
  check "codemode header no JavaScript claim"
    (not (contains header "only work as JavaScript"));
  check "codemode header no await call form"
    (not (contains header "await tools."));
  check "codemode header search form" (contains header "search \"query\"");
  let description =
    Codemode.execute_description_with_agents ~agents:false ~full:false
      ~repl:false ~wait:false
  in
  check "execute description says OCaml"
    (contains description "Run OCaml in a confined Code Mode runtime");
  check "execute description no JavaScript"
    (not (contains description "JavaScript"));
  let schema_text =
    Json.to_string
      (Session_cmd.json_of_message_json (Codemode_exec.input_schema ()))
  in
  check "execute input schema says OCaml"
    (contains schema_text "OCaml to run in the Code Mode runtime");
  check "execute input schema no JavaScript"
    (not (contains schema_text "JavaScript to run"));

  (* 2. remote fork: static assertion (the path needs a live
     server) -- the fork branch must not fall back to the
     original session id *)
  let repo_root () =
    let rec go dir depth =
      if
        Sys.file_exists (Filename.concat dir "lib/cli.ml")
        && Sys.file_exists (Filename.concat dir "dune-project")
      then dir
      else if depth = 0 then failwith "par89: repo root not found"
      else go (Filename.dirname dir) (depth - 1)
    in
    go (Sys.getcwd ()) 8
  in
  let cli_source =
    let path = Filename.concat (repo_root ()) "lib/cli.ml" in
    let channel = open_in_bin path in
    let text = really_input_string channel (in_channel_length channel) in
    close_in channel;
    text
  in
  let fork_at =
    let needle = "\"/api/session/\" ^ id ^ \"/fork\"" in
    let h = String.length cli_source and n = String.length needle in
    let rec go i =
      if i + n > h then failwith "par89: remote fork call not found"
      else if String.sub cli_source i n = needle then i
      else go (i + 1)
    in
    go 0
  in
  let fork_branch =
    String.sub cli_source fork_at
      (min 600 (String.length cli_source - fork_at))
  in
  check "remote fork success takes new id"
    (contains fork_branch "Some (Json.String forked) -> Some forked");
  check "remote fork failure does not reuse original id"
    (not (contains fork_branch "Some id)"));
  check "remote fork failure is None (fail Session not found)"
    (contains fork_branch "| _ -> None" && contains fork_branch "| None -> None");
  print_endline "test_par89 ok"
