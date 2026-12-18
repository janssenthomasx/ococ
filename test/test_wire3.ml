open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let eq name expected actual =
  if expected <> actual then
    failwith (Printf.sprintf "%s: expected %S got %S" name expected actual)

let temp_dir () =
  let dir = Filename.temp_file "wire3" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let write_file path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let str_field name json =
  match Json.find name json with Some (Json.String s) -> Some s | _ -> None

let () =
  let dir = temp_dir () in
  (* --- ACP permission previews (acp/permission.ts) --- *)
  write_file (Filename.concat dir "a.txt") "hello world\n";
  let request =
    Permission.make_request ~session_id:"ses_1" ~action:"edit"
      ~resources:[ "a.txt" ] ~save:[ "a.txt" ]
      ~source:{ Permission.message_id = "msg_1"; id = "call_1" }
      ~tool_name:"edit"
      ~tool_input:
        (Message.Object
           [
             ("path", Message.String "a.txt");
             ("oldString", Message.String "world");
             ("newString", Message.String "there");
           ])
      ~files:
        (Message.Array
           [
             Message.Object
               [
                 ("file", Message.String "a.txt");
                 ( "patch",
                   Message.String
                     "--- a/a.txt\n+++ b/a.txt\n@@ -1 +1 @@\n-hello world\n+hello there\n" );
                 ("additions", Message.Int 1);
                 ("deletions", Message.Int 1);
                 ("status", Message.String "modified");
               ];
           ])
      ()
  in
  let params = Acp.permission_params ~cwd:dir request in
  let tool_call = Option.get (Json.find "toolCall" params) in
  eq "acp edit name" "edit" (Option.value (str_field "name" tool_call) ~default:"");
  eq "acp edit title" "a.txt"
    (Option.value (str_field "title" tool_call) ~default:"");
  eq "acp edit kind" "edit"
    (Option.value (str_field "kind" tool_call) ~default:"");
  (match Json.find "content" tool_call with
   | Some (Json.Array [ diff ]) ->
       eq "acp diff type" "diff"
         (Option.value (str_field "type" diff) ~default:"");
       eq "acp diff old" "hello world\n"
         (Option.value (str_field "oldText" diff) ~default:"");
       eq "acp diff new" "hello there\n"
         (Option.value (str_field "newText" diff) ~default:"")
   | _ -> failwith "acp edit preview missing");
  check "acp rawInput present" (Json.find "rawInput" tool_call <> None);
  (match Json.find "locations" tool_call with
   | Some (Json.Array [ location ]) ->
       eq "acp location" (Filename.concat dir "a.txt")
         (Option.value (str_field "path" location) ~default:"")
   | _ -> failwith "acp locations missing");
  (* patch: add + update previews, multi-file title *)
  let request =
    Permission.make_request ~session_id:"ses_1" ~action:"edit"
      ~resources:[ "a.txt"; "b.txt" ] ~tool_name:"apply_patch"
      ~tool_input:
        (Message.Object
           [
             ( "patchText",
               Message.String
                 "*** Begin Patch\n\
                  *** Add File: b.txt\n\
                  +new file\n\
                  *** Update File: a.txt\n\
                  @@\n\
                  -hello world\n\
                  +hello there\n\
                  *** End Patch" );
           ])
      ()
  in
  let params = Acp.permission_params ~cwd:dir request in
  let tool_call = Option.get (Json.find "toolCall" params) in
  eq "acp patch title" "2 files"
    (Option.value (str_field "title" tool_call) ~default:"");
  (match Json.find "content" tool_call with
   | Some (Json.Array [ add; update ]) ->
       check "acp patch add oldText null"
         (Json.find "oldText" add = Some Json.Null);
       eq "acp patch add new" "new file\n"
         (Option.value (str_field "newText" add) ~default:"");
       eq "acp patch update new" "hello there\n"
         (Option.value (str_field "newText" update) ~default:"")
   | _ -> failwith "acp patch previews missing");
  (* shell: command title, rawInput gains cwd, workdir location *)
  let request =
    Permission.make_request ~session_id:"ses_1" ~action:"shell"
      ~resources:[ "ls *" ] ~tool_name:"bash"
      ~tool_input:(Message.Object [ ("command", Message.String "ls -la") ])
      ()
  in
  let params = Acp.permission_params ~cwd:dir request in
  let tool_call = Option.get (Json.find "toolCall" params) in
  eq "acp shell title" "ls -la"
    (Option.value (str_field "title" tool_call) ~default:"");
  eq "acp shell kind" "execute"
    (Option.value (str_field "kind" tool_call) ~default:"");
  (match Json.find "rawInput" tool_call with
   | Some raw ->
       eq "acp shell rawInput cwd" dir
         (Option.value (str_field "cwd" raw) ~default:"")
   | None -> failwith "acp shell rawInput missing");
  (* no tool call: action stands in, no name/rawInput *)
  let request =
    Permission.make_request ~session_id:"ses_1" ~action:"read"
      ~resources:[ ".env" ] ()
  in
  let params = Acp.permission_params ~cwd:dir request in
  let tool_call = Option.get (Json.find "toolCall" params) in
  check "acp no-tool name omitted" (Json.find "name" tool_call = None);
  check "acp no-tool rawInput omitted"
    (Json.find "rawInput" tool_call = None);
  eq "acp no-tool title" "read"
    (Option.value (str_field "title" tool_call) ~default:"");

  (* --- panel data refresh (tui_wiring.refresh_data) --- *)
  let session = Session.create_new () in
  let data =
    {
      Tui_wiring.empty_data with
      usage_lines = [ "old usage" ];
      screens =
        {
          Tui_screens.default_data with
          diff_base = Some "main";
          diff_source = "branch";
        };
    }
  in
  let state =
    Tui_wiring.create_state ~width:120 ~height:30 ~directory:dir ~data
      session
  in
  let state = Tui_app.open_panel state Tui_app.Usage in
  let fresh =
    {
      Tui_wiring.empty_data with
      usage_lines = [ "fresh usage" ];
      model_variants = [ ("opencode/m", [ "high" ]) ];
    }
  in
  let state = Tui_wiring.refresh_data state fresh in
  check "refresh usage lines" (state.usage_lines = [ "fresh usage" ]);
  check "refresh model variants"
    (state.model_variants = [ ("opencode/m", [ "high" ]) ]);
  check "refresh keeps diff base" (state.screens.diff_base = Some "main");
  check "refresh keeps diff source" (state.screens.diff_source = "branch");
  check "refresh rebuilds open panel"
    (Option.map fst state.panel = Some Tui_app.Usage);
  (match state.panel with
   | Some (_, panel) ->
       check "panel shows fresh usage"
         (List.exists
            (fun line -> String.contains line 'f')
            panel.Tui_dialogs.lines)
   | None -> failwith "panel closed by refresh");

  (* --- artifact manifest/snapshot (core artifact.ts) --- *)
  let request_of method_ path ?(body = "") () =
    match
      Http_server.parse_request
        (Printf.sprintf
           "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: %d\r\n\r\n%s" method_ path
           (String.length body) body)
    with
    | Ok request -> request
    | Error message -> failwith message
  in
  let state = Server_gap.make_state ~directory:dir () in
  Server_gap.set_flags state
    (Json.Object [ ("artifacts", Json.Bool true) ]);
  let call method_ path ?body () =
    Http_server.handle ~handler:(Server_gap.handler state)
      (request_of method_ path ?body ())
  in
  let data_of response =
    match Json.parse response.Http_server.body with
    | Ok json -> (
        match Json.find "data" json with
        | Some data -> data
        | None -> failwith "missing data envelope")
    | Error e -> failwith (Json.error_to_string e)
  in
  (* manifest assets: only dist/ is public, private file dropped
     from the snapshot, entry resolved inside assets *)
  let body =
    Json.to_string
      (Json.Object
         [
           ("title", Json.String "  Site  ");
           ( "files",
             Json.Object
               [
                 ( "artifact.json",
                   Json.String {|{"assets":"dist"}|} );
                 ("dist/index.html", Json.String "<h1>site</h1>");
                 ("dist/app.js", Json.String "console.log(1)");
                 ("secret.txt", Json.String "private");
               ] );
         ])
  in
  let response = call "POST" "/api/experimental/artifacts" ~body () in
  eq "artifact manifest create" "200" (string_of_int response.status);
  let info = data_of response in
  let id = Option.value (str_field "id" info) ~default:"" in
  eq "artifact title trimmed" "Site"
    (Option.value (str_field "title" info) ~default:"");
  eq "artifact entry in assets" "index.html"
    (Option.value (str_field "entry" info) ~default:"");
  eq "artifact visibility default" "local"
    (Option.value (str_field "visibility" info) ~default:"");
  let response = call "GET" ("/api/experimental/artifacts/" ^ id) () in
  let content = data_of response in
  eq "artifact get source" "snapshot"
    (Option.value (str_field "source" content) ~default:"");
  (match Json.find "files" content with
   | Some (Json.Object files) ->
       check "snapshot keeps artifact.json"
         (List.mem_assoc "artifact.json" files);
       check "snapshot keeps dist"
         (List.mem_assoc "dist/index.html" files);
       check "snapshot drops private"
         (not (List.mem_assoc "secret.txt" files))
   | _ -> failwith "artifact get files missing");
  let response =
    call "GET" ("/api/experimental/artifacts/" ^ id ^ "/view/") ()
  in
  eq "artifact view assets entry" "<h1>site</h1>" response.body;
  let response =
    call "GET" ("/api/experimental/artifacts/" ^ id ^ "/view/app.js") ()
  in
  eq "artifact view asset" "console.log(1)" response.body;
  let response =
    call "GET"
      ("/api/experimental/artifacts/" ^ id ^ "/view/secret.txt") ()
  in
  eq "artifact view private 404" "404" (string_of_int response.status);
  (* spa/server bundles refused by the local provider *)
  let body =
    Json.to_string
      (Json.Object
         [
           ("title", Json.String "SPA");
           ( "files",
             Json.Object
               [
                 ( "artifact.json",
                   Json.String {|{"assets":"dist","spa":true}|} );
                 ("dist/index.html", Json.String "<h1>spa</h1>");
               ] );
         ])
  in
  let response = call "POST" "/api/experimental/artifacts" ~body () in
  check "artifact spa refused" (response.status >= 400);
  check "artifact spa wording"
    (let needle = "doesn't support spa" in
     let rec find i =
       i + String.length needle <= String.length response.body
       && (String.sub response.body i (String.length needle) = needle
          || find (i + 1))
     in
     find 0);
  (* inline limits: entry first, 256KiB total, omitted by size *)
  let big = String.make (200 * 1024) 'x' in
  let body =
    Json.to_string
      (Json.Object
         [
           ("title", Json.String "Big");
           ( "files",
             Json.Object
               [
                 ("index.html", Json.String "<h1>big</h1>");
                 ("a.txt", Json.String big);
                 ("b.txt", Json.String big);
               ] );
         ])
  in
  let response = call "POST" "/api/experimental/artifacts" ~body () in
  let id =
    Option.value (str_field "id" (data_of response)) ~default:""
  in
  let response = call "GET" ("/api/experimental/artifacts/" ^ id) () in
  let content = data_of response in
  (match (Json.find "files" content, Json.find "omitted" content) with
   | Some (Json.Object files), Some (Json.Object omitted) ->
       check "inline keeps entry" (List.mem_assoc "index.html" files);
       check "inline omits big a" (List.mem_assoc "a.txt" omitted);
       check "inline omits big b" (List.mem_assoc "b.txt" omitted)
   | _ -> failwith "artifact inline shape");
  print_endline "test_wire3 ok"
