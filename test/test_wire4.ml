open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let eq name expected actual =
  if expected <> actual then
    failwith (Printf.sprintf "%s: expected %S got %S" name expected actual)

let contains haystack needle =
  let rec find i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || find (i + 1))
  in
  find 0

let temp_dir () =
  let dir = Filename.temp_file "wire4" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let write_file path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let str_field name json =
  match Json.find name json with Some (Json.String s) -> Some s | _ -> None

let diff_json file status patch additions deletions =
  Message.Object
    [
      ("file", Message.String file);
      ("patch", Message.String patch);
      ("additions", Message.Int additions);
      ("deletions", Message.Int deletions);
      ("status", Message.String status);
    ]

let () =
  let dir = temp_dir () in
  (* --- codemode diffs.ts changed: record, batch once, cap --- *)
  let seen = ref [] in
  let collector =
    Codemode_exec.make_diff_collector
      ~on_changed:(fun files _calls ->
        seen := List.length files :: !seen)
      ()
  in
  let entry file =
    {
      Codemode_exec.file;
      status = "modified";
      additions = Some 1;
      deletions = Some 0;
      patch = None;
    }
  in
  Codemode_exec.record_diff collector (entry "a.txt");
  Codemode_exec.record_diffs collector [ entry "b.txt"; entry "c.txt" ];
  Codemode_exec.record_diffs collector [];
  check "changed snapshots" (!seen = [ 3; 1 ]);
  for i = 4 to 55 do
    Codemode_exec.record_diff collector (entry (Printf.sprintf "f%d" i))
  done;
  check "collector capped at 50"
    (List.length (Codemode_exec.diff_snapshot collector) = 50);
  check "changed still fires past cap" (List.hd !seen = 50);
  (* progress metadata shape: toolCalls always, files when any *)
  let metadata =
    Codemode_exec.progress_metadata [ entry "a.txt" ]
      [
        {
          Codemode_exec.name = "edit";
          status = "completed";
          input = Some (Message.Object [ ("path", Message.String "a.txt") ]);
        };
      ]
  in
  check "progress has toolCalls" (List.mem_assoc "toolCalls" metadata);
  check "progress has files" (List.mem_assoc "files" metadata);
  check "progress omits empty files"
    (not (List.mem_assoc "files" (Codemode_exec.progress_metadata [] [])));
  (* --- Turn progress fold --- *)
  let state = Turn.empty () in
  ignore
    (Turn.reduce state
       (Turn.Tool_call
          {
            id = "call_1";
            name = "execute";
            namespace = None;
            input = Message.Object [];
            providerExecuted = None;
            native = None;
          }));
  ignore
    (Turn.reduce state
       (Turn.Tool_progress
          { id = "call_1"; metadata = [ ("files", Message.Array []) ] }));
  (match Turn.content state with
   | [ Message.Tool { state = Message.Running { metadata; _ }; _ } ] ->
       check "progress metadata replaces" (List.mem_assoc "files" metadata)
   | _ -> failwith "running tool missing");
  ignore
    (Turn.reduce state
       (Turn.Tool_result
          {
            id = "call_1";
            name = "execute";
            namespace = None;
            result =
              Message.Object
                [
                  ("type", Message.String "text");
                  ("value", Message.String "done");
                ];
            providerExecuted = None;
            native = None;
            metadata = Some [ ("toolCalls", Message.Array []) ];
          }));
  ignore
    (Turn.reduce state
       (Turn.Tool_progress
          { id = "call_1"; metadata = [ ("files", Message.Array []) ] }));
  (match Turn.content state with
   | [ Message.Tool { state = Message.Completed { metadata; _ }; _ } ] ->
       check "result metadata kept"
         (match metadata with
          | Some fields -> List.mem_assoc "toolCalls" fields
          | None -> false);
       check "settled ignores progress"
         (match metadata with
          | Some fields -> not (List.mem_assoc "files" fields)
          | None -> false)
   | _ -> failwith "completed tool missing");
  (* --- ACP completed diffs (acp/permission.ts) --- *)
  write_file (Filename.concat dir "a.txt") "hello there\n";
  let patch =
    "--- a/a.txt\n+++ b/a.txt\n@@ -1 +1 @@\n-hello world\n+hello there\n"
  in
  let metadata =
    Some
      [
        ( "files",
          Message.Array [ diff_json "a.txt" "modified" patch 1 1 ] );
      ]
  in
  let update =
    Acp.completed_tool_update ~cwd:dir ~tool_call_id:"call_1"
      ~tool_name:"edit"
      ~input:(Some (Message.Object [ ("path", Message.String "a.txt") ]))
      ~metadata ~content:[ Message.ToolText { text = "ok" } ]
  in
  let with_diffs =
    Acp.with_completed_diffs ~cwd:dir
      { Acp.tool_name = "edit"; input = None; metadata }
      update
  in
  (match Json.find "content" with_diffs with
   | Some (Json.Array parts) -> (
       match
         List.find_opt
           (fun part -> str_field "type" part = Some "diff")
           parts
       with
       | Some diff ->
           eq "completed diff path" (Filename.concat dir "a.txt")
             (Option.value (str_field "path" diff) ~default:"");
           eq "completed diff old" "hello world\n"
             (Option.value (str_field "oldText" diff) ~default:"");
           eq "completed diff new" "hello there\n"
             (Option.value (str_field "newText" diff) ~default:"")
       | None -> failwith "completed diff missing")
   | _ -> failwith "completed content missing");
  (* execute source is left alone, even with two entries for one file *)
  let execute_metadata =
    Some
      [
        ( "files",
          Message.Array
            [
              diff_json "a.txt" "modified" patch 1 1;
              diff_json "a.txt" "modified" patch 1 1;
            ] );
      ]
  in
  let execute_update =
    Acp.completed_tool_update ~cwd:dir ~tool_call_id:"call_2"
      ~tool_name:"execute" ~input:None ~metadata:execute_metadata
      ~content:[ Message.ToolText { text = "ok" } ]
  in
  check "execute update unchanged"
    (Acp.with_completed_diffs ~cwd:dir
       { Acp.tool_name = "execute"; input = None; metadata = execute_metadata }
       execute_update
    == execute_update);
  (* added: oldText null; deleted: newText empty *)
  write_file (Filename.concat dir "new.txt") "fresh\n";
  let added_metadata =
    Some
      [
        ( "files",
          Message.Array
            [
              diff_json "new.txt" "added"
                "--- /dev/null\n+++ b/new.txt\n@@ -0,0 +1 @@\n+fresh\n" 1 0;
              diff_json "gone.txt" "deleted"
                "--- a/gone.txt\n+++ /dev/null\n@@ -1 +0,0 @@\n-old\n" 0 1;
            ] );
      ]
  in
  let added_update =
    Acp.with_completed_diffs ~cwd:dir
      { Acp.tool_name = "write"; input = None; metadata = added_metadata }
      (Acp.completed_tool_update ~cwd:dir ~tool_call_id:"call_3"
         ~tool_name:"write" ~input:None ~metadata:added_metadata
         ~content:[])
  in
  (match Json.find "content" added_update with
   | Some (Json.Array parts) ->
       let diffs =
         List.filter (fun part -> str_field "type" part = Some "diff") parts
       in
       check "added+deleted diffs" (List.length diffs = 2);
       check "added oldText null"
         (Json.find "oldText" (List.hd diffs) = Some Json.Null);
       eq "deleted newText empty" ""
         (Option.value (str_field "newText" (List.nth diffs 1)) ~default:"x")
   | _ -> failwith "added content missing");
  (* permission previews come from metadata.files, not the input *)
  write_file (Filename.concat dir "b.txt") "one\n";
  let previews =
    Acp.permission_previews ~cwd:dir "edit"
      (Some
         (Message.Object
            [
              ("path", Message.String "b.txt");
              ("oldString", Message.String "one");
              ("newString", Message.String "two");
            ]))
      (Some
         (Message.Array
            [
              diff_json "b.txt" "modified"
                "--- a/b.txt\n+++ b/b.txt\n@@ -1 +1 @@\n-one\n+two\n" 1 1;
            ]))
  in
  (match previews with
   | [ preview ] ->
       eq "preview old" "one\n"
         (Option.value preview.Acp.old_text ~default:"");
       eq "preview new" "two\n" preview.new_text
   | _ -> failwith "permission preview missing");
  check "external ask has no diff preview"
    (Acp.permission_previews ~cwd:dir "external_directory"
       (Some (Message.Object [ ("filepath", Message.String "/etc") ]))
       None
    = []);
  (* --- artifact manifest deep schema + complete update --- *)
  let request_of method_ path ?(body = "") () =
    match
      Http_server.parse_request
        (Printf.sprintf "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: %d\r\n\r\n%s"
           method_ path (String.length body) body)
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
  let create manifest =
    let body =
      Json.to_string
        (Json.Object
           [
             ("title", Json.String "Site");
             ( "files",
               Json.Object
                 [
                   ("artifact.json", Json.String manifest);
                   ("dist/index.html", Json.String "<h1>site</h1>");
                 ] );
           ])
    in
    call "POST" "/api/experimental/artifacts" ~body ()
  in
  let response =
    create {|{"assets":"dist","bindings":[{"name":"db","kind":"postgres"}]}|}
  in
  check "bad binding kind refused" (response.status >= 400);
  check "bad binding kind wording"
    (contains response.body "bindings[0].kind");
  let response = create {|{"assets":"dist","bindings":[{"kind":"kv"}]}|} in
  check "binding name required" (contains response.body "bindings[0].name");
  let response =
    create {|{"assets":"dist","crons":[{"path":"/tick"}]}|}
  in
  check "cron schedule required" (contains response.body "crons[0].schedule");
  let response =
    create
      {|{"assets":"dist","bindings":[{"name":"cache","kind":"kv","migrations":"x"}]}|}
  in
  check "migrations must be strings"
    (contains response.body "bindings[0].migrations");
  (* complete update drops omitted carried files; plain update keeps *)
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
               ] );
         ])
  in
  let response = call "POST" "/api/experimental/artifacts" ~body () in
  eq "big create" "200" (string_of_int response.status);
  let id = Option.value (str_field "id" (data_of response)) ~default:"" in
  let update complete =
    let body =
      Json.to_string
        (Json.Object
           ([
              ( "files",
                Json.Object
                  [ ("index.html", Json.String "<h1>v2</h1>") ] );
            ]
           @ if complete then [ ("complete", Json.Bool true) ] else []))
    in
    call "PATCH" ("/api/experimental/artifacts/" ^ id) ~body ()
  in
  let files_of () =
    let response = call "GET" ("/api/experimental/artifacts/" ^ id) () in
    let content = data_of response in
    match
      (Json.find "files" content, Json.find "omitted" content)
    with
    | Some (Json.Object files), Some (Json.Object omitted) ->
        List.map fst files @ List.map fst omitted
    | _ -> failwith "artifact get shape"
  in
  let response = update false in
  eq "plain update" "200" (string_of_int response.status);
  check "omitted carried on plain update" (List.mem "a.txt" (files_of ()));
  let response = update true in
  eq "complete update" "200" (string_of_int response.status);
  check "omitted dropped on complete update"
    (not (List.mem "a.txt" (files_of ())));
  print_endline "test_wire4 ok"
