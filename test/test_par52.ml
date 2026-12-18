(* par52: serve remaining differential - session list filters/cursor,
   fs/read traversal display, catalog snapshot merge/order, skill
   builtin embedding. *)
open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let n = String.length needle and m = String.length haystack in
  let rec go i = i + n <= m && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let store = Session_store.create_store ()

let add id ~updated ?title ?archived ?project ?directory () =
  let session =
    Session.create ?title ~time_created:1000L ~time_updated:updated
      ?time_archived:archived ?projectID:project
      ~location:
        {
          Session.directory = Option.value directory ~default:"/work";
          workspaceID = None;
        }
      id
  in
  ignore (Session_store.put store session)

let () =
  add "ses_a" ~updated:3000L ~title:"Alpha" ();
  add "ses_b" ~updated:2000L ~title:"Beta" ~archived:2500L ();
  add "ses_c" ~updated:1000L ();
  add "ses_d" ~updated:4000L ~title:"Delta" ~project:"proj_2"
    ~directory:"/other" ();
  let ctx =
    Server_handlers.make_context ~directory:"/work" ~project_id:"proj_1"
      ~version:"2.5.1" store
  in
  let call path =
    let request =
      match
        Http_server.parse_request
          (Printf.sprintf "GET %s HTTP/1.1\r\nhost: localhost\r\nhost: localhost\r\ncontent-length: 0\r\n\r\n" path)
      with
      | Ok request -> request
      | Error message -> failwith message
    in
    Http_server.handle ~handler:(Server_handlers.handler ctx) request
  in
  (* archived filter *)
  let r = call "/api/session?archived=false" in
  check "archived=false excludes" (not (contains r.body "ses_b"));
  let r = call "/api/session?archived=true" in
  check "archived=true only" (contains r.body "ses_b" && not (contains r.body "ses_a"));
  let r = call "/api/session?archived=yes" in
  check "archived invalid 400" (r.status = 400);
  (* project filter + info location from session row *)
  let r = call "/api/session?project=proj_2" in
  check "project filter" (contains r.body "ses_d" && not (contains r.body "ses_a"));
  check "info location own directory" (contains r.body "\"directory\":\"/other\"");
  (* search empty includes untitled *)
  let r = call "/api/session?search=" in
  check "search empty all" (contains r.body "ses_c");
  (* cursor envelope: non-empty page both cursors, no nulls *)
  let r = call "/api/session?limit=2&archived=false" in
  check "cursor both present"
    (contains r.body "\"previous\":\"" && contains r.body "\"next\":\""
    && not (contains r.body "null"));
  (* follow next cursor only: filters carried *)
  let json = match Json.parse r.body with Ok j -> j | Error _ -> failwith "json" in
  let next =
    match Json.find "cursor" json with
    | Some cursor -> (
        match Json.find "next" cursor with
        | Some (Json.String next) -> next
        | _ -> failwith "next cursor")
    | None -> failwith "cursor"
  in
  let r2 = call ("/api/session?limit=2&cursor=" ^ next) in
  check "cursor page2 no archived" (not (contains r2.body "ses_b"));
  check "cursor page2 has ses_c" (contains r2.body "ses_c");
  (* previous from page2 returns page1 *)
  let json2 = match Json.parse r2.body with Ok j -> j | Error _ -> failwith "json2" in
  let previous =
    match Json.find "cursor" json2 with
    | Some cursor -> (
        match Json.find "previous" cursor with
        | Some (Json.String previous) -> previous
        | _ -> failwith "previous cursor")
    | None -> failwith "cursor2"
  in
  let r3 = call ("/api/session?limit=2&cursor=" ^ previous) in
  check "previous page1" (contains r3.body "ses_d" && contains r3.body "ses_a");
  (* empty page cursor nulls *)
  let r = call "/api/session?directory=/nowhere" in
  check "empty cursor nulls" (contains r.body "\"cursor\":{\"previous\":null,\"next\":null}");
  (* message type validation *)
  let r = call "/api/session/ses_a/message?type=bogus" in
  check "message type 400" (r.status = 400);
  (* model types comma not split *)
  let r = call "/api/model?types=chat,image" in
  check "types comma empty" (contains r.body "\"data\":[]");
  (* fs/read traversal display *)
  let dir = Filename.temp_file "par52" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let oc = open_out (Filename.concat dir "outside.txt") in
  output_string oc "inside";
  close_out oc;
  Server_gap.configure ~directory:dir ~project_id:"proj_1" ();
  let gap_call path =
    let request =
      match
        Http_server.parse_request
          (Printf.sprintf "GET %s HTTP/1.1\r\nhost: localhost\r\nhost: localhost\r\ncontent-length: 0\r\n\r\n" path)
      with
      | Ok request -> request
      | Error message -> failwith message
    in
    Http_server.handle ~handler:(Server_handlers.handler ctx) request
  in
  let r = gap_call "/api/fs/read/..%2F..%2Foutside.txt" in
  check "encoded traversal 404 verbatim"
    (r.status = 404 && contains r.body "../../outside.txt");
  let r = gap_call "/api/fs/read/a%2F..%2Fmissing.txt" in
  check "encoded internal dot verbatim"
    (r.status = 404 && contains r.body "a/../missing.txt");
  let r = gap_call "/api/fs/read/%ZZ" in
  check "strict decode 404 raw" (r.status = 404 && contains r.body "%ZZ");
  let r = gap_call "/api/fs/read/outside.txt" in
  check "plain read ok" (r.status = 200 && r.body = "inside");
  (* catalog snapshot merge + field order *)
  let provider =
    {
      (Models_catalog.empty_provider "p1") with
      name = "P1";
      package = "pkg";
      integration_id = Some "p1";
      settings =
        Some
          (Json.Object
             [
               ("baseURL", Json.String "https://x");
               ("timeout", Json.Number "1000");
             ]);
      headers = Some [ ("x-a", "1") ];
    }
  in
  let model = Models_catalog.empty_model "p1" "m1" in
  let json = Models_catalog.snapshot_model_json provider model in
  let text = Json.to_string json in
  check "snapshot package inherited" (contains text "\"package\":\"pkg\"");
  check "snapshot baseURL inherited" (contains text "https://x");
  check "snapshot timeout stripped" (not (contains text "timeout"));
  check "snapshot headers inherited" (contains text "\"x-a\":\"1\"");
  let keys =
    match json with Json.Object fields -> List.map fst fields | _ -> []
  in
  check "model field order"
    (List.filteri (fun i _ -> i < 5) keys
     = [ "id"; "modelID"; "providerID"; "type"; "name" ]);
  let pjson = Models_catalog.provider_to_json provider in
  let pkeys =
    match pjson with Json.Object fields -> List.map fst fields | _ -> []
  in
  check "provider field order"
    (List.filteri (fun i _ -> i < 4) pkeys
     = [ "id"; "integrationID"; "name"; "activation" ]);
  (* skill builtin content embedded *)
  check "opencode skill content"
    (String.length Skill_builtins.opencode_md > 6000);
  check "report skill content" (String.length Skill_builtins.report_md > 6000);
  check "codemode skill content"
    (String.length Skill_builtins.codemode_agents_md > 8000);
  check "api files 34" (List.length Skill_builtins.opencode_api_files = 34);
  print_endline "test_par52 ok"
