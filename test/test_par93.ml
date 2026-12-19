(* par93: session list cursor pagination 1:1 sweep.
   Original: protocol/groups/session.ts SessionsQuery (limit
   NumberFromString+PositiveInt, ListFilter fields, cursor),
   schema/session.ts ListCursor/ListCursorInput union,
   core/session.ts list (default limit 50, cursor carries filter,
   previous/next from first/last, undefined on empty page),
   core/session/store.ts list (order desc default, time_updated+id
   tuple boundary, previous flips order, search titlePattern GLOB,
   archived/parent/directory/project/subpath conditions). *)
open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let n = String.length needle and m = String.length haystack in
  let rec go i = i + n <= m && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

(* Fresh store + handler per section. *)
let make () =
  let store = Session_store.create_store () in
  let ctx =
    Server_handlers.make_context ~directory:"/work" ~project_id:"proj_1"
      ~version:"2.5.1"
      ~project_worktree:(function
        | "proj_1" -> Some "/work"
        | "proj_2" -> Some "/other-root"
        | _ -> None)
      store
  in
  let add id ~updated ?title ?archived ?parent ?project ?directory ?subpath
      () =
    let session =
      Session.create ?title ?parentID:parent ~time_created:1000L
        ~time_updated:updated ?time_archived:archived ?projectID:project
        ?subpath
        ~location:
          {
            Session.directory = Option.value directory ~default:"/work";
            workspaceID = None;
          }
        id
    in
    ignore (Session_store.put store session)
  in
  let call path =
    let request =
      match
        Http_server.parse_request
          (Printf.sprintf
             "GET %s HTTP/1.1\r\nhost: localhost\r\nhost: localhost\r\n\
              content-length: 0\r\n\r\n"
             path)
      with
      | Ok request -> request
      | Error message -> failwith message
    in
    Http_server.handle ~handler:(Server_handlers.handler ctx) request
  in
  (add, call)

let json_of response =
  match Json.parse response.Http_server.body with
  | Ok json -> json
  | Error _ -> failwith ("bad json: " ^ response.Http_server.body)

let ids_of response =
  match Json.find "data" (json_of response) with
  | Some (Json.Array items) ->
      List.map
        (fun item ->
          match Json.find "id" item with
          | Some (Json.String id) -> id
          | _ -> failwith "data id")
        items
  | _ -> failwith "data shape"

let cursor_of response direction =
  match Json.find "cursor" (json_of response) with
  | Some cursor -> (
      match Json.find direction cursor with
      | Some (Json.String cursor) -> Some cursor
      | Some Json.Null -> None
      | _ -> failwith "cursor shape")
  | None -> failwith "cursor missing"

let cursor_json response direction =
  match cursor_of response direction with
  | Some cursor -> (
      match Server_handlers.base64url_decode cursor with
      | Some text -> (
          match Json.parse text with
          | Ok json -> json
          | Error _ -> failwith "cursor json")
      | None -> failwith "cursor b64")
  | None -> failwith "cursor null"

let craft json_text = Server_handlers.base64url_encode json_text

(* Walk next cursors to the empty page; returns all ids in order. *)
let walk call base limit =
  let rec go cursor acc =
    let path =
      Printf.sprintf "%s%slimit=%d%s" base
        (if contains base "?" then "&" else "?")
        limit
        (match cursor with None -> "" | Some c -> "&cursor=" ^ c)
    in
    let response = call path in
    check "walk 200" (response.Http_server.status = 200);
    match ids_of response with
    | [] ->
        check "walk empty cursor nulls"
          (contains response.Http_server.body
             "\"cursor\":{\"previous\":null,\"next\":null}");
        List.concat (List.rev acc)
    | ids -> go (cursor_of response "next") (ids :: acc)
  in
  go None []

let () =
  (* --- default limit 50, desc order --- *)
  let add, call = make () in
  for i = 1 to 55 do
    add (Printf.sprintf "ses_%02d" i) ~updated:(Int64.of_int (i * 1000)) ()
  done;
  let r = call "/api/session" in
  check "default 200" (r.Http_server.status = 200);
  check "default limit 50" (List.length (ids_of r) = 50);
  check "default desc newest first" (List.hd (ids_of r) = "ses_55");
  check "default desc page end" (List.nth (ids_of r) 49 = "ses_06");
  let r2 =
    call ("/api/session?cursor=" ^ Option.get (cursor_of r "next"))
  in
  check "default limit page2"
    (ids_of r2 = [ "ses_05"; "ses_04"; "ses_03"; "ses_02"; "ses_01" ]);
  (* cursor JSON: no order key when query omitted it *)
  check "cursor omits absent order"
    (Json.find "order" (cursor_json r "next") = None);
  check "cursor anchor direction"
    (match Json.find "anchor" (cursor_json r "next") with
     | Some anchor ->
         Json.find "direction" anchor = Some (Json.String "next")
         && Json.find "id" anchor = Some (Json.String "ses_06")
         && Json.find "time" anchor = Some (Json.Number "6000")
     | None -> false);

  (* --- asc/desc paging, ties on time_updated, no dup/miss --- *)
  let add, call = make () in
  List.iter
    (fun id -> add id ~updated:5000L ())
    [ "ses_c"; "ses_a"; "ses_e"; "ses_b"; "ses_d" ];
  add "ses_z" ~updated:9000L ();
  add "ses_y" ~updated:1000L ();
  check "desc walk ties"
    (walk call "/api/session" 2
     = [ "ses_z"; "ses_e"; "ses_d"; "ses_c"; "ses_b"; "ses_a"; "ses_y" ]);
  check "asc walk ties"
    (walk call "/api/session?order=asc" 2
     = [ "ses_y"; "ses_a"; "ses_b"; "ses_c"; "ses_d"; "ses_e"; "ses_z" ]);
  check "limit1 walk"
    (walk call "/api/session?order=asc" 1
     = [ "ses_y"; "ses_a"; "ses_b"; "ses_c"; "ses_d"; "ses_e"; "ses_z" ]);
  (* previous chain from a middle page, limit changes allowed *)
  let p1 = call "/api/session?order=asc&limit=3" in
  check "asc p1" (ids_of p1 = [ "ses_y"; "ses_a"; "ses_b" ]);
  let p2 =
    call
      ("/api/session?limit=2&cursor=" ^ Option.get (cursor_of p1 "next"))
  in
  check "asc p2 smaller limit" (ids_of p2 = [ "ses_c"; "ses_d" ]);
  let back =
    call
      ("/api/session?limit=3&cursor="
      ^ Option.get (cursor_of p2 "previous"))
  in
  check "previous returns p1" (ids_of back = ids_of p1);
  let before_first =
    call
      ("/api/session?limit=3&cursor="
      ^ Option.get (cursor_of p1 "previous"))
  in
  check "previous of first empty" (ids_of before_first = []);
  check "previous of first nulls"
    (cursor_of before_first "previous" = None
    && cursor_of before_first "next" = None);
  (* explicit order=desc is carried in the cursor *)
  let r = call "/api/session?order=desc&limit=1" in
  check "cursor carries explicit desc"
    (Json.find "order" (cursor_json r "next") = Some (Json.String "desc"));

  (* --- empty / single / exact-limit pages --- *)
  let add, call = make () in
  let r = call "/api/session" in
  check "empty data" (ids_of r = []);
  check "empty cursor nulls exact"
    (contains r.Http_server.body
       "\"cursor\":{\"previous\":null,\"next\":null}");
  add "ses_only" ~updated:1000L ();
  let r = call "/api/session?limit=1" in
  check "single both cursors"
    (cursor_of r "previous" <> None && cursor_of r "next" <> None);
  let after =
    call ("/api/session?cursor=" ^ Option.get (cursor_of r "next"))
  in
  check "single next empty" (ids_of after = []);
  let exact = call "/api/session?limit=1&order=asc" in
  check "exact limit still next cursor" (cursor_of exact "next" <> None);

  (* --- limit boundaries (NumberFromString + PositiveInt) --- *)
  let add, call = make () in
  for i = 1 to 12 do
    add (Printf.sprintf "ses_%02d" i) ~updated:(Int64.of_int i) ()
  done;
  List.iter
    (fun (raw, expected) ->
      let r = call ("/api/session?limit=" ^ raw) in
      check ("limit " ^ raw) (r.Http_server.status = 200);
      check ("limit count " ^ raw) (List.length (ids_of r) = expected))
    [
      ("1", 1);
      ("12", 12);
      ("100", 12);
      ("1e1", 10);
      ("0x2", 2);
      ("0b11", 3);
      ("%20%32%20", 2);
      ("2.0", 2);
      ("%2B2", 2);
      ("999999999999999999999", 12);
      ("1e21", 12);
    ];
  List.iter
    (fun raw ->
      let r = call ("/api/session?limit=" ^ raw) in
      check ("limit bad " ^ raw) (r.Http_server.status = 400);
      check ("limit bad kind " ^ raw)
        (contains r.Http_server.body "\"kind\":\"Query\""))
    [ "0"; "-1"; "-0"; ""; "abc"; "1.5"; "Infinity"; "-Infinity"; "NaN";
      "1_0"; "0x"; "1e"; "--1" ];
  let r = call "/api/session?limit=0" in
  check "limit 0 message"
    (contains r.Http_server.body
       "Expected a value greater than 0\\n  at [\\\"limit\\\"]");
  let r = call "/api/session?limit=abc" in
  check "limit abc message"
    (contains r.Http_server.body
       "Expected an integer\\n  at [\\\"limit\\\"]");
  let r = call "/api/session?limit=1&limit=2" in
  check "duplicate limit"
    (r.Http_server.status = 400
    && contains r.Http_server.body "Expected string\\n  at [\\\"limit\\\"]");

  (* --- duplicate params + validation order --- *)
  List.iter
    (fun name ->
      let r =
        call (Printf.sprintf "/api/session?%s=x&%s=y" name name)
      in
      check ("duplicate " ^ name)
        (r.Http_server.status = 400
        && contains r.Http_server.body
             (Printf.sprintf "Expected string\\n  at [\\\"%s\\\"]" name)))
    [ "order"; "search"; "parentID"; "archived"; "directory"; "project";
      "subpath"; "cursor" ];
  let r = call "/api/session?bogus=1&bogus=2&limit=1" in
  check "unknown params ignored" (r.Http_server.status = 200);
  let r = call "/api/session?limit=0&archived=yes" in
  check "limit validated before archived"
    (contains r.Http_server.body "[\\\"limit\\\"]");
  let r = call "/api/session?order=bogus&archived=yes" in
  check "order validated before archived"
    (contains r.Http_server.body "[\\\"order\\\"]");
  let r = call "/api/session?parentID=x&archived=yes" in
    check "parentID validated before archived"
    (contains r.Http_server.body "[\\\"parentID\\\"]");
  let r = call "/api/session?archived=yes&cursor=garbage!!!" in
  check "query decode before cursor parse"
    (contains r.Http_server.body "InvalidRequestError"
    && contains r.Http_server.body "[\\\"archived\\\"]");
  let good = call "/api/session?limit=1" in
  let good_cursor = Option.get (cursor_of good "next") in
  let r = call ("/api/session?cursor=" ^ good_cursor ^ "&order=bogus") in
  check "invalid filter beside cursor still 400"
    (r.Http_server.status = 400
    && contains r.Http_server.body "[\\\"order\\\"]");
  List.iter
    (fun (path, field) ->
      let r = call path in
      check ("invalid " ^ path)
        (r.Http_server.status = 400
        && contains r.Http_server.body ("[\\\"" ^ field ^ "\\\"]")))
    [
      ("/api/session?order=", "order");
      ("/api/session?order=ASC", "order");
      ("/api/session?archived=", "archived");
      ("/api/session?archived=TRUE", "archived");
      ("/api/session?parentID=", "parentID");
      ("/api/session?parentID=NULL", "parentID");
      ("/api/session?parentID=se", "parentID");
    ];
  let r = call "/api/session?parentID=ses" in
  check "parentID ses prefix ok" (r.Http_server.status = 200);
  let r = call "/api/session?directory=relative&project=&subpath=x" in
  check "directory/project/subpath any string" (r.Http_server.status = 200);

  (* --- filters --- *)
  let add, call = make () in
  add "ses_root1" ~updated:4000L ~title:"Alpha Report" ();
  add "ses_root2" ~updated:3000L ~title:"beta" ~archived:3500L ();
  add "ses_child" ~updated:2000L ~title:"Alpha child" ~parent:"ses_root1"
    ();
  add "ses_untitled" ~updated:1000L ();
  check "archived absent all"
    (ids_of (call "/api/session") |> List.length = 4);
  check "archived false"
    (ids_of (call "/api/session?archived=false")
     = [ "ses_root1"; "ses_child"; "ses_untitled" ]);
  check "archived true"
    (ids_of (call "/api/session?archived=true") = [ "ses_root2" ]);
  check "parent null roots"
    (ids_of (call "/api/session?parentID=null")
     = [ "ses_root1"; "ses_root2"; "ses_untitled" ]);
  check "parent id children"
    (ids_of (call "/api/session?parentID=ses_root1") = [ "ses_child" ]);
  check "search case-insensitive"
    (ids_of (call "/api/session?search=ALPHA")
     = [ "ses_root1"; "ses_child" ]);
  check "search empty includes untitled"
    (List.length (ids_of (call "/api/session?search=")) = 4);
  check "search excludes untitled"
    (ids_of (call "/api/session?search=a")
     = [ "ses_root1"; "ses_root2"; "ses_child" ]);
  check "search percent wildcard"
    (ids_of (call "/api/session?search=Alpha%25child") = [ "ses_child" ]);
  check "search underscore wildcard"
    (ids_of (call "/api/session?search=bet_") = [ "ses_root2" ]);
  check "search star literal"
    (ids_of (call "/api/session?search=%2A") = []);
  (* cursor carries archived+search+parent; conflicting query ignored *)
  let p1 =
    call "/api/session?archived=false&parentID=null&search=a&limit=1"
  in
  check "combo p1" (ids_of p1 = [ "ses_root1" ]);
  let cj = cursor_json p1 "next" in
  check "cursor carries archived false"
    (Json.find "archived" cj = Some (Json.String "false"));
  check "cursor carries parent null"
    (Json.find "parentID" cj = Some (Json.String "null"));
  check "cursor carries search"
    (Json.find "search" cj = Some (Json.String "a"));
  let p2 =
    call
      ("/api/session?limit=10&archived=true&parentID=ses_child&search=zzz\
        &order=asc&directory=/nowhere&project=nope&subpath=x&cursor="
      ^ Option.get (cursor_of p1 "next"))
  in
  check "cursor filters win over query" (ids_of p2 = [ "ses_untitled" ]
    || ids_of p2 = []);
  (* p1 filter: archived=false, roots, title contains a -> root1 only
     (untitled excluded by search), so page2 is empty *)
  check "combo p2 empty" (ids_of p2 = []);

  (* --- unicode search --- *)
  let add, call = make () in
  add "ses_e1" ~updated:3000L ~title:"Éclair" ();
  add "ses_e2" ~updated:2000L ~title:"éclair" ();
  add "ses_e3" ~updated:1000L ~title:"plain" ();
  check "search unicode fold"
    (ids_of (call "/api/session?search=%C3%A9cl") = [ "ses_e1"; "ses_e2" ]);
  check "search underscore one codepoint"
    (ids_of (call "/api/session?search=_clair") = [ "ses_e1"; "ses_e2" ]);
  check "search underscore not byte"
    (ids_of (call "/api/session?search=__clair") = []);
  check "title_pattern unicode class"
    (Sqlite_store.title_pattern "É" = "*[Éé]*");
  check "title_pattern wildcards"
    (Sqlite_store.title_pattern "%_*" = "**?[*]*");

  (* --- directory / project / subpath --- *)
  let add, call = make () in
  add "ses_a" ~updated:6000L ~project:"proj_1" ~directory:"/work" ();
  add "ses_b" ~updated:5000L ~project:"proj_1" ~directory:"/work"
    ~subpath:"" ();
  add "ses_c" ~updated:4000L ~project:"proj_1" ~directory:"/work/sub"
    ~subpath:"sub" ();
  add "ses_d" ~updated:3000L ~project:"proj_2" ~directory:"/other-root" ();
  add "ses_e" ~updated:2000L ~project:"proj_2" ~directory:"/elsewhere" ();
  add "ses_f" ~updated:1000L ~project:"proj_1" ~directory:"/elsewhere" ();
  check "directory exact"
    (ids_of (call "/api/session?directory=/work") = [ "ses_a"; "ses_b" ]);
  check "project filter"
    (ids_of (call "/api/session?project=proj_2") = [ "ses_d"; "ses_e" ]);
  check "subpath exact"
    (ids_of (call "/api/session?project=proj_1&subpath=sub") = [ "ses_c" ]);
  check "subpath empty root via worktree"
    (ids_of (call "/api/session?project=proj_1&subpath=")
     = [ "ses_a"; "ses_b" ]);
  check "subpath empty other project worktree"
    (ids_of (call "/api/session?project=proj_2&subpath=") = [ "ses_d" ]);
  check "subpath empty unknown project"
    (ids_of (call "/api/session?project=proj_unknown&subpath=") = []);
  check "subpath without project ignored"
    (List.length (ids_of (call "/api/session?subpath=sub")) = 6);
  check "directory+project both on first page"
    (ids_of (call "/api/session?directory=/elsewhere&project=proj_2")
     = [ "ses_e" ]);
  (* ...but the cursor union keeps only directory, so page 2 drops
     the project filter (schema/session.ts ListCursorInput). *)
  let p1 = call "/api/session?directory=/elsewhere&limit=1" in
  check "directory p1" (ids_of p1 = [ "ses_e" ]);
  let p1 =
    call "/api/session?directory=/elsewhere&project=proj_1&limit=1"
  in
  check "directory+project p1" (ids_of p1 = [ "ses_f" ]);
  let cj = cursor_json p1 "next" in
  check "cursor directory variant strips project"
    (Json.find "directory" cj = Some (Json.String "/elsewhere")
    && Json.find "project" cj = None);
  let p2 =
    call ("/api/session?limit=10&cursor=" ^ Option.get (cursor_of p1 "next"))
  in
  check "directory+project page2 previous side empty next"
    (ids_of p2 = []);
  let back =
    call
      ("/api/session?limit=10&cursor="
      ^ Option.get (cursor_of p1 "previous"))
  in
  check "page back drops project filter" (ids_of back = [ "ses_e" ]);
  (* project+subpath cursor keeps both *)
  let p1 = call "/api/session?project=proj_1&subpath=&limit=1" in
  let cj = cursor_json p1 "next" in
  check "cursor project+subpath kept"
    (Json.find "project" cj = Some (Json.String "proj_1")
    && Json.find "subpath" cj = Some (Json.String ""));
  let p2 =
    call ("/api/session?limit=10&cursor=" ^ Option.get (cursor_of p1 "next"))
  in
  check "project+subpath page2" (ids_of p2 = [ "ses_b" ]);

  (* --- invalid cursors --- *)
  let add, call = make () in
  add "ses_a" ~updated:2000L ~title:"A" ();
  add "ses_b" ~updated:1000L ~title:"B" ();
  let anchor = "\"anchor\":{\"id\":\"ses_a\",\"time\":2000,\"direction\":\"next\"}" in
  let expect_invalid name cursor =
    let r = call ("/api/session?cursor=" ^ cursor) in
    check ("invalid cursor " ^ name)
      (r.Http_server.status = 400
      && r.Http_server.body
         = "{\"_tag\":\"InvalidCursorError\",\"message\":\"Invalid cursor\"}")
  in
  let expect_ok name cursor expected =
    let r = call ("/api/session?cursor=" ^ cursor) in
    check ("valid cursor " ^ name)
      (r.Http_server.status = 200 && ids_of r = expected)
  in
  expect_invalid "empty" "";
  expect_invalid "chars" "!!!";
  expect_invalid "plus slash" "ab+/";
  expect_invalid "not json" (craft "hello");
  expect_invalid "json array" (craft "[]");
  expect_invalid "json string" (craft "\"x\"");
  expect_invalid "no anchor" (craft "{}");
  expect_invalid "anchor null" (craft "{\"anchor\":null}");
  expect_invalid "anchor id not ses"
    (craft "{\"anchor\":{\"id\":\"x\",\"time\":1,\"direction\":\"next\"}}");
  expect_invalid "anchor time string"
    (craft
       "{\"anchor\":{\"id\":\"ses_a\",\"time\":\"2000\",\"direction\":\"next\"}}");
  expect_invalid "anchor time infinite"
    (craft
       "{\"anchor\":{\"id\":\"ses_a\",\"time\":1e999,\"direction\":\"next\"}}");
  expect_invalid "anchor direction"
    (craft
       "{\"anchor\":{\"id\":\"ses_a\",\"time\":2000,\"direction\":\"up\"}}");
  expect_invalid "order bogus" (craft ("{\"order\":\"bogus\"," ^ anchor ^ "}"));
  expect_invalid "search number" (craft ("{\"search\":1," ^ anchor ^ "}"));
  expect_invalid "parentID not ses"
    (craft ("{\"parentID\":\"xyz\"," ^ anchor ^ "}"));
  expect_invalid "parentID number"
    (craft ("{\"parentID\":1," ^ anchor ^ "}"));
  expect_invalid "archived boolean"
    (craft ("{\"archived\":true," ^ anchor ^ "}"));
  expect_invalid "archived yes"
    (craft ("{\"archived\":\"yes\"," ^ anchor ^ "}"));
  (* Union excess stripping: wrongly-typed directory/project/subpath
     fall through to the bare variant and are ignored. *)
  expect_ok "directory number stripped"
    (craft ("{\"directory\":1," ^ anchor ^ "}")) [ "ses_b" ];
  expect_ok "project number stripped"
    (craft ("{\"project\":1," ^ anchor ^ "}")) [ "ses_b" ];
  expect_ok "subpath alone stripped"
    (craft ("{\"subpath\":\"sub\"," ^ anchor ^ "}")) [ "ses_b" ];
  expect_ok "unknown key stripped"
    (craft ("{\"bogus\":[1,2]," ^ anchor ^ "}")) [ "ses_b" ];
  expect_ok "null optionals absent"
    (craft
       ("{\"order\":null,\"search\":null,\"parentID\":null,\
         \"archived\":null,\"directory\":null,\"project\":null,\
         \"subpath\":null," ^ anchor ^ "}"))
    [ "ses_b" ];
  (* duplicate JSON keys: last wins *)
  expect_ok "duplicate key last wins"
    (craft ("{\"order\":\"asc\",\"order\":\"desc\"," ^ anchor ^ "}"))
    [ "ses_b" ];
  (* directory+project crafted: directory variant wins *)
  expect_ok "crafted directory+project"
    (craft ("{\"directory\":\"/work\",\"project\":\"nope\"," ^ anchor ^ "}"))
    [ "ses_b" ];
  (* anchor need not exist; fractional time is a tuple boundary *)
  expect_ok "anchor fractional nonexistent"
    (craft
       "{\"anchor\":{\"id\":\"ses_zzz\",\"time\":1500.5,\"direction\":\"next\"}}")
    [ "ses_b" ];
  expect_ok "anchor previous fractional"
    (craft
       "{\"order\":\"desc\",\"anchor\":{\"id\":\"ses_aaa\",\"time\":1500.5,\
        \"direction\":\"previous\"}}")
    [ "ses_a" ];

  (* --- backend-only rows: empty search + unicode search --- *)
  let wired =
    match Store_wiring.open_store ":memory:" with
    | Ok wired -> wired
    | Error error -> failwith (Store_wiring.error_to_string error)
  in
  let db = Store_wiring.db wired in
  (match Sqlite_store.upsert_project db ~id:"proj_1" ~worktree:"/work" () with
   | Ok () -> ()
   | Error error ->
       failwith (Store_wiring.error_to_string (Store_wiring.Store error)));
  let backend_location =
    {
      Sqlite_store.project_id = "proj_1";
      directory = "/work";
      slug = "par93";
      version = "2.5.1";
      workspace_id = None;
      path = None;
    }
  in
  (match
     Sqlite_store.create_session db ~id:"ses_backend_untitled"
       ~location:backend_location ()
   with
   | Ok _ -> ()
   | Error error -> failwith (Store_wiring.error_to_string (Store_wiring.Store error)));
  (match
     Sqlite_store.create_session db ~id:"ses_backend_eclair"
       ~title:"Éclair"
       ~location:backend_location ()
   with
   | Ok _ -> ()
   | Error error -> failwith (Store_wiring.error_to_string (Store_wiring.Store error)));
  let sessions = Store_wiring.sessions wired in
  let listed =
    Session_store.list sessions ~search:"" ~limit:10 ()
    |> List.map Session.id
  in
  check "backend empty search includes untitled"
    (List.mem "ses_backend_untitled" listed);
  let listed =
    Session_store.list sessions ~search:"écl" ~limit:10 ()
    |> List.map Session.id
  in
  check "backend unicode search" (listed = [ "ses_backend_eclair" ]);
  Store_wiring.close wired;

  print_endline "test_par93 ok"
