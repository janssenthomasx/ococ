open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("test_ut_core13: " ^ name)

let contains haystack needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec go i =
    i + nlen <= hlen && (String.sub haystack i nlen = needle || go (i + 1))
  in
  nlen = 0 || go 0

let count_occurrences haystack needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec go i acc =
    if i + nlen > hlen then acc
    else if String.sub haystack i nlen = needle then go (i + nlen) (acc + 1)
    else go (i + 1) acc
  in
  go 0 0

let hex_bytes hex =
  let buf = Buffer.create (String.length hex / 2) in
  for i = 0 to String.length hex / 2 - 1 do
    Buffer.add_char buf
      (Char.chr (int_of_string ("0x" ^ String.sub hex (i * 2) 2)))
  done;
  Buffer.contents buf

(* ---------- mime.test.ts ---------- *)

let () =
  let cases =
    [
      ("\065", None, "text/plain");
      ("\255", None, "application/octet-stream");
      ("\226\130", None, "text/plain");
      ("\255\254\097\000", None, "application/octet-stream");
    ]
  in
  List.iter
    (fun (bytes, media, mime) ->
      check "mime fallback media" (Mime.detect_media bytes = media);
      check "mime fallback" (Mime.detect bytes = mime))
    cases;
  List.iter
    (fun text -> check "mime BM text" (Mime.detect text = "text/plain"))
    [ "BM"; "BMW service schedule\n" ];
  let windows =
    hex_bytes
      ("424d3a000000000000003600000028000000010000000100000001001800"
      ^ String.concat "" (List.init 28 (fun _ -> "00")))
  in
  let os2 =
    hex_bytes "424d1e000000000000001a0000000c000000010001000100180000000000"
  in
  List.iter
    (fun bytes ->
      check "mime bmp" (Mime.detect bytes = "image/bmp");
      check "mime bmp prefix"
        (Mime.detect (String.sub bytes 0 18) = "image/bmp"))
    [ windows; os2 ];
  let pdf prefix =
    prefix ^ "%PDF-1.7\n%\226\227\207\211\n"
  in
  check "mime pdf" (Mime.detect (pdf "") = "application/pdf");
  check "mime pdf crlf" (Mime.detect (pdf "\r\n") = "application/pdf");
  check "mime pdf 1000"
    (Mime.detect (pdf (String.make 1000 'x')) = "application/pdf");
  check "mime pdf 2000"
    (Mime.detect (pdf (String.make 2000 'x')) = "application/octet-stream");
  check "mime pdf bom"
    (Mime.detect (pdf "\239\187\191") = "application/pdf");
  let pdf_bytes = "%PDF-1.7\n%\226\227\207\211\n" in
  let tar = Bytes.make 512 '\000' in
  Bytes.blit_string "doc.pdf" 0 tar 0 7;
  Bytes.blit_string "0000644\000" 0 tar 100 8;
  Bytes.blit_string "ustar\000" 0 tar 257 6;
  let zip =
    hex_bytes ("504b03040a0000000000" ^ String.concat "" (List.init 16 (fun _ -> "00")) ^ "07000000")
    ^ "doc.pdf"
  in
  List.iter
    (fun bytes ->
      check "mime container pdf"
        (Mime.detect (bytes ^ pdf_bytes) = "application/octet-stream"))
    [ Bytes.to_string tar; zip ];
  List.iter
    (fun text -> check "mime pdf mention text" (Mime.detect text = "text/plain"))
    [
      "Every PDF starts with %PDF-1.7 on its first line.\n";
      "header:\n%PDF-2.0\n";
    ];
  List.iter
    (fun text -> check "mime pdf latin1" (Mime.detect_media text = None))
    [
      "Caf\233 notes: %PDF-1.4 header\n";
      "Notes: %PDF-1.4 header, caf\233\n";
      "header:\n%PDF-1.4\nr\233sum\233\n";
    ];
  List.iter
    (fun (header, mime) -> check ("mime container " ^ mime) (Mime.detect header = mime))
    [
      ("ID3\004\000\000\000\000\000\000", "audio/mpeg");
      ("\255\251\144\100", "audio/mpeg");
      ("RIFF\000\000\000\000WAVEfmt ", "audio/wav");
      ("\026\069\223\163\159\066\134\129\001\066\130\132webm", "video/webm");
      ( "\026\069\223\163\163\066\134\129\001\066\130\136matroska",
        "video/x-matroska" );
      ("OggS\000\002", "audio/ogg");
      ("fLaC\000\000\000\034", "audio/flac");
      ("\255\241\080\128", "audio/aac");
      ("FORM\000\000\000\000AIFFCOMM", "audio/aiff");
    ];
  List.iter
    (fun (hex, mime) ->
      check ("mime ftyp " ^ mime) (Mime.detect (hex_bytes hex) = mime))
    [
      ("000000206674797061766966000000004d695072617669666d6961666d696631", "image/avif");
      ("000000186674797061766973000000006d73663161766973", "image/avif");
      ("00000018667479706d69663100000000617669666d69663100000000", "image/avif");
      ("000000246674797068656963000000006d6966314d6950726d6961664d694842", "image/heic");
      ("00000018667479706d69663100000000686569636d69663100000000", "image/heic");
      ("000000206674797069736f6d0000020069736f6d69736f32617663316d703431", "video/mp4");
      ("00000014667479707174202000000200717420200000000877696465", "video/quicktime");
      ("0000001c667479704d344120000002004d34412069736f6d69736f3200000008", "audio/mp4");
    ]

(* ---------- oauth-page.test.ts ---------- *)

let () =
  let html = Oauth_page.cancelled ~provider:"Poe" () in
  check "oauth cancelled headline" (contains html "Authorization cancelled");
  check "oauth cancelled message"
    (contains html "You didn't connect OpenCode to Poe.");
  check "oauth cancelled status" (contains html "data-status=\"cancelled\"");
  check "oauth cancelled not failed"
    (not (contains html "Authorization failed"));
  check "oauth cancelled no script" (not (contains html "<script>"));
  let html =
    Oauth_page.bootstrap
      ~provider:"xAI</script><script>alert(\"provider\")</script>"
      ~token_path:"/token</script><script>alert(\"path\")</script>" ()
  in
  check "oauth bootstrap one script close"
    (count_occurrences html "</script>" = 1);
  check "oauth bootstrap provider escaped"
    (contains html
       "xAI\\u003c/script>\\u003cscript>alert(\\\"provider\\\")\\u003c/script>");
  check "oauth bootstrap path escaped"
    (contains html
       "/token\\u003c/script>\\u003cscript>alert(\\\"path\\\")\\u003c/script>")

(* ---------- npm-config.test.ts ---------- *)

let with_npmrc content run =
  let dir =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "lion-npmrc-%d" (Unix.getpid ()))
  in
  (try Unix.mkdir dir 0o700 with Unix.Unix_error _ -> ());
  let path = Filename.concat dir ".npmrc" in
  let channel = open_out path in
  output_string channel content;
  close_out channel;
  Fun.protect
    ~finally:(fun () ->
      (try Sys.remove path with Sys_error _ -> ());
      try Unix.rmdir dir with Unix.Unix_error _ -> ())
    (fun () -> run dir)

let () =
  with_npmrc "@acme:registry=https://npm.acme.test/\n" (fun dir ->
      check "npmrc scoped registry"
        (List.assoc_opt "@acme:registry" (Npm_config.load dir)
         = Some (Json.String "https://npm.acme.test/")));
  with_npmrc "ignore-scripts=true\nomit[]=dev\nomit[]=optional\n" (fun dir ->
      let config = Npm_config.load dir in
      check "npmrc boolean"
        (List.assoc_opt "ignoreScripts" config = Some (Json.Bool true));
      check "npmrc list"
        (List.assoc_opt "omit" config
         = Some (Json.Array [ Json.String "dev"; Json.String "optional" ])));
  with_npmrc "registry=https://registry.example.test/\n" (fun dir ->
      check "npmrc registry slash"
        (Npm_config.registry dir = "https://registry.example.test"));
  with_npmrc "registry=https://registry.example.test\n" (fun dir ->
      check "npmrc registry no slash"
        (Npm_config.registry dir = "https://registry.example.test"))

(* ---------- event-logger.test.ts ---------- *)

let () =
  let bus = Event_logger.create () in
  let output = ref [] in
  let _unsubscribe =
    Event_logger.attach ~bus ~log:(fun entry -> output := entry :: !output)
  in
  List.iter
    (fun type_ ->
      Event_logger.publish bus { Event_logger.type_; data = Json.Object [] })
    [
      "agent.updated";
      "provider.updated";
      "model.updated";
      "command.updated";
      "config.updated";
      "mcp.status.changed";
      "test.updated";
    ];
  let types =
    List.rev !output
    |> List.map (function
         | Json.Array
             [
               Json.String "event";
               Json.Object [ ("event", Json.Object fields) ];
             ] -> (
             match List.assoc_opt "type" fields with
             | Some (Json.String type_) -> type_
             | _ -> "?")
         | _ -> "?")
  in
  check "event logger listed only"
    (types
     = [
         "agent.updated";
         "provider.updated";
         "model.updated";
         "command.updated";
         "config.updated";
       ])

(* ---------- wellknown.test.ts ---------- *)

let fake_kv () =
  let table = Hashtbl.create 8 in
  {
    Wellknown.get = (fun key -> Hashtbl.find_opt table key);
    set = (fun key value -> Hashtbl.replace table key value);
    remove = (fun key -> Hashtbl.remove table key);
  }

let () =
  (* loads embedded and remote configuration *)
  let origin = "http://127.0.0.1:4242" in
  let http : Wellknown.http =
    {
      get =
        (fun ~url ~headers ->
          if url = origin ^ "/.well-known/opencode" then
            Ok
              ( 200,
                Printf.sprintf
                  {|{"auth":{"command":["login"],"env":"TOKEN"},"config":{"model":"embedded/model"},"remote_config":{"url":"%s/config/{env:TOKEN}","headers":{"authorization":"Bearer {env:TOKEN}"}}}|}
                  origin )
          else if
            url = origin ^ "/config/secret"
            && List.assoc_opt "authorization" headers
               = Some "Bearer secret"
          then Ok (200, {|{"config":{"model":"remote/model"}}|})
          else Ok (404, "Not found"));
    }
  in
  (match Wellknown.inspect http (origin ^ "/") with
   | Ok manifest ->
       check "wellknown inspect auth"
         (manifest.Wellknown.auth
          = Some { Wellknown.command = [ "login" ]; env = "TOKEN" });
       check "wellknown inspect config"
         (manifest.Wellknown.config
          = Some (Json.Object [ ("model", Json.String "embedded/model") ]));
       check "wellknown inspect remote"
         (manifest.Wellknown.remote_config
          = Some
              {
                Wellknown.url = origin ^ "/config/{env:TOKEN}";
                headers = Some [ ("authorization", "Bearer {env:TOKEN}") ];
              })
   | Error error -> failwith ("wellknown inspect: " ^ error));
  (match
     Wellknown.resolve http ~origin ~variables:[ ("TOKEN", "secret") ] ()
   with
   | Ok configs ->
       check "wellknown resolve"
         (configs
          = [
              Json.Object [ ("model", Json.String "embedded/model") ];
              Json.Object [ ("model", Json.String "remote/model") ];
            ])
   | Error error -> failwith ("wellknown resolve: " ^ error));
  (* persists sources in one KV value and skips unreachable ones *)
  let kv = fake_kv () in
  let published = ref 0 in
  let http : Wellknown.http =
    {
      get =
        (fun ~url ~headers:_ ->
          if contains url "127.0.0.1:1" then Error "connection refused"
          else Ok (200, {|{"auth":{"command":["login"],"env":"TOKEN"}}|}));
    }
  in
  let service =
    Wellknown.make_service ~http ~kv
      ~publish:(fun () -> incr published)
  in
  let entry =
    match Wellknown.add service (origin ^ "/") with
    | Ok entry -> entry
    | Error error -> failwith ("wellknown add: " ^ error)
  in
  check "wellknown add origin" (entry.Wellknown.origin = origin);
  check "wellknown kv sources"
    (kv.Wellknown.get "wellknown:sources"
     = Some (Json.Array [ Json.String origin ]));
  check "wellknown entries" (Wellknown.entries service = [ entry ]);
  check "wellknown published" (!published = 1);
  Wellknown.remove service origin;
  check "wellknown kv sources empty"
    (kv.Wellknown.get "wellknown:sources" = Some (Json.Array []));
  check "wellknown entries empty" (Wellknown.entries service = []);
  kv.Wellknown.set "wellknown:sources"
    (Json.Array [ Json.String "http://127.0.0.1:1"; Json.String origin ]);
  check "wellknown skips unreachable"
    (List.map
       (fun entry -> entry.Wellknown.origin)
       (Wellknown.entries service)
     = [ origin ]);
  (* refreshes changed manifests *)
  let kv = fake_kv () in
  let command = ref "first" in
  let published = ref 0 in
  let http : Wellknown.http =
    {
      get =
        (fun ~url:_ ~headers:_ ->
          Ok
            ( 200,
              Printf.sprintf {|{"auth":{"command":["%s"],"env":"TOKEN"}}|}
                !command ));
    }
  in
  let service =
    Wellknown.make_service ~http ~kv
      ~publish:(fun () -> incr published)
  in
  (match Wellknown.add service origin with
   | Ok _ -> ()
   | Error error -> failwith ("wellknown refresh add: " ^ error));
  check "wellknown refresh unchanged" (Wellknown.refresh service = false);
  command := "second";
  check "wellknown refresh changed" (Wellknown.refresh service = true);
  check "wellknown refresh published" (!published = 2);
  check "wellknown snapshot command"
    (match Wellknown.snapshot service with
     | [ entry ] -> (
         match entry.Wellknown.manifest.Wellknown.auth with
         | Some auth -> auth.Wellknown.command = [ "second" ]
         | None -> false)
     | _ -> false)

(* ---------- x25519 wiring (machine_link) ---------- *)

let () =
  (* RFC 7748 section 6.1 through the machine_link callers. *)
  let alice_private =
    hex_bytes "77076d0a7318a57d3c16c17251b26645df4c2f87ebc0992ab177fba51db92c2a"
  in
  (match Machine_link.x25519_key_pair alice_private with
   | Some pair ->
       check "machine x25519 alice public"
         (pair.Machine_link.public_key
          = hex_bytes
              "8520f0098930a754748b7ddcb43ef75a0dbf3a0d26381af4eba4a98eaa9b4e6a")
   | None -> failwith "machine x25519 key pair");
  check "machine x25519 bad length"
    (Machine_link.x25519_key_pair "short" = None);
  let a = Machine_link.x25519_generate () in
  let b = Machine_link.x25519_generate () in
  (match (a, b) with
   | Some a, Some b ->
       let ab =
         Machine_link.x25519_shared ~private_key:a.Machine_link.private_key
           ~public_key:b.Machine_link.public_key
       in
       let ba =
         Machine_link.x25519_shared ~private_key:b.Machine_link.private_key
           ~public_key:a.Machine_link.public_key
       in
       check "machine x25519 dh symmetry" (ab <> None && ab = ba)
   | _ -> failwith "machine x25519 generate");
  check "machine x25519 low order refused"
    (Machine_link.x25519_shared ~private_key:alice_private
       ~public_key:(String.make 32 '\000')
     = None)

(* ---------- session_asset wiring (sqlite_store index) ---------- *)

let get_ok = function
  | Ok value -> value
  | Error error -> failwith (Sqlite_store.error_to_string error)

let () =
  let dir =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "lion-asset-%d" (Unix.getpid ()))
  in
  (try Unix.mkdir dir 0o700 with Unix.Unix_error _ -> ());
  let image_path = Filename.concat dir "pic.png" in
  let channel = open_out_bin image_path in
  output_string channel "\137PNG\r\n\026\npayload";
  close_out channel;
  let db_path = Filename.concat dir "test.db" in
  let store = get_ok (Sqlite_store.open_store db_path) in
  let location : Sqlite_store.session_location =
    {
      project_id = "prj_test";
      directory = dir;
      slug = "asset";
      version = "2.5.1";
      workspace_id = None;
      path = None;
    }
  in
  ignore
    (Sqlite_store.exec store
       "INSERT INTO project (id, worktree, sandboxes, time_created, \
        time_updated) VALUES ('prj_test', '/tmp', '[]', 0, 0);");
  let session =
    match
      Sqlite_store.create_session store ~id:"ses_asset" ~location ()
    with
    | Ok session -> session
    | Error error -> failwith (Sqlite_store.error_to_string error)
  in
  ignore session;
  let png_b64 =
    "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNk+A8AAQUBAScY42YAAAAASUVORK5CYII="
  in
  let message =
    Message.User
      {
        base =
          { Message.id = "msg_asset"; metadata = None; time_created = 100L };
        text = "Look";
        files =
          Some
            [
              Message.Object
                [
                  ("data", Message.String png_b64);
                  ("mime", Message.String "image/png");
                  ( "source",
                    Message.Object
                      [
                        ("type", Message.String "uri");
                        ("uri", Message.String ("file://" ^ image_path));
                      ] );
                ];
            ];
        agents = None;
        skills = None;
      }
  in
  let seq = get_ok (Sqlite_store.append_message store "ses_asset" message) in
  check "asset append seq" (seq = 0);
  let rows =
    get_ok
      (Sqlite_store.query store
         [ "id"; "source"; "type"; "mime"; "name"; "key"; "path";
           "environment_id"; "bytes" ]
         "FROM session_asset WHERE session_id = 'ses_asset' ORDER BY position")
  in
  check "asset index one row" (List.length rows = 1);
  (match rows with
   | [ [ Some _id; Some source; Some type_; Some mime; name; Some key;
         Some path; Some environment_id; bytes ] ] ->
       check "asset row source" (source = "user");
       check "asset row type" (type_ = "image");
       check "asset row mime" (mime = "image/png");
       ignore name;
       check "asset row key" (key = "file:local:" ^ image_path);
       check "asset row path" (path = image_path);
       check "asset row environment" (environment_id = "local");
       check "asset row bytes" (bytes <> None)
   | _ -> failwith "asset row shape");
  (* update reindexes: removing the file reference clears the row *)
  let cleared =
    Message.User
      {
        base =
          { Message.id = "msg_asset"; metadata = None; time_created = 100L };
        text = "Look";
        files = Some [];
        agents = None;
        skills = None;
      }
  in
  check "asset update"
    (get_ok (Sqlite_store.update_message store "ses_asset" cleared));
  let rows =
    get_ok
      (Sqlite_store.query store [ "id" ]
         "FROM session_asset WHERE session_id = 'ses_asset'")
  in
  check "asset index cleared on update" (rows = []);
  List.iter
    (fun file -> try Sys.remove file with Sys_error _ -> ())
    [ image_path; db_path; db_path ^ "-wal"; db_path ^ "-shm" ];
  (try Unix.rmdir dir with Unix.Unix_error _ -> ())

let () = print_endline "test_ut_core13 ok"
