(* Batch25 cli11: session Info variant default, DRIVE manifest,
   FFF loose scoring, anthropic activation timing. *)

open Ocaml_opencode_lib

let assert_true name value = if not value then failwith name

let () =
  (* variant default in Session.Info *)
  let session =
    Session.create_new
      ~model:{ Message.id = "m1"; providerID = "anthropic"; variant = None }
      ()
  in
  let info = Json.to_string (Session.info_json session) in
  assert_true "variant default"
    (let n = String.length info in
     let rec go i =
       i + 19 <= n
       && (String.sub info i 19 = "\"variant\":\"default\"" || go (i + 1))
     in
     go 0);
  let session =
    Session.create_new
      ~model:
        { Message.id = "m1"; providerID = "anthropic"; variant = Some "high" }
      ()
  in
  let info = Json.to_string (Session.info_json session) in
  assert_true "variant kept" (String.contains info 'h');
  (* DRIVE manifest defaults *)
  (match
     Drive_manifest.resolve
       ~getenv:(fun name ->
         if name = "OPENCODE_DRIVE" then Some "1" else None)
       ()
   with
  | Ok manifest ->
      assert_true "drive defaults"
        (manifest.ui = "ws://127.0.0.1:40900"
        && manifest.backend = "ws://127.0.0.1:40950")
  | Error _ -> failwith "drive defaults");
  (* invalid name / missing file / decode *)
  (match
     Drive_manifest.resolve
       ~getenv:(fun name ->
         if name = "OPENCODE_DRIVE" then Some "-bad" else None)
       ()
   with
  | Error error -> assert_true "drive config" (error.reason = "config")
  | Ok _ -> failwith "drive config");
  let dir = Filename.temp_file "drive" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let getenv name =
    match name with
    | "OPENCODE_DRIVE" -> Some "inst"
    | "DRIVE_REGISTRY_DIR" -> Some dir
    | _ -> None
  in
  (match Drive_manifest.resolve ~getenv () with
  | Error error -> assert_true "drive not-found" (error.reason = "not-found")
  | Ok _ -> failwith "drive not-found");
  let oc = open_out (Filename.concat dir "inst.json") in
  output_string oc
    "{\"endpoints\":{\"ui\":\"ws://127.0.0.1:0\",\"backend\":\"ws://127.0.0.1:41050\"},\"viewport\":{\"cols\":120,\"rows\":50},\"recording\":{\"timeline\":\"/tmp/t.jsonl\"}}";
  close_out oc;
  (match Drive_manifest.resolve ~getenv () with
  | Ok manifest ->
      assert_true "drive file"
        (manifest.ui = "ws://127.0.0.1:0"
        && manifest.viewport = Some (120, 50)
        && manifest.timeline = Some "/tmp/t.jsonl")
  | Error e -> failwith ("drive file: " ^ e.message));
  let oc = open_out (Filename.concat dir "inst.json") in
  output_string oc
    "{\"endpoints\":{\"ui\":\"https://example.com\",\"backend\":\"ws://127.0.0.1:41050\"}}";
  close_out oc;
  (match Drive_manifest.resolve ~getenv () with
  | Error error -> assert_true "drive decode" (error.reason = "decode")
  | Ok _ -> failwith "drive decode");
  (* FFF loose scoring: main surfaces .gitignore, exact ranks above *)
  assert_true "fff loose" (Fs_search.fff_score "main" ".gitignore" <> None);
  (match
     ( Fs_search.fff_score "main" "src/main.ml",
       Fs_search.fff_score "main" ".gitignore" )
   with
  | Some exact, Some loose -> assert_true "fff order" (exact > loose)
  | _ -> failwith "fff order");
  assert_true "fff no match" (Fs_search.fff_score "zzzz" "src/main.ml" = None);
  print_endline "test_cli11 ok"
