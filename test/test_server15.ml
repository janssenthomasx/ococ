open Ocaml_opencode_lib

let check name cond =
  if not cond then failwith ("check failed: " ^ name)

let mkdir_p path =
  let rec go dir =
    if dir <> "/" && dir <> "." && not (Sys.file_exists dir) then begin
      go (Filename.dirname dir);
      Unix.mkdir dir 0o755
    end
  in
  go path

let write_file path content =
  mkdir_p (Filename.dirname path);
  let channel = open_out_bin path in
  output_string channel content;
  close_out channel

(* Compile an OCaml plugin fixture with the SDK (test_sqplugin
   pattern); the repo root is found by walking up so this works
   under both dune exec (cwd = repo root) and dune runtest
   (cwd = _build/default/test). *)
let repo_root () =
  let rec go dir depth =
    if
      Sys.file_exists (Filename.concat dir "lib/plugin_sdk.ml")
      && Sys.file_exists (Filename.concat dir "dune-project")
    then dir
    else if depth = 0 then failwith "repo root not found"
    else go (Filename.dirname dir) (depth - 1)
  in
  go (Sys.getcwd ()) 8

let compile_plugin ~dir ~name source =
  let repo = repo_root () in
  write_file (Filename.concat dir (name ^ ".ml")) source;
  let output = Filename.concat dir name in
  let command =
    Printf.sprintf
      "cp %s %s %s && cd %s && ocamlopt -thread -o %s unix.cmxa \
       threads.cmxa json.ml plugin_sdk.ml %s"
      (Filename.quote (Filename.concat repo "lib/json.ml"))
      (Filename.quote (Filename.concat repo "lib/plugin_sdk.ml"))
      (Filename.quote dir) (Filename.quote dir) (Filename.quote output)
      (Filename.quote (name ^ ".ml"))
  in
  if Sys.command command <> 0 then failwith ("compile plugin " ^ name);
  output

let () =
  (* --- session.retry hook decision normalization (retry.ts) --- *)
  check "hook refuse"
    (Session_runner.apply_retry_hook ~delay_ms:2000 None = None);
  check "hook delay ceil"
    (Session_runner.apply_retry_hook ~delay_ms:2000 (Some 1500.2)
     = Some 1501);
  check "hook delay zero"
    (Session_runner.apply_retry_hook ~delay_ms:2000 (Some 0.) = Some 0);
  check "hook delay negative keeps policy"
    (Session_runner.apply_retry_hook ~delay_ms:2000 (Some (-5.))
     = Some 2000);
  check "hook delay nan keeps policy"
    (Session_runner.apply_retry_hook ~delay_ms:2000 (Some Float.nan)
     = Some 2000);
  check "hook delay inf keeps policy"
    (Session_runner.apply_retry_hook ~delay_ms:2000 (Some Float.infinity)
     = Some 2000);

  (* --- fresh-assistant fold split: Step_finish error then a new
     Step_start resets the surface fold to the retry attempt --- *)
  let text id body =
    [
      Turn.Text_start { id; native = None };
      Turn.Text_delta { id; text = body; native = None };
      Turn.Text_end { id; text = None; native = None };
    ]
  in
  let folded =
    Turn.fold
      (Turn.Step_start { index = 1 }
       :: text "t1" "partial"
       @ [
           Turn.Step_finish
             {
               index = 1;
               finish =
                 { Turn.reason = Turn.Error; detail = Some "boom"; raw = None };
               usage = None;
               native = None;
             };
           Turn.Step_start { index = 1 };
         ]
       @ text "t1" "final"
       @ [
           Turn.Finish
             {
               finish =
                 { Turn.reason = Turn.Stop; detail = None; raw = None };
               usage = None;
               native = None;
             };
         ])
  in
  check "fresh fold holds retry only" (Turn.text folded = "final");

  (* --- credentialID connection resolution --- *)
  let store = Credential.create_store () in
  let key value =
    Credential.Key { key = value; metadata = None }
  in
  let own1 =
    Credential.create store ~integration_id:"openai" (key "k1")
  in
  let own2 =
    Credential.create store ~integration_id:"openai" (key "k2")
  in
  check "own active credential id"
    (Credential.connection_credential_id store ~integration_id:"openai" ()
     = Some own2.id);
  ignore own1;
  let shared =
    Credential.create store ~integration_id:"identity:shared" (key "ks")
  in
  check "shared sign-in first"
    (Credential.connection_credential_id store ~integration_id:"openai"
       ~shared_integration_ids:[ "identity:shared" ] ()
     = Some shared.id);
  check "identity named carries none"
    (Credential.connection_credential_id store ~integration_id:"openai"
       ~identity_named:true ()
     = None);
  check "env only carries none"
    (Credential.connection_credential_id store ~integration_id:"anthropic"
       ~env_names:[ "ANTHROPIC_API_KEY" ]
       ~getenv:(fun _ -> Some "secret") ()
     = None);
  check "no connection carries none"
    (Credential.connection_credential_id store ~integration_id:"anthropic" ()
     = None);

  (* --- OCaml plugin: session.retry hook + experimental.artifact --- *)
  let root = Filename.temp_file "server15" "" in
  Sys.remove root;
  Unix.mkdir root 0o755;
  let config_dir = Filename.concat root "config" in
  let plugin_dir = Filename.concat config_dir "plugin/art" in
  mkdir_p plugin_dir;
  ignore
    (compile_plugin ~dir:plugin_dir ~name:"server"
       {|open Plugin_sdk

let set_field name value = function
  | Json.Object fields ->
      Json.Object ((name, value) :: List.remove_assoc name fields)
  | other -> other

let string_field name json =
  match Json.find name json with
  | Some (Json.String value) -> value
  | _ -> ""

let () =
  serve_server
    { (default_server ~id:"test.art") with
      hooks =
        [ { domain = "session"; name = "retry"; provider_id = None;
            run =
              (fun event ->
                let attempt =
                  match Json.find "attempt" event with
                  | Some (Json.Number text) ->
                      Option.value (int_of_string_opt text) ~default:0
                  | _ -> 0
                in
                let decision =
                  if attempt >= 3 then
                    Json.Object [ ("retry", Json.Bool false) ]
                  else
                    Json.Object
                      [ ("retry", Json.Bool true);
                        ("delay", Json.Number "123.4") ]
                in
                Ok (set_field "decision" decision event)) } ];
      artifact_providers =
        [ { id = "mine"; name = "Mine"; capabilities = [ "static" ];
            audiences = [ "public" ]; default_audience = "public";
            prompt = "Publish to mine."; has_read = true;
            run =
              (fun ~op ~input ->
                match op with
                | "destination" ->
                    Ok
                      (Json.Object
                         [ ( "destination",
                             Json.String ("mine:" ^ string_field "id" input) )
                         ])
                | "create" ->
                    let asset =
                      match Json.find "assets" input with
                      | Some assets -> (
                          match Json.find "index.html" assets with
                          | Some asset -> asset
                          | None -> Json.Object [])
                      | None -> Json.Object []
                    in
                    let server =
                      match Json.find "serverFiles" input with
                      | Some files -> string_field "server.js" files
                      | None -> ""
                    in
                    Ok
                      (Json.Object
                         [ ( "url",
                             Json.String
                               ("https://mine.example/"
                               ^ string_field "id" input ^ "/"
                               ^ string_field "entry" input) );
                           ( "receipt",
                             Json.Object
                               [ ("title", Json.String (string_field "title" input));
                                 ( "asset",
                                   Json.String
                                     (base64_decode
                                        (string_field "bytesBase64" asset)) );
                                 ( "contentType",
                                   Json.String
                                     (string_field "contentType" asset) );
                                 ( "server",
                                   Json.String (base64_decode server) );
                                 ( "sessionID",
                                   Json.String
                                     (string_field "sessionID" input) ) ] ) ])
                | "update" ->
                    Ok
                      (Json.Object
                         [ ( "url",
                             Json.String
                               ("https://mine.example/"
                               ^ string_field "id" input) );
                           ( "receipt",
                             Json.Object
                               [ ( "previous",
                                   match Json.find "receipt" input with
                                   | Some value -> value
                                   | None -> Json.Null );
                                 ( "visibility",
                                   Json.String
                                     (string_field "visibility" input) ) ] )
                         ])
                | "read" ->
                    let title =
                      match Json.find "receipt" input with
                      | Some receipt -> string_field "title" receipt
                      | None -> ""
                    in
                    Ok
                      (Json.Object
                         [ ( "files",
                             Json.Object
                               [ ( "index.html",
                                   Json.String
                                     (base64_encode
                                        ("read:" ^ string_field "id" input
                                        ^ ":" ^ title)) ) ] ) ])
                | "delete" -> (
                    match Json.find "receipt" input with
                    | Some receipt
                      when string_field "title" receipt = "Hello" ->
                        Ok Json.Null
                    | _ -> Error "bad receipt")
                | _ -> Error ("unknown artifact op: " ^ op)) } ];
      artifact_default = Some "mine" }
|});
  let plan =
    Plugin_wiring.plan ~config_directories:[ config_dir ]
      ~config_directory:root []
  in
  let wiring = Plugin_wiring.load plan in
  check "retry hook registered"
    (Plugin_wiring.has_hook_point wiring ~domain:"session" ~name:"retry");
  let retry_event attempt =
    Json.Object
      [
        ("sessionID", Json.String "ses_1");
        ("agent", Json.String "build");
        ("attempt", Json.Number (string_of_int attempt));
        ( "decision",
          Json.Object
            [ ("retry", Json.Bool true); ("delay", Json.Number "2000") ] );
      ]
  in
  (match
     Plugin_wiring.trigger wiring ~domain:"session" ~name:"retry"
       (retry_event 2)
   with
   | Ok edited -> (
       match Json.find "decision" edited with
       | Some decision ->
           check "retry hook delay override"
             (Json.find "delay" decision = Some (Json.Number "123.4"))
       | None -> failwith "decision missing")
   | Error message -> failwith message);
  (match
     Plugin_wiring.trigger wiring ~domain:"session" ~name:"retry"
       (retry_event 3)
   with
   | Ok edited -> (
       match Json.find "decision" edited with
       | Some decision ->
           check "retry hook refuse"
             (Json.find "retry" decision = Some (Json.Bool false))
       | None -> failwith "decision missing")
   | Error message -> failwith message);
  check "artifact default from plugin"
    (Plugin_wiring.artifact_default wiring = Some "mine");
  (match Plugin_wiring.artifact_providers wiring with
   | [ provider ] ->
       check "artifact provider id" (provider.id = "mine");
       check "artifact provider prompt"
         (provider.prompt = "Publish to mine.");
       (match
          provider.destination
            { Artifact_provider.id = "art_1"; title = "Hello"; receipt = None }
        with
        | Ok destination -> check "artifact destination" (destination = "mine:art_1")
        | Error message -> failwith message);
       let input : Artifact_provider.publish_input =
         {
           id = "art_1";
           title = "Hello";
           entry = "index.html";
           visibility = "public";
           destination = "mine:art_1";
           manifest = Json.Object [];
           assets = [ ("index.html", "<h1>hi</h1>") ];
           server_files = [ ("server.js", "export default {}") ];
           receipt = None;
           session_id = Some "ses_1";
         }
       in
       let receipt =
         match provider.create input with
         | Ok published ->
             check "artifact create url"
               (published.url
                = Some "https://mine.example/art_1/index.html");
             published.receipt
         | Error message -> failwith message
       in
       (match receipt with
        | Some (Json.Object fields) ->
            check "artifact asset bytes round trip"
              (List.assoc_opt "asset" fields
               = Some (Json.String "<h1>hi</h1>"));
            check "artifact server bytes round trip"
              (List.assoc_opt "server" fields
               = Some (Json.String "export default {}"));
            check "artifact session id"
              (List.assoc_opt "sessionID" fields
               = Some (Json.String "ses_1"))
        | _ -> failwith "receipt missing");
       (match provider.update "art_1" { input with receipt } with
        | Ok published ->
            check "artifact update url"
              (published.url = Some "https://mine.example/art_1")
        | Error message -> failwith message);
       (match provider.read "art_1" receipt with
        | Ok files ->
            check "artifact read files"
              (files = [ ("index.html", "read:art_1:Hello") ])
        | Error message -> failwith message);
       (match provider.delete "art_1" receipt with
        | Ok () -> ()
        | Error message -> failwith message);
       (match provider.delete "art_1" None with
        | Error _ -> ()
        | Ok () -> failwith "delete without receipt should fail")
   | providers ->
       failwith
         (Printf.sprintf "expected 1 artifact provider, got %d"
            (List.length providers)));
  Plugin_wiring.shutdown wiring;
  print_endline "test_server15 ok"
