(* Differential oracle for the artifact_provider crate.
   Mirrors artifact_provider_harness.sla line for line.
   The console transport is a scripted response queue
   consumed in order; every request is logged and printed
   so request shapes compare byte for byte. *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 32 || Char.code c >= 127 ->
          Printf.bprintf buf "\\x%02x" (Char.code c)
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let line fmt = Printf.ksprintf (fun s -> print_string (s ^ "\n")) fmt

let opt_str = function None -> "NONE" | Some s -> esc s

let res_str = function
  | Ok s -> "OK " ^ esc s
  | Error e -> "ERR " ^ esc e

(* ---- slugify ---- *)

let slug_cases =
  [
    "Hello World!";
    "  --Weird__Title--  ";
    "!!!";
    "";
    "a";
    String.make 60 'a';
    String.make 53 'a' ^ "-b";
    "Caf\xc3\xa9 Menu";
    "A1-B2 c3";
    "---";
    "x" ^ String.make 60 '-' ^ "y";
    "Under_score";
  ]

let () =
  List.iteri
    (fun i name -> line "slugify[%d]=%s" i (opt_str (Artifact_provider.slugify name)))
    slug_cases

(* ---- workspace_of ---- *)

let meta pairs = Some pairs

let ws_cases : Credential.value option list =
  [
    None;
    Some (Credential.External { method_id = "m"; metadata = None });
    Some (Credential.Key { key = "secretkey123"; metadata = None });
    Some
      (Credential.Key
         { key = "k"; metadata = meta [ ("orgID", Json.String "org_42") ] });
    Some
      (Credential.Key
         { key = "secretkey123"; metadata = meta [ ("orgID", Json.Number "7") ] });
    Some
      (Credential.OAuth
         {
           method_id = "device";
           refresh = "r";
           access = "a";
           expires = 0;
           metadata = meta [ ("accountID", Json.String "acct9") ];
         });
    Some
      (Credential.OAuth
         {
           method_id = "device";
           refresh = "r";
           access = "a";
           expires = 0;
           metadata =
             meta
               [
                 ("orgID", Json.String "orgx");
                 ("accountID", Json.String "acct9");
               ];
         });
    Some
      (Credential.OAuth
         {
           method_id = "device";
           refresh = "r";
           access = "a";
           expires = 0;
           metadata = None;
         });
    Some
      (Credential.Key
         {
           key = "k";
           metadata =
             meta
               [
                 ("orgID", Json.String "o1");
                 ("server", Json.String "https://example.com:8443/console");
               ];
         });
    Some
      (Credential.Key
         {
           key = "k";
           metadata =
             meta
               [
                 ("orgID", Json.String "o1");
                 ("server", Json.String "https://console.opencode.ai");
               ];
         });
    Some
      (Credential.Key
         {
           key = "k";
           metadata =
             meta
               [
                 ("orgID", Json.String "o1");
                 ("server", Json.String "https://console.opencode.ai/custom");
               ];
         });
    Some
      (Credential.Key
         {
           key = "k";
           metadata =
             meta
               [ ("orgID", Json.String "o1"); ("server", Json.String "example.com") ];
         });
    Some
      (Credential.Key
         {
           key = "k";
           metadata =
             meta
               [
                 ("orgID", Json.String "o1");
                 ("server", Json.String "https://console.opencode.ai.evil.com");
               ];
         });
    Some
      (Credential.OAuth
         {
           method_id = "device";
           refresh = "r";
           access = "a";
           expires = 0;
           metadata = Some [];
         });
    Some
      (Credential.Key
         { key = "k"; metadata = meta [ ("orgID", Json.String "") ] });
  ]

let () =
  List.iteri
    (fun i cred -> line "ws[%d]=%s" i (res_str (Artifact_provider.workspace_of cred)))
    ws_cases

(* ---- registry ---- *)

let dummy_provider id name capabilities audiences default_audience prompt :
    Artifact_provider.provider =
  {
    id;
    name;
    capabilities;
    audiences;
    default_audience;
    prompt;
    destination = (fun _ -> Error "unused");
    create = (fun _ -> Error "unused");
    update = (fun _ _ -> Error "unused");
    read = (fun _ _ -> Error "unused");
    delete = (fun _ _ -> Ok ());
  }

let show_registry tag registry =
  let default =
    match Artifact_provider.default_provider registry with
    | None -> "NONE"
    | Some p -> p.id
  in
  line "%s default=%s" tag default;
  line "%s render=%s" tag
    (opt_str (Artifact_provider.render_create_description registry));
  line "%s order=%s" tag
    (String.concat ","
       (List.map (fun (p : Artifact_provider.provider) -> p.id) registry.providers))

let () =
  let registry = Artifact_provider.create_registry () in
  show_registry "reg0" registry;
  line "reg0 get-x=%s" (match Artifact_provider.get registry "x" with None -> "NONE" | Some p -> p.id);
  let local =
    dummy_provider "local" "Local" [ "static"; "spa" ] [ "public" ] "public"
      Artifact_provider.local_prompt
  in
  let console_desc =
    dummy_provider "console" "OpenCode Console" [ "static" ] [ "private" ]
      "private" "Console prompt."
  in
  let zeta =
    dummy_provider "zeta" "Zeta" [] [ "a"; "b" ] "a" "Z prompt"
  in
  Artifact_provider.add registry local;
  Artifact_provider.add registry console_desc;
  Artifact_provider.add registry zeta;
  show_registry "reg1" registry;
  Artifact_provider.set_default registry "zeta";
  show_registry "reg2" registry;
  let local2 =
    dummy_provider "local" "Local" [ "static" ] [ "public" ] "public" "Local v2"
  in
  Artifact_provider.add registry local2;
  show_registry "reg3" registry;
  Artifact_provider.remove registry "zeta";
  show_registry "reg4" registry;
  Artifact_provider.remove registry "nope";
  line "reg4 get-console=%s"
    (match Artifact_provider.get registry "console" with None -> "NONE" | Some p -> p.id);
  Artifact_provider.set_default registry "ghost";
  show_registry "reg5" registry;
  (match Artifact_provider.prompts registry with
   | None -> line "reg5 prompts=NONE"
   | Some (default, others) ->
       line "reg5 prompts=%s|%s" default.id
         (String.concat ","
            (List.map (fun (p : Artifact_provider.provider) -> p.id) others)));
  line "local_prompt=%s" (esc Artifact_provider.local_prompt);
  line "console_header=%s" (esc Artifact_provider.console_header);
  line "console_provider_id=%s" (esc Artifact_provider.console_provider_id)

(* ---- console provider ---- *)

type resp = Err of string | Resp of int * string

let script : resp list ref = ref []
let requests : (string * string * string option) list ref = ref []
let printed = ref 0

let transport ~method_ ~path ~body =
  requests := !requests @ [ (method_, path, body) ];
  match !script with
  | [] -> Error "script exhausted"
  | Err e :: rest ->
      script := rest;
      Error e
  | Resp (status, b) :: rest ->
      script := rest;
      Ok (status, b)

let flush_requests () =
  let all = !requests in
  let n = List.length all in
  let rec go i = function
    | [] -> ()
    | (m, p, b) :: rest ->
        if i >= !printed then
          line "req[%d] %s %s body=%s" i m p
            (match b with None -> "-" | Some body -> esc body);
        go (i + 1) rest
  in
  go 0 all;
  printed := n

let storage : (string * string) list ref = ref []

let storage_get key = List.assoc_opt key !storage

let storage_set key value =
  storage := (key, value) :: List.remove_assoc key !storage

let storage_remove key = storage := List.remove_assoc key !storage

let credential : Credential.value option ref = ref None

let make_provider ~wakes =
  Artifact_provider.console_provider ~transport
    ~credential:(fun () -> !credential) ~storage_get ~storage_set
    ~storage_remove ~wakes

let input ?(entry = "index.html") ?(session_id = None) ~id ~title ~assets () :
    Artifact_provider.publish_input =
  {
    id;
    title;
    entry;
    visibility = "private";
    destination = "console";
    manifest = Json.Null;
    assets;
    server_files = [ ("server.js", "srv") ];
    receipt = None;
    session_id;
  }

let show_published tag = function
  | Ok (p : Artifact_provider.published) ->
      line "%s=OK url=%s receipt=%s" tag (opt_str p.url)
        (match p.receipt with None -> "NONE" | Some j -> esc (Json.to_string j))
  | Error e -> line "%s=ERR %s" tag (esc e)

let show_storage tag id =
  line "%s storage=%s" tag
    (opt_str (storage_get ("artifact-slug:" ^ id)))

let sha = Provider_bedrock.sha256_hex

let () =
  let provider = make_provider ~wakes:false in
  line "desc id=%s name=%s caps=%s auds=%s da=%s prompt=%s" provider.id
    provider.name
    (String.concat "," provider.capabilities)
    (String.concat "," provider.audiences)
    provider.default_audience (esc provider.prompt);
  let provider_w = make_provider ~wakes:true in
  line "desc_wakes prompt=%s" (esc provider_w.prompt);
  (* D19 destination *)
  credential := None;
  line "dest-none=%s"
    (res_str (provider.destination { id = "a"; title = "t"; receipt = None }));
  credential :=
    Some
      (Credential.Key
         { key = "k"; metadata = meta [ ("orgID", Json.String "org_42") ] });
  line "dest-key=%s"
    (res_str (provider.destination { id = "a"; title = "t"; receipt = None }));
  (* D1 create happy *)
  script :=
    [
      Resp
        ( 200,
          Printf.sprintf "{\"missing\":[\"%s\",\"%s\"]}" (sha "code")
            (sha "<h1>hi</h1>") );
      Resp (200, "");
      Resp (200, "");
      Resp (200, "{\"url\":\"https://console.example/p/my-cool-page-123xyz\"}");
    ];
  let inp =
    input ~id:"art_ABC123xyz" ~title:"My Cool Page!"
      ~assets:
        [ ("index.html", "<h1>hi</h1>"); ("app.js", "code"); ("dup.js", "code") ]
      ()
  in
  show_published "d1-create" (provider.create inp);
  flush_requests ();
  show_storage "d1" "art_ABC123xyz";
  (* D24 update after create *)
  script := [ Resp (200, "{\"missing\":[]}"); Resp (200, "{\"url\":\"u-upd\"}") ];
  show_published "d24-update"
    (provider.update "art_ABC123xyz"
       (input ~id:"art_ABC123xyz" ~title:"My Cool Page!"
          ~assets:[ ("index.html", "<h1>v2</h1>") ] ()));
  flush_requests ();
  (* D2 entry rejected *)
  script := [];
  show_published "d2-create"
    (provider.create
       (input ~entry:"main.html" ~id:"e1" ~title:"T"
          ~assets:[ ("main.html", "x") ] ()));
  flush_requests ();
  (* D3 owner conflict *)
  script := [ Resp (409, "{\"owner\":\"bob\",\"message\":\"taken\"}") ];
  show_published "d3-create"
    (provider.create (input ~id:"e2" ~title:"T" ~assets:[ ("index.html", "x") ] ()));
  flush_requests ();
  (* D4 404 on POST *)
  script := [ Resp (404, "{}") ];
  show_published "d4-create"
    (provider.create (input ~id:"e3" ~title:"T" ~assets:[ ("index.html", "x") ] ()));
  flush_requests ();
  (* D5 500 with message *)
  script := [ Resp (500, "{\"message\":\"boom\"}") ];
  show_published "d5-create"
    (provider.create (input ~id:"e4" ~title:"T" ~assets:[ ("index.html", "x") ] ()));
  flush_requests ();
  (* D6 503 garbage *)
  script := [ Resp (503, "garbage") ];
  show_published "d6-create"
    (provider.create (input ~id:"e5" ~title:"T" ~assets:[ ("index.html", "x") ] ()));
  flush_requests ();
  (* D7 transport error *)
  script := [ Err "net down" ];
  show_published "d7-create"
    (provider.create (input ~id:"e6" ~title:"T" ~assets:[ ("index.html", "x") ] ()));
  flush_requests ();
  (* D8 prepare invalid JSON -> missing [] *)
  script := [ Resp (200, "not json"); Resp (200, "{\"url\":\"u2\"}") ];
  show_published "d8-create"
    (provider.create (input ~id:"e7" ~title:"T" ~assets:[ ("index.html", "x") ] ()));
  flush_requests ();
  show_storage "d8" "e7";
  (* D9 publish no url *)
  script := [ Resp (200, "{\"missing\":[]}"); Resp (200, "{}") ];
  show_published "d9-create"
    (provider.create (input ~id:"e8" ~title:"T" ~assets:[ ("index.html", "x") ] ()));
  flush_requests ();
  (* D10 publish invalid JSON *)
  script := [ Resp (200, "{\"missing\":[]}"); Resp (200, "xx") ];
  show_published "d10-create"
    (provider.create (input ~id:"e9" ~title:"T" ~assets:[ ("index.html", "x") ] ()));
  flush_requests ();
  (* D11 wakes session *)
  script := [ Resp (200, "{\"missing\":[]}"); Resp (200, "{\"url\":\"u3\"}") ];
  show_published "d11-create"
    (provider_w.create
       (input ~session_id:(Some "ses_1") ~id:"e10" ~title:"T"
          ~assets:[ ("index.html", "x") ] ()));
  flush_requests ();
  script := [ Resp (200, "{\"missing\":[]}"); Resp (200, "{\"url\":\"u4\"}") ];
  show_published "d11b-create"
    (provider.create
       (input ~session_id:(Some "ses_1") ~id:"e11" ~title:"T"
          ~assets:[ ("index.html", "x") ] ()));
  flush_requests ();
  (* D12 slug/title edges *)
  script := [ Resp (200, "{\"missing\":[]}"); Resp (200, "{\"url\":\"u5\"}") ];
  show_published "d12a-create"
    (provider.create (input ~id:"id9" ~title:"!!!" ~assets:[ ("index.html", "x") ] ()));
  flush_requests ();
  show_storage "d12a" "id9";
  script := [ Resp (200, "{\"missing\":[]}"); Resp (200, "{\"url\":\"u6\"}") ];
  show_published "d12b-create"
    (provider.create
       (input ~id:"idlong" ~title:(String.make 300 'a')
          ~assets:[ ("index.html", "x") ] ()));
  flush_requests ();
  show_storage "d12b" "idlong";
  script := [ Resp (200, "{\"missing\":[]}"); Resp (200, "{\"url\":\"u7\"}") ];
  show_published "d12c-create"
    (provider.create
       (input ~id:"idpad" ~title:"  padded\t\n" ~assets:[ ("index.html", "x") ] ()));
  flush_requests ();
  script := [ Resp (200, "{\"missing\":[]}"); Resp (200, "{\"url\":\"u8\"}") ];
  show_published "d12d-create"
    (provider.create
       (input ~id:"idb" ~title:(String.make 60 'b')
          ~assets:[ ("index.html", "x") ] ()));
  flush_requests ();
  show_storage "d12d" "idb";
  (* D13 update missing slug *)
  script := [];
  show_published "d13-update"
    (provider.update "ghost" (input ~id:"ghost" ~title:"T" ~assets:[] ()));
  flush_requests ();
  (* D22 empty assets *)
  script := [ Resp (200, "{\"missing\":[]}"); Resp (200, "{\"url\":\"u9\"}") ];
  show_published "d22-create"
    (provider.create (input ~id:"e12" ~title:"Empty" ~assets:[] ()));
  flush_requests ();
  (* D23 missing non-strings *)
  script :=
    [
      Resp
        ( 200,
          Printf.sprintf "{\"missing\":[1,\"%s\",null]}" (sha "x") );
      Resp (200, "");
      Resp (200, "{\"url\":\"u10\"}");
    ];
  show_published "d23-create"
    (provider.create (input ~id:"e13" ~title:"T" ~assets:[ ("index.html", "x") ] ()));
  flush_requests ();
  (* D14 read happy *)
  storage_set "artifact-slug:r1" "read-slug";
  script :=
    [
      Resp
        ( 200,
          Printf.sprintf
            "{\"revision\":7,\"files\":[{\"path\":\"a.txt\",\"text\":\"hello\"},{\"path\":\"b.bin\",\"sha256\":\"%s\"},{\"path\":\"c.txt\"},{\"nopath\":1},\"junk\",{\"path\":\"d.txt\",\"text\":\"x\",\"sha256\":\"%s\"}]}"
            (sha "BINDATA") (sha "other") );
      Resp (200, "BINDATA");
    ];
  (match provider.read "r1" None with
   | Ok files ->
       line "d14-read=OK %s"
         (String.concat ";"
            (List.map (fun (p, b) -> p ^ "=" ^ esc b) files))
   | Error e -> line "d14-read=ERR %s" (esc e));
  flush_requests ();
  (* D21 revision missing / string *)
  script :=
    [
      Resp
        ( 200,
          Printf.sprintf "{\"files\":[{\"path\":\"b.bin\",\"sha256\":\"%s\"}]}"
            (sha "B2") );
      Resp (200, "B2");
    ];
  (match provider.read "r1" None with
   | Ok files ->
       line "d21a-read=OK %s"
         (String.concat ";"
            (List.map (fun (p, b) -> p ^ "=" ^ esc b) files))
   | Error e -> line "d21a-read=ERR %s" (esc e));
  flush_requests ();
  script :=
    [
      Resp
        ( 200,
          Printf.sprintf
            "{\"revision\":\"9\",\"files\":[{\"path\":\"b.bin\",\"sha256\":\"%s\"}]}"
            (sha "B3") );
      Resp (200, "B3");
    ];
  (match provider.read "r1" None with
   | Ok files ->
       line "d21b-read=OK %s"
         (String.concat ";"
            (List.map (fun (p, b) -> p ^ "=" ^ esc b) files))
   | Error e -> line "d21b-read=ERR %s" (esc e));
  flush_requests ();
  (* D15 read invalid listing *)
  script := [ Resp (200, "oops") ];
  (match provider.read "r1" None with
   | Ok _ -> line "d15-read=OK"
   | Error e -> line "d15-read=ERR %s" (esc e));
  flush_requests ();
  (* D16 read 404 *)
  script := [ Resp (404, "{}") ];
  (match provider.read "r1" None with
   | Ok _ -> line "d16-read=OK"
   | Error e -> line "d16-read=ERR %s" (esc e));
  flush_requests ();
  (* D17 blob fetch error *)
  script :=
    [
      Resp
        ( 200,
          Printf.sprintf "{\"files\":[{\"path\":\"b.bin\",\"sha256\":\"%s\"}]}"
            (sha "B4") );
      Resp (500, "{\"message\":\"blob boom\"}");
    ];
  (match provider.read "r1" None with
   | Ok _ -> line "d17-read=OK"
   | Error e -> line "d17-read=ERR %s" (esc e));
  flush_requests ();
  (* read missing slug *)
  script := [];
  (match provider.read "ghost" None with
   | Ok _ -> line "d17b-read=OK"
   | Error e -> line "d17b-read=ERR %s" (esc e));
  flush_requests ();
  (* D18 delete *)
  storage_set "artifact-slug:del1" "del-slug";
  script := [ Resp (200, "") ];
  (match provider.delete "del1" None with
   | Ok () -> line "d18a-delete=OK"
   | Error e -> line "d18a-delete=ERR %s" (esc e));
  flush_requests ();
  show_storage "d18a" "del1";
  storage_set "artifact-slug:del2" "del-slug2";
  script := [ Resp (404, "{}") ];
  (match provider.delete "del2" None with
   | Ok () -> line "d18b-delete=OK"
   | Error e -> line "d18b-delete=ERR %s" (esc e));
  flush_requests ();
  show_storage "d18b" "del2";
  script := [];
  (match provider.delete "ghost" None with
   | Ok () -> line "d18c-delete=OK"
   | Error e -> line "d18c-delete=ERR %s" (esc e));
  flush_requests ();
  (* delete 500 *)
  storage_set "artifact-slug:del3" "del-slug3";
  script := [ Resp (500, "{\"message\":\"del boom\"}") ];
  (match provider.delete "del3" None with
   | Ok () -> line "d18d-delete=OK"
   | Error e -> line "d18d-delete=ERR %s" (esc e));
  flush_requests ();
  show_storage "d18d" "del3"
