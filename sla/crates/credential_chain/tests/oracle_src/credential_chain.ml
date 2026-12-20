(* Default credential chains, 1:1 semantic replica of the chains the
   original delegates to its SDKs:
   - AWS: @aws-sdk/credential-providers fromNodeProviderChain
     (packages/ai/src/protocols/utils/bedrock-auth.ts defaultChain):
     environment, SSO, web identity, shared credentials/config INI
     (static keys, credential_process, assume-role via source_profile),
     ECS container metadata, EC2 instance metadata (IMDSv2).
   - Google ADC: google-auth-library via
     packages/ai/src/protocols/utils/google-adc.ts loadClient:
     GOOGLE_APPLICATION_CREDENTIALS, the gcloud well-known file
     (CLOUDSDK_CONFIG honored), then the GCE metadata server.
     Credential types: authorized_user, service_account (RS256 JWT
     bearer via openssl), impersonated_service_account,
     external_account (STS token exchange).
   HTTP goes through Http_engine (sqrequest, curl fallback);
   secrets never appear in argv on the sqrequest engine, and
   token-exchange bodies go through stdin on both engines. *)

type getenv = string -> string option

let env getenv name =
  match getenv name with Some value when value <> "" -> Some value | _ -> None

let home getenv = Option.value (env getenv "HOME") ~default:""

let read_file path =
  try
    let ic = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in ic)
      (fun () ->
        let buf = Buffer.create 4096 in
        (try
           while true do
             Buffer.add_channel buf ic 4096
           done
         with End_of_file -> ());
        Some (Buffer.contents buf))
  with _ -> None

let write_temp content =
  let path = Filename.temp_file "opencode-cred-" ".tmp" in
  let fd = Unix.openfile path [ Unix.O_CLOEXEC; Unix.O_WRONLY; Unix.O_TRUNC ] 0o600 in
  Unix.fchmod fd 0o600;
  Http_server.write_all fd content;
  Unix.close fd;
  path

(* Run a command, feeding [input] on stdin, capturing stdout. *)
let run ?(input = "") argv =
  try
    let stdin_r, stdin_w = Unix.pipe ~cloexec:true () in
    let stdout_r, stdout_w = Unix.pipe ~cloexec:true () in
    let stderr_r, stderr_w = Unix.pipe ~cloexec:true () in
    List.iter Unix.set_close_on_exec [ stdin_w; stdout_r; stderr_r ];
    let pid =
      Unix.create_process (List.hd argv) (Array.of_list argv) stdin_r stdout_w
        stderr_w
    in
    Unix.close stdin_r;
    Unix.close stdout_w;
    Unix.close stderr_w;
    (* Writer thread: inline write-then-read deadlocks when the
       child fills stdout/stderr before consuming a >4KiB stdin. *)
    let writer =
      Thread.create
        (fun () ->
          (try
             let rec loop pos =
               if pos < String.length input then
                 loop
                   (pos
                   + Unix.write_substring stdin_w input pos
                       (String.length input - pos))
             in
             loop 0
           with Unix.Unix_error _ -> ());
          try Unix.close stdin_w with Unix.Unix_error _ -> ())
        ()
    in
    let read_all fd =
      let buf = Buffer.create 4096 in
      let chunk = Bytes.create 4096 in
      let rec loop () =
        match Unix.read fd chunk 0 (Bytes.length chunk) with
        | 0 -> ()
        | n ->
            Buffer.add_subbytes buf chunk 0 n;
            loop ()
      in
      loop ();
      Unix.close fd;
      Buffer.contents buf
    in
    let err_text = ref "" in
    let err_thread =
      Thread.create (fun () -> err_text := read_all stderr_r) ()
    in
    let out = read_all stdout_r in
    Thread.join writer;
    Thread.join err_thread;
    ignore !err_text;
    let _, status = Unix.waitpid [] pid in
    match status with Unix.WEXITED 0 -> Ok out | _ -> Error out
  with Unix.Unix_error (err, _, _) -> Error (Unix.error_message err)

(* Http_engine: status + body. [timeout] seconds, no redirects
   (metadata/token endpoints answer directly, as curl did). *)
let http ?(timeout = 10) ?(headers = []) ?body ~meth url =
  let curl_argv _config =
    let header_args =
      List.concat_map
        (fun (name, value) -> [ "-H"; name ^ ": " ^ value ])
        headers
    in
    [ "curl"; "-sS"; "-i"; "--max-time"; string_of_int timeout; "-X"; meth ]
    @ header_args
    @ (match body with
       | Some _ -> [ "-H"; "expect:"; "--data-binary"; "@-" ]
       | None ->
           (* Bodyless POST/PUT/PATCH still sends Content-Length: 0
              like fetch (2.6.1 #72112). *)
           (match String.uppercase_ascii meth with
            | "POST" | "PUT" | "PATCH" -> [ "-H"; "content-length: 0" ]
            | _ -> []))
    @ [ url ]
  in
  match
    Http_engine.request ~method_:meth ~url ~headers ~body ~redirects:0
      ~curl_argv
      ~deadline:(Unix.gettimeofday () +. float_of_int timeout)
      ()
  with
  | Error message -> Error message
  | Ok collected when collected.status <> Unix.WEXITED 0 ->
      Error
        (if collected.raw <> "" then collected.raw else collected.stderr)
  | Ok collected ->
      let raw = collected.raw in
      (
      (* Skip intermediate header blocks (proxy CONNECT, 1xx). *)
      let rec parse raw =
        match String.index_opt raw '\n' with
        | None -> Error "malformed HTTP response"
        | Some line_end -> (
            let line = String.trim (String.sub raw 0 line_end) in
            match String.split_on_char ' ' line with
            | _version :: code :: _ -> (
                match int_of_string_opt code with
                | None -> Error "malformed HTTP response"
                | Some status ->
                    let header_end =
                      let rec find i =
                        if
                          i + 4 <= String.length raw
                          && String.sub raw i 4 = "\r\n\r\n"
                        then Some (i + 4)
                        else if
                          i + 2 <= String.length raw
                          && String.sub raw i 2 = "\n\n"
                        then Some (i + 2)
                        else if i < String.length raw then find (i + 1)
                        else None
                      in
                      find 0
                    in
                    (match header_end with
                     | None -> Error "malformed HTTP response"
                     | Some start ->
                         let body =
                           String.sub raw start (String.length raw - start)
                         in
                         if
                           (status >= 100 && status < 200)
                           || (status = 200
                              && String.length line >= 12
                              && String.sub line
                                   (String.length line - 12)
                                   12
                                 = "established")
                         then parse body
                         else Ok (status, body)))
            | _ -> Error "malformed HTTP response")
      in
      parse raw)

let url_encode s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      if
        (c >= 'A' && c <= 'Z')
        || (c >= 'a' && c <= 'z')
        || (c >= '0' && c <= '9')
        || c = '-' || c = '_' || c = '.' || c = '~'
      then Buffer.add_char buf c
      else Printf.bprintf buf "%%%02X" (Char.code c))
    s;
  Buffer.contents buf

let form_encode pairs =
  pairs
  |> List.map (fun (k, v) -> url_encode k ^ "=" ^ url_encode v)
  |> String.concat "&"

let json_string json name =
  match Json.find name json with Some (Json.String value) -> Some value | _ -> None

let parse_json text =
  match Json.parse text with Ok json -> Some json | Error _ -> None

(* ---------- AWS ---------- *)

type aws_credentials = Provider_bedrock.credentials

let aws_of_json ~region json =
  let access =
    match json_string json "AccessKeyId" with
    | Some _ as v -> v
    | None -> json_string json "accessKeyId"
  in
  let secret =
    match json_string json "SecretAccessKey" with
    | Some _ as v -> v
    | None -> json_string json "secretAccessKey"
  in
  match (access, secret) with
  | Some access_key_id, Some secret_access_key
    when access_key_id <> "" && secret_access_key <> "" ->
      Some
        {
          Provider_bedrock.region;
          access_key_id;
          secret_access_key;
          session_token =
            (match json_string json "Token" with
             | Some _ as v -> v
             | None -> (
                 match json_string json "SessionToken" with
                 | Some _ as v -> v
                 | None -> json_string json "sessionToken"));
        }
  | _ -> None

(* INI profile sections; config file sections are [profile name]
   except [default]. Returns merged key/value pairs for [profile]. *)
let ini_profile ~config_file profile path =
  match read_file path with
  | None -> []
  | Some text ->
      let section = ref "" in
      let values = ref [] in
      List.iter
        (fun raw ->
          let line = String.trim raw in
          if String.length line >= 2 && line.[0] = '[' then begin
            let inner =
              String.trim (String.sub line 1 (max 0 (String.length line - 2)))
            in
            section :=
              if config_file && String.length inner > 8
                 && String.sub inner 0 8 = "profile "
              then String.trim (String.sub inner 8 (String.length inner - 8))
              else inner
          end
          else if !section = profile && line <> "" && line.[0] <> '#'
                  && line.[0] <> ';'
          then
            match String.index_opt line '=' with
            | Some i ->
                values :=
                  ( String.trim (String.sub line 0 i),
                    String.trim
                      (String.sub line (i + 1) (String.length line - i - 1)) )
                  :: !values
            | None -> ())
        (String.split_on_char '\n' text);
      List.rev !values

let aws_profile_values getenv profile =
  let credentials_path =
    Option.value (env getenv "AWS_SHARED_CREDENTIALS_FILE")
      ~default:(Filename.concat (home getenv) ".aws/credentials")
  in
  let config_path =
    Option.value (env getenv "AWS_CONFIG_FILE")
      ~default:(Filename.concat (home getenv) ".aws/config")
  in
  (* Shared credentials win over shared config for the same key. *)
  ini_profile ~config_file:false profile credentials_path
  @ ini_profile ~config_file:true profile config_path

let xml_field text name =
  let open_tag = "<" ^ name ^ ">" and close_tag = "</" ^ name ^ ">" in
  let find needle from =
    let n = String.length needle and len = String.length text in
    let rec go i =
      if i + n > len then None
      else if String.sub text i n = needle then Some i
      else go (i + 1)
    in
    go from
  in
  match find open_tag 0 with
  | None -> None
  | Some i -> (
      let start = i + String.length open_tag in
      match find close_tag start with
      | None -> None
      | Some j -> Some (String.sub text start (j - start)))

let aws_of_sts_xml ~region text =
  match
    ( xml_field text "AccessKeyId",
      xml_field text "SecretAccessKey",
      xml_field text "SessionToken" )
  with
  | Some access_key_id, Some secret_access_key, session_token ->
      Some
        {
          Provider_bedrock.region;
          access_key_id;
          secret_access_key;
          session_token;
        }
  | _ -> None

let sts_endpoint getenv region =
  Option.value (env getenv "AWS_ENDPOINT_URL_STS")
    ~default:
      (Option.value (env getenv "AWS_ENDPOINT_URL")
         ~default:(Printf.sprintf "https://sts.%s.amazonaws.com" region))

let datetime_now () =
  let tm = Unix.gmtime (Unix.time ()) in
  Printf.sprintf "%04d%02d%02dT%02d%02d%02dZ" (tm.tm_year + 1900)
    (tm.tm_mon + 1) tm.tm_mday tm.tm_hour tm.tm_min tm.tm_sec

let aws_web_identity getenv ~region =
  match
    ( env getenv "AWS_WEB_IDENTITY_TOKEN_FILE",
      env getenv "AWS_ROLE_ARN" )
  with
  | Some token_file, Some role_arn -> (
      match read_file token_file with
      | None -> None
      | Some token ->
          let body =
            form_encode
              [
                ("Action", "AssumeRoleWithWebIdentity");
                ("Version", "2011-06-15");
                ("RoleArn", role_arn);
                ( "RoleSessionName",
                  Option.value (env getenv "AWS_ROLE_SESSION_NAME")
                    ~default:"opencode" );
                ("WebIdentityToken", String.trim token);
              ]
          in
          (match
             http ~meth:"POST"
               ~headers:
                 [ ("content-type", "application/x-www-form-urlencoded") ]
               ~body (sts_endpoint getenv region)
           with
           | Ok (200, text) -> aws_of_sts_xml ~region text
           | _ -> None))
  | _ -> None

let aws_sso getenv ~region profile values =
  let get name = List.assoc_opt name values in
  match
    ( get "sso_start_url",
      get "sso_account_id",
      get "sso_role_name",
      get "sso_region" )
  with
  | Some start_url, Some account_id, Some role_name, sso_region ->
      let sso_region = Option.value sso_region ~default:region in
      let cache_dir = Filename.concat (home getenv) ".aws/sso/cache" in
      let token =
        try
          Sys.readdir cache_dir |> Array.to_list
          |> List.find_map (fun name ->
                 if Filename.check_suffix name ".json" then
                   match read_file (Filename.concat cache_dir name) with
                   | Some text -> (
                       match parse_json text with
                       | Some json
                         when json_string json "startUrl" = Some start_url ->
                           json_string json "accessToken"
                       | _ -> None)
                   | None -> None
                 else None)
        with _ -> None
      in
      (match token with
       | None -> None
       | Some token ->
           let url =
             Printf.sprintf
               "https://portal.sso.%s.amazonaws.com/federation/credentials?account_id=%s&role_name=%s"
               sso_region (url_encode account_id) (url_encode role_name)
           in
           (match
              http ~meth:"GET"
                ~headers:[ ("x-amz-sso_bearer_token", token) ]
                url
            with
            | Ok (200, text) -> (
                match parse_json text with
                | Some json -> (
                    match Json.find "roleCredentials" json with
                    | Some role -> aws_of_json ~region role
                    | None -> None)
                | None -> None)
            | _ -> None))
  | _ ->
      ignore profile;
      None

let aws_assume_role getenv ~region values source =
  let get name = List.assoc_opt name values in
  match get "role_arn" with
  | None -> None
  | Some role_arn ->
      let body =
        form_encode
          ([
             ("Action", "AssumeRole");
             ("Version", "2011-06-15");
             ("RoleArn", role_arn);
             ( "RoleSessionName",
               Option.value (get "role_session_name") ~default:"opencode" );
           ]
          @ (match get "external_id" with
             | Some external_id -> [ ("ExternalId", external_id) ]
             | None -> [])
          @
          match get "mfa_serial" with
          | Some serial -> [ ("SerialNumber", serial) ]
          | None -> [])
      in
      let url = sts_endpoint getenv region in
      let headers =
        Provider_bedrock.sign_request ~url
          ~headers:[ ("content-type", "application/x-www-form-urlencoded") ]
          ~body ~credentials:source ~datetime:(datetime_now ()) ~service:"sts"
          ()
      in
      (match http ~meth:"POST" ~headers ~body url with
       | Ok (200, text) -> aws_of_sts_xml ~region text
       | _ -> None)

let rec aws_shared getenv ~region profile depth =
  if depth > 5 then None
  else
    let values = aws_profile_values getenv profile in
    let get name = List.assoc_opt name values in
    match (get "aws_access_key_id", get "aws_secret_access_key") with
    | Some access_key_id, Some secret_access_key
      when access_key_id <> "" && secret_access_key <> "" ->
        let static =
          {
            Provider_bedrock.region;
            access_key_id;
            secret_access_key;
            session_token = get "aws_session_token";
          }
        in
        if get "role_arn" <> None then
          match aws_assume_role getenv ~region values static with
          | Some _ as assumed -> assumed
          | None -> Some static
        else Some static
    | _ -> (
        match get "credential_process" with
        | Some command -> (
            match run [ "/bin/sh"; "-c"; command ] with
            | Ok out -> (
                match parse_json (String.trim out) with
                | Some json -> aws_of_json ~region json
                | None -> None)
            | Error _ -> None)
        | None -> (
            match aws_sso getenv ~region profile values with
            | Some _ as sso -> sso
            | None -> (
                match (get "role_arn", get "source_profile") with
                | Some _, Some source_profile -> (
                    match aws_shared getenv ~region source_profile (depth + 1) with
                    | Some source -> aws_assume_role getenv ~region values source
                    | None -> None)
                | _ -> None)))

let aws_container getenv ~region =
  let uri =
    match env getenv "AWS_CONTAINER_CREDENTIALS_FULL_URI" with
    | Some _ as uri -> uri
    | None ->
        Option.map
          (fun relative -> "http://169.254.170.2" ^ relative)
          (env getenv "AWS_CONTAINER_CREDENTIALS_RELATIVE_URI")
  in
  match uri with
  | None -> None
  | Some uri ->
      let token =
        match env getenv "AWS_CONTAINER_AUTHORIZATION_TOKEN" with
        | Some _ as token -> token
        | None -> (
            match env getenv "AWS_CONTAINER_AUTHORIZATION_TOKEN_FILE" with
            | Some path -> Option.map String.trim (read_file path)
            | None -> None)
      in
      let headers =
        match token with
        | Some token -> [ ("authorization", token) ]
        | None -> []
      in
      (match http ~timeout:5 ~meth:"GET" ~headers uri with
       | Ok (200, text) -> (
           match parse_json text with
           | Some json -> aws_of_json ~region json
           | None -> None)
       | _ -> None)

let aws_imds getenv ~region =
  if env getenv "AWS_EC2_METADATA_DISABLED" = Some "true" then None
  else
    let base =
      Option.value (env getenv "AWS_EC2_METADATA_SERVICE_ENDPOINT")
        ~default:"http://169.254.169.254"
    in
    let token =
      match
        http ~timeout:2 ~meth:"PUT"
          ~headers:[ ("x-aws-ec2-metadata-token-ttl-seconds", "21600") ]
          (base ^ "/latest/api/token")
      with
      | Ok (200, text) -> Some (String.trim text)
      | _ -> None
    in
    let headers =
      match token with
      | Some token -> [ ("x-aws-ec2-metadata-token", token) ]
      | None -> []
    in
    match
      http ~timeout:2 ~meth:"GET" ~headers
        (base ^ "/latest/meta-data/iam/security-credentials/")
    with
    | Ok (200, role) -> (
        let role = String.trim role in
        match
          http ~timeout:2 ~meth:"GET" ~headers
            (base ^ "/latest/meta-data/iam/security-credentials/" ^ role)
        with
        | Ok (200, text) -> (
            match parse_json text with
            | Some json -> aws_of_json ~region json
            | None -> None)
        | _ -> None)
    | _ -> None

(* fromNodeProviderChain order: env, SSO (profile), web identity,
   shared INI, container, instance metadata. *)
let aws_default_chain ~getenv ~region ?profile () =
  let profile =
    Option.value profile
      ~default:(Option.value (env getenv "AWS_PROFILE") ~default:"default")
  in
  let from_env =
    match
      (env getenv "AWS_ACCESS_KEY_ID", env getenv "AWS_SECRET_ACCESS_KEY")
    with
    | Some access_key_id, Some secret_access_key ->
        Some
          {
            Provider_bedrock.region;
            access_key_id;
            secret_access_key;
            session_token = env getenv "AWS_SESSION_TOKEN";
          }
    | _ -> None
  in
  let attempts =
    [
      (fun () -> from_env);
      (fun () ->
        aws_sso getenv ~region profile (aws_profile_values getenv profile));
      (fun () -> aws_web_identity getenv ~region);
      (fun () -> aws_shared getenv ~region profile 0);
      (fun () -> aws_container getenv ~region);
      (fun () -> aws_imds getenv ~region);
    ]
  in
  List.find_map (fun attempt -> attempt ()) attempts

(* ---------- Google ADC ---------- *)

let google_scope = "https://www.googleapis.com/auth/cloud-platform"

let base64url s =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let buf = Buffer.create ((String.length s + 2) / 3 * 4) in
  let rec go i =
    if i < String.length s then begin
      let a = Char.code s.[i] in
      let b = if i + 1 < String.length s then Char.code s.[i + 1] else 0 in
      let c = if i + 2 < String.length s then Char.code s.[i + 2] else 0 in
      Buffer.add_char buf alphabet.[a lsr 2];
      Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      if i + 1 < String.length s then
        Buffer.add_char buf alphabet.[((b land 15) lsl 2) lor (c lsr 6)];
      if i + 2 < String.length s then Buffer.add_char buf alphabet.[c land 63];
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buf
  |> String.map (function '+' -> '-' | '/' -> '_' | c -> c)

let token_of_response text =
  match parse_json text with
  | Some json -> json_string json "access_token"
  | None -> None

let google_post_form url pairs =
  match
    http ~meth:"POST"
      ~headers:[ ("content-type", "application/x-www-form-urlencoded") ]
      ~body:(form_encode pairs) url
  with
  | Ok (200, text) -> token_of_response text
  | _ -> None

let rec google_from_json getenv json =
  match json_string json "type" with
  | Some "authorized_user" -> (
      match
        ( json_string json "client_id",
          json_string json "client_secret",
          json_string json "refresh_token" )
      with
      | Some client_id, Some client_secret, Some refresh_token ->
          google_post_form "https://oauth2.googleapis.com/token"
            [
              ("grant_type", "refresh_token");
              ("client_id", client_id);
              ("client_secret", client_secret);
              ("refresh_token", refresh_token);
            ]
      | _ -> None)
  | Some "service_account" -> (
      match
        ( json_string json "client_email",
          json_string json "private_key",
          json_string json "token_uri" )
      with
      | Some client_email, Some private_key, token_uri ->
          let token_uri =
            Option.value token_uri ~default:"https://oauth2.googleapis.com/token"
          in
          let now = int_of_float (Unix.time ()) in
          let header =
            Json.Object
              ([ ("alg", Json.String "RS256"); ("typ", Json.String "JWT") ]
              @
              match json_string json "private_key_id" with
              | Some kid -> [ ("kid", Json.String kid) ]
              | None -> [])
          in
          let claims =
            Json.Object
              [
                ("iss", Json.String client_email);
                ("scope", Json.String google_scope);
                ("aud", Json.String token_uri);
                ("iat", Json.Number (string_of_int now));
                ("exp", Json.Number (string_of_int (now + 3600)));
              ]
          in
          let signing_input =
            base64url (Json.to_string header)
            ^ "." ^ base64url (Json.to_string claims)
          in
          let key_path = write_temp private_key in
          let signed =
            run ~input:signing_input
              [ "openssl"; "dgst"; "-sha256"; "-sign"; key_path; "-binary" ]
          in
          (try Sys.remove key_path with _ -> ());
          (match signed with
           | Error _ -> None
           | Ok signature ->
               let assertion =
                 signing_input ^ "." ^ base64url signature
               in
               google_post_form token_uri
                 [
                   ( "grant_type",
                     "urn:ietf:params:oauth:grant-type:jwt-bearer" );
                   ("assertion", assertion);
                 ])
      | _ -> None)
  | Some "impersonated_service_account" -> (
      match
        ( json_string json "service_account_impersonation_url",
          Json.find "source_credentials" json )
      with
      | Some url, Some source -> (
          match google_from_json getenv source with
          | None -> None
          | Some source_token ->
              let body =
                Json.to_string
                  (Json.Object
                     [
                       ("scope", Json.Array [ Json.String google_scope ]);
                       ("lifetime", Json.String "3600s");
                     ])
              in
              (match
                 http ~meth:"POST"
                   ~headers:
                     [
                       ("authorization", "Bearer " ^ source_token);
                       ("content-type", "application/json");
                     ]
                   ~body url
               with
               | Ok (200, text) -> token_of_response text
               | _ -> None))
      | _ -> None)
  | Some "external_account" -> (
      match
        ( json_string json "audience",
          json_string json "subject_token_type",
          Json.find "credential_source" json )
      with
      | Some audience, Some subject_token_type, Some source ->
          let subject_token =
            match json_string source "file" with
            | Some file -> Option.map String.trim (read_file file)
            | None -> (
                match json_string source "url" with
                | Some url -> (
                    let headers =
                      match Json.find "headers" source with
                      | Some (Json.Object fields) ->
                          List.filter_map
                            (function
                              | name, Json.String value -> Some (name, value)
                              | _ -> None)
                            fields
                      | _ -> []
                    in
                    match http ~meth:"GET" ~headers url with
                    | Ok (200, text) -> (
                        match json_string source "format" with
                        | Some "json" -> (
                            match
                              ( parse_json text,
                                json_string source "subject_token_field_name" )
                            with
                            | Some doc, Some field -> json_string doc field
                            | _ -> None)
                        | _ -> Some (String.trim text))
                    | _ -> None)
                | None -> None)
          in
          (match subject_token with
           | None -> None
           | Some subject_token ->
               let sts_url =
                 Option.value (json_string json "token_url")
                   ~default:"https://sts.googleapis.com/v1/token"
               in
               google_post_form sts_url
                 [
                   ( "grant_type",
                     "urn:ietf:params:oauth:grant-type:token-exchange" );
                   ("audience", audience);
                   ("scope", google_scope);
                   ( "requested_token_type",
                     "urn:ietf:params:oauth:token-type:access_token" );
                   ("subject_token", subject_token);
                   ("subject_token_type", subject_token_type);
                 ])
      | _ -> None)
  | _ -> None

let google_well_known_file getenv =
  match env getenv "CLOUDSDK_CONFIG" with
  | Some config ->
      let directory =
        if config = "~" then home getenv
        else if String.length config > 2 && String.sub config 0 2 = "~/" then
          Filename.concat (home getenv)
            (String.sub config 2 (String.length config - 2))
        else config
      in
      Filename.concat directory "application_default_credentials.json"
  | None -> (
      match env getenv "APPDATA" with
      | Some appdata ->
          Filename.concat appdata "gcloud/application_default_credentials.json"
      | None ->
          Filename.concat (home getenv)
            ".config/gcloud/application_default_credentials.json")

let google_metadata getenv =
  if env getenv "NO_GCE_CHECK" = Some "true" then None
  else
    let host =
      Option.value (env getenv "GCE_METADATA_HOST")
        ~default:"metadata.google.internal"
    in
    let base =
      if
        String.length host > 7
        && (String.sub host 0 7 = "http://"
           || String.sub host 0 8 = "https://")
      then host
      else "http://" ^ host
    in
    match
      http ~timeout:2 ~meth:"GET"
        ~headers:[ ("Metadata-Flavor", "Google") ]
        (base ^ "/computeMetadata/v1/instance/service-accounts/default/token")
    with
    | Ok (200, text) -> token_of_response text
    | _ -> None

let google_adc_token ~getenv () =
  let from_file path =
    match read_file path with
    | Some text -> (
        match parse_json text with
        | Some json -> google_from_json getenv json
        | None -> None)
    | None -> None
  in
  match env getenv "GOOGLE_APPLICATION_CREDENTIALS" with
  | Some path -> (
      match from_file path with
      | Some _ as token -> token
      | None -> google_metadata getenv)
  | None -> (
      match from_file (google_well_known_file getenv) with
      | Some _ as token -> token
      | None -> google_metadata getenv)
