(* Stub-zero audit: credential chains + heap-dump handler.
   Local one-shot HTTP servers stand in for STS / metadata / Google
   token endpoints; no external network. *)

open Ocaml_opencode_lib

let assert_eq name expected actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "assert failed: %s\nexpected: %s\nactual:   %s" name
         expected actual)

let temp_dir () =
  let dir = Filename.temp_file "stub-zero-" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let write path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let mkdir_p dir =
  let rec go dir =
    if dir <> "/" && dir <> "." && not (Sys.file_exists dir) then begin
      go (Filename.dirname dir);
      Unix.mkdir dir 0o755
    end
  in
  go dir

(* One-shot HTTP server on an ephemeral port; [respond] maps the
   request text to (status, body). Returns base URL. *)
let serve_once respond =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt sock Unix.SO_REUSEADDR true;
  Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen sock 4;
  let port =
    match Unix.getsockname sock with
    | Unix.ADDR_INET (_, port) -> port
    | _ -> assert false
  in
  match Unix.fork () with
  | 0 ->
      let rec loop () =
        let client, _ = Unix.accept sock in
        let buf = Buffer.create 4096 in
        let chunk = Bytes.create 4096 in
        let rec read_headers () =
          let n = Unix.read client chunk 0 (Bytes.length chunk) in
          if n > 0 then begin
            Buffer.add_subbytes buf chunk 0 n;
            let text = Buffer.contents buf in
            let header_end =
              let rec find i =
                if i + 4 <= String.length text
                   && String.sub text i 4 = "\r\n\r\n"
                then Some (i + 4)
                else if i < String.length text then find (i + 1)
                else None
              in
              find 0
            in
            match header_end with
            | None -> read_headers ()
            | Some start ->
                let headers = String.sub text 0 start in
                let content_length =
                  String.split_on_char '\n' headers
                  |> List.find_map (fun line ->
                         let line = String.trim line in
                         let lower = String.lowercase_ascii line in
                         if
                           String.length lower > 15
                           && String.sub lower 0 15 = "content-length:"
                         then
                           int_of_string_opt
                             (String.trim
                                (String.sub line 15
                                   (String.length line - 15)))
                         else None)
                  |> Option.value ~default:0
                in
                let rec read_body () =
                  if Buffer.length buf - start < content_length then begin
                    let n = Unix.read client chunk 0 (Bytes.length chunk) in
                    if n > 0 then begin
                      Buffer.add_subbytes buf chunk 0 n;
                      read_body ()
                    end
                  end
                in
                read_body ()
          end
        in
        read_headers ();
        let status, body = respond (Buffer.contents buf) in
        let response =
          Printf.sprintf
            "HTTP/1.1 %d OK\r\ncontent-length: %d\r\nconnection: close\r\n\r\n%s"
            status (String.length body) body
        in
        Http_server.write_all client response;
        Unix.close client;
        loop ()
      in
      (try loop () with _ -> ());
      exit 0
  | pid ->
      Unix.close sock;
      (Printf.sprintf "http://127.0.0.1:%d" port, pid)

let getenv_of pairs name = List.assoc_opt name pairs

let () =
  let home = temp_dir () in
  (* AWS shared INI: config profile + credentials override *)
  mkdir_p (Filename.concat home ".aws");
  write
    (Filename.concat home ".aws/config")
    "[profile dev]\naws_access_key_id = CONFIGKEY\naws_secret_access_key = \
     configsecret\n";
  write
    (Filename.concat home ".aws/credentials")
    "[dev]\naws_access_key_id = CREDKEY\naws_secret_access_key = credsecret\n\
     aws_session_token = credtoken\n";
  let getenv =
    getenv_of
      [
        ("HOME", home);
        ("AWS_EC2_METADATA_DISABLED", "true");
        ("NO_GCE_CHECK", "true");
      ]
  in
  (match
     Credential_chain.aws_default_chain ~getenv ~region:"us-east-1"
       ~profile:"dev" ()
   with
   | Some creds ->
       assert_eq "ini access" "CREDKEY" creds.access_key_id;
       assert_eq "ini token" "credtoken"
         (Option.value creds.session_token ~default:"")
   | None -> failwith "ini chain failed");
  (* credential_process *)
  write
    (Filename.concat home ".aws/credentials")
    "[proc]\ncredential_process = printf '%s' \
     '{\"Version\":1,\"AccessKeyId\":\"PROCKEY\",\"SecretAccessKey\":\"procsecret\",\"SessionToken\":\"proctoken\"}'\n";
  (match
     Credential_chain.aws_default_chain ~getenv ~region:"eu-west-1"
       ~profile:"proc" ()
   with
   | Some creds ->
       assert_eq "process access" "PROCKEY" creds.access_key_id;
       assert_eq "process region" "eu-west-1" creds.region
   | None -> failwith "credential_process failed");
  (* web identity via local STS *)
  let token_file = Filename.concat home "web-token" in
  write token_file "subject-token\n";
  let sts_url, sts_pid =
    serve_once (fun request ->
        assert (
          let needle = "AssumeRoleWithWebIdentity" in
          let rec find i =
            i + String.length needle <= String.length request
            && (String.sub request i (String.length needle) = needle
               || find (i + 1))
          in
          find 0);
        ( 200,
          "<AssumeRoleWithWebIdentityResponse><Credentials><AccessKeyId>WEBKEY</AccessKeyId><SecretAccessKey>websecret</SecretAccessKey><SessionToken>webtoken</SessionToken></Credentials></AssumeRoleWithWebIdentityResponse>"
        ))
  in
  let getenv_web =
    getenv_of
      [
        ("HOME", home);
        ("AWS_EC2_METADATA_DISABLED", "true");
        ("AWS_WEB_IDENTITY_TOKEN_FILE", token_file);
        ("AWS_ROLE_ARN", "arn:aws:iam::123456789012:role/test");
        ("AWS_ENDPOINT_URL_STS", sts_url);
      ]
  in
  (match
     Credential_chain.aws_default_chain ~getenv:getenv_web ~region:"us-east-1"
       ~profile:"missing" ()
   with
   | Some creds -> assert_eq "web identity access" "WEBKEY" creds.access_key_id
   | None -> failwith "web identity failed");
  Unix.kill sts_pid Sys.sigkill;
  ignore (Unix.waitpid [] sts_pid);
  (* container metadata *)
  let container_url, container_pid =
    serve_once (fun _ ->
        ( 200,
          "{\"AccessKeyId\":\"ECSKEY\",\"SecretAccessKey\":\"ecssecret\",\"Token\":\"ecstoken\"}"
        ))
  in
  let getenv_ecs =
    getenv_of
      [
        ("HOME", home);
        ("AWS_EC2_METADATA_DISABLED", "true");
        ("AWS_CONTAINER_CREDENTIALS_FULL_URI", container_url ^ "/creds");
      ]
  in
  (match
     Credential_chain.aws_default_chain ~getenv:getenv_ecs ~region:"us-east-1"
       ~profile:"missing" ()
   with
   | Some creds -> assert_eq "container access" "ECSKEY" creds.access_key_id
   | None -> failwith "container metadata failed");
  Unix.kill container_pid Sys.sigkill;
  ignore (Unix.waitpid [] container_pid);
  (* Google ADC: authorized_user via well-known file is covered by
     file discovery; here the metadata server path. *)
  let gce_url, gce_pid =
    serve_once (fun request ->
        assert (
          let needle = "Metadata-Flavor: Google" in
          let rec find i =
            i + String.length needle <= String.length request
            && (String.sub request i (String.length needle) = needle
               || find (i + 1))
          in
          find 0);
        (200, "{\"access_token\":\"gce-token\",\"expires_in\":3600}"))
  in
  let getenv_gce =
    getenv_of [ ("HOME", home); ("GCE_METADATA_HOST", gce_url) ]
  in
  (match Credential_chain.google_adc_token ~getenv:getenv_gce () with
   | Some token -> assert_eq "gce token" "gce-token" token
   | None -> failwith "gce metadata failed");
  Unix.kill gce_pid Sys.sigkill;
  ignore (Unix.waitpid [] gce_pid);
  (* heap-dump handler *)
  let state = Server_gap.make_state () in
  let route =
    match Protocol.find_operation "debug.heapDump" with
    | Some route -> route
    | None -> failwith "heapDump route missing"
  in
  let dump_dir = Filename.concat home "dumps" in
  let request : Http_server.request =
    {
      method_ = "POST";
      path = "/api/debug/heap-dump";
      query = [ ("directory", dump_dir) ];
      headers = [];
      body = "";
    }
  in
  (match Server_gap.handler state request route [] with
   | Some response ->
       assert_eq "heap status" "200" (string_of_int response.status);
       (match Json.parse response.body with
        | Ok json -> (
            match Json.find "path" json with
            | Some (Json.String path) ->
                assert (Sys.file_exists path);
                let stat = Unix.stat path in
                assert_eq "heap mode" "384"
                  (string_of_int (stat.Unix.st_perm land 0o777))
            | _ -> failwith "heap path missing")
        | Error _ -> failwith "heap body not json")
   | None -> failwith "heap handler missing");
  let relative : Http_server.request =
    { request with query = [ ("directory", "relative") ] }
  in
  (match Server_gap.handler state relative route [] with
   | Some response ->
       assert_eq "heap relative status" "400" (string_of_int response.status)
   | None -> failwith "heap handler missing");
  print_endline "test_stub_zero ok"
