open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("audit_headers: " ^ name)

let request session_id : Session_runner.request =
  {
    session_id;
    agent = Agent.default_info "build";
    model = { Message.id = "m"; providerID = "opencode"; variant = None };
    step = 1;
    attempt = 1;
    last_step = false;
    system = [];
    history = [];
  }

let config ?parent_session_id ?fork_session_id ?project_id () =
  Runner_provider.create ~catalog:[] ~credentials:(Credential.create_store ())
    ~app_name:"cli" ~app_version:"2.5.1" ~app_channel:"latest"
    ?project_id ?parent_session_id ?fork_session_id ()

let () =
  (* Root session: exact header set and order of
     session/model-request.ts. *)
  check "root headers"
    (Runner_provider.session_headers
       (config ~project_id:"abc123" ())
       (request "ses_root")
     = [
         ("x-opencode-session-id", "ses_root");
         ("x-session-affinity", "ses_root");
         ("X-Session-Id", "ses_root");
         ("User-Agent", "opencode/latest/2.5.1/cli");
         ("x-opencode-project", "abc123");
         ("x-opencode-session", "ses_root");
         ("x-opencode-client", "cli");
       ]);
  (* Child session: affinity is the parent, parent headers in
     original positions. *)
  check "child headers"
    (Runner_provider.session_headers
       (config ~parent_session_id:"ses_parent" ~project_id:"abc123" ())
       (request "ses_child")
     = [
         ("x-opencode-session-id", "ses_child");
         ("x-opencode-parent-session-id", "ses_parent");
         ("x-session-affinity", "ses_parent");
         ("X-Session-Id", "ses_parent");
         ("x-parent-session-id", "ses_parent");
         ("User-Agent", "opencode/latest/2.5.1/cli");
         ("x-opencode-project", "abc123");
         ("x-opencode-session", "ses_parent");
         ("x-opencode-client", "cli");
       ]);
  (* Fork: affinity is the fork source, no parent headers. *)
  let fork_headers =
    Runner_provider.session_headers
      (config ~fork_session_id:"ses_fork" ())
      (request "ses_new")
  in
  check "fork affinity"
    (List.assoc_opt "x-session-affinity" fork_headers = Some "ses_fork"
    && List.assoc_opt "x-opencode-parent-session-id" fork_headers = None
    && List.assoc_opt "x-opencode-project" fork_headers = Some "global");
  (* Transport: auth last, content-type/length forced, Expect
     suppressed (empty value removes curl's internal header). *)
  let transport =
    Provider_transport.make_request ~url:"http://127.0.0.1/v1/chat"
      ~body:"{\"a\":1}"
      ~headers:[ ("content-type", "text/plain"); ("x-opencode-client", "cli") ]
      ~auth:(Provider_transport.openai_auth "public") ()
  in
  (match Provider_transport.request_headers transport with
   | Error _ -> failwith "request_headers"
   | Ok headers ->
       check "transport headers"
         (List.filter (fun (n,_) -> n <> "b3" && n <> "traceparent") headers
          = [
              ("x-opencode-client", "cli");
              ("authorization", "Bearer public");
              ("content-type", "application/json");
              ("content-length", "7");
              ("expect", "");
            ] && List.mem_assoc "b3" headers && List.mem_assoc "traceparent" headers));
  check "curl expect removal"
    (Provider_transport.curl_config [ ("expect", "") ]
     = "header = \"Expect:\"\n"
    || Provider_transport.curl_config [ ("expect", "") ]
       = "header = \"expect:\"\n");
  (* Project ID: Hash.fast is SHA-1 hex (known vectors). *)
  check "sha1 empty"
    (Project_id.sha1_hex "" = "da39a3ee5e6b4b0d3255bfef95601890afd80709");
  check "sha1 abc"
    (Project_id.sha1_hex "abc"
     = "a9993e364706816aba3e25717850c26c9cd0d89d");
  check "remote https"
    (Project_id.normalize_remote "https://github.com/layola13/ococ.git"
     = Some "github.com/layola13/ococ");
  check "remote scp"
    (Project_id.normalize_remote "git@github.com:layola13/ococ.git"
     = Some "github.com/layola13/ococ");
  check "remote file"
    (Project_id.normalize_remote "file:///tmp/repo" = None);
  print_endline "test_audit_headers ok"
