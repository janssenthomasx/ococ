open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let temp_dir () =
  let dir = Filename.temp_file "opencode-service-test-" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o777;
  dir

let paths_in root =
  {
    Global_paths.home = root;
    data = root ^ "/data";
    cache = root ^ "/cache";
    config = root ^ "/config";
    state = root ^ "/state";
    tmp = root ^ "/tmp";
    bin = root ^ "/cache/bin";
    log = root ^ "/data/log";
    repos = root ^ "/data/repos";
    db = root ^ "/data/opencode.db";
  }

let ok = function Ok value -> value | Error message -> failwith message
let err = function Ok _ -> failwith "expected error" | Error message -> message

let handler _request route _params =
  match route.Protocol.operation with
  | "server.info" ->
      Some
        (Http_server.json_response
           (Json.Object
              [
                ("version", Json.String "2.5.1");
                ("pid", Json.Number (string_of_int (Unix.getpid ())));
                ("urls", Json.Array []);
                ( "paths",
                  Json.Object [ ("tmp", Json.String "/tmp/opencode") ] );
                ( "capabilities",
                  Json.Object [ ("persistentPty", Json.Bool false) ] );
              ]))
  | _ -> None

(* Fork a server child, register it, return (pid, url, file). *)
let spawn_registered paths =
  let fd = Http_server.listen ~port:0 () in
  let port = Http_server.port_of_socket fd in
  let url = Printf.sprintf "http://127.0.0.1:%d" port in
  match Unix.fork () with
  | 0 ->
      while true do
        Http_server.serve_n ~password:"secret" ~handler fd 1
      done;
      assert false
  | pid ->
      Unix.close fd;
      let file = Service.registration_file paths () in
      Service.write_info file
        {
          Service.id = Some "instance-1";
          version = Some "2.5.1";
          url;
          pid;
          password = Some "secret";
        };
      (pid, url, file)

let () =
  (* channel filenames and default ports *)
  assert (Service.filename ~channel:"latest" () = "service.json");
  assert (Service.filename ~channel:"dev" () = "service.json");
  assert (Service.filename ~channel:"local" () = "service-local.json");
  assert (Service.filename ~channel:"feat/x" () = "service-feat-x.json");
  assert (Service.default_port ~channel:"latest" () = 0xc0de);
  assert (Service.default_port ~channel:"local" () = 0xc0df);
  assert (Service.default_port ~channel:"latest" ~platform:"win32" () = 0x70de);
  let custom_port = Service.default_port ~channel:"custom" () in
  assert (custom_port >= 10_000 && custom_port < 60_000);
  assert (Service.legacy_filename ~channel:"local" () = None);
  assert (Service.sha1_hex "abc" = "a9993e364706816aba3e25717850c26c9cd0d89d");

  (* serve option validation: no --mdns in v2, service/stdio exclusive *)
  assert (
    err
      (Service.validate_serve_options
         { Service.default_serve_options with service = true; stdio = true })
    = "--service and --stdio cannot be combined");
  assert (
    Result.is_error
      (Service.validate_serve_options
         { Service.default_serve_options with port = Some 65_536 }));
  assert (
    Result.is_ok
      (Service.validate_serve_options
         { Service.default_serve_options with port = Some 0 }));

  let root = temp_dir () in
  let paths = paths_in root in

  (* resolve_serve defaults: hostname, service port, password minting *)
  let resolved =
    ok
      (Service.resolve_serve ~env:(fun _ -> None) paths
         { Service.default_serve_options with service = true })
  in
  assert (resolved.Service.hostname = "127.0.0.1");
  assert (resolved.Service.port = Some 0xc0df);
  assert (String.length resolved.Service.password = 43);
  let resolved =
    ok
      (Service.resolve_serve
         ~env:(fun name ->
           if name = "OPENCODE_SERVER_PASSWORD" then Some "envpw" else None)
         paths Service.default_serve_options)
  in
  assert (resolved.Service.port = None);
  assert (resolved.Service.password = "envpw");
  assert resolved.Service.environment_password;

  (* service config get/set/unset *)
  assert (ok (Service.service_get paths ~key:"disabled" ()) = "false");
  assert (ok (Service.service_get paths ~key:"hostname" ()) = "");
  assert (ok (Service.service_get paths ~key:"port" ()) = "");
  assert (ok (Service.service_get paths ~key:"cors" ()) = "[]");
  let stopped = ref 0 in
  let stop_service () = incr stopped in
  ok
    (Service.service_set paths ~stop_service ~key:"port" ~value:"4097" ());
  assert (!stopped = 1);
  assert (ok (Service.service_get paths ~key:"port" ()) = "4097");
  assert (
    err (Service.service_set paths ~key:"port" ~value:"0" ())
    = "Port must be between 1 and 65535");
  assert (
    err (Service.service_set paths ~key:"disabled" ~value:"yes" ())
    = "Disabled must be true or false");
  assert (
    err (Service.service_set paths ~key:"nope" ~value:"x" ())
    = "Unknown service config key: nope");
  ok
    (Service.service_set paths ~stop_service ~key:"cors"
       ~value:"https://example.com, http://localhost:3000" ());
  assert (
    contains (ok (Service.service_get paths ~key:"cors" ()))
      "https://example.com");
  assert (
    err
      (Service.service_set paths ~key:"cors" ~value:"https://example.com/"
         ())
    = "CORS must be a comma-separated list of HTTP(S) origins without paths \
       or trailing slashes");
  ok
    (Service.service_set paths ~stop_service ~key:"env" ~value:"FOO"
       ~nested_value:"bar" ());
  assert (ok (Service.service_get paths ~key:"env" ~name:"FOO" ()) = "bar");
  assert (
    err (Service.service_set paths ~key:"env" ~value:"FOO" ())
    = "Usage: opencode service set env <key> <value>");
  (* get without key redacts password and remote route *)
  ok
    (Service.service_set paths ~stop_service ~key:"password" ~value:"hunter2"
       ());
  ok (Service.service_set paths ~stop_service ~key:"remote" ~value:"true" ());
  let all = ok (Service.service_get paths ()) in
  assert (not (contains all "hunter2"));
  assert (contains all "\"remote\": {}");
  assert (ok (Service.service_get paths ~key:"remote" ()) = "true");
  assert (ok (Service.service_get paths ~key:"password" ()) = "hunter2");
  ok (Service.service_unset paths ~stop_service ~key:"remote" ());
  assert (ok (Service.service_get paths ~key:"remote" ()) = "false");
  ok (Service.service_unset paths ~stop_service ~key:"port" ());
  assert (ok (Service.service_get paths ~key:"port" ()) = "");
  (* config file is mode 0600 *)
  let config_stat = Unix.stat (Service.config_file paths ()) in
  assert (config_stat.Unix.st_perm land 0o777 = 0o600);
  (* process_env drops XDG_STATE_HOME *)
  let config = ok (Service.read_config paths ()) in
  let config =
    {
      config with
      Service.env = Some [ ("XDG_STATE_HOME", "/elsewhere"); ("A", "1") ];
    }
  in
  assert (Service.process_env config = [ ("A", "1") ]);

  (* CORS origin rules *)
  assert (Service.is_allowed_cors_origin None);
  assert (Service.is_allowed_cors_origin (Some "http://localhost:5173"));
  assert (Service.is_allowed_cors_origin (Some "http://127.0.0.1:4096"));
  assert (Service.is_allowed_cors_origin (Some "https://app.opencode.ai"));
  assert (Service.is_allowed_cors_origin (Some "tauri://localhost"));
  assert (not (Service.is_allowed_cors_origin (Some "https://evil.example")));
  assert (
    Service.is_allowed_cors_origin ~cors:[ "https://evil.example" ]
      (Some "https://evil.example"));

  (* server URL flags *)
  assert (
    ok (Service.infer_server_url "localhost:4096") = "http://localhost:4096");
  assert (ok (Service.infer_server_url "example.com") = "https://example.com");
  assert (
    ok (Service.infer_server_url "http://127.0.0.1:4096")
    = "http://127.0.0.1:4096");
  assert (Result.is_error (Service.infer_server_url "ftp://example.com"));
  assert (
    ok (Service.parse_server_url "https://example.com/")
    = "https://example.com");
  assert (
    Result.is_error (Service.parse_server_url "https://user@example.com"));
  assert (
    Result.is_error (Service.parse_server_url "https://example.com/?x=1"));

  (* registration + probe + discover + status + ensure reuse + stop *)
  let pid, url, file = spawn_registered paths in
  let reg_stat = Unix.stat file in
  assert (reg_stat.Unix.st_perm land 0o777 = 0o600);
  (match Service.discover ~file () with
   | Some endpoint -> assert (endpoint.Service.url = url)
   | None -> failwith "discover failed");
  assert (Service.discover ~file ~version:"9.9.9" () = None);
  assert (Service.status ~file () = url);
  (match Service.ensure ~file ~version:"2.5.1" () with
   | Ok endpoint -> assert (endpoint.Service.url = url)
   | Error message -> failwith message);
  (* explicit --server health check + standalone conflict *)
  (match
     Service.resolve_connection ~env:(fun _ -> Some "secret") ~server:url
       paths ()
   with
   | Ok (Service.Explicit endpoint) -> assert (endpoint.Service.url = url)
   | Ok _ -> failwith "expected explicit"
   | Error message -> failwith message);
  assert (
    err
      (Service.resolve_connection ~server:url ~standalone:true paths ())
    = "--server and --standalone cannot be combined");
  Service.stop ~file ();
  assert (not (Service.process_running pid));
  assert (Service.status ~file () = "stopped");
  assert (not (Sys.file_exists file));

  (* ensure failure: contender exits nonzero *)
  let fast_timing =
    {
      Service.default_timing with
      poll_interval_ms = 10;
      spawn_delay_ms = 0;
      promise_timeout_ms = 5_000;
    }
  in
  let missing_file = root ^ "/state/service-local.json" in
  (match
     Service.ensure ~file:missing_file ~command:[ "/bin/false" ]
       ~timing:fast_timing ()
   with
   | Ok _ -> failwith "ensure should fail"
   | Error message ->
       assert (contains message "Server process exited with code 1"));

  (* standalone: ready line, endpoint auth, stop *)
  let script = root ^ "/fake-serve.sh" in
  let oc = open_out script in
  output_string oc
    "#!/bin/sh\necho '{\"url\":\"http://127.0.0.1:49999\"}'\nsleep 30\n";
  close_out oc;
  Unix.chmod script 0o755;
  (match Service.start_standalone ~command:[ script ] () with
   | Error message -> failwith message
   | Ok standalone ->
       assert (standalone.Service.endpoint.Service.url = "http://127.0.0.1:49999");
       assert (standalone.Service.endpoint.Service.password <> None);
       Service.stop_standalone standalone;
       assert (not (Service.process_running standalone.Service.pid)));

  print_endline "test_service ok"
