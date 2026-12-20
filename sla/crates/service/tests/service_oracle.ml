(* Differential oracle for service: runs the real
   lib/service.ml (oracle_src copy with host-seam substitutions)
   against the scripted Host world and prints one escaped line
   per case plus the exact host log and final FS state per
   scenario; the SLA harness mirrors it case for case. *)
module S = Service

let p label value = Printf.printf "%s=%s\n" label (Host.esc value)
let pi label value = p label (string_of_int value)
let pb label value = p label (string_of_bool value)

let show_opt = function None -> "none" | Some v -> "some:" ^ v
let show_opt_int = function None -> "none" | Some v -> "some:" ^ string_of_int v
let show_opt_bool = function None -> "none" | Some v -> "some:" ^ string_of_bool v
let show_strs xs = "[" ^ String.concat "|" xs ^ "]"
let show_opt_strs = function None -> "none" | Some xs -> "some:" ^ show_strs xs
let show_pairs xs = "[" ^ String.concat ";" (List.map (fun (k, v) -> k ^ "=" ^ v) xs) ^ "]"
let show_opt_pairs = function None -> "none" | Some xs -> "some:" ^ show_pairs xs

let show_config (c : S.config) =
  Printf.sprintf "disabled=%s route=%s accepted=%s hostname=%s port=%s password=%s cors=%s env=%s"
    (show_opt_bool c.disabled) (show_opt c.remote_route)
    (string_of_bool c.remote_accepted) (show_opt c.hostname) (show_opt_int c.port)
    (show_opt c.password) (show_opt_strs c.cors) (show_opt_pairs c.env)

let show_config_json_result = function
  | Ok (c, legacy) -> "ok:" ^ show_config c ^ " legacy=" ^ show_opt_bool legacy
  | Error e -> "err:" ^ e

let show_config_result = function
  | Ok c -> "ok:" ^ show_config c
  | Error e -> "err:" ^ e

let show_str_result = function Ok v -> "ok:" ^ v | Error e -> "err:" ^ e
let show_unit_result = function Ok () -> "ok:unit" | Error e -> "err:" ^ e

let show_info (i : S.info) =
  Printf.sprintf "id=%s version=%s url=%s pid=%d password=%s" (show_opt i.id)
    (show_opt i.version) i.url i.pid (show_opt i.password)

let show_info_opt = function None -> "none" | Some i -> "some:" ^ show_info i

let show_endpoint (e : S.endpoint) =
  Printf.sprintf "url=%s password=%s" e.url (show_opt e.password)

let show_endpoint_opt = function None -> "none" | Some e -> "some:" ^ show_endpoint e

let show_state = function S.Ready -> "ready" | S.Waiting -> "waiting" | S.Failed -> "failed"

let show_probed (f : S.probed) =
  Printf.sprintf "info=[%s] endpoint=[%s] version=%s state=%s compatible=%s"
    (show_info f.info) (show_endpoint f.endpoint) (show_opt f.version) (show_state f.state)
    (string_of_bool f.compatible)

let show_probed_opt = function None -> "none" | Some f -> "some:" ^ show_probed f

let show_decision = function
  | S.Reuse -> "reuse"
  | S.Wait -> "wait"
  | S.Replace `Handoff -> "replace-handoff"
  | S.Replace `Clear -> "replace-clear"
  | S.Fail m -> "fail:" ^ m

let show_endpoint_result = function
  | Ok e -> "ok:" ^ show_endpoint e
  | Error e -> "err:" ^ e

let guard label f show =
  match f () with
  | v -> p label (show v)
  | exception e -> p label ("raise:" ^ Host.exn_text e)

let dump label =
  let entries = Host.log_entries () in
  pi (label ^ ".logcount") (List.length entries);
  List.iteri (fun i entry -> Printf.printf "%s.log%d=%s\n" label i (Host.esc entry)) entries;
  let fs = Host.fs_dump () in
  pi (label ^ ".fscount") (List.length fs);
  List.iteri (fun i entry -> Printf.printf "%s.fs%d=%s\n" label i (Host.esc entry)) fs;
  pi (label ^ ".clock") (Host.now ());
  flush stdout

let reset seed =
  Host.reset ~seed ~pid:4242 ~state:"/state" ~config:"/config";
  Host.add_dir "/state";
  Host.add_dir "/config"

let paths = { Global_paths.home = "/home"; data = "/data"; cache = "/cache"; config = "/config"; state = "/state"; tmp = "/tmp"; bin = "/bin"; log = "/log"; repos = "/repos"; db = "/db" }

let timing_fast : S.timing =
  {
    poll_interval_ms = 5;
    request_timeout_ms = 100;
    spawn_delay_ms = 50;
    max_spawn_delay_ms = 400;
    promise_timeout_ms = 2000;
    stop_poll_interval_ms = 10;
    stop_poll_attempts = 5;
  }

let mk_info ?id ?version ?password ~url ~pid () : S.info =
  { id; version; url; pid; password }

let info_json ?id ?version ?password ~url ~pid () =
  Json.to_string (S.info_to_json (mk_info ?id ?version ?password ~url ~pid ()))

let api_info_body version pid =
  Printf.sprintf "{\"version\":\"%s\",\"pid\":%d}" version pid

let raw_response status body =
  Printf.sprintf "HTTP/1.1 %d X\r\ncontent-type: application/json\r\n\r\n%s" status body

let on_start_log reason version =
  Host.add_log
    (Printf.sprintf "on_start %s %s" reason
       (match version with Some v -> v | None -> "none"))

let stop_log () = Host.add_log "stop_service"

let () =
  (* ---- A. small helpers ---- *)
  reset 1;
  pb "a.startswith1" (S.starts_with "ab" "abc");
  pb "a.startswith2" (S.starts_with "abc" "ab");
  pb "a.startswith3" (S.starts_with "" "x");
  pb "a.startswith4" (S.starts_with "" "");
  pb "a.endswith1" (S.ends_with "bc" "abc");
  pb "a.endswith2" (S.ends_with "abc" "bc");
  pb "a.endswith3" (S.ends_with "" "x");
  p "a.trim1" (S.trim "  hi\t");
  p "a.trim2" (S.trim "\t hi \r");
  p "a.trim3" (S.trim "\n hi \n");
  p "a.trim4" (S.trim "   ");
  p "a.trim5" (S.trim "");
  p "a.trim6" (S.trim "a b");
  p "a.trim7" (S.trim "\r\rx\r");
  dump "a";

  (* mkdir_p / read_file / write_file_atomic *)
  reset 1;
  guard "a.mkdir1" (fun () -> S.mkdir_p "/state/a/b/c") (fun () -> "unit");
  guard "a.mkdir2" (fun () -> S.mkdir_p "/state/a/b/c") (fun () -> "unit");
  guard "a.mkdir3" (fun () -> S.mkdir_p "") (fun () -> "unit");
  guard "a.mkdir4" (fun () -> S.mkdir_p ".") (fun () -> "unit");
  guard "a.mkdir5" (fun () -> S.mkdir_p "/") (fun () -> "unit");
  Host.add_file "/state/file.txt" "data" 0o644;
  guard "a.mkdir6" (fun () -> S.mkdir_p "/state/file.txt/sub") (fun () -> "unit");
  guard "a.mkdir7" (fun () -> S.mkdir_p "relative/path") (fun () -> "unit");
  Host.add_fs_error "mkdir" "/state/denied" Host.EACCES;
  guard "a.mkdir8" (fun () -> S.mkdir_p "/state/denied") (fun () -> "unit");
  p "a.read1" (show_opt (S.read_file "/state/file.txt"));
  p "a.read2" (show_opt (S.read_file "/state/missing"));
  p "a.read3" (show_opt (S.read_file "/state"));
  Host.add_fs_error "read" "/state/file.txt" Host.EACCES;
  p "a.read4" (show_opt (S.read_file "/state/file.txt"));
  guard "a.write1" (fun () -> S.write_file_atomic "/state/x/y.txt" "hello") (fun () -> "unit");
  guard "a.write2" (fun () -> S.write_file_atomic "/state/x/y.txt" "second") (fun () -> "unit");
  Host.add_fs_error "openfile" "/state/x/y.txt.4242.tmp" Host.ENOSPC;
  guard "a.write3" (fun () -> S.write_file_atomic "/state/x/y.txt" "third") (fun () -> "unit");
  Host.add_fs_error "rename" "/state/x/y.txt.4242.tmp" Host.EACCES;
  guard "a.write4" (fun () -> S.write_file_atomic "/state/x/y.txt" "fourth") (fun () -> "unit");
  Host.add_fs_error "fchmod" "/state/x/y.txt.4242.tmp" Host.EPERM;
  guard "a.write5" (fun () -> S.write_file_atomic "/state/x/y.txt" "fifth") (fun () -> "unit");
  dump "a2";

  (* ---- B. base64 / random / sha1 ---- *)
  reset 1;
  let b64_cases = [ ""; "f"; "fo"; "foo"; "foob"; "fooba"; "foobar"; "\255\254\253"; "\000\001\002"; "opencode:pw" ] in
  List.iteri
    (fun i s ->
      p (Printf.sprintf "b.b64.%d" i) (S.base64_encode s);
      p (Printf.sprintf "b.b64url.%d" i) (S.base64url_encode s))
    b64_cases;
  let all_bytes = String.init 256 Char.chr in
  p "b.b64.all" (S.base64_encode all_bytes);
  p "b.b64url.all" (S.base64url_encode all_bytes);
  p "b.password1" (S.random_password ());
  p "b.route1" (S.random_route ());
  p "b.uuid1" (S.random_uuid ());
  p "b.password2" (S.random_password ());
  dump "b";
  reset 200;
  p "b.uuid2" (S.random_uuid ());
  p "b.route2" (S.random_route ());
  p "b.password3" (S.random_password ());
  dump "b2";
  let sha_cases =
    [ ""; "abc"; "local"; "latest"; "feat/x"; String.make 55 'a'; String.make 56 'a';
      String.make 64 'a'; String.make 119 'a'; String.make 120 'a'; String.make 128 'a';
      "The quick brown fox jumps over the lazy dog" ]
  in
  List.iteri (fun i s -> p (Printf.sprintf "b.sha1.%d" i) (S.sha1_hex s)) sha_cases;

  (* ---- C. channel / filename / port ---- *)
  let channels = [ "latest"; "dev"; "beta"; "next"; "local"; ""; "feat/x"; "a b.c_d-e"; "UPPER"; "v1.2.3"; "a/b/c"; "café"; "x" ] in
  List.iteri
    (fun i ch ->
      p (Printf.sprintf "c.filename.%d" i) (S.filename ~channel:ch ());
      p (Printf.sprintf "c.legacy.%d" i) (show_opt (S.legacy_filename ~channel:ch ()));
      pi (Printf.sprintf "c.port.%d" i) (S.channel_port ch);
      pi (Printf.sprintf "c.defport.%d" i) (S.default_port ~channel:ch ());
      pi (Printf.sprintf "c.winport.%d" i) (S.default_port ~channel:ch ~platform:"win32" ()))
    channels;
  p "c.filename.default" (S.filename ());
  p "c.regfile" (S.registration_file paths ());
  p "c.regfile.beta" (S.registration_file paths ~channel:"beta" ());
  p "c.cfgfile" (S.config_file paths ~channel:"feat/x" ());
  p "c.default_channel" S.default_channel;
  dump "c";

  (* ---- D. config JSON ---- *)
  let full_config : S.config =
    {
      disabled = Some true;
      remote_route = Some "abc123";
      remote_accepted = true;
      hostname = Some "0.0.0.0";
      port = Some 8080;
      password = Some "secret";
      cors = Some [ "https://a.example"; "http://b.example:3000" ];
      env = Some [ ("K1", "V1"); ("K2", "V 2") ];
    }
  in
  p "d.tojson.full" (Json.to_string (S.config_to_json full_config));
  p "d.tojson.full.pretty" (Json.to_string_pretty (S.config_to_json full_config));
  p "d.tojson.empty" (Json.to_string (S.config_to_json S.empty_config));
  p "d.tojson.accepted_only"
    (Json.to_string (S.config_to_json { S.empty_config with remote_accepted = true }));
  p "d.tojson.empty_lists"
    (Json.to_string
       (S.config_to_json { S.empty_config with cors = Some []; env = Some [] }));
  p "d.keys" (show_strs S.config_keys);
  let parse s = match Json.parse s with Ok j -> S.config_of_json j | Error e -> Error ("parse:" ^ Json.error_to_string e) in
  let cfg_cases =
    [
      "{}";
      "{\"disabled\":true}";
      "{\"disabled\":\"yes\"}";
      "{\"disabled\":null}";
      "{\"remoteAccepted\":true}";
      "{\"remoteAccepted\":false}";
      "{\"remoteAccepted\":\"true\"}";
      "{\"hostname\":\"h\"}";
      "{\"hostname\":5}";
      "{\"password\":\"pw\"}";
      "{\"password\":true}";
      "{\"port\":1}";
      "{\"port\":65535}";
      "{\"port\":0}";
      "{\"port\":65536}";
      "{\"port\":-1}";
      "{\"port\":1.5}";
      "{\"port\":\"12\"}";
      "{\"port\":1e2}";
      "{\"port\":true}";
      "{\"port\":9007199254740993}";
      "{\"cors\":[]}";
      "{\"cors\":[\"a\",\"b\"]}";
      "{\"cors\":[\"a\",5]}";
      "{\"cors\":\"a\"}";
      "{\"env\":{}}";
      "{\"env\":{\"A\":\"1\",\"B\":\"2\"}}";
      "{\"env\":{\"A\":5}}";
      "{\"env\":[]}";
      "{\"remote\":true}";
      "{\"remote\":false}";
      "{\"remote\":{\"route\":\"r1\"}}";
      "{\"remote\":{}}";
      "{\"remote\":{\"route\":5}}";
      "{\"remote\":\"x\"}";
      "{\"remote\":null}";
      "{\"unknown\":[1,2],\"port\":80}";
      "{\"port\":80,\"port\":81}";
      "[]";
      "5";
      "\"str\"";
      "null";
      "{\"disabled\":true,\"remote\":{\"route\":\"r\"},\"hostname\":\"h\",\"port\":9,\"password\":\"p\",\"cors\":[\"c\"],\"env\":{\"E\":\"v\"}}";
      "{\"remoteAccepted\":true,\"remote\":true}";
    ]
  in
  List.iteri (fun i s -> p (Printf.sprintf "d.ofjson.%d" i) (show_config_json_result (parse s))) cfg_cases;
  (* round trip *)
  p "d.roundtrip" (show_config_json_result (S.config_of_json (S.config_to_json full_config)));
  p "d.roundtrip.empty" (show_config_json_result (S.config_of_json (S.config_to_json S.empty_config)));

  (* ---- E. config files ---- *)
  reset 7;
  p "e.read.missing" (show_config_result (S.read_config paths ()));
  guard "e.write" (fun () -> S.write_config paths full_config) (fun () -> "unit");
  p "e.read.back" (show_config_result (S.read_config paths ()));
  Host.add_file "/config/service-local.json" "not json {" 0o600;
  p "e.read.badjson" (show_config_result (S.read_config paths ()));
  Host.add_file "/config/service-local.json" "" 0o600;
  p "e.read.empty" (show_config_result (S.read_config paths ()));
  Host.add_file "/config/service-local.json" "{" 0o600;
  p "e.read.brace" (show_config_result (S.read_config paths ()));
  Host.add_file "/config/service-local.json" "{\"a\":}" 0o600;
  p "e.read.novalue" (show_config_result (S.read_config paths ()));
  Host.add_file "/config/service-local.json" "{\"a\" 1}" 0o600;
  p "e.read.nocolon" (show_config_result (S.read_config paths ()));
  Host.add_file "/config/service-local.json" "tru" 0o600;
  p "e.read.tru" (show_config_result (S.read_config paths ()));
  Host.add_file "/config/service-local.json" "\"abc" 0o600;
  p "e.read.untermstr" (show_config_result (S.read_config paths ()));
  Host.add_file "/config/service-local.json" "01" 0o600;
  p "e.read.leadingzero" (show_config_result (S.read_config paths ()));
  Host.add_file "/config/service-local.json" "{\"a\":\"b\\q\"}" 0o600;
  p "e.read.badescape" (show_config_result (S.read_config paths ()));
  Host.add_file "/config/service-local.json" "{\"a\":\"b\x01\"}" 0o600;
  p "e.read.ctrl" (show_config_result (S.read_config paths ()));
  Host.add_file "/config/service-local.json" "/* comment" 0o600;
  p "e.read.untermcomment" (show_config_result (S.read_config paths ()));
  Host.add_file "/config/service-local.json" "{\"port\":80,}" 0o600;
  p "e.read.trailingcomma" (show_config_result (S.read_config paths ()));
  Host.add_file "/config/service-local.json" "// c\n{\"port\":81} /* x */" 0o600;
  p "e.read.comments" (show_config_result (S.read_config paths ()));
  Host.add_file "/config/service-local.json" "{\"port\":\"x\"}" 0o600;
  p "e.read.badfield" (show_config_result (S.read_config paths ()));
  Host.add_file "/config/service-local.json" "[1,2]" 0o600;
  p "e.read.array" (show_config_result (S.read_config paths ()));
  Host.add_file "/config/service-local.json" "{\"remote\":true,\"port\":90}" 0o600;
  p "e.read.legacy_true" (show_config_result (S.read_config paths ()));
  p "e.read.legacy_true.again" (show_config_result (S.read_config paths ()));
  Host.add_file "/config/service-local.json" "{\"remote\":false}" 0o600;
  p "e.read.legacy_false" (show_config_result (S.read_config paths ()));
  Host.add_file "/config/service-local.json" (String.make 513 '[' ^ "1" ^ String.make 513 ']') 0o600;
  p "e.read.deep" (show_config_result (S.read_config paths ()));
  Host.add_file "/config/service-local.json" (String.make 512 '[' ^ "1" ^ String.make 512 ']') 0o600;
  p "e.read.deep512" (show_config_result (S.read_config paths ()));
  Host.add_file "/config/service-local.json" "\xef\xbb\xbf{\"port\":82}" 0o600;
  p "e.read.bom" (show_config_result (S.read_config paths ()));
  Host.add_file "/config/service-beta.json" "{\"port\":83}" 0o600;
  p "e.read.beta" (show_config_result (S.read_config paths ~channel:"beta" ()));
  p "e.readfile.direct" (show_config_result (S.read_config_file "/config/service.json"));
  guard "e.writefile.direct"
    (fun () -> S.write_config_file "/config/direct.json" full_config) (fun () -> "unit");
  dump "e";

  (* process_env / config_password *)
  p "e.proccess_env.none" (show_pairs (S.process_env S.empty_config));
  p "e.process_env.filter"
    (show_pairs
       (S.process_env
          { S.empty_config with env = Some [ ("XDG_STATE_HOME", "/x"); ("A", "1"); ("XDG_STATE_HOME", "/y") ] }));
  reset 11;
  p "e.password.gen" (show_str_result (S.config_password paths ()));
  p "e.password.again" (show_str_result (S.config_password paths ()));
  p "e.password.set" (show_str_result (S.config_password paths ~value:"chosen" ()));
  p "e.password.read" (show_str_result (S.config_password paths ()));
  Host.add_file "/config/service-local.json" "{\"port\":\"bad\"}" 0o600;
  p "e.password.badcfg" (show_str_result (S.config_password paths ()));
  dump "e2";

  (* ---- G. info / endpoint / auth ---- *)
  let info1 = mk_info ~id:"id-1" ~version:"1.2.3" ~password:"pw" ~url:"http://127.0.0.1:4096" ~pid:777 () in
  let info2 = mk_info ~url:"http://127.0.0.1:4096" ~pid:777 () in
  p "g.info.json1" (Json.to_string (S.info_to_json info1));
  p "g.info.json2" (Json.to_string (S.info_to_json info2));
  let info_parse s = match Json.parse s with Ok j -> S.info_of_json j | Error _ -> None in
  let info_cases =
    [
      "{\"url\":\"http://h:1\",\"pid\":5}";
      "{\"url\":\"http://h:1\",\"pid\":0}";
      "{\"url\":\"http://h:1\",\"pid\":-3}";
      "{\"url\":\"http://h:1\",\"pid\":5.0}";
      "{\"url\":\"http://h:1\",\"pid\":5.5}";
      "{\"url\":\"http://h:1\",\"pid\":\"5\"}";
      "{\"pid\":5}";
      "{\"url\":\"http://h:1\"}";
      "{\"url\":5,\"pid\":5}";
      "{\"id\":\"i\",\"version\":\"v\",\"url\":\"u\",\"pid\":9,\"password\":\"p\",\"extra\":true}";
      "{\"id\":5,\"version\":true,\"url\":\"u\",\"pid\":9,\"password\":null}";
      "[]";
      "\"x\"";
      "{\"url\":\"u\",\"pid\":9007199254740993}";
    ]
  in
  List.iteri (fun i s -> p (Printf.sprintf "g.info.ofjson.%d" i) (show_info_opt (info_parse s))) info_cases;
  p "g.endpoint" (show_endpoint (S.endpoint_of_info info1));
  pb "g.same1" (S.same_info info1 info1);
  pb "g.same2" (S.same_info info1 { info1 with password = Some "other" });
  pb "g.same3" (S.same_info info1 { info1 with pid = 778 });
  pb "g.same4" (S.same_info info1 { info1 with id = None });
  pb "g.owns1" (S.owns_info info1 info1);
  pb "g.owns2" (S.owns_info info1 { info1 with password = Some "other" });
  pb "g.owns3" (S.owns_info info1 { info1 with password = None });
  p "g.auth.none" (show_pairs (S.auth_headers { S.url = "u"; password = None }));
  p "g.auth.some" (show_pairs (S.auth_headers { S.url = "u"; password = Some "pw" }));
  p "g.auth.unicode" (show_pairs (S.auth_headers { S.url = "u"; password = Some "p\xc3\xa4ss" }));
  reset 3;
  p "g.readinfo.missing" (show_info_opt (S.read_info "/state/service.json"));
  Host.add_file "/state/service.json" "garbage" 0o600;
  p "g.readinfo.corrupt" (show_info_opt (S.read_info "/state/service.json"));
  Host.add_file "/state/service.json" "{\"url\":\"u\",\"pid\":0}" 0o600;
  p "g.readinfo.badpid" (show_info_opt (S.read_info "/state/service.json"));
  guard "g.writeinfo.id" (fun () -> S.write_info "/state/service.json" info1) (fun () -> "unit");
  p "g.readinfo.back" (show_info_opt (S.read_info "/state/service.json"));
  guard "g.writeinfo.noid" (fun () -> S.write_info "/state/service.json" info2) (fun () -> "unit");
  guard "g.writeinfo.nested" (fun () -> S.write_info "/state/deep/dir/service.json" info1) (fun () -> "unit");
  Host.add_fs_error "openfile" "/state/service.json.id-1.tmp" Host.EACCES;
  guard "g.writeinfo.fail" (fun () -> S.write_info "/state/service.json" info1) (fun () -> "unit");
  dump "g";

  (* ---- H. parse_http_url / http_get ---- *)
  let url_cases =
    [
      "http://127.0.0.1:4096";
      "http://127.0.0.1:4096/api";
      "http://localhost";
      "http://localhost:80/";
      "http://[::1]:8080/x";
      "http://[::1]";
      "http://[::1]x";
      "http://[::1";
      "https://example.com";
      "HTTP://example.com";
      "http://";
      "http://:80";
      "http://h:0";
      "http://h:65536";
      "http://h:65535";
      "http://h:abc";
      "http://h:";
      "http://u@h:80/";
      "http://h:80:90";
      "http://h/path:80";
      "ftp://h";
      "http://h:00080";
      "http://h:+80";
      "http://h:0x50";
    ]
  in
  List.iteri
    (fun i u ->
      p (Printf.sprintf "h.parse.%d" i)
        (match S.parse_http_url u with
         | None -> "none"
         | Some (h, port, path) -> Printf.sprintf "some:%s|%d|%s" h port path))
    url_cases;

  let show_http = function None -> "none" | Some (st, body) -> Printf.sprintf "some:%d:%s" st body in
  reset 5;
  Host.set_server "127.0.0.1" 4096 (raw_response 200 "{\"ok\":true}") 3 false;
  p "h.get.ok" (show_http (S.http_get ~timeout_ms:2000 "http://127.0.0.1:4096" [] "/api/info"));
  Host.set_server "127.0.0.1" 4097 (raw_response 404 "nope") 4096 false;
  p "h.get.404"
    (show_http
       (S.http_get ~timeout_ms:500 "http://127.0.0.1:4097/base" [ ("authorization", "Basic eA==") ] "/api/info"));
  p "h.get.down" (show_http (S.http_get ~timeout_ms:300 "http://127.0.0.1:4999" [] "/api/info"));
  p "h.get.dns" (show_http (S.http_get ~timeout_ms:300 "http://no-such-host.invalid:80" [] "/api/info"));
  Host.push_sock 1 Host.ECONNREFUSED "" 4096 false;
  p "h.get.connect_timeout" (show_http (S.http_get ~timeout_ms:250 "http://127.0.0.1:4096" [] "/api/info"));
  Host.push_sock 3 Host.ECONNRESET "" 4096 false;
  p "h.get.connect_raise" (show_http (S.http_get ~timeout_ms:250 "http://127.0.0.1:4096" [] "/api/info"));
  Host.push_sock 4 Host.ECONNREFUSED (raw_response 201 "made") 2 false;
  p "h.get.immediate" (show_http (S.http_get ~timeout_ms:250 "http://127.0.0.1:4096" [] "/api/info"));
  Host.push_sock 0 Host.ECONNREFUSED "garbage-no-status" 4096 false;
  p "h.get.garbage" (show_http (S.http_get ~timeout_ms:250 "http://127.0.0.1:4096" [] "/api/info"));
  Host.push_sock 0 Host.ECONNREFUSED "" 4096 false;
  p "h.get.empty" (show_http (S.http_get ~timeout_ms:250 "http://127.0.0.1:4096" [] "/api/info"));
  Host.push_sock 0 Host.ECONNREFUSED "HTTP/1.1 200 OK\n\nbody-no-crlf" 4096 false;
  p "h.get.lfonly" (show_http (S.http_get ~timeout_ms:250 "http://127.0.0.1:4096" [] "/api/info"));
  Host.push_sock 0 Host.ECONNREFUSED "HTTP/1.1 abc X\r\n\r\nbody" 4096 false;
  p "h.get.badcode" (show_http (S.http_get ~timeout_ms:250 "http://127.0.0.1:4096" [] "/api/info"));
  Host.push_sock 0 Host.ECONNREFUSED "HTTP/1.1 200" 4096 false;
  p "h.get.nolf" (show_http (S.http_get ~timeout_ms:250 "http://127.0.0.1:4096" [] "/api/info"));
  Host.push_sock 0 Host.ECONNREFUSED (raw_response 200 "partial") 3 true;
  p "h.get.stall" (show_http (S.http_get ~timeout_ms:120 "http://127.0.0.1:4096" [] "/api/info"));
  p "h.get.badurl" (show_http (S.http_get ~timeout_ms:100 "gopher://x" [] "/api/info"));
  dump "h";

  (* https via Http_engine *)
  reset 5;
  Host.push_https_ok (raw_response 200 "{\"v\":1}");
  p "h.https.ok" (show_http (S.http_get ~timeout_ms:2000 "https://example.com" [ ("x-a", "1") ] "/api/info"));
  Host.push_https_ok "HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 200 OK\r\n\r\nbody";
  guard "h.https.interim"
    (fun () -> S.http_get ~timeout_ms:1500 "https://example.com/" [] "/api/info") show_http;
  Host.push_https_ok
    ("HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 200 OK\r\nx-pad: " ^ String.make 30 'x' ^ "\r\n\r\nBODY");
  guard "h.https.interim_long"
    (fun () -> S.http_get ~timeout_ms:1500 "https://example.com/" [] "/api/info") show_http;
  Host.push_https_ok "HTTP/1.1 200 Connection established\r\n\r\nHTTP/1.1 404 X\r\n\r\nnf";
  guard "h.https.connect"
    (fun () -> S.http_get ~timeout_ms:999 "https://example.com" [] "/api/info") show_http;
  Host.push_https_ok
    ("HTTP/1.1 200 Connection established\r\n\r\nHTTP/1.1 404 X\r\nx-pad: " ^ String.make 40 'y' ^ "\r\n\r\nNF");
  guard "h.https.connect_long"
    (fun () -> S.http_get ~timeout_ms:999 "https://example.com" [] "/api/info") show_http;
  Host.push_https_err "boom";
  p "h.https.err" (show_http (S.http_get ~timeout_ms:0 "https://example.com" [] "/api/info"));
  Host.push_https_ok "no head at all";
  p "h.https.nohead" (show_http (S.http_get ~timeout_ms:100 "https://example.com" [] "/api/info"));
  Host.push_https_ok "HTTP/1.1 200 OK\nx-a: b\n\nlfbody";
  p "h.https.lf" (show_http (S.http_get ~timeout_ms:100 "https://example.com" [] "/api/info"));
  dump "h2";

  (* ---- J. probe / discover / incumbent / decide ---- *)
  reset 9;
  let probe_info = mk_info ~id:"i1" ~version:"1.0" ~password:"pw" ~url:"http://127.0.0.1:4096" ~pid:777 () in
  let set_probe status body =
    Host.set_server "127.0.0.1" 4096 (raw_response status body) 4096 false
  in
  set_probe 200 (api_info_body "1.0" 777);
  p "j.probe.ready" (show_probed_opt (S.probe probe_info));
  set_probe 201 (api_info_body "1.0" 777);
  p "j.probe.201" (show_probed_opt (S.probe probe_info));
  set_probe 301 (api_info_body "1.0" 777);
  p "j.probe.301" (show_probed_opt (S.probe probe_info));
  set_probe 500 (api_info_body "1.0" 777);
  p "j.probe.500" (show_probed_opt (S.probe probe_info));
  set_probe 199 (api_info_body "1.0" 777);
  p "j.probe.199" (show_probed_opt (S.probe probe_info));
  set_probe 404 "not here";
  p "j.probe.404" (show_probed_opt (S.probe probe_info));
  set_probe 200 (api_info_body "2.0" 777);
  p "j.probe.version_mismatch" (show_probed_opt (S.probe probe_info));
  p "j.probe.version_none_info"
    (show_probed_opt (S.probe { probe_info with version = None }));
  set_probe 200 (api_info_body "1.0" 778);
  p "j.probe.pid_mismatch" (show_probed_opt (S.probe probe_info));
  set_probe 200 (api_info_body "1.0" 0);
  p "j.probe.pid0" (show_probed_opt (S.probe { probe_info with pid = 0 }));
  set_probe 200 "{\"version\":\"1.0\",\"pid\":-1}";
  p "j.probe.pidneg" (show_probed_opt (S.probe probe_info));
  set_probe 200 "{\"version\":\"1.0\",\"pid\":777.0}";
  p "j.probe.pidfloat" (show_probed_opt (S.probe probe_info));
  set_probe 200 "{\"pid\":777}";
  p "j.probe.noversion" (show_probed_opt (S.probe probe_info));
  set_probe 200 "{\"version\":\"1.0\"}";
  p "j.probe.nopid" (show_probed_opt (S.probe probe_info));
  set_probe 200 "not json";
  p "j.probe.badjson" (show_probed_opt (S.probe probe_info));
  p "j.probe.down" (show_probed_opt (S.probe { probe_info with url = "http://127.0.0.1:4999" }));
  pb "j.matches.none" (S.matches_version (Some "1.0") None);
  pb "j.matches.eq" (S.matches_version (Some "1.0") (Some "1.0"));
  pb "j.matches.ne" (S.matches_version (Some "1.0") (Some "2.0"));
  pb "j.matches.noversion" (S.matches_version None (Some "1.0"));
  dump "j";

  reset 9;
  let reg_text = info_json ~id:"i1" ~version:"1.0" ~password:"pw" ~url:"http://127.0.0.1:4096" ~pid:777 () in
  Host.add_file "/state/service-local.json" reg_text 0o600;
  Host.set_server "127.0.0.1" 4096 (raw_response 200 (api_info_body "1.0" 777)) 4096 false;
  p "j.discover.ok" (show_endpoint_opt (S.discover ()));
  p "j.discover.version_ok" (show_endpoint_opt (S.discover ~version:"1.0" ()));
  p "j.discover.version_bad" (show_endpoint_opt (S.discover ~version:"2.0" ()));
  p "j.incumbent.ok"
    (match S.incumbent ~url:"http://127.0.0.1:4096" () with
     | None -> "none"
     | Some (e, st) -> "some:" ^ show_endpoint e ^ " state=" ^ show_state st);
  Host.set_server "127.0.0.1" 4096 (raw_response 301 (api_info_body "1.0" 777)) 4096 false;
  p "j.discover.waiting" (show_endpoint_opt (S.discover ()));
  p "j.incumbent.waiting"
    (match S.incumbent ~url:"http://127.0.0.1:4096" () with
     | None -> "none"
     | Some (e, st) -> "some:" ^ show_endpoint e ^ " state=" ^ show_state st);
  Host.set_server "127.0.0.1" 4096 (raw_response 500 (api_info_body "1.0" 777)) 4096 false;
  p "j.incumbent.failed"
    (match S.incumbent ~url:"http://127.0.0.1:4096" () with
     | None -> "none"
     | Some (e, st) -> "some:" ^ show_endpoint e ^ " state=" ^ show_state st);
  Host.set_server "127.0.0.1" 4096 (raw_response 404 "x") 4096 false;
  p "j.incumbent.incompatible"
    (match S.incumbent ~url:"http://127.0.0.1:4096" () with
     | None -> "none"
     | Some (e, st) -> "some:" ^ show_endpoint e ^ " state=" ^ show_state st);
  p "j.incumbent.other_url"
    (match S.incumbent ~url:"http://127.0.0.1:4999" () with
     | None -> "none"
     | Some (e, st) -> "some:" ^ show_endpoint e ^ " state=" ^ show_state st);
  Host.add_file "/custom/reg.json" reg_text 0o600;
  Host.add_dir "/custom";
  Host.set_server "127.0.0.1" 4096 (raw_response 200 (api_info_body "1.0" 777)) 4096 false;
  p "j.discover.file" (show_endpoint_opt (S.discover ~file:"/custom/reg.json" ()));
  p "j.discover.missing_file" (show_endpoint_opt (S.discover ~file:"/custom/nope.json" ()));
  dump "j2";

  let mk_probed state compatible version : S.probed =
    {
      info = probe_info;
      endpoint = S.endpoint_of_info probe_info;
      version;
      state;
      compatible;
    }
  in
  p "j.decide.reuse" (show_decision (S.decide (mk_probed S.Ready true (Some "1.0")) ()));
  p "j.decide.wait" (show_decision (S.decide (mk_probed S.Waiting true (Some "1.0")) ()));
  p "j.decide.failed" (show_decision (S.decide (mk_probed S.Failed true (Some "1.0")) ()));
  p "j.decide.incompatible" (show_decision (S.decide (mk_probed S.Ready false (Some "1.0")) ()));
  p "j.decide.mismatch_ready" (show_decision (S.decide (mk_probed S.Ready true (Some "1.0")) ~version:"2.0" ()));
  p "j.decide.mismatch_waiting" (show_decision (S.decide (mk_probed S.Waiting true (Some "1.0")) ~version:"2.0" ()));
  p "j.decide.mismatch_failed" (show_decision (S.decide (mk_probed S.Failed true (Some "1.0")) ~version:"2.0" ()));
  p "j.decide.mismatch_incompatible" (show_decision (S.decide (mk_probed S.Ready false (Some "1.0")) ~version:"2.0" ()));
  p "j.decide.noversion_required" (show_decision (S.decide (mk_probed S.Ready true None) ~version:"2.0" ()));

  (* ---- L. timing / process / terminate / stop ---- *)
  pi "l.deadline" S.shutdown_deadline_ms;
  pi "l.flush" S.shutdown_log_flush_ms;
  pi "l.timing.poll" S.default_timing.poll_interval_ms;
  pi "l.timing.request" S.default_timing.request_timeout_ms;
  pi "l.timing.spawn" S.default_timing.spawn_delay_ms;
  pi "l.timing.maxspawn" S.default_timing.max_spawn_delay_ms;
  pi "l.timing.promise" S.default_timing.promise_timeout_ms;
  pi "l.timing.stoppoll" S.default_timing.stop_poll_interval_ms;
  pi "l.timing.stopattempts" S.default_timing.stop_poll_attempts;
  reset 13;
  guard "l.sleep0" (fun () -> S.sleep_ms 0) (fun () -> "unit");
  guard "l.sleepneg" (fun () -> S.sleep_ms (-5)) (fun () -> "unit");
  guard "l.sleep10" (fun () -> S.sleep_ms 10) (fun () -> "unit");
  Host.add_external 6001 0 0 false;
  pb "l.running.external" (S.process_running 6001);
  pb "l.running.missing" (S.process_running 6999);
  Host.add_external 6002 0 0 true;
  pb "l.running.eperm" (S.process_running 6002);
  guard "l.signal" (fun () -> S.signal 6001 Sys.sigterm) (fun () -> "unit");
  pb "l.running.after_term" (S.process_running 6001);
  pb "l.running.after_term2" (S.process_running 6001);
  guard "l.signal.missing" (fun () -> S.signal 6999 Sys.sigkill) (fun () -> "unit");
  pb "l.wait_stopped.dead" (S.wait_stopped timing_fast 6001);
  Host.add_external 6003 2 0 false;
  guard "l.signal3" (fun () -> S.signal 6003 Sys.sigterm) (fun () -> "unit");
  pb "l.wait_stopped.polls" (S.wait_stopped timing_fast 6003);
  Host.add_external 6004 (-1) (-1) false;
  pb "l.wait_stopped.timeout" (S.wait_stopped timing_fast 6004);
  pb "l.wait_stopped.zero_attempts" (S.wait_stopped { timing_fast with stop_poll_attempts = 0 } 6004);
  dump "l";

  (* child process_running via spawn *)
  reset 13;
  Host.set_env_list [ "PATH=/bin"; "HOME=/home" ];
  (match S.spawn_contender ~command:[ "srv"; "--flag" ] ~env:[ ("A", "1") ] with
   | Error e -> p "l.child.spawn" ("err:" ^ e)
   | Ok c ->
       pi "l.child.pid" c.pid;
       pb "l.child.running" (S.process_running c.pid);
       guard "l.child.term" (fun () -> S.signal c.pid Sys.sigterm) (fun () -> "unit");
       pb "l.child.running2" (S.process_running c.pid);
       pb "l.child.running3" (S.process_running c.pid));
  dump "l2";

  (* terminate / stop *)
  reset 17;
  let term_info = mk_info ~id:"t1" ~version:"1.0" ~password:"pw" ~url:"http://127.0.0.1:4096" ~pid:6001 () in
  Host.add_external 6001 0 0 false;
  Host.add_file "/state/service-local.json" (info_json ~id:"t1" ~version:"1.0" ~password:"pw" ~url:"http://127.0.0.1:4096" ~pid:6001 ()) 0o600;
  guard "l.terminate.ok" (fun () -> S.terminate ~timing:timing_fast ~file:"/state/service-local.json" term_info) (fun () -> "unit");
  p "l.terminate.file_after" (show_info_opt (S.read_info "/state/service-local.json"));
  Host.add_external 6002 2 0 false;
  let term_info2 = { term_info with pid = 6002 } in
  Host.add_file "/state/service-local.json" (Json.to_string (S.info_to_json term_info2)) 0o600;
  guard "l.terminate.polls" (fun () -> S.terminate ~timing:timing_fast ~file:"/state/service-local.json" term_info2) (fun () -> "unit");
  Host.add_external 6003 (-1) 0 false;
  let term_info3 = { term_info with pid = 6003 } in
  Host.add_file "/state/service-local.json" (Json.to_string (S.info_to_json term_info3)) 0o600;
  guard "l.terminate.kill" (fun () -> S.terminate ~timing:timing_fast ~file:"/state/service-local.json" term_info3) (fun () -> "unit");
  Host.add_external 6004 (-1) (-1) false;
  let term_info4 = { term_info with pid = 6004 } in
  Host.add_file "/state/service-local.json" (Json.to_string (S.info_to_json term_info4)) 0o600;
  guard "l.terminate.immortal" (fun () -> S.terminate ~timing:timing_fast ~file:"/state/service-local.json" term_info4) (fun () -> "unit");
  p "l.terminate.immortal.file" (show_info_opt (S.read_info "/state/service-local.json"));
  Host.add_external 6005 3 0 false;
  let term_info5 = { term_info with pid = 6005 } in
  Host.add_file "/state/service-local.json" (Json.to_string (S.info_to_json term_info5)) 0o600;
  Host.schedule_write 25 "/state/service-local.json"
    (Json.to_string (S.info_to_json { term_info5 with pid = 6006; id = Some "t2" }));
  guard "l.terminate.replaced" (fun () -> S.terminate ~timing:timing_fast ~file:"/state/service-local.json" term_info5) (fun () -> "unit");
  p "l.terminate.replaced.file" (show_info_opt (S.read_info "/state/service-local.json"));
  guard "l.terminate.mismatch" (fun () -> S.terminate ~timing:timing_fast ~file:"/state/service-local.json" term_info) (fun () -> "unit");
  guard "l.terminate.missing" (fun () -> S.terminate ~timing:timing_fast ~file:"/state/nope.json" term_info) (fun () -> "unit");
  Host.add_external 6006 0 0 false;
  Host.add_file "/state/service-local.json"
    (Json.to_string (S.info_to_json { term_info5 with pid = 6006; id = Some "t2" })) 0o600;
  guard "l.stop" (fun () -> S.stop ~timing:timing_fast ()) (fun () -> "unit");
  guard "l.stop.again" (fun () -> S.stop ~timing:timing_fast ()) (fun () -> "unit");
  dump "l3";

  (* ---- N. spawn contender ---- *)
  reset 19;
  p "n.spawn.empty"
    (match S.spawn_contender ~command:[] ~env:[] with Ok _ -> "ok" | Error e -> "err:" ^ e);
  Host.set_env_list [ "PATH=/bin"; "A=old"; "NOEQUALS"; "B=keep" ];
  Host.push_spawn { Host.default_spawn with exit_kind = 1; exit_code = 3; exit_polls = 1; stderr_text = "  boom happened \r" };
  (match S.spawn_contender ~command:[ "srv"; "x" ] ~env:[ ("A", "new"); ("C", "3") ] with
   | Error e -> p "n.spawn1" ("err:" ^ e)
   | Ok c ->
       pi "n.spawn1.pid" c.pid;
       p "n.spawn1.stderr_file" c.stderr_file;
       pb "n.spawn1.finished1" (S.contender_finished c);
       p "n.spawn1.failure1" (show_opt (S.contender_failure c));
       pb "n.spawn1.finished2" (S.contender_finished c);
       p "n.spawn1.failure2" (show_opt (S.contender_failure c));
       pb "n.spawn1.finished3" (S.contender_finished c));
  Host.push_spawn { Host.default_spawn with exit_kind = 2; exit_code = Sys.sigsegv; exit_polls = 0; stderr_text = "" };
  (match S.spawn_contender ~command:[ "srv" ] ~env:[] with
   | Error e -> p "n.spawn2" ("err:" ^ e)
   | Ok c ->
       pb "n.spawn2.finished" (S.contender_finished c);
       p "n.spawn2.failure" (show_opt (S.contender_failure c)));
  Host.push_spawn { Host.default_spawn with exit_kind = 1; exit_code = 0; exit_polls = 0; stderr_text = "ignored" };
  (match S.spawn_contender ~command:[ "srv" ] ~env:[] with
   | Error e -> p "n.spawn3" ("err:" ^ e)
   | Ok c ->
       pb "n.spawn3.finished" (S.contender_finished c);
       p "n.spawn3.failure" (show_opt (S.contender_failure c)));
  Host.push_spawn
    { Host.default_spawn with exit_kind = 1; exit_code = 1; exit_polls = 0;
      stderr_text = String.make 9000 'x' ^ "END" };
  (match S.spawn_contender ~command:[ "srv" ] ~env:[] with
   | Error e -> p "n.spawn4" ("err:" ^ e)
   | Ok c ->
       pb "n.spawn4.finished" (S.contender_finished c);
       p "n.spawn4.failure" (show_opt (S.contender_failure c)));
  Host.push_spawn { Host.default_spawn with exit_kind = 2; exit_code = 42; exit_polls = 0 };
  (match S.spawn_contender ~command:[ "srv" ] ~env:[] with
   | Error e -> p "n.spawn5" ("err:" ^ e)
   | Ok c ->
       pb "n.spawn5.finished" (S.contender_finished c);
       p "n.spawn5.failure" (show_opt (S.contender_failure c)));
  Host.push_spawn { Host.default_spawn with fail_err = Some Host.EACCES };
  p "n.spawn.fail"
    (match S.spawn_contender ~command:[ "srv" ] ~env:[] with Ok _ -> "ok" | Error e -> "err:" ^ e);
  Host.add_fs_error "temp_file" "" Host.ENOSPC;
  guard "n.spawn.tempfail"
    (fun () -> S.spawn_contender ~command:[ "srv" ] ~env:[])
    (fun r -> match r with Ok _ -> "ok" | Error e -> "err:" ^ e);
  p "n.signame.kill" (S.signal_name Sys.sigkill);
  p "n.signame.term" (S.signal_name Sys.sigterm);
  p "n.signame.ill" (S.signal_name Sys.sigill);
  p "n.signame.segv" (S.signal_name Sys.sigsegv);
  p "n.signame.abrt" (S.signal_name Sys.sigabrt);
  p "n.signame.other" (S.signal_name 42);
  p "n.signame.neg" (S.signal_name (-99));
  dump "n";

  (* ---- O. ensure / start / status / restart ---- *)
  let ensure_reg pid version =
    info_json ~id:"e1" ~version ~password:"pw" ~url:"http://127.0.0.1:4096" ~pid ()
  in
  (* reuse *)
  reset 23;
  Host.add_file "/state/service-local.json" (ensure_reg 777 "1.0") 0o600;
  Host.set_server "127.0.0.1" 4096 (raw_response 200 (api_info_body "1.0" 777)) 4096 false;
  p "o.ensure.reuse"
    (show_endpoint_result
       (S.ensure ~timing:timing_fast ~on_start:on_start_log ()));
  p "o.status.url" (S.status ());
  dump "o1";
  (* waiting then ready *)
  reset 23;
  Host.add_file "/state/service-local.json" (ensure_reg 777 "1.0") 0o600;
  Host.set_server "127.0.0.1" 4096 (raw_response 301 (api_info_body "1.0" 777)) 4096 false;
  Host.schedule_server 30 "127.0.0.1" 4096 (raw_response 200 (api_info_body "1.0" 777));
  p "o.ensure.waiting"
    (show_endpoint_result (S.ensure ~timing:timing_fast ~on_start:on_start_log ()));
  dump "o2";
  (* failed / incompatible *)
  reset 23;
  Host.add_file "/state/service-local.json" (ensure_reg 777 "1.0") 0o600;
  Host.set_server "127.0.0.1" 4096 (raw_response 500 (api_info_body "1.0" 777)) 4096 false;
  p "o.ensure.failed" (show_endpoint_result (S.ensure ~timing:timing_fast ()));
  Host.set_server "127.0.0.1" 4096 (raw_response 404 "x") 4096 false;
  p "o.ensure.incompatible" (show_endpoint_result (S.ensure ~timing:timing_fast ()));
  dump "o3";
  (* missing -> spawn registers *)
  reset 23;
  Host.push_spawn
    { Host.default_spawn with reg_delay = 40; reg_file = "/state/service-local.json";
      reg_text = ensure_reg 5000 "1.0"; srv_host = "127.0.0.1"; srv_port = 4096;
      srv_raw = raw_response 200 (api_info_body "1.0" 5000) };
  p "o.ensure.spawn"
    (show_endpoint_result (S.ensure ~timing:timing_fast ~on_start:on_start_log ()));
  dump "o4";
  (* spawn exits with code *)
  reset 23;
  Host.push_spawn
    { Host.default_spawn with exit_kind = 1; exit_code = 2; exit_polls = 0; stderr_text = "cannot bind" };
  p "o.ensure.spawn_fail" (show_endpoint_result (S.ensure ~timing:timing_fast ()));
  dump "o5";
  (* spawn exits 0, respawn registers *)
  reset 23;
  Host.push_spawn { Host.default_spawn with exit_kind = 1; exit_code = 0; exit_polls = 0 };
  Host.push_spawn
    { Host.default_spawn with reg_delay = 20; reg_file = "/state/service-local.json";
      reg_text = ensure_reg 5001 "1.0"; srv_host = "127.0.0.1"; srv_port = 4096;
      srv_raw = raw_response 200 (api_info_body "1.0" 5001) };
  p "o.ensure.respawn" (show_endpoint_result (S.ensure ~timing:timing_fast ~on_start:on_start_log ()));
  dump "o6";
  (* version mismatch replace (ready) *)
  reset 23;
  Host.add_external 777 0 0 false;
  Host.add_file "/state/service-local.json" (ensure_reg 777 "1.0") 0o600;
  Host.set_server "127.0.0.1" 4096 (raw_response 200 (api_info_body "1.0" 777)) 4096 false;
  Host.push_spawn
    { Host.default_spawn with reg_delay = 10; reg_file = "/state/service-local.json";
      reg_text = ensure_reg 5000 "2.0"; srv_host = "127.0.0.1"; srv_port = 4096;
      srv_raw = raw_response 200 (api_info_body "2.0" 5000) };
  p "o.ensure.replace"
    (show_endpoint_result (S.ensure ~version:"2.0" ~timing:timing_fast ~on_start:on_start_log ()));
  dump "o7";
  (* version mismatch while waiting *)
  reset 23;
  Host.add_external 777 0 0 false;
  Host.add_file "/state/service-local.json" (ensure_reg 777 "1.0") 0o600;
  Host.set_server "127.0.0.1" 4096 (raw_response 301 (api_info_body "1.0" 777)) 4096 false;
  Host.push_spawn
    { Host.default_spawn with reg_delay = 10; reg_file = "/state/service-local.json";
      reg_text = ensure_reg 5000 "2.0"; srv_host = "127.0.0.1"; srv_port = 4096;
      srv_raw = raw_response 200 (api_info_body "2.0" 5000) };
  p "o.ensure.replace_waiting"
    (show_endpoint_result (S.ensure ~version:"2.0" ~timing:timing_fast ~on_start:on_start_log ()));
  dump "o8";
  (* timeout: contender never registers, never exits *)
  reset 23;
  Host.push_spawn Host.default_spawn;
  Host.push_spawn Host.default_spawn;
  p "o.ensure.timeout"
    (show_endpoint_result
       (S.ensure ~timing:{ timing_fast with promise_timeout_ms = 300 } ~on_start:on_start_log ()));
  dump "o9";
  (* timeout with recorded failure: one fails, one hangs *)
  reset 23;
  Host.push_spawn { Host.default_spawn with exit_kind = 1; exit_code = 5; exit_polls = 0; stderr_text = "first died" };
  Host.push_spawn Host.default_spawn;
  p "o.ensure.timeout_failure"
    (show_endpoint_result
       (S.ensure ~timing:{ timing_fast with promise_timeout_ms = 400; spawn_delay_ms = 20 } ()));
  dump "o10";
  (* registration present but probe down, contender registers anew *)
  reset 23;
  Host.add_file "/state/service-local.json" (ensure_reg 777 "1.0") 0o600;
  Host.push_spawn
    { Host.default_spawn with reg_delay = 30; reg_file = "/state/service-local.json";
      reg_text = ensure_reg 5000 "1.0"; srv_host = "127.0.0.1"; srv_port = 4096;
      srv_raw = raw_response 200 (api_info_body "1.0" 5000) };
  p "o.ensure.stale_reg" (show_endpoint_result (S.ensure ~timing:timing_fast ~on_start:on_start_log ()));
  dump "o11";
  (* spawn command failure *)
  reset 23;
  p "o.ensure.badcommand"
    (show_endpoint_result (S.ensure ~command:[] ~timing:timing_fast ()));
  dump "o12";
  (* start = ensure; status stopped; restart *)
  reset 23;
  p "o.status.stopped" (S.status ());
  Host.push_spawn
    { Host.default_spawn with reg_delay = 10; reg_file = "/state/service-local.json";
      reg_text = ensure_reg 5000 "1.0"; srv_host = "127.0.0.1"; srv_port = 4096;
      srv_raw = raw_response 200 (api_info_body "1.0" 5000) };
  p "o.start" (show_endpoint_result (S.start ~timing:timing_fast ()));
  Host.push_spawn
    { Host.default_spawn with reg_delay = 10; reg_file = "/state/service-local.json";
      reg_text = ensure_reg 5001 "1.0"; srv_host = "127.0.0.1"; srv_port = 4096;
      srv_raw = raw_response 200 (api_info_body "1.0" 5001) };
  p "o.restart" (show_endpoint_result (S.restart ~timing:timing_fast ~on_start:on_start_log ()));
  dump "o13";

  (* ---- P. service get/set/unset ---- *)
  reset 29;
  p "p.key.ok" (show_str_result (S.config_key "port"));
  p "p.key.bad" (show_str_result (S.config_key "nope"));
  p "p.key.empty" (show_str_result (S.config_key ""));
  Host.add_file "/config/service-local.json"
    (Json.to_string_pretty (S.config_to_json full_config) ^ "\n") 0o600;
  p "p.get.all" (show_str_result (S.service_get paths ()));
  p "p.get.disabled" (show_str_result (S.service_get paths ~key:"disabled" ()));
  p "p.get.remote" (show_str_result (S.service_get paths ~key:"remote" ()));
  p "p.get.hostname" (show_str_result (S.service_get paths ~key:"hostname" ()));
  p "p.get.port" (show_str_result (S.service_get paths ~key:"port" ()));
  p "p.get.password" (show_str_result (S.service_get paths ~key:"password" ()));
  p "p.get.cors" (show_str_result (S.service_get paths ~key:"cors" ()));
  p "p.get.env" (show_str_result (S.service_get paths ~key:"env" ()));
  p "p.get.env.named" (show_str_result (S.service_get paths ~key:"env" ~name:"K2" ()));
  p "p.get.env.missing" (show_str_result (S.service_get paths ~key:"env" ~name:"ZZ" ()));
  p "p.get.unknown" (show_str_result (S.service_get paths ~key:"nope" ()));
  p "p.get.usage" (show_str_result (S.service_get paths ~key:"port" ~name:"x" ()));
  dump "p1";
  reset 29;
  p "p.get.empty.all" (show_str_result (S.service_get paths ()));
  p "p.get.empty.disabled" (show_str_result (S.service_get paths ~key:"disabled" ()));
  p "p.get.empty.remote" (show_str_result (S.service_get paths ~key:"remote" ()));
  p "p.get.empty.hostname" (show_str_result (S.service_get paths ~key:"hostname" ()));
  p "p.get.empty.port" (show_str_result (S.service_get paths ~key:"port" ()));
  p "p.get.empty.cors" (show_str_result (S.service_get paths ~key:"cors" ()));
  p "p.get.empty.env" (show_str_result (S.service_get paths ~key:"env" ()));
  p "p.get.password.gen" (show_str_result (S.service_get paths ~key:"password" ()));
  p "p.get.password.gen2" (show_str_result (S.service_get paths ~key:"password" ()));
  dump "p2";

  reset 31;
  let set k v = show_unit_result (S.service_set paths ~stop_service:stop_log ~key:k ~value:v ()) in
  let setn k v nv = show_unit_result (S.service_set paths ~stop_service:stop_log ~key:k ~value:v ~nested_value:nv ()) in
  let unset k = show_unit_result (S.service_unset paths ~stop_service:stop_log ~key:k ()) in
  let unsetn k n = show_unit_result (S.service_unset paths ~stop_service:stop_log ~key:k ~name:n ()) in
  p "p.set.disabled.false" (set "disabled" "false");
  p "p.set.disabled.true" (set "disabled" "true");
  p "p.set.disabled.bad" (set "disabled" "yes");
  p "p.set.remote.true" (set "remote" "true");
  p "p.get.remote.after" (show_str_result (S.service_get paths ~key:"remote" ()));
  p "p.set.remote.true2" (set "remote" "true");
  p "p.set.remote.false" (set "remote" "false");
  p "p.set.remote.bad" (set "remote" "1");
  p "p.set.hostname" (set "hostname" "0.0.0.0");
  p "p.set.port" (set "port" "8080");
  p "p.set.port.hex" (set "port" "0x10");
  p "p.set.port.plus" (set "port" "+80");
  p "p.set.port.space" (set "port" " 80");
  p "p.set.port.zero" (set "port" "0");
  p "p.set.port.big" (set "port" "65536");
  p "p.set.port.alpha" (set "port" "abc");
  p "p.set.port.underscore" (set "port" "8_0");
  p "p.set.password" (set "password" "newpw");
  p "p.set.env" (setn "env" "MYKEY" "myval");
  p "p.set.env2" (setn "env" "OTHER" "x");
  p "p.set.env.overwrite" (setn "env" "MYKEY" "changed");
  p "p.get.env.after" (show_str_result (S.service_get paths ~key:"env" ()));
  p "p.set.env.nonested" (set "env" "K");
  p "p.set.port.nested" (setn "port" "80" "x");
  p "p.set.cors" (set "cors" "https://a.example, http://b.example:3000");
  p "p.set.cors.bad" (set "cors" "https://a.example/");
  p "p.set.cors.empty" (set "cors" "");
  p "p.set.unknown" (set "nope" "x");
  p "p.unset.env" (unsetn "env" "OTHER");
  p "p.unset.env.last" (unsetn "env" "MYKEY");
  p "p.unset.env.noname" (unset "env");
  p "p.unset.port" (unset "port");
  p "p.unset.disabled" (unset "disabled");
  p "p.unset.remote" (unset "remote");
  p "p.unset.hostname" (unset "hostname");
  p "p.unset.password" (unset "password");
  p "p.unset.cors" (unset "cors");
  p "p.unset.unknown" (unset "nope");
  p "p.unset.usage" (unsetn "port" "x");
  p "p.get.all.after" (show_str_result (S.service_get paths ()));
  dump "p3";
  Host.add_file "/config/service-local.json" "{\"port\":\"bad\"}" 0o600;
  p "p.set.badcfg" (set "port" "80");
  p "p.get.badcfg" (show_str_result (S.service_get paths ()));
  p "p.unset.badcfg" (unset "port");
  dump "p4";

  (* ---- Q. valid_cors_origin ---- *)
  let cors_cases =
    [
      "http://example.com";
      "https://example.com";
      "http://example.com:8080";
      "http://example.com:80";
      "https://example.com:443";
      "https://example.com:80";
      "http://example.com/";
      "http://example.com/path";
      "http://example.com?q=1";
      "http://example.com#frag";
      "http://user@example.com";
      "ftp://example.com";
      "example.com";
      "http://";
      "http://EXAMPLE.com";
      "http://ex ample.com";
      "http://[::1]";
      "http://[::1]:8080";
      "http://[::1]:80";
      "http://[::1]x";
      "http://[::1";
      "http://example.com:0";
      "http://example.com:65536";
      "http://example.com:65535";
      "http://example.com:080";
      "http://example.com:+80";
      "http://example.com:80x";
      "http://-bad-.com";
      "http://a_b.com";
      "https://sub.domain.example.co.uk";
      "http://localhost:3000";
      "";
      "http://example.com:8080 ";
    ]
  in
  List.iteri (fun i o -> pb (Printf.sprintf "q.cors.%d" i) (S.valid_cors_origin o)) cors_cases;

  (* ---- R. CORS origin checks ---- *)
  let opencode_cases =
    [
      "https://opencode.ai";
      "https://app.opencode.ai";
      "https://a.b.opencode.ai";
      "https://evilopencode.ai";
      "https://opencode.ai.evil.com";
      "http://opencode.ai";
      "https://opencode.ai:443";
      "https://APP.opencode.ai";
      "https://opencode.ai/";
      "https://.opencode.ai";
      "https://opencode.ai.";
    ]
  in
  List.iteri (fun i o -> pb (Printf.sprintf "r.opencode.%d" i) (S.is_opencode_origin o)) opencode_cases;
  pb "r.allowed.none" (S.is_allowed_cors_origin None);
  let allowed_cases =
    [
      "http://localhost:3000";
      "http://localhost";
      "http://127.0.0.1:8080";
      "http://127.0.0.1";
      "oc://renderer";
      "oc://renderer/index.html";
      "tauri://localhost";
      "http://tauri.localhost";
      "https://tauri.localhost";
      "https://app.opencode.ai";
      "https://example.com";
      "http://localhost:3000/path";
    ]
  in
  List.iteri
    (fun i o -> pb (Printf.sprintf "r.allowed.%d" i) (S.is_allowed_cors_origin (Some o)))
    allowed_cases;
  pb "r.allowed.list"
    (S.is_allowed_cors_origin ~cors:[ "https://example.com" ] (Some "https://example.com"));
  pb "r.allowed.list.miss"
    (S.is_allowed_cors_origin ~cors:[ "https://example.com" ] (Some "https://other.com"));
  pb "r.req.none" (S.is_allowed_request_origin None (Some "h"));
  pb "r.req.samehost" (S.is_allowed_request_origin (Some "http://example.com:8080") (Some "example.com:8080"));
  pb "r.req.samehost.path" (S.is_allowed_request_origin (Some "http://example.com/x") (Some "example.com"));
  pb "r.req.diffhost" (S.is_allowed_request_origin (Some "http://example.com") (Some "other.com"));
  pb "r.req.nohost" (S.is_allowed_request_origin (Some "http://example.com") None);
  pb "r.req.localhost" (S.is_allowed_request_origin (Some "http://localhost:3000") (Some "api.example.com"));
  pb "r.req.noscheme" (S.is_allowed_request_origin (Some "example.com") (Some "example.com"));
  pb "r.req.corslist"
    (S.is_allowed_request_origin ~cors:[ "https://example.com" ] (Some "https://example.com") (Some "api.example.com"));

  (* ---- S. connection_urls ---- *)
  reset 37;
  let ifaces1 =
    [
      ("eth0", [ ("192.168.1.10", "IPv4", false); ("fe80::1", "IPv6", false); ("127.0.0.1", "IPv4", true) ]);
      ("wlan0", [ ("10.0.0.5", "IPv4", false); ("192.168.1.10", "IPv4", false) ]);
    ]
  in
  Host.set_interfaces ifaces1;
  let ifaces_fn () =
    List.map
      (fun (name, entries) ->
        ( name,
          List.map
            (fun (address, family, internal) -> { S.address; family; internal })
            entries ))
      (Host.interfaces ())
  in
  p "s.urls.plain" (show_strs (S.connection_urls "http://127.0.0.1:4096" ~interfaces:ifaces_fn ()));
  p "s.urls.v4" (show_strs (S.connection_urls "http://0.0.0.0:4096" ~interfaces:ifaces_fn ()));
  p "s.urls.v4.suffix" (show_strs (S.connection_urls "http://0.0.0.0:4096/api/" ~interfaces:ifaces_fn ()));
  p "s.urls.v6" (show_strs (S.connection_urls "http://[::]:4096" ~interfaces:ifaces_fn ()));
  p "s.urls.v6.bare" (show_strs (S.connection_urls "http://:::4096" ~interfaces:ifaces_fn ()));
  p "s.urls.requested" (show_strs (S.connection_urls "http://127.0.0.1:4096" ~requested_hostname:"0.0.0.0" ~interfaces:ifaces_fn ()));
  p "s.urls.requested.v6" (show_strs (S.connection_urls "http://127.0.0.1:4096" ~requested_hostname:"[::]" ~interfaces:ifaces_fn ()));
  p "s.urls.requested.host" (show_strs (S.connection_urls "http://0.0.0.0:4096" ~requested_hostname:"example.com" ~interfaces:ifaces_fn ()));
  p "s.urls.noscheme" (show_strs (S.connection_urls "0.0.0.0:4096" ~interfaces:ifaces_fn ()));
  Host.set_interfaces [];
  p "s.urls.noifaces" (show_strs (S.connection_urls "http://0.0.0.0:4096" ~interfaces:ifaces_fn ()));
  Host.set_interfaces_error ();
  p "s.urls.iface_error" (show_strs (S.connection_urls "http://0.0.0.0:4096" ~interfaces:ifaces_fn ()));
  dump "s";

  (* ---- T. request_pathname ---- *)
  let pathname_cases =
    [
      "/api/info";
      "http://h:4096/api/info";
      "http://h:4096/api/info?x=1";
      "http://h:4096/api/info#frag";
      "http://h:4096/api/info;param";
      "http://h:4096";
      "http://h:4096/";
      "/a//b///c";
      "/%61pi/info";
      "/a%2fb";
      "/a%zz";
      "/a%4";
      "/a%";
      "/a%41b";
      "relative/path";
      "";
      "http://h/a%3Fb";
      "/a;b/c?d#e";
      "//double/slash";
      "https://h:443/x/y?z";
    ]
  in
  List.iteri (fun i u -> p (Printf.sprintf "t.pathname.%d" i) (S.request_pathname u)) pathname_cases;

  (* ---- U. request_site_rejected ---- *)
  let rejected ?cors url headers =
    S.request_site_rejected ?cors ~url ~headers ()
  in
  pb "u.none" (rejected "http://h/api/info" []);
  pb "u.same_origin" (rejected "http://h/api/info" [ ("sec-fetch-site", "same-origin") ]);
  pb "u.cross_nonapi" (rejected "http://h/index.html" [ ("sec-fetch-site", "cross-site") ]);
  pb "u.cross_api_navigate"
    (rejected "http://h/api/info" [ ("sec-fetch-site", "cross-site"); ("sec-fetch-mode", "navigate") ]);
  pb "u.cross_api_noorigin" (rejected "http://h/api/info" [ ("sec-fetch-site", "cross-site") ]);
  pb "u.cross_api_bad_origin"
    (rejected "http://h/api/info"
       [ ("sec-fetch-site", "cross-site"); ("origin", "https://evil.com"); ("host", "h") ]);
  pb "u.cross_api_same_host"
    (rejected "http://h/api/info"
       [ ("sec-fetch-site", "cross-site"); ("origin", "http://h"); ("host", "h") ]);
  pb "u.cross_api_localhost_origin"
    (rejected "http://h/api/info"
       [ ("sec-fetch-site", "cross-site"); ("origin", "http://localhost:3000"); ("host", "h") ]);
  pb "u.samesite_api"
    (rejected "http://h/api/info"
       [ ("sec-fetch-site", "same-site"); ("origin", "https://evil.com"); ("host", "h") ]);
  pb "u.artifact_view"
    (rejected "http://h/api/experimental/artifacts/abc/view"
       [ ("sec-fetch-site", "cross-site"); ("sec-fetch-mode", "navigate") ]);
  pb "u.artifact_view_sub"
    (rejected "http://h/api/experimental/artifacts/abc/view/x"
       [ ("sec-fetch-site", "cross-site"); ("sec-fetch-mode", "navigate") ]);
  pb "u.artifact_viewx"
    (rejected "http://h/api/experimental/artifacts/abc/viewx"
       [ ("sec-fetch-site", "cross-site"); ("sec-fetch-mode", "navigate") ]);
  pb "u.artifact_noid"
    (rejected "http://h/api/experimental/artifacts//view"
       [ ("sec-fetch-site", "cross-site"); ("sec-fetch-mode", "navigate") ]);
  pb "u.api_exact"
    (rejected "http://h/api" [ ("sec-fetch-site", "cross-site"); ("sec-fetch-mode", "navigate") ]);
  pb "u.apix"
    (rejected "http://h/apix" [ ("sec-fetch-site", "cross-site"); ("sec-fetch-mode", "navigate") ]);
  pb "u.uppercase"
    (rejected "http://h/API/INFO" [ ("sec-fetch-site", "cross-site"); ("sec-fetch-mode", "navigate") ]);
  pb "u.cors_list"
    (rejected ~cors:[ "https://ok.com" ] "http://h/api/info"
       [ ("sec-fetch-site", "cross-site"); ("origin", "https://ok.com"); ("host", "h") ]);
  pb "u.navigate_no_site" (rejected "http://h/api/info" [ ("sec-fetch-mode", "navigate") ]);

  (* ---- V. cors_handler ---- *)
  reset 41;
  let app_handler (req : Http_server.request) route params =
    Host.add_log
      (Printf.sprintf "handler %s %s route=%s params=[%s]" req.method_ req.path route
         (String.concat ";" (List.map (fun (k, v) -> k ^ "=" ^ v) params)));
    match Host.next_handler () with
    | None -> None
    | Some (status, headers, body) -> Some { Http_server.status; headers; body }
  in
  let show_response = function
    | None -> "none"
    | Some (r : Http_server.response) ->
        Printf.sprintf "some:%d headers=[%s] body=%s" r.status
          (String.concat ";" (List.map (fun (k, v) -> k ^ "=" ^ v) r.headers)) r.body
  in
  let mk_req method_ headers : Http_server.request =
    { method_; path = "/api/info"; query = []; headers; body = "" }
  in
  let cors_h = S.cors_handler ~cors:[ "https://ok.com" ] app_handler in
  p "v.options.allowed"
    (show_response
       (cors_h
          (mk_req "OPTIONS" [ ("origin", "https://ok.com"); ("access-control-request-headers", "x-a, x-b") ])
          "r1" []));
  p "v.options.allowed.noheaders"
    (show_response (cors_h (mk_req "OPTIONS" [ ("origin", "http://localhost:3000") ]) "r1" []));
  p "v.options.disallowed"
    (show_response (cors_h (mk_req "OPTIONS" [ ("origin", "https://evil.com") ]) "r1" []));
  Host.push_handler (Some (200, [ ("x-app", "1") ], "hello"));
  p "v.options.noorigin"
    (show_response (cors_h (mk_req "OPTIONS" []) "r1" [ ("id", "9") ]));
  Host.push_handler (Some (200, [ ("x-app", "1") ], "hello"));
  p "v.get.allowed"
    (show_response (cors_h (mk_req "GET" [ ("origin", "https://ok.com") ]) "r2" []));
  Host.push_handler (Some (404, [], "nf"));
  p "v.get.disallowed"
    (show_response (cors_h (mk_req "GET" [ ("origin", "https://evil.com") ]) "r2" []));
  Host.push_handler None;
  p "v.get.handler_none"
    (show_response (cors_h (mk_req "GET" [ ("origin", "https://ok.com") ]) "r2" []));
  Host.push_handler (Some (200, [], "x"));
  p "v.get.noorigin" (show_response (cors_h (mk_req "GET" []) "r2" []));
  p "v.options.upper_origin_header"
    (show_response (cors_h (mk_req "OPTIONS" [ ("Origin", "https://ok.com") ]) "r1" []));
  dump "v";

  (* ---- W. serve options / resolve ---- *)
  let show_validate r = show_unit_result r in
  p "w.validate.ok" (show_validate (S.validate_serve_options S.default_serve_options));
  p "w.validate.both"
    (show_validate (S.validate_serve_options { S.default_serve_options with service = true; stdio = true }));
  p "w.validate.port.neg"
    (show_validate (S.validate_serve_options { S.default_serve_options with port = Some (-1) }));
  p "w.validate.port.big"
    (show_validate (S.validate_serve_options { S.default_serve_options with port = Some 65536 }));
  p "w.validate.port.zero"
    (show_validate (S.validate_serve_options { S.default_serve_options with port = Some 0 }));
  p "w.validate.port.max"
    (show_validate (S.validate_serve_options { S.default_serve_options with port = Some 65535 }));
  p "w.validate.cors.empty"
    (show_validate (S.validate_serve_options { S.default_serve_options with cors = [ "https://a.com"; "" ] }));
  p "w.validate.both_and_port"
    (show_validate
       (S.validate_serve_options { S.default_serve_options with service = true; stdio = true; port = Some 99999 }));
  let show_server_options (o : S.server_options) =
    Printf.sprintf "port=%s cors=%s app=%s/%s/%s persist=%s" (show_opt_int o.port)
      (show_opt_strs o.cors) (show_opt o.app_name) (show_opt o.app_version) (show_opt o.app_channel)
      (show_opt_bool o.events_persist)
  in
  let decode s = match Json.parse s with Ok j -> S.decode_server_options j | Error e -> Error ("parse:" ^ Json.error_to_string e) in
  let decode_cases =
    [
      "{}";
      "{\"port\":4096}";
      "{\"port\":0}";
      "{\"port\":65536}";
      "{\"port\":-1}";
      "{\"port\":1.5}";
      "{\"cors\":[\"a\",\"b\"]}";
      "{\"cors\":[\"a\",1]}";
      "{\"cors\":\"a\"}";
      "{\"app\":{\"name\":\"n\",\"version\":\"v\",\"channel\":\"c\"}}";
      "{\"app\":{\"name\":5}}";
      "{\"app\":\"x\"}";
      "{\"events\":{\"persist\":true}}";
      "{\"events\":{\"persist\":\"yes\"}}";
      "{\"events\":5}";
      "5";
      "\"str\"";
      "[]";
      "{\"port\":70000,\"cors\":[1]}";
    ]
  in
  List.iteri
    (fun i s ->
      p (Printf.sprintf "w.decode.%d" i)
        (match decode s with Ok o -> "ok:" ^ show_server_options o | Error e -> "err:" ^ e))
    decode_cases;
  p "w.mode.default"
    (match S.serve_mode S.default_serve_options with S.Default -> "default" | S.Service_mode -> "service" | S.Stdio_mode -> "stdio");
  p "w.mode.service"
    (match S.serve_mode { S.default_serve_options with service = true } with S.Default -> "default" | S.Service_mode -> "service" | S.Stdio_mode -> "stdio");
  p "w.mode.stdio"
    (match S.serve_mode { S.default_serve_options with stdio = true } with S.Default -> "default" | S.Service_mode -> "service" | S.Stdio_mode -> "stdio");
  let env_of pairs name = List.assoc_opt name pairs in
  p "w.envpw.none" (show_opt (S.env_password (env_of [])));
  p "w.envpw.main" (show_opt (S.env_password (env_of [ ("OPENCODE_PASSWORD", "a") ])));
  p "w.envpw.server" (show_opt (S.env_password (env_of [ ("OPENCODE_SERVER_PASSWORD", "b") ])));
  p "w.envpw.both" (show_opt (S.env_password (env_of [ ("OPENCODE_PASSWORD", "a"); ("OPENCODE_SERVER_PASSWORD", "b") ])));
  p "w.envpw.empty_main" (show_opt (S.env_password (env_of [ ("OPENCODE_PASSWORD", ""); ("OPENCODE_SERVER_PASSWORD", "b") ])));
  p "w.envpw.empty_both" (show_opt (S.env_password (env_of [ ("OPENCODE_PASSWORD", ""); ("OPENCODE_SERVER_PASSWORD", "") ])));

  let show_resolved (r : S.resolved_serve) =
    Printf.sprintf "mode=%s hostname=%s port=%s cors=%s password=%s envpw=%s"
      (match r.mode with S.Default -> "default" | S.Service_mode -> "service" | S.Stdio_mode -> "stdio")
      r.hostname (show_opt_int r.port) (show_strs r.cors) r.password
      (string_of_bool r.environment_password)
  in
  let show_resolved_result = function Ok r -> "ok:" ^ show_resolved r | Error e -> "err:" ^ e in
  reset 43;
  p "w.resolve.default" (show_resolved_result (S.resolve_serve ~env:Host.getenv_opt paths S.default_serve_options));
  Host.set_env [ ("OPENCODE_PASSWORD", "envpw") ];
  p "w.resolve.default.envpw" (show_resolved_result (S.resolve_serve ~env:Host.getenv_opt paths S.default_serve_options));
  p "w.resolve.default.opts"
    (show_resolved_result
       (S.resolve_serve ~env:Host.getenv_opt paths
          { S.default_serve_options with hostname = Some "0.0.0.0"; port = Some 1234; cors = [ "https://x.com" ] }));
  p "w.resolve.stdio"
    (show_resolved_result (S.resolve_serve ~env:Host.getenv_opt paths { S.default_serve_options with stdio = true }));
  p "w.resolve.invalid"
    (show_resolved_result
       (S.resolve_serve ~env:Host.getenv_opt paths { S.default_serve_options with service = true; stdio = true }));
  Host.add_file "/config/service-local.json"
    "{\"hostname\":\"cfghost\",\"port\":5555,\"password\":\"cfgpw\",\"cors\":[\"https://cfg.com\"]}" 0o600;
  p "w.resolve.service.cfg"
    (show_resolved_result
       (S.resolve_serve ~env:Host.getenv_opt paths { S.default_serve_options with service = true }));
  p "w.resolve.service.override"
    (show_resolved_result
       (S.resolve_serve ~env:Host.getenv_opt paths
          { S.default_serve_options with service = true; hostname = Some "opthost"; port = Some 6666; cors = [ "https://opt.com" ] }));
  p "w.resolve.service.beta"
    (show_resolved_result
       (S.resolve_serve ~env:Host.getenv_opt ~channel:"beta" paths { S.default_serve_options with service = true }));
  Host.add_file "/config/service-local.json" "{}" 0o600;
  p "w.resolve.service.defaults"
    (show_resolved_result
       (S.resolve_serve ~env:Host.getenv_opt paths { S.default_serve_options with service = true }));
  Host.add_file "/config/service-local.json" "{\"password\":\"\"}" 0o600;
  p "w.resolve.service.emptypw"
    (show_resolved_result
       (S.resolve_serve ~env:Host.getenv_opt paths { S.default_serve_options with service = true }));
  Host.add_file "/config/service-local.json" "{\"port\":\"bad\"}" 0o600;
  p "w.resolve.service.badcfg"
    (show_resolved_result
       (S.resolve_serve ~env:Host.getenv_opt paths { S.default_serve_options with service = true }));
  p "w.resolve.default.badcfg_ignored"
    (show_resolved_result (S.resolve_serve ~env:Host.getenv_opt paths S.default_serve_options));
  dump "w";

  p "w.service_url.v4" (S.service_url "127.0.0.1" 4096);
  p "w.service_url.v6" (S.service_url "::1" 4096);
  p "w.service_url.v6bracket" (S.service_url "[::1]" 4096);
  p "w.service_url.host" (S.service_url "example.com" 80);

  (* ---- Y. listen / run_serve ---- *)
  reset 47;
  let resolved_explicit : S.resolved_serve =
    { mode = S.Default; hostname = "127.0.0.1"; port = Some 4096; cors = []; password = "pw"; environment_password = false }
  in
  guard "y.listen.explicit" (fun () -> S.listen_serve resolved_explicit) (fun fd -> "fd" ^ string_of_int fd);
  Host.push_listen 1 Host.EADDRINUSE (-1);
  guard "y.listen.busy" (fun () -> S.listen_serve resolved_explicit) (fun fd -> "fd" ^ string_of_int fd);
  Host.push_listen 1 Host.EADDRINUSE (-1);
  Host.push_listen 1 Host.EADDRINUSE (-1);
  guard "y.listen.scan"
    (fun () -> S.listen_serve { resolved_explicit with port = None })
    (fun fd -> "fd" ^ string_of_int fd);
  Host.push_listen 2 Host.EADDRINUSE (-1);
  guard "y.listen.resolvefail" (fun () -> S.listen_serve resolved_explicit) (fun fd -> "fd" ^ string_of_int fd);
  dump "y1";

  let run_handler (req : Http_server.request) route params =
    Host.add_log
      (Printf.sprintf "handler %s %s route=%s params=[%s]" req.method_ req.path route
         (String.concat ";" (List.map (fun (k, v) -> k ^ "=" ^ v) params)));
    match Host.next_handler () with
    | None -> None
    | Some (status, headers, body) -> Some { Http_server.status; headers; body }
  in
  reset 47;
  Host.set_stop_after 2;
  p "y.run.default"
    (show_unit_result (S.run_serve ~env:Host.getenv_opt ~should_stop:Host.should_stop paths S.default_serve_options run_handler));
  dump "y2";
  reset 47;
  Host.set_env [ ("OPENCODE_PASSWORD", "envpw") ];
  Host.set_stop_after 0;
  Host.push_accept
    { Host.a_method = "GET"; a_path = "/api/info"; a_query = []; a_headers = [ ("origin", "https://ok.com") ];
      a_body = ""; a_route = "info"; a_params = [] };
  Host.push_handler (Some (200, [ ("content-type", "application/json") ], "{\"ok\":true}"));
  p "y.run.default.accept"
    (show_unit_result
       (S.run_serve ~env:Host.getenv_opt ~should_stop:Host.should_stop paths
          { S.default_serve_options with cors = [ "https://ok.com" ]; port = Some 4096 } run_handler));
  dump "y3";
  reset 47;
  Host.set_stop_after 1;
  p "y.run.stdio"
    (show_unit_result
       (S.run_serve ~env:Host.getenv_opt ~should_stop:Host.should_stop paths
          { S.default_serve_options with stdio = true; port = Some 0 } run_handler));
  dump "y4";
  reset 47;
  Host.set_stop_after 25;
  p "y.run.service"
    (show_unit_result
       (S.run_serve ~env:Host.getenv_opt ~version:"9.9" ~should_stop:Host.should_stop paths
          { S.default_serve_options with service = true } run_handler));
  dump "y5";
  reset 47;
  Host.add_file "/config/service-local.json" "{\"password\":\"cfgpw\"}" 0o600;
  Host.set_stop_after 1;
  p "y.run.service.cfgpw"
    (show_unit_result
       (S.run_serve ~env:Host.getenv_opt ~version:"9.9" ~should_stop:Host.should_stop paths
          { S.default_serve_options with service = true } run_handler));
  dump "y6";
  reset 47;
  Host.add_file "/state/service-local.json"
    (info_json ~id:"old" ~version:"1.0" ~password:"pw" ~url:"http://127.0.0.1:49375" ~pid:777 ()) 0o600;
  Host.set_server "127.0.0.1" 49375 (raw_response 200 (api_info_body "1.0" 777)) 4096 false;
  p "y.run.service.incumbent"
    (show_unit_result
       (S.run_serve ~env:Host.getenv_opt ~version:"9.9" ~should_stop:Host.should_stop paths
          { S.default_serve_options with service = true } run_handler));
  dump "y7";
  reset 47;
  Host.set_stop_after 100;
  Host.schedule_write 6000 "/state/service-local.json"
    (info_json ~id:"new" ~version:"2.0" ~password:"pw2" ~url:"http://127.0.0.1:49375" ~pid:888 ());
  p "y.run.service.replaced"
    (show_unit_result
       (S.run_serve ~env:Host.getenv_opt ~version:"9.9" ~should_stop:Host.should_stop paths
          { S.default_serve_options with service = true } run_handler));
  dump "y8";
  reset 47;
  Host.push_listen 1 Host.EADDRINUSE (-1);
  p "y.run.listen_err"
    (show_unit_result
       (S.run_serve ~env:Host.getenv_opt ~should_stop:Host.should_stop paths
          { S.default_serve_options with port = Some 4096 } run_handler));
  Host.push_listen 2 Host.EADDRINUSE (-1);
  guard "y.run.resolvefail"
    (fun () ->
      S.run_serve ~env:Host.getenv_opt ~should_stop:Host.should_stop paths
        { S.default_serve_options with port = Some 4096 } run_handler)
    show_unit_result;
  p "y.run.badcfg"
    (show_unit_result
       (S.run_serve ~env:Host.getenv_opt paths { S.default_serve_options with service = true; stdio = true } run_handler));
  dump "y9";

  (* ---- Z. server URL flags ---- *)
  let loopback_cases =
    [
      "localhost"; "localhost."; "x.localhost"; "a.b.localhost"; "::1"; "[::1]"; "127.0.0.1";
      "127.5.6.7"; "127."; "LOCALHOST"; "localhost.."; "example.com"; "128.0.0.1"; "xlocalhost";
      "localhostx"; "";
    ]
  in
  List.iteri (fun i h -> pb (Printf.sprintf "z.loopback.%d" i) (S.is_loopback h)) loopback_cases;
  let parse_url_cases =
    [
      "http://example.com";
      "http://example.com/";
      "http://example.com///";
      "https://example.com:8443/path";
      "http://example.com/path?x=1";
      "http://example.com/path#frag";
      "http://user@example.com";
      "ftp://example.com";
      "example.com";
      "http://";
      "http:///path";
      "http://example.com:80";
      "HTTP://example.com";
      "http://[::1]:4096";
      "";
      "http://example.com/a/b/";
    ]
  in
  List.iteri (fun i u -> p (Printf.sprintf "z.parse_url.%d" i) (show_str_result (S.parse_server_url u))) parse_url_cases;
  let infer_cases =
    [
      "http://example.com";
      "https://example.com/path";
      "ftp://example.com";
      "http://";
      "example.com";
      "example.com:8443";
      "example.com/path";
      "localhost";
      "localhost:4096";
      "127.0.0.1:4096";
      "[::1]:4096";
      "[::1]";
      "sub.localhost:3000/x";
      "";
      "/path";
      "example.com?x=1";
      "a://b";
      "example.com:abc";
    ]
  in
  List.iteri (fun i u -> p (Printf.sprintf "z.infer.%d" i) (show_str_result (S.infer_server_url u))) infer_cases;

  (* ---- AA. standalone ---- *)
  reset 53;
  Host.set_env_list [ "PATH=/bin"; "OPENCODE_PASSWORD=old"; "HOME=/home" ];
  Host.push_spawn { Host.default_spawn with stdout_text = "{\"url\":\"http://127.0.0.1:5001\"}\n" };
  (match S.start_standalone () with
   | Error e -> p "aa.start.ok" ("err:" ^ e)
   | Ok st ->
       p "aa.start.ok" ("ok:" ^ show_endpoint st.endpoint);
       pi "aa.start.pid" st.pid;
       guard "aa.stop" (fun () -> S.stop_standalone st) (fun () -> "unit"));
  dump "aa1";
  reset 53;
  Host.set_env [ ("OPENCODE_PRINT_LOGS", "1") ];
  Host.push_spawn { Host.default_spawn with stdout_text = "{\"url\":\"http://127.0.0.1:5002\"}\n" };
  (match S.start_standalone ~command:[ "opencode"; "serve"; "--extra" ] () with
   | Error e -> p "aa.start.logs" ("err:" ^ e)
   | Ok st ->
       p "aa.start.logs" ("ok:" ^ show_endpoint st.endpoint);
       Host.push_spawn Host.default_spawn;
       guard "aa.stop.kill" (fun () -> S.stop_standalone st) (fun () -> "unit"));
  dump "aa2";
  reset 53;
  p "aa.start.empty"
    (match S.start_standalone ~command:[] () with Ok _ -> "ok" | Error e -> "err:" ^ e);
  Host.push_spawn { Host.default_spawn with stdout_text = "garbage\n" };
  p "aa.start.garbage"
    (match S.start_standalone () with Ok _ -> "ok" | Error e -> "err:" ^ e);
  Host.push_spawn { Host.default_spawn with stdout_text = "{\"nope\":1}\n" };
  p "aa.start.nourl"
    (match S.start_standalone () with Ok _ -> "ok" | Error e -> "err:" ^ e);
  Host.push_spawn { Host.default_spawn with stdout_text = "{\"url\":5}\n" };
  p "aa.start.urlnum"
    (match S.start_standalone () with Ok _ -> "ok" | Error e -> "err:" ^ e);
  Host.push_spawn { Host.default_spawn with exit_kind = 1; exit_code = 1; exit_polls = 0; stdout_text = "" };
  p "aa.start.eof"
    (match S.start_standalone () with Ok _ -> "ok" | Error e -> "err:" ^ e);
  Host.push_spawn Host.default_spawn;
  p "aa.start.stall"
    (match S.start_standalone () with Ok _ -> "ok" | Error e -> "err:" ^ e);
  Host.push_spawn { Host.default_spawn with fail_err = Some Host.ENOENT };
  p "aa.start.spawnfail"
    (match S.start_standalone () with Ok _ -> "ok" | Error e -> "err:" ^ e);
  dump "aa3";
  (* stop_standalone kill path: term ignored *)
  reset 53;
  Host.push_spawn
    { Host.default_spawn with stdout_text = "{\"url\":\"http://127.0.0.1:5003\"}\n"; term_polls = -1; kill_polls = 0 };
  (match S.start_standalone () with
   | Error e -> p "aa.start.killpath" ("err:" ^ e)
   | Ok st ->
       p "aa.start.killpath" ("ok:" ^ show_endpoint st.endpoint);
       guard "aa.stop.killpath" (fun () -> S.stop_standalone st) (fun () -> "unit"));
  dump "aa4";

  (* ---- AB. resolve_connection ---- *)
  let show_connection = function
    | S.Explicit e -> "explicit:" ^ show_endpoint e
    | S.Standalone_conn st -> "standalone:" ^ show_endpoint st.endpoint ^ " pid=" ^ string_of_int st.pid
    | S.Managed e -> "managed:" ^ show_endpoint e
  in
  let show_connection_result = function
    | Ok c -> "ok:" ^ show_connection c
    | Error e -> "err:" ^ e
  in
  p "ab.endpoint.explicit"
    (show_endpoint (S.connection_endpoint (S.Explicit { S.url = "u"; password = Some "p" })));
  reset 59;
  p "ab.both" (show_connection_result (S.resolve_connection ~env:Host.getenv_opt ~server:"http://x" ~standalone:true paths ()));
  Host.set_server "srv.example" 8443 (raw_response 200 "{\"version\":\"3.0\",\"pid\":1}") 4096 false;
  Host.add_host "srv.example";
  p "ab.explicit.ok"
    (show_connection_result (S.resolve_connection ~env:Host.getenv_opt ~server:"http://srv.example:8443" paths ()));
  Host.set_env [ ("OPENCODE_PASSWORD", "pw9") ];
  p "ab.explicit.auth"
    (show_connection_result (S.resolve_connection ~env:Host.getenv_opt ~server:"http://srv.example:8443" paths ()));
  Host.set_server "srv.example" 8443 (raw_response 200 "{\"pid\":1}") 4096 false;
  p "ab.explicit.noversion"
    (show_connection_result (S.resolve_connection ~env:Host.getenv_opt ~server:"http://srv.example:8443" paths ()));
  Host.set_server "srv.example" 8443 (raw_response 200 "junk") 4096 false;
  p "ab.explicit.badjson"
    (show_connection_result (S.resolve_connection ~env:Host.getenv_opt ~server:"http://srv.example:8443" paths ()));
  Host.set_server "srv.example" 8443 (raw_response 200 "{\"version\":5}") 4096 false;
  p "ab.explicit.versionnum"
    (show_connection_result (S.resolve_connection ~env:Host.getenv_opt ~server:"http://srv.example:8443" paths ()));
  Host.set_server "srv.example" 8443 (raw_response 401 "{\"name\":\"Unauthorized\",\"data\":{\"message\":\"bad password\"}}") 4096 false;
  p "ab.explicit.401named"
    (show_connection_result (S.resolve_connection ~env:Host.getenv_opt ~server:"http://srv.example:8443" paths ()));
  Host.set_server "srv.example" 8443 (raw_response 401 "{}") 4096 false;
  p "ab.explicit.401bare"
    (show_connection_result (S.resolve_connection ~env:Host.getenv_opt ~server:"http://srv.example:8443" paths ()));
  Host.set_server "srv.example" 8443 (raw_response 401 "{\"name\":\"X\"}") 4096 false;
  p "ab.explicit.401partial"
    (show_connection_result (S.resolve_connection ~env:Host.getenv_opt ~server:"http://srv.example:8443" paths ()));
  Host.set_server "srv.example" 8443 (raw_response 401 "plain text") 4096 false;
  p "ab.explicit.401text"
    (show_connection_result (S.resolve_connection ~env:Host.getenv_opt ~server:"http://srv.example:8443" paths ()));
  Host.set_server "srv.example" 8443 (raw_response 500 "oops") 4096 false;
  p "ab.explicit.500"
    (show_connection_result (S.resolve_connection ~env:Host.getenv_opt ~server:"http://srv.example:8443" paths ()));
  Host.set_server "srv.example" 8443 (raw_response 301 "redir") 4096 false;
  p "ab.explicit.301"
    (show_connection_result (S.resolve_connection ~env:Host.getenv_opt ~server:"http://srv.example:8443" paths ()));
  p "ab.explicit.down"
    (show_connection_result (S.resolve_connection ~env:Host.getenv_opt ~server:"http://srv.example:9999" paths ()));
  dump "ab1";

  reset 59;
  Host.push_spawn { Host.default_spawn with stdout_text = "{\"url\":\"http://127.0.0.1:6001\"}\n" };
  p "ab.standalone.flag"
    (show_connection_result (S.resolve_connection ~env:Host.getenv_opt ~standalone:true paths ()));
  Host.add_file "/config/service-local.json" "{\"disabled\":true}" 0o600;
  Host.push_spawn { Host.default_spawn with stdout_text = "{\"url\":\"http://127.0.0.1:6002\"}\n" };
  p "ab.disabled"
    (show_connection_result (S.resolve_connection ~env:Host.getenv_opt paths ()));
  Host.add_file "/config/service-local.json" "{\"disabled\":false}" 0o600;
  Host.add_file "/state/service-local.json"
    (info_json ~id:"m1" ~version:"1.0" ~password:"pw" ~url:"http://127.0.0.1:4096" ~pid:777 ()) 0o600;
  Host.set_server "127.0.0.1" 4096 (raw_response 200 (api_info_body "1.0" 777)) 4096 false;
  p "ab.noautostart.discover"
    (show_connection_result (S.resolve_connection ~env:Host.getenv_opt ~autostart:false paths ()));
  Host.set_server "127.0.0.1" 4096 (raw_response 500 (api_info_body "1.0" 777)) 4096 false;
  Host.push_spawn { Host.default_spawn with stdout_text = "{\"url\":\"http://127.0.0.1:6003\"}\n" };
  p "ab.noautostart.standalone"
    (show_connection_result (S.resolve_connection ~env:Host.getenv_opt ~autostart:false paths ()));
  dump "ab2";

  reset 59;
  Host.add_file "/state/service-local.json"
    (info_json ~id:"m1" ~version:"1.0" ~password:"pw" ~url:"http://127.0.0.1:4096" ~pid:777 ()) 0o600;
  Host.set_server "127.0.0.1" 4096 (raw_response 200 (api_info_body "1.0" 777)) 4096 false;
  p "ab.mismatch.error.ok"
    (show_connection_result
       (S.resolve_connection ~env:Host.getenv_opt ~mismatch:`Error ~version:"1.0" paths ()));
  p "ab.mismatch.error.bad"
    (show_connection_result
       (S.resolve_connection ~env:Host.getenv_opt ~mismatch:`Error ~version:"2.0" paths ()));
  p "ab.mismatch.ignore"
    (show_connection_result
       (S.resolve_connection ~env:Host.getenv_opt ~mismatch:`Ignore ~version:"2.0" paths ()));
  dump "ab3";
  reset 59;
  Host.add_external 777 0 0 false;
  Host.add_file "/state/service-local.json"
    (info_json ~id:"m1" ~version:"1.0" ~password:"pw" ~url:"http://127.0.0.1:4096" ~pid:777 ()) 0o600;
  Host.set_server "127.0.0.1" 4096 (raw_response 200 (api_info_body "1.0" 777)) 4096 false;
  Host.push_spawn
    { Host.default_spawn with reg_delay = 10; reg_file = "/state/service-local.json";
      reg_text = info_json ~id:"m2" ~version:"2.0" ~password:"pw" ~url:"http://127.0.0.1:4096" ~pid:5000 ();
      srv_host = "127.0.0.1"; srv_port = 4096;
      srv_raw = raw_response 200 (api_info_body "2.0" 5000) };
  (* ensure inside resolve_connection uses default timing (5s spawn delay):
     the replacement spawn happens immediately after stop, so the run is
     still fast in scripted time. *)
  p "ab.mismatch.replace"
    (show_connection_result
       (S.resolve_connection ~env:Host.getenv_opt ~mismatch:`Replace ~version:"2.0" paths ()));
  dump "ab4";
  reset 59;
  Host.add_file "/config/service-local.json" "{\"port\":\"bad\"}" 0o600;
  Host.add_file "/state/service-local.json"
    (info_json ~id:"m1" ~version:"1.0" ~password:"pw" ~url:"http://127.0.0.1:4096" ~pid:777 ()) 0o600;
  Host.set_server "127.0.0.1" 4096 (raw_response 200 (api_info_body "1.0" 777)) 4096 false;
  p "ab.badcfg.ensure"
    (show_connection_result (S.resolve_connection ~env:Host.getenv_opt paths ()));
  dump "ab5";
  reset 59;
  Host.push_spawn { Host.default_spawn with stdout_text = "{\"url\":\"http://127.0.0.1:6004\"}\n" };
  p "ab.standalone.command"
    (show_connection_result
       (S.resolve_connection ~env:Host.getenv_opt ~standalone:true ~standalone_command:[ "myserve" ] paths ()));
  p "ab.standalone.fail"
    (show_connection_result
       (S.resolve_connection ~env:Host.getenv_opt ~standalone:true ~standalone_command:[] paths ()));
  dump "ab6"
