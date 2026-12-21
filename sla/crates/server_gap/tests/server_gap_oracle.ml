(* server_gap differential oracle: mirrors server_gap_harness.sla
   case for case against lib/server_gap.ml over the scripted
   faces in oracle_src. Entropy/time outputs are normalized to
   shapes on both sides (G440). *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b = 92 then Buffer.add_string buf "\\\\"
      else if b = 10 then Buffer.add_string buf "\\n"
      else if b = 13 then Buffer.add_string buf "\\r"
      else if b = 9 then Buffer.add_string buf "\\t"
      else if b < 32 || b > 126 then
        Buffer.add_string buf (Printf.sprintf "\\x%02x" b)
      else Buffer.add_char buf c)
    s;
  Buffer.contents buf

let case id = print_endline ("case " ^ id)
let line s = print_endline s
let bool_s b = if b then "true" else "false"
let opt_str = function None -> "-" | Some s -> "+" ^ esc s

let code_shape code =
  let ok =
    let rec loop i =
      if i >= String.length code then true
      else
        let c = code.[i] in
        ((c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')
        || (c >= '0' && c <= '9') || c = '-' || c = '_')
        && loop (i + 1)
    in
    loop 0
  in
  Printf.sprintf "code(len=%d,charset=%b)" (String.length code) ok

let code_shape code =
  let ok =
    let rec loop i =
      if i >= String.length code then true
      else
        let c = code.[i] in
        ((c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')
        || (c >= '0' && c <= '9') || c = '-' || c = '_')
        && loop (i + 1)
    in
    loop 0
  in
  Printf.sprintf "code(len=%d,charset=%b)" (String.length code) ok

let mask_ref body =
  let marker = "\"ref\":\"err_" in
  let mlen = String.length marker in
  let rec find i =
    if i + mlen > String.length body then None
    else if String.sub body i mlen = marker then Some i
    else find (i + 1)
  in
  match find 0 with
  | Some i when i + mlen + 8 <= String.length body ->
      String.sub body 0 (i + mlen) ^ "XXXXXXXX"
      ^ String.sub body (i + mlen + 8) (String.length body - i - mlen - 8)
  | _ -> body

let mask_cred text =
  let marker = "cred_" in
  let mlen = String.length marker in
  let buf = Buffer.create (String.length text) in
  let rec go i =
    if i >= String.length text then ()
    else if i + mlen <= String.length text && String.sub text i mlen = marker
    then begin
      let j = ref (i + mlen) in
      while
        !j < String.length text
        && ((text.[!j] >= '0' && text.[!j] <= '9')
           || (text.[!j] >= 'A' && text.[!j] <= 'Z')
           || (text.[!j] >= 'a' && text.[!j] <= 'z'))
      do
        incr j
      done;
      Buffer.add_string buf
        (Printf.sprintf "cred(len=%d)" (!j - i - mlen));
      go !j
    end
    else begin
      Buffer.add_char buf text.[i];
      go (i + 1)
    end
  in
  go 0;
  Buffer.contents buf

let resp_s (r : Http_server.response) =
  let headers =
    String.concat ";"
      (List.map
         (fun (k, v) ->
           let v =
             if k = "location" && String.length v > 7
                && String.sub v 0 7 = "/#pair="
             then "/#pair=" ^ code_shape (String.sub v 7 (String.length v - 7))
             else v
           in
           k ^ "=" ^ esc v)
         r.Http_server.headers)
  in
  Printf.sprintf "status=%d headers=[%s] body=%s" r.Http_server.status headers
    (esc (mask_ref r.Http_server.body))

let req ?(method_ = "GET") ?(path = "/") ?(query = []) ?(headers = [])
    ?(body = "") () : Http_server.request =
  { Http_server.method_; path; query; headers; body }

let json_s j = Json.to_string j

let token_shape token =
  match String.split_on_char '.' token with
  | [ stamp; mac ] ->
      let digits =
        stamp <> ""
        && String.for_all (fun c -> c >= '0' && c <= '9') stamp
      in
      Printf.sprintf "token(digits=%s,maclen=%d)" (bool_s digits)
        (String.length mac)
  | _ -> "token(bad)"

let code_shape code =
  let ok_char c =
    (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')
    || (c >= '0' && c <= '9') || c = '-' || c = '_'
  in
  Printf.sprintf "code(len=%d,charset=%s)" (String.length code)
    (bool_s (String.for_all ok_char code))

let join_shape join =
  let prefix = "machine.invite:" in
  let plen = String.length prefix in
  if String.length join <= plen || String.sub join 0 plen <> prefix then
    "join(bad):" ^ esc join
  else
    let rest = String.sub join plen (String.length join - plen) in
    match String.index_opt rest ':' with
    | None -> "join(bad):" ^ esc join
    | Some ci -> (
        let name = String.sub rest 0 ci in
        let after = String.sub rest (ci + 1) (String.length rest - ci - 1) in
        match String.rindex_opt after ':' with
        | None -> "join(bad):" ^ esc join
        | Some li ->
            let reach = String.sub after 0 li in
            let pub =
              String.sub after (li + 1) (String.length after - li - 1)
            in
            Printf.sprintf "join(name=%s,reach=%s,publen=%d)" name (esc reach)
              (String.length pub))

let make_test_state ?password ?(machines_enabled = false) ?pair_denied
    ?(directory = "/work") ?(project_id = "proj1") () =
  Server_gap.make_state ?password ~machines_enabled ?pair_denied ~directory
    ~project_id ()

let hello : Machine_link.hello =
  { Machine_link.protocol = 1; os = "linux"; arch = "x64"; home = "/home/tester";
    shell = Some "/bin/sh"; instance = "inst1"; version = Some "0.2.0";
    capabilities = [ "fs" ]; raw = Json.Object [] }

let register_test_connection state ~files ~dirs ~update_reply =
  let registry = Server_gap.registry_of state in
  let connection : Machine_link.connection =
    { Machine_link.machine = "alpha"; key = "key_1"; hello; alive = true;
      files; dirs; update_reply }
  in
  Machine_link.register_connection registry connection

(* ---------- S1 cases ---------- *)

let case_envelopes () =
  case "s1_envelopes";
  let state = make_test_state () in
  line (resp_s (Server_gap.json (Json.Object [ ("a", Json.Number "1") ])));
  line (resp_s (Server_gap.json ~status:201 (Json.String "x")));
  line (resp_s (Server_gap.data (Json.Array [ Json.Bool true ])));
  line (resp_s (Server_gap.data ~status:202 Json.Null));
  line (resp_s (Server_gap.location_data state (Json.String "v")));
  let r1 = req ~query:[ ("location[directory]", "/loc1") ] () in
  line (resp_s (Server_gap.location_data_for state r1 (Json.Number "2")));
  let r2 = req ~headers:[ ("x-opencode-directory", "/loc%202") ] () in
  line (resp_s (Server_gap.location_data_for state r2 Json.Null));
  let r3 = req ~query:[ ("location[directory]", "") ] ~headers:[ ("x-opencode-directory", "/h") ] () in
  line (Server_gap.requested_directory state r3);
  line (Server_gap.requested_directory state (req ()));
  line (resp_s Server_gap.no_content)

let case_errors () =
  case "s1_errors";
  line (resp_s (Server_gap.error "InvalidRequestError" [ ("field", Json.String "f") ] "bad"));
  line (resp_s (Server_gap.error "ConflictError" [ ("resource", Json.String "r") ] "clash"));
  line (resp_s (Server_gap.error "RpcError" [ ("type", Json.String "t"); ("data", Json.Number "1") ] "rpcfail"));
  line (resp_s (Server_gap.error "RpcInternalError" [] "boom"));
  line (resp_s (Server_gap.error "MachineNotFoundError" [ ("machine", Json.String "m") ] "gone"));
  line (resp_s (Server_gap.error "NopeError" [] "mystery"));
  line (resp_s (Server_gap.invalid "plain"));
  line (resp_s (Server_gap.invalid ~field:"name" "need name"));
  line (resp_s (Server_gap.invalid ~kind:"k1" "kinded"));
  line (resp_s (Server_gap.invalid ~field:"f" ~kind:"k" "both"));
  line (resp_s (Server_gap.forbidden "no entry"));
  line (resp_s (Server_gap.unauthorized "who"));
  line (resp_s (Server_gap.unavailable "svc" "down"));
  line (resp_s (Server_gap.payload_error "bad payload"))

let case_parse_body () =
  case "s1_parse_body";
  let show label r =
    match Server_gap.parse_body r with
    | Ok v -> line (label ^ " ok " ^ json_s v)
    | Error resp -> line (label ^ " err " ^ resp_s resp)
  in
  show "empty" (req ());
  show "spaces" (req ~body:"  \t " ());
  show "object" (req ~body:"{\"a\":1,\"b\":\"x\"}" ());
  show "array" (req ~body:"[1,2]" ());
  show "string" (req ~body:"\"hi\"" ());
  show "invalid" (req ~body:"{bad" ());
  show "number" (req ~body:"42" ());
  let payload = Json.Object [ ("s", Json.String "v"); ("n", Json.Number "3") ] in
  line (opt_str (Server_gap.string_field payload "s"));
  line (opt_str (Server_gap.string_field payload "n"));
  line (opt_str (Server_gap.string_field payload "missing"));
  line (opt_str (Server_gap.string_field Json.Null "s"))

let case_events () =
  case "s1_events";
  let state = make_test_state () in
  Server_gap.record_event state "a.b" (Json.Number "1");
  Server_gap.record_event_id state ~id:"evt_9" "c.d" (Json.String "x");
  Server_gap.record_event state "e.f" Json.Null;
  let drained = Server_gap.drain_events_with_id state in
  List.iter
    (fun (t, d, id) ->
      line (Printf.sprintf "ev %s %s %s" t (json_s d) (opt_str id)))
    drained;
  line ("again " ^ string_of_int (List.length (Server_gap.drain_events state)));
  Server_gap.record_event state "g.h" (Json.Bool false);
  let plain = Server_gap.drain_events state in
  List.iter (fun (t, d) -> line ("ev2 " ^ t ^ " " ^ json_s d)) plain

let case_auth () =
  case "s1_auth";
  let state = make_test_state ~password:(Some "secret") () in
  let basic user pass =
    let raw = user ^ ":" ^ pass in
    let b64 =
      let alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/" in
      let buf = Buffer.create 32 in
      let rec go i =
        if i < String.length raw then begin
          let a = Char.code raw.[i] in
          let b = if i + 1 < String.length raw then Char.code raw.[i+1] else 0 in
          let c = if i + 2 < String.length raw then Char.code raw.[i+2] else 0 in
          Buffer.add_char buf alphabet.[a lsr 2];
          Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
          Buffer.add_char buf (if i + 1 < String.length raw then alphabet.[((b land 15) lsl 2) lor (c lsr 6)] else '=');
          Buffer.add_char buf (if i + 2 < String.length raw then alphabet.[c land 63] else '=');
          go (i + 3)
        end
      in
      go 0; Buffer.contents buf
    in
    req ~headers:[ ("authorization", "Basic " ^ b64) ] ()
  in
  line (bool_s (Http_server.authorized ?password:(Some "secret") (basic "opencode" "secret")));
  line (bool_s (Http_server.authorized ?password:(Some "secret") (basic "opencode" "wrong")));
  line (bool_s (Http_server.authorized ?password:(Some "secret") (basic "other" "secret")));
  line (bool_s (Http_server.authorized ?password:None (req ())));
  line (bool_s (Http_server.authorized ?password:(Some "") (req ())));
  line (bool_s (Http_server.authorized ?password:(Some "secret") (req ~query:[ ("auth_token", "b3BlbmNvZGU6c2VjcmV0") ] ())));
  line (resp_s (Http_server.unauthorized (req ())));
  line (resp_s (Http_server.unauthorized (req ~headers:[ ("sec-fetch-mode", "cors") ] ())));
  (* session issue/verify roundtrip *)
  let now = Server_gap.now_ms () in
  (match Server_auth.issue_session state.Server_gap.auth ~now_ms:now with
   | Some token ->
       line (token_shape token);
       line (bool_s (Server_auth.verify_session token state.Server_gap.auth));
       line (bool_s (Server_auth.verify_session (token ^ "x") state.Server_gap.auth))
   | None -> line "no-token");
  (* file ticket roundtrip *)
  (match Server_auth.issue_file_ticket state.Server_gap.auth ~path:"alpha:/x" ~now_ms:now with
   | Some (ticket, expires) ->
       line (Printf.sprintf "ticket(%s,expires>now=%s)" (token_shape ticket) (bool_s (expires > now)));
       line (bool_s (Server_auth.verify_file_ticket ticket ~path:"alpha:/x" state.Server_gap.auth ~now_ms:now));
       line (bool_s (Server_auth.verify_file_ticket ticket ~path:"alpha:/y" state.Server_gap.auth ~now_ms:now));
       line (bool_s (Server_auth.verify_file_ticket ticket ~path:"alpha:/x" state.Server_gap.auth ~now_ms:(expires + 1000)))
   | None -> line "no-ticket")

let case_policy () =
  case "s1_policy";
  let state = make_test_state () in
  Server_gap.set_policies state
    [ Json.Object [ ("action", Json.String "experimental.server.pair"); ("resource", Json.String "*"); ("effect", Json.String "deny"); ("message", Json.String "pairing off") ];
      Json.Object [ ("action", Json.String "read"); ("resource", Json.String "/work/*"); ("effect", Json.String "allow") ];
      Json.Object [ ("action", Json.String "read"); ("resource", Json.String "*"); ("effect", Json.String "deny"); ("message", Json.String "no reads") ] ];
  let show action resource =
    match Server_gap.policy_statement state action resource with
    | Some (effect, message) -> line (action ^ " " ^ resource ^ " -> " ^ effect ^ "/" ^ message)
    | None -> line (action ^ " " ^ resource ^ " -> none")
  in
  show "read" "/work/file.txt";
  show "read" "/etc/passwd";
  show "write" "/work/file.txt";
  show "experimental.server.pair" "*";
  line (opt_str (Server_gap.policy_effect state "read" "/work/x"));
  line (opt_str (Server_gap.pair_denied_message state));
  let state2 = make_test_state ~pair_denied:"maintenance" () in
  line (opt_str (Server_gap.pair_denied_message state2));
  let state3 = make_test_state () in
  line (opt_str (Server_gap.pair_denied_message state3))

let case_pair () =
  case "s1_pair";
  let state = make_test_state ~password:(Some "secret") () in
  let issued = Server_gap.pair_issue state in
  let code =
    match Json.parse issued.Http_server.body with
    | Ok j -> Option.value (Json.as_string (Option.value (Json.find "code" j) ~default:Json.Null)) ~default:""
    | Error _ -> ""
  in
  line (Printf.sprintf "issue status=%d %s" issued.Http_server.status (code_shape code));
  (match Json.parse issued.Http_server.body with
   | Ok j -> line ("expires_in " ^ json_s (Option.value (Json.find "expires_in" j) ~default:Json.Null))
   | Error _ -> line "bad-body");
  (* html redirect does not consume *)
  let html_req = req ~headers:[ ("accept", "text/html,application/xhtml+xml") ] () in
  line (resp_s (Server_gap.pair_connect state html_req [ ("code", code) ]));
  (* json redemption *)
  let connected = Server_gap.pair_connect state (req ()) [ ("code", code) ] in
  (match Json.parse connected.Http_server.body with
   | Ok j ->
       let token = Option.value (Json.as_string (Option.value (Json.find "token" j) ~default:Json.Null)) ~default:"" in
       line (Printf.sprintf "connect status=%d %s" connected.Http_server.status (token_shape token))
   | Error _ -> line ("connect " ^ resp_s connected));
  (* reuse fails *)
  line (resp_s (Server_gap.pair_connect state (req ()) [ ("code", code) ]));
  (* unknown code *)
  line (resp_s (Server_gap.pair_connect state (req ()) [ ("code", "nope") ]));
  (* expired code *)
  Hashtbl.replace state.Server_gap.pair_codes "expired-code" (Unix.gettimeofday () -. 10.);
  line (resp_s (Server_gap.pair_connect state (req ()) [ ("code", "expired-code") ]));
  (* no password: token is None *)
  let state2 = make_test_state () in
  let issued2 = Server_gap.pair_issue state2 in
  let code2 =
    match Json.parse issued2.Http_server.body with
    | Ok j -> Option.value (Json.as_string (Option.value (Json.find "code" j) ~default:Json.Null)) ~default:""
    | Error _ -> ""
  in
  line (resp_s (Server_gap.pair_connect state2 (req ()) [ ("code", code2) ]));
  (* denied *)
  let state3 = make_test_state ~pair_denied:"off for maintenance" () in
  line (resp_s (Server_gap.pair_issue state3));
  line (resp_s (Server_gap.pair_connect state3 (req ()) [ ("code", "x") ]))

let case_machine_names () =
  case "s1_machine_names";
  List.iter
    (fun name -> line (name ^ " " ^ bool_s (Server_gap.valid_machine_name name)))
    [ "ab"; "a"; "alpha-1"; "Alpha"; "local"; "a_b"; "-ab"; "a-"; "wrk_x"; ""; "9lives"; String.make 63 'a'; String.make 64 'a' ];
  List.iter
    (fun v -> line (v ^ " " ^ bool_s (Server_gap.valid_version v)))
    [ "1.2.3"; "0.0.0"; "01.2.3"; "1.2"; "1.2.3.4"; "v1.2.3"; "1..3"; "10.20.30"; "" ];
  List.iter
    (fun text ->
      match Server_gap.parse_machine_path text with
      | Some (m, rest) -> line (esc text ^ " -> " ^ m ^ "|" ^ esc rest)
      | None -> line (esc text ^ " -> none"))
    [ "alpha:/etc/hosts"; "alpha:~/docs"; "alpha:~"; "alpha:relative"; "alpha:"; ": /x"; "wrk_abc:/x"; "ALPHA:/x"; "alpha:/x\000y"; "nocolon" ]

let case_machine_crud () =
  case "s1_machine_crud";
  let off = make_test_state () in
  line (resp_s (Server_gap.machine_list off));
  line (resp_s (Server_gap.machine_add off (req ~body:"{\"name\":\"alpha\"}" ())));
  line (resp_s (Server_gap.machine_remove off [ ("name", "alpha") ]));
  let state = make_test_state ~machines_enabled:true () in
  line (resp_s (Server_gap.machine_list state));
  line (resp_s (Server_gap.machine_add state (req ~body:"{\"name\":\"BAD\"}" ())));
  line (resp_s (Server_gap.machine_add state (req ~body:"{}" ())));
  let added = Server_gap.machine_add state (req ~body:"{\"name\":\"alpha\",\"reach\":[\"https://relay.example\"]}" ()) in
  (match Json.parse added.Http_server.body with
   | Ok j ->
       let data = Option.value (Json.find "data" j) ~default:Json.Null in
       let join = Option.value (Json.as_string (Option.value (Json.find "join" data) ~default:Json.Null)) ~default:"" in
       let expires = Option.value (Json.find "expires" data) ~default:Json.Null in
       line (Printf.sprintf "add status=%d %s expires-num=%s" added.Http_server.status (join_shape join)
               (bool_s (match expires with Json.Number _ -> true | _ -> false)));
       line ("add-data " ^ json_s (Json.Object [ ("name", Option.value (Json.find "name" data) ~default:Json.Null); ("reach", Option.value (Json.find "reach" data) ~default:Json.Null) ]))
   | Error _ -> line ("add " ^ resp_s added));
  line (resp_s (Server_gap.machine_list state));
  line (resp_s (Server_gap.machine_add state (req ~body:"{\"name\":\"alpha\"}" ())));
  let replaced = Server_gap.machine_add state (req ~body:"{\"name\":\"alpha\",\"replace\":true}" ()) in
  line ("replace status=" ^ string_of_int replaced.Http_server.status);
  line (resp_s (Server_gap.machine_remove state [ ("name", "alpha") ]));
  line (resp_s (Server_gap.machine_remove state [ ("name", "alpha") ]));
  line (resp_s (Server_gap.machine_list state));
  line (json_s (Server_gap.machine_info { Server_gap.name = "beta"; paired = true; online = false }));
  line (json_s (Server_gap.machine_info { Server_gap.name = "beta"; paired = true; online = true }));
  line (json_s (Server_gap.machine_info { Server_gap.name = "beta"; paired = false; online = false }))

let case_machine_update () =
  case "s1_machine_update";
  let state = make_test_state ~machines_enabled:true () in
  line (resp_s (Server_gap.machine_update state (req ~body:"{\"version\":\"01.2\"}" ()) [ ("name", "alpha") ]));
  line (resp_s (Server_gap.machine_update state (req ~body:"{}" ()) [ ("name", "ghost") ]));
  ignore (Server_gap.machine_add state (req ~body:"{\"name\":\"alpha\"}" ()));
  line (resp_s (Server_gap.machine_update state (req ~body:"{}" ()) [ ("name", "alpha") ]));
  register_test_connection state ~files:[] ~dirs:[] ~update_reply:None;
  line (resp_s (Server_gap.machine_update state (req ~body:"{\"version\":\"1.2.3\"}" ()) [ ("name", "alpha") ]));
  register_test_connection state ~files:[] ~dirs:[]
    ~update_reply:(Some (Json.Object [ ("ok", Json.Bool true); ("state", Json.String "installing"); ("runningProcesses", Json.Number "2") ]));
  line (resp_s (Server_gap.machine_update state (req ~body:"{}" ()) [ ("name", "alpha") ]));
  register_test_connection state ~files:[] ~dirs:[]
    ~update_reply:(Some (Json.Object [ ("ok", Json.Bool false); ("message", Json.String "refused") ]));
  line (resp_s (Server_gap.machine_update state (req ~body:"{\"mode\":\"force\"}" ()) [ ("name", "alpha") ]));
  register_test_connection state ~files:[] ~dirs:[]
    ~update_reply:(Some (Json.Object [ ("ok", Json.Bool true) ]));
  line (resp_s (Server_gap.machine_update state (req ~body:"{\"version\":\"2.0.0\"}" ()) [ ("name", "alpha") ]))

let case_machine_file () =
  case "s1_machine_file";
  let state = make_test_state ~machines_enabled:true ~password:(Some "secret") () in
  line (resp_s (Server_gap.machine_file_ticket state (req ~query:[ ("path", "bad path") ] ())));
  let ticket_resp = Server_gap.machine_file_ticket state (req ~query:[ ("path", "alpha:~/my file.txt") ] ()) in
  (match Json.parse ticket_resp.Http_server.body with
   | Ok j ->
       let data = Option.value (Json.find "data" j) ~default:Json.Null in
       let url = Option.value (Json.as_string (Option.value (Json.find "url" data) ~default:Json.Null)) ~default:"" in
       let has_ticket = String.length url > 0 && (try ignore (String.index url '&'); true with Not_found -> false) in
       line (Printf.sprintf "ticket status=%d has-ticket=%s url-prefix=%s" ticket_resp.Http_server.status (bool_s has_ticket)
               (esc (String.sub url 0 (min 60 (String.length url)))))
   | Error _ -> line ("ticket " ^ resp_s ticket_resp));
  let state2 = make_test_state ~machines_enabled:true () in
  line (resp_s (Server_gap.machine_file_ticket state2 (req ~query:[ ("path", "alpha:/x y") ] ())));
  (* file read/list with scripted connection *)
  register_test_connection state
    ~files:[ ("/home/tester/docs/readme.txt", "hello machine") ]
    ~dirs:[ ("/home/tester/docs", [ ("readme.txt", "file"); ("sub", "directory"); ("link", "symlink"); ("aaa.txt", "file") ]) ]
    ~update_reply:None;
  line (resp_s (Server_gap.machine_file state (req ~query:[ ("path", "alpha:~/docs") ] ()) ~list:true));
  line (resp_s (Server_gap.machine_file state (req ~query:[ ("path", "alpha:~/docs/readme.txt") ] ()) ~list:false));
  line (resp_s (Server_gap.machine_file state (req ~query:[ ("path", "alpha:/nope") ] ()) ~list:false));
  line (resp_s (Server_gap.machine_file state (req ~query:[ ("path", "ghost:/x") ] ()) ~list:true));
  line (resp_s (Server_gap.machine_file state (req ~query:[ ("path", "nonsense") ] ()) ~list:true));
  (* bad ticket precedes machine lookup *)
  line (resp_s (Server_gap.machine_file state (req ~query:[ ("path", "ghost:/x"); ("ticket", "bad") ] ()) ~list:false));
  (* error mapping *)
  line (resp_s (Server_gap.machine_file_error "alpha" "alpha:/x" "File" { Machine_link.kind = "wrong_kind"; message = "is a directory"; actual = None }));
  line (resp_s (Server_gap.machine_file_error "alpha" "alpha:/x" "File" { Machine_link.kind = "failed"; message = "EACCES: denied"; actual = None }));
  line (resp_s (Server_gap.machine_file_error "alpha" "alpha:/x" "Directory" { Machine_link.kind = "failed"; message = "io error"; actual = None }))

let case_shapes () =
  case "s1_shapes";
  let ref_ = Server_gap.unknown_error_ref () in
  line (Printf.sprintf "ref(len=%d,prefix=%s)" (String.length ref_) (String.sub ref_ 0 4));
  let uuid = Server_gap.random_uuid () in
  let var_ok =
    uuid.[19] = '8' || uuid.[19] = '9' || uuid.[19] = 'a' || uuid.[19] = 'b'
  in
  line
    (Printf.sprintf "uuid(len=%d,v=%c,var-ok=%b)" (String.length uuid)
       uuid.[14] var_ok)

(* ---------- S2 ---------- *)

let jparse text =
  match Json.parse text with Ok v -> v | Error _ -> Json.Null

let print_collection state name =
  line
    (Printf.sprintf "collection %s %s" name
       (mask_cred
          (Json.to_string (Json.Array !(Server_gap.collection state name)))))

let route_of operation =
  { Protocol.group = "g"; method_ = "GET"; operation; path = "/x";
    experimental = false }

let crud_call state operation params body wrap_kind =
  let wrap =
    if wrap_kind = 1 then
      fun v -> Server_gap.location_data_for state (req ()) v
    else fun v -> Server_gap.data v
  in
  match
    Server_gap.crud state (req ~method_:"POST" ~body ()) (route_of operation)
      params ~wrap
  with
  | Some response -> line (resp_s response)
  | None -> line "none"

let case_collections () =
  case "s2_collections";
  let state = make_test_state () in
  Server_gap.seed state "skill"
    [ jparse "{\"id\":\"s1\",\"name\":\"One\"}"; jparse "{\"name\":\"NoId\"}" ];
  print_collection state "skill";
  let show_find id =
    line
      (match Server_gap.find_item state "skill" id with
       | Some item -> "+" ^ Json.to_string item
       | None -> "-")
  in
  show_find "s1";
  show_find "nope";
  line (Server_gap.next_id state "artifact");
  line (Server_gap.next_id state "artifact");
  line (Json.to_string (Server_gap.with_id (jparse "{\"a\":1,\"id\":\"old\"}") "new"));
  line (Json.to_string (Server_gap.with_id (jparse "[1]") "new"));
  line
    (Json.to_string
       (Server_gap.merge (jparse "{\"b\":2,\"c\":3}") (jparse "{\"a\":1,\"b\":9}")));
  line (Json.to_string (Server_gap.merge (jparse "[1]") (jparse "{\"a\":1}")));
  line (Json.to_string (Server_gap.merge (jparse "{\"a\":1}") (jparse "[1]")));
  let show_int payload name =
    line
      (match Server_gap.int_field (jparse payload) name with
       | Some n -> string_of_int n
       | None -> "-")
  in
  show_int "{\"n\":3}" "n";
  show_int "{\"n\":3.5}" "n";
  show_int "{\"n\":\"3\"}" "n";
  show_int "{\"n\":1e2}" "n";
  show_int "{\"n\":-7}" "n";
  show_int "{}" "n";
  line
    (match Server_gap.time_field (jparse "{\"time\":{\"created\":42}}") "created" with
     | Some n -> string_of_int n
     | None -> "-");
  List.iter
    (fun id -> line (Printf.sprintf "%s %b" (esc id) (Server_gap.safe_id id)))
    [ ""; "."; ".."; "a/b"; "ok"; "a\x00b"; "a.b" ];
  line (Server_gap.secret_scope_key "global" (Some "p1"));
  line (Server_gap.secret_scope_key "project" (Some "p1"));
  line (Server_gap.secret_scope_key "project" None);
  List.iter
    (fun op -> line (Server_gap.strip_experimental op))
    [ "experimental.artifact.get"; "artifact.get"; "experimental." ];
  List.iter
    (fun op -> line (Server_gap.collection_name op))
    [ "permission.saved.list"; "permission.request.get"; "artifact.get";
      "nodot"; "experimental.artifact.get" ];
  line (opt_str (Server_gap.id_param [ ("name", "n"); ("id", "i") ]));
  line (opt_str (Server_gap.id_param [ ("artifactID", "a"); ("id", "i") ]));
  line (opt_str (Server_gap.id_param [ ("x", "1") ]));
  List.iter
    (fun op -> line (resp_s (Server_gap.not_found op "x1")))
    [ "artifact.get"; "automation.get"; "blob.get"; "project.get";
      "shell.get"; "pty.get"; "persistentPty.get"; "push.get"; "skill.get";
      "plugin.get"; "mcp.get"; "integration.get"; "permission.get";
      "form.get"; "weird.get"; "experimental.blob.get" ];
  Server_gap.set_policies state
    [ jparse "{\"action\":\"read\",\"resource\":\"/work/*\",\"effect\":\"allow\"}" ];
  line (opt_str (Server_gap.policy_effect state "read" "/work/x"));
  line (opt_str (Server_gap.policy_effect state "read" "/etc/x"))

let case_crud () =
  case "s2_crud";
  let state = make_test_state () in
  crud_call state "artifact.create" [] "{\"id\":\"a1\",\"title\":\"One\"}" 0;
  crud_call state "artifact.create" [] "{\"title\":\"Two\"}" 0;
  crud_call state "artifact.create" [] "{\"title\":\"Three\"}" 0;
  crud_call state "artifact.list" [] "" 0;
  crud_call state "artifact.get" [ ("artifactID", "a1") ] "" 0;
  crud_call state "artifact.get" [ ("artifactID", "ghost") ] "" 0;
  crud_call state "artifact.get" [] "" 0;
  crud_call state "artifact.update" [ ("artifactID", "a1") ]
    "{\"title\":\"One v2\",\"extra\":true}" 0;
  crud_call state "artifact.update" [ ("artifactID", "ghost") ] "{}" 0;
  crud_call state "artifact.update" [] "{bad" 0;
  crud_call state "artifact.update" [] "{}" 0;
  crud_call state "artifact.remove" [ ("artifactID", "a1") ] "" 0;
  crud_call state "artifact.remove" [ ("artifactID", "a1") ] "" 0;
  crud_call state "artifact.list" [] "" 1;
  crud_call state "artifact.providers" [] "" 0;
  crud_call state "artifact.frobnicate" [] "" 0;
  crud_call state "artifact.create" [] "{bad" 0;
  Server_gap.seed state "skill"
    [ jparse "{\"id\":\"keep\",\"name\":\"Keep\"}";
      jparse "{\"id\":\"drop\",\"name\":\"Drop\"}";
      jparse "{\"name\":\"NoId\"}" ];
  Server_gap.set_policies state
    [ jparse "{\"action\":\"skill.use\",\"resource\":\"drop\",\"effect\":\"deny\"}";
      jparse "{\"action\":\"integration.connect\",\"resource\":\"hide\",\"effect\":\"deny\"}" ];
  crud_call state "skill.list" [] "" 0;
  Server_gap.seed state "integration"
    [ jparse "{\"id\":\"show\",\"name\":\"Show\"}";
      jparse "{\"id\":\"hide\",\"name\":\"Hide\"}";
      jparse "{\"id\":\"hide\",\"name\":\"McpHide\",\"metadata\":{\"source\":\"mcp\"}}";
      jparse "{\"name\":\"NoId\"}" ];
  crud_call state "integration.list" [] "" 0;
  Server_gap.set_skill_provider state (fun directory ->
      if directory = "/other" then
        [ jparse "{\"id\":\"fed\",\"name\":\"Fed\"}" ]
      else []);
  (match
     Server_gap.crud state
       (req ~method_:"POST"
          ~query:[ ("location[directory]", "/other") ] ())
       (route_of "skill.list") [] ~wrap:(fun v -> Server_gap.data v)
   with
   | Some response -> line (resp_s response)
   | None -> line "none")

let show_rows db columns rest =
  match Sqlite_store.query db columns rest with
  | Error e -> line ("error " ^ Sqlite_store.error_to_string e)
  | Ok rows ->
      List.iter
        (fun row ->
          line
            (String.concat "|"
               (List.map (function Some v -> esc v | None -> "NULL") row)))
        rows

let case_sql () =
  case "s2_sql";
  let db = Sqlite_store.make ~path:"test.db" () in
  let exec script =
    match Sqlite_store.exec db script with
    | Ok _ -> line "ok"
    | Error e -> line ("error " ^ Sqlite_store.error_to_string e)
  in
  exec "INSERT INTO t (id, name, n) VALUES (CAST(x'61' AS TEXT), CAST(x'6262' AS TEXT), 5);";
  exec "INSERT OR REPLACE INTO t (id, name, n) VALUES (CAST(x'61' AS TEXT), CAST(x'6363' AS TEXT), 9);";
  exec "INSERT INTO t (id, name, n) VALUES (CAST(x'62' AS TEXT), NULL, 3);";
  exec "INSERT INTO t (id, name, n) VALUES (CAST(x'63' AS TEXT), CAST(x'6464' AS TEXT), 12);";
  show_rows db [ "id"; "name"; "n" ] "FROM t ORDER BY n DESC, id ASC";
  show_rows db [ "id"; "n" ] "FROM t WHERE n >= 5 AND name IS NOT NULL ORDER BY id ASC";
  show_rows db [ "count(*)" ] "FROM t";
  show_rows db [ "1" ] "FROM t WHERE id = CAST(x'62' AS TEXT) LIMIT 1";
  exec "UPDATE t SET n = 7 WHERE id = CAST(x'62' AS TEXT);";
  show_rows db [ "id"; "n" ] "FROM t WHERE id = CAST(x'62' AS TEXT)";
  exec "DELETE FROM t WHERE n < 8;";
  show_rows db [ "id" ] "FROM t ORDER BY id ASC";
  exec "INSERT INTO env_secret (id, name, scope, scope_key, project_id, value, time_created, time_updated) VALUES (CAST(x'7331' AS TEXT), CAST(x'6e' AS TEXT), CAST(x'67' AS TEXT), CAST(x'67' AS TEXT), NULL, CAST(x'76' AS TEXT), 1, 1) ON CONFLICT(scope_key, name) DO UPDATE SET id = excluded.id, value = excluded.value;";
  exec "INSERT INTO env_secret (id, name, scope, scope_key, project_id, value, time_created, time_updated) VALUES (CAST(x'7332' AS TEXT), CAST(x'6e' AS TEXT), CAST(x'67' AS TEXT), CAST(x'67' AS TEXT), NULL, CAST(x'77' AS TEXT), 2, 2) ON CONFLICT(scope_key, name) DO UPDATE SET id = excluded.id, value = excluded.value;";
  show_rows db [ "count(*)" ] "FROM env_secret";
  exec "INSERT INTO env_secret (id, name, scope, scope_key, project_id, value, time_created, time_updated) VALUES (CAST(x'7331' AS TEXT), CAST(x'6e' AS TEXT), CAST(x'67' AS TEXT), CAST(x'67' AS TEXT), NULL, CAST(x'7a' AS TEXT), 3, 3) ON CONFLICT(scope_key, name) DO UPDATE SET id = excluded.id, value = excluded.value;";
  show_rows db [ "id"; "value" ] "FROM env_secret ORDER BY id ASC"

let fresh_db_state () =
  let state = make_test_state () in
  let db = Sqlite_store.make ~path:"test.db" () in
  Server_gap.attach_db state db;
  (state, db)

let restart db =
  let state = make_test_state () in
  Server_gap.attach_db state db;
  state

let case_persist_artifact () =
  case "s2_persist_artifact";
  let state, db = fresh_db_state () in
  Server_gap.persist_artifact state
    (jparse
       "{\"info\":{\"id\":\"art1\",\"sessionID\":\"ses1\",\"provider\":\"cloud\",\"title\":\"T1\",\"entry\":\"index.html\",\"url\":\"https://x\",\"visibility\":\"public\",\"time\":{\"created\":100,\"updated\":200}},\"files\":{\"a.txt\":\"hello\",\"sub/b.txt\":\"deep\",\"../evil\":\"no\",\"x//y\":\"no\",\"num\":5},\"destination\":\"dest1\",\"receipt\":{\"ok\":true}}");
  Server_gap.persist_artifact state
    (jparse
       "{\"id\":\"art2\",\"title\":\"T2\",\"projectID\":\"p9\",\"directory\":\"/other\",\"time\":{\"created\":50,\"updated\":300}}");
  Server_gap.persist_artifact state (jparse "{\"title\":\"noid\"}");
  let state2 = restart db in
  print_collection state2 "artifact";
  Server_gap.delete_artifact state2 "art2";
  let state3 = restart db in
  print_collection state3 "artifact";
  let nodb = make_test_state () in
  Server_gap.persist_artifact nodb (jparse "{\"id\":\"x\"}");
  print_collection nodb "artifact";
  Server_gap.persist_artifact state3
    (jparse "{\"id\":\"art3\",\"title\":\"T3\"}");
  let state4 = restart db in
  (match Server_gap.find_item state4 "artifact" "art3" with
   | Some item -> (
       match Server_gap.time_field
               (match Json.find "info" item with
                | Some info -> info
                | None -> item)
               "created"
       with
       | Some created ->
           let updated =
             Server_gap.time_field
               (match Json.find "info" item with
                | Some info -> info
                | None -> item)
               "updated"
           in
           line
             (Printf.sprintf "art3 created>0=%b created=updated=%b"
                (created > 0) (updated = Some created))
       | None -> line "art3 no-time")
   | None -> line "art3 missing")

let case_persist_automation () =
  case "s2_persist_automation";
  let state, db = fresh_db_state () in
  Server_gap.persist_automation state
    (jparse
       "{\"id\":\"auto1\",\"name\":\"Nightly\",\"sessionID\":\"ses1\",\"trigger\":{\"kind\":\"cron\",\"expr\":\"0 0 * * *\"},\"tz\":\"Asia/Shanghai\",\"action\":{\"kind\":\"prompt\",\"text\":\"hi\"},\"status\":\"paused\",\"nextDueAt\":1000,\"expiresAt\":2000,\"runCount\":5,\"failures\":3,\"lastRunAt\":900,\"lastMessageID\":\"m1\",\"lastOutcome\":\"ok\",\"lastOutput\":\"done\",\"timeout\":\"5m\",\"retryAt\":1100,\"state\":{\"step\":1},\"eventPosition\":{\"seq\":7},\"time\":{\"created\":100,\"updated\":200}}");
  Server_gap.persist_automation state
    (jparse "{\"id\":\"auto2\",\"name\":\"Min\",\"time\":{\"created\":50,\"updated\":60}}");
  let state2 = restart db in
  print_collection state2 "automation";
  Server_gap.delete_automation state2 "auto1";
  let state3 = restart db in
  print_collection state3 "automation"

let show_result label = function
  | Ok () -> line (label ^ " ok")
  | Error message -> line (label ^ " error " ^ message)

let case_secret () =
  case "s2_secret";
  let state, db = fresh_db_state () in
  show_result "persist-global"
    (Server_gap.persist_secret state
       (jparse
          "{\"id\":\"sec1\",\"name\":\"API_KEY\",\"scope\":\"global\",\"value\":\"v1\",\"timeCreated\":10,\"timeUpdated\":20}"));
  show_result "persist-project"
    (Server_gap.persist_secret state
       (jparse
          "{\"id\":\"sec2\",\"name\":\"TOKEN\",\"scope\":\"project\",\"projectID\":\"p1\",\"value\":\"v2\",\"timeCreated\":11,\"timeUpdated\":21}"));
  show_rows db [ "count(*)" ] "FROM project";
  show_result "persist-upsert"
    (Server_gap.persist_secret state
       (jparse
          "{\"id\":\"sec1\",\"name\":\"API_KEY\",\"scope\":\"global\",\"value\":\"v1b\",\"timeCreated\":10,\"timeUpdated\":30}"));
  show_result "persist-same-name"
    (Server_gap.persist_secret state
       (jparse
          "{\"id\":\"sec9\",\"name\":\"API_KEY\",\"scope\":\"global\",\"value\":\"v9\",\"timeCreated\":12,\"timeUpdated\":22}"));
  show_result "persist-incomplete"
    (Server_gap.persist_secret state (jparse "{\"id\":\"x\",\"name\":\"N\"}"));
  let state2 = restart db in
  print_collection state2 "secret";
  show_result "delete-project"
    (Server_gap.delete_secret state2 ~name:(Some "TOKEN") ~scope:(Some "project")
       ~project_id:(Some "p1"));
  show_result "delete-none"
    (Server_gap.delete_secret state2 ~name:None ~scope:(Some "global")
       ~project_id:None);
  let state3 = restart db in
  print_collection state3 "secret"

let case_credential () =
  case "s2_credential";
  let state = make_test_state () in
  show_result "local-key"
    (Server_gap.store_connect_credential state ~integration_id:"openai"
       ~label:(Some "main")
       (Credential.Key { key = "sk-1"; metadata = None }));
  show_result "local-key2"
    (Server_gap.store_connect_credential state ~integration_id:"openai"
       ~label:None
       (Credential.Key
          { key = "sk-2";
            metadata = Some [ ("region", Json.String "eu") ] }));
  show_result "local-ext"
    (Server_gap.store_connect_credential state ~integration_id:"github"
       ~label:None
       (Credential.External { method_id = "gh-cli"; metadata = None }));
  print_collection state "credential";
  let state2, db = fresh_db_state () in
  show_result "db-oauth"
    (Server_gap.store_connect_credential state2 ~integration_id:"anthropic"
       ~label:(Some "work")
       (Credential.OAuth
          { method_id = "oauth-1"; refresh = "r1"; access = "a1";
            expires = 9999; metadata = None }));
  show_result "db-key"
    (Server_gap.store_connect_credential state2 ~integration_id:"anthropic"
       ~label:None (Credential.Key { key = "sk-a"; metadata = None }));
  print_collection state2 "credential";
  ignore
    (Sqlite_store.exec db
       "INSERT INTO credential (id, integration_id, label, active, value) VALUES (CAST(x'626164' AS TEXT), CAST(x'78' AS TEXT), CAST(x'62' AS TEXT), 0, CAST(x'7b7d' AS TEXT));");
  let state3 = restart db in
  print_collection state3 "credential"

let device id name =
  { Server_gap.id; name; platform = "ios";
    callback_url = "https://cb/" ^ id; phone_key = "pk-" ^ id;
    server_key = "sk-" ^ id; secret = "sec-" ^ id; expires_at = 5000;
    default_level = "all"; paused = false;
    sessions = [ ("s1", Json.Object [ ("level", Json.String "all") ]) ];
    created = 100; updated = 200 }

let print_push state =
  line ("settings " ^ Json.to_string state.Server_gap.push_settings);
  let devices =
    Hashtbl.fold (fun _ d acc -> d :: acc) state.Server_gap.push_devices []
    |> List.sort (fun a b -> String.compare a.Server_gap.id b.Server_gap.id)
  in
  List.iter
    (fun d ->
      line ("device " ^ Json.to_string (Server_gap.push_device_stored_json d)))
    devices;
  let bells =
    Hashtbl.fold (fun k v acc -> (k, v) :: acc) state.Server_gap.push_session_bells []
    |> List.sort compare
  in
  List.iter (fun (k, v) -> line ("bell " ^ k ^ " " ^ Json.to_string v)) bells

let case_push () =
  case "s2_push";
  let state, db = fresh_db_state () in
  state.Server_gap.push_settings <-
    Json.Object [ ("paused", Json.Bool true); ("level", Json.String "x") ];
  Hashtbl.replace state.Server_gap.push_devices "d1" (device "d1" "Phone");
  Hashtbl.replace state.Server_gap.push_devices "d2" (device "d2" "Tablet");
  Hashtbl.replace state.Server_gap.push_session_bells "s1"
    (Json.Object [ ("level", Json.String "all") ]);
  Hashtbl.replace state.Server_gap.push_session_bells "s2"
    (Json.Object [ ("level", Json.String "none") ]);
  Server_gap.persist_push state;
  let state2 = restart db in
  print_push state2;
  Hashtbl.remove state2.Server_gap.push_devices "d2";
  Hashtbl.remove state2.Server_gap.push_session_bells "s2";
  Server_gap.persist_push state2;
  Kv.set db "push:device:bad"
    (Json.Object [ ("id", Json.String "bad"); ("name", Json.String "Bad") ]);
  let state3 = restart db in
  print_push state3


let () =
  case_envelopes ();
  case_errors ();
  case_parse_body ();
  case_events ();
  case_auth ();
  case_policy ();
  case_pair ();
  case_machine_names ();
  case_machine_crud ();
  case_machine_update ();
  case_machine_file ();
  case_shapes ();
  case_collections ();
  case_crud ();
  case_sql ();
  case_persist_artifact ();
  case_persist_automation ();
  case_secret ();
  case_credential ();
  case_push ()
