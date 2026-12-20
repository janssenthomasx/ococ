(* Oracle for the machine SLA port: drives the real
   lib/machine.ml (oracle_src copy) with the same cases as
   machine_harness.sla and prints identical canonical lines.
   Runs with TZ=UTC0 so Unix.localtime in format_expiry matches
   the harness's injected hour/minute parts. *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let line label value = Printf.printf "%s=%s\n" label value

let opt_str = function Some s -> "some(" ^ esc s ^ ")" | None -> "none"

let opt_int = function
  | Some n -> "some(" ^ string_of_int n ^ ")"
  | None -> "none"

let refusal = function
  | Machine.Protocol_mismatch { worker; server } ->
      Printf.sprintf "pm(%d,%d)" worker server
  | Machine.Protocol_error -> "pe"

let connection (c : Machine.connection) =
  let rtt =
    match c.rtt with
    | Some f -> "some(" ^ Int64.to_string (Int64.bits_of_float f) ^ ")"
    | None -> "none"
  in
  Printf.sprintf "conn(%s,%s,%s)" (esc c.kind) (opt_str c.route_path) rtt

let status = function
  | Machine.Unpaired -> "unpaired"
  | Machine.Offline -> "offline"
  | Machine.Online { os; arch; version; connection = conn } ->
      let conn = match conn with Some c -> connection c | None -> "none" in
      Printf.sprintf "online(%s,%s,%s,%s)" (esc os) (esc arch)
        (opt_str version) conn
  | Machine.Incompatible r -> "incompatible(" ^ refusal r ^ ")"

let info (i : Machine.info) =
  Printf.sprintf "info(%s,%s)" (esc i.id) (status i.status)

let reach = function
  | Machine.Url u -> "url(" ^ esc u ^ ")"
  | Machine.Iroh -> "iroh"

let reach_list rs = "[" ^ String.concat ";" (List.map reach rs) ^ "]"

let invite (inv : Machine.invite) =
  let reach =
    match inv.reach with
    | Some rs -> "some(" ^ reach_list rs ^ ")"
    | None -> "none"
  in
  Printf.sprintf "invite(%s,%s,%d,%s)" (esc inv.name) (esc inv.join)
    inv.expires reach

let upd (u : Machine.update_result) =
  Printf.sprintf "upd(%s,%s,%s,%s,%s)" (esc u.machine) (esc u.version)
    (esc u.state) (opt_int u.running_processes) (opt_int u.active_forwards)

let err (e : Machine.api_error) =
  Printf.sprintf "err(%s,%s,%s,%s,%s)" (esc e.tag) (esc e.message)
    (opt_str e.kind) (opt_str e.resource) (opt_str e.machine)

let ds label text =
  match Json.parse text with
  | Ok json -> (
      match Machine.decode_status json with
      | Some s -> line label (status s)
      | None -> line label "none")
  | Error _ -> line label "parse-none"

let decode_status () =
  ds "ds-unpaired" {|{"type":"unpaired"}|};
  ds "ds-offline" {|{"type":"offline"}|};
  ds "ds-online-full"
    {|{"type":"online","os":"linux","arch":"x64","version":"1.2.3","connection":{"type":"iroh","route":{"path":"/relay","rtt":12.5}}}|};
  ds "ds-online-min" {|{"type":"online"}|};
  ds "ds-online-direct"
    {|{"type":"online","os":"darwin","arch":"arm64","connection":{"type":"direct"}}|};
  ds "ds-online-route-nortt"
    {|{"type":"online","os":"linux","arch":"x64","connection":{"type":"iroh","route":{"path":"/r"}}}|};
  ds "ds-online-rtt-str"
    {|{"type":"online","connection":{"type":"iroh","route":{"rtt":"fast"}}}|};
  ds "ds-online-rtt-01"
    {|{"type":"online","connection":{"type":"iroh","route":{"rtt":0.1}}}|};
  ds "ds-online-rtt-exp"
    {|{"type":"online","connection":{"type":"iroh","route":{"rtt":1e2}}}|};
  ds "ds-online-conn-bad" {|{"type":"online","connection":{"route":{}}}|};
  ds "ds-online-conn-num" {|{"type":"online","connection":42}|};
  ds "ds-inc-mismatch"
    {|{"type":"incompatible","reason":{"type":"protocol-mismatch","worker":3,"server":5}}|};
  ds "ds-inc-mismatch-def"
    {|{"type":"incompatible","reason":{"type":"protocol-mismatch"}}|};
  ds "ds-inc-mismatch-float"
    {|{"type":"incompatible","reason":{"type":"protocol-mismatch","worker":3.0,"server":5.5}}|};
  ds "ds-inc-error"
    {|{"type":"incompatible","reason":{"type":"protocol-error"}}|};
  ds "ds-inc-badreason" {|{"type":"incompatible","reason":{"type":"other"}}|};
  ds "ds-inc-noreason" {|{"type":"incompatible"}|};
  ds "ds-unknown" {|{"type":"sleeping"}|};
  ds "ds-notype" {|{}|};
  ds "ds-typenum" {|{"type":7}|};
  ds "ds-array" {|[1,2]|};
  ds "ds-null" {|null|};
  ds "ds-badjson" {|{|}

let di label text =
  match Json.parse text with
  | Ok json -> (
      match Machine.decode_info json with
      | Some v -> line label (info v)
      | None -> line label "none")
  | Error _ -> line label "parse-none"

let decode_info () =
  di "di-ok" {|{"id":"alpha","status":{"type":"offline"}}|};
  di "di-noid" {|{"status":{"type":"offline"}}|};
  di "di-nostatus" {|{"id":"alpha"}|};
  di "di-badstatus" {|{"id":"alpha","status":{"type":"x"}}|};
  di "di-idnum" {|{"id":9,"status":{"type":"offline"}}|}

let dinv label text =
  match Json.parse text with
  | Ok json -> (
      match Machine.decode_invite json with
      | Some v -> line label (invite v)
      | None -> line label "none")
  | Error _ -> line label "parse-none"

let decode_invite () =
  dinv "dinv-full"
    {|{"name":"alpha","join":"join-abc","expires":1893456000000,"reach":[{"type":"url","url":"https://h:1"},{"type":"iroh"},{"type":"bogus"},{"type":"url"}]}|};
  dinv "dinv-reach-nonarray" {|{"name":"a","join":"j","expires":5,"reach":"x"}|};
  dinv "dinv-reach-missing" {|{"name":"a","join":"j","expires":5}|};
  dinv "dinv-reach-empty" {|{"name":"a","join":"j","expires":5,"reach":[]}|};
  dinv "dinv-nojoin" {|{"name":"a","expires":5}|};
  dinv "dinv-exp-float" {|{"name":"a","join":"j","expires":1.5}|};
  dinv "dinv-exp-exp" {|{"name":"a","join":"j","expires":1e3}|};
  dinv "dinv-exp-str" {|{"name":"a","join":"j","expires":"5"}|};
  dinv "dinv-exp-big" {|{"name":"a","join":"j","expires":9007199254740993}|}

let dup label text =
  match Json.parse text with
  | Ok json -> (
      match Machine.decode_update_result json with
      | Some v -> line label (upd v)
      | None -> line label "none")
  | Error _ -> line label "parse-none"

let decode_update () =
  dup "dup-full"
    {|{"machine":"alpha","version":"2.0","state":"draining","runningProcesses":3,"activeForwards":1}|};
  dup "dup-min" {|{"machine":"alpha","version":"2.0","state":"restarting"}|};
  dup "dup-nostate" {|{"machine":"alpha","version":"2.0"}|};
  dup "dup-rp-float"
    {|{"machine":"a","version":"v","state":"s","runningProcesses":2.5,"activeForwards":"x"}|}

let de label status body = line label (err (Machine.decode_error status body))

let decode_error () =
  de "de-tagged" 404
    {|{"_tag":"MachineNotFoundError","message":"gone","machine":"alpha"}|};
  de "de-tagged-nomsg" 500 {|{"_tag":"BoomError"}|};
  de "de-tagged-msgnum" 500 {|{"_tag":"BoomError","message":3}|};
  de "de-tagged-full" 409
    {|{"_tag":"ConflictError","message":"c","kind":"k","resource":"r","machine":"m"}|};
  de "de-untagged" 400 {|{"message":"plain bad"}|};
  de "de-untagged-nomsg" 400 {|{}|};
  de "de-array" 502 {|[1]|};
  de "de-notjson" 502 "not json";
  de "de-empty" 503 "";
  de "de-truncated" 500 {|{"_tag":"X"|}

let online os arch version connection : Machine.status =
  Machine.Online { os; arch; version; connection }

let conn kind route_path rtt : Machine.connection = { kind; route_path; rtt }

let fd label st =
  match Machine.format_details st with
  | Some s -> line label (esc s)
  | None -> line label "none"

let format_details () =
  fd "fd-iroh-full"
    (online "linux" "x64" (Some "1.2.3")
       (Some (conn "iroh" (Some "/relay") (Some 12.5))));
  fd "fd-iroh-rtt124"
    (online "linux" "x64" None (Some (conn "iroh" None (Some 12.4))));
  fd "fd-iroh-rtt05"
    (online "linux" "x64" None (Some (conn "iroh" (Some "/r") (Some 0.5))));
  fd "fd-iroh-nortt"
    (online "linux" "x64" (Some "9") (Some (conn "iroh" (Some "/r") None)));
  fd "fd-direct"
    (online "darwin" "arm64" (Some "1.0")
       (Some (conn "direct" (Some "/ignored") (Some 99.9))));
  fd "fd-noconn" (online "win32" "x64" None None);
  fd "fd-empty-os" (online "" "" None None);
  fd "fd-inc-err" (Machine.Incompatible Machine.Protocol_error);
  fd "fd-inc-old"
    (Machine.Incompatible
       (Machine.Protocol_mismatch { worker = 3; server = 5 }));
  fd "fd-inc-new"
    (Machine.Incompatible
       (Machine.Protocol_mismatch { worker = 7; server = 5 }));
  fd "fd-inc-eq"
    (Machine.Incompatible
       (Machine.Protocol_mismatch { worker = 5; server = 5 }));
  fd "fd-unpaired" Machine.Unpaired;
  fd "fd-offline" Machine.Offline

let format_list () =
  line "fl-empty" (esc (Machine.format_list []));
  line "fl-one"
    (esc (Machine.format_list [ { Machine.id = "solo"; status = Offline } ]));
  line "fl-mixed"
    (esc
       (Machine.format_list
          [
            { Machine.id = "a"; status = online "linux" "x64" (Some "1.0") None };
            { Machine.id = "longer-name"; status = Unpaired };
            {
              Machine.id = "mid";
              status = Incompatible Machine.Protocol_error;
            };
            { Machine.id = "b"; status = Offline };
          ]))

let format_expiry () =
  line "fe-now"
    (esc (Machine.format_expiry ~expires:1893456000000 ~now:1893456000000));
  line "fe-past"
    (esc (Machine.format_expiry ~expires:1893456000000 ~now:1893456100000));
  line "fe-29s"
    (esc (Machine.format_expiry ~expires:1893456029000 ~now:1893456000000));
  line "fe-30s"
    (esc (Machine.format_expiry ~expires:1893456030000 ~now:1893456000000));
  line "fe-90s"
    (esc (Machine.format_expiry ~expires:1893456090000 ~now:1893456000000));
  line "fe-60m"
    (esc (Machine.format_expiry ~expires:1893459600000 ~now:1893456000000));
  line "fe-905"
    (esc (Machine.format_expiry ~expires:1893491100000 ~now:1893456000000))

let url_hostname () =
  line "uh-1" (esc (Machine.url_hostname "https://example.com:8443/x"));
  line "uh-2" (esc (Machine.url_hostname "http://user:pass@host/"));
  line "uh-3" (esc (Machine.url_hostname "http://[::1]:8080/"));
  line "uh-4" (esc (Machine.url_hostname "http://[::1/"));
  line "uh-5" (esc (Machine.url_hostname "example.com"));
  line "uh-6" (esc (Machine.url_hostname "http://"));
  line "uh-7" (esc (Machine.url_hostname "http://a@b@c:1/"));
  line "uh-8" (esc (Machine.url_hostname "ftp://h"));
  line "uh-9" (esc (Machine.url_hostname "http://h:80:90"));
  line "uh-10" (esc (Machine.url_hostname ""));
  line "uh-11" (esc (Machine.url_hostname "http://h?q=1"));
  line "uh-12" (esc (Machine.url_hostname "http://h#f"))

let format_add () =
  line "fa-notty"
    (esc
       (Machine.format_add ~name:"alpha" ~join:"join-xyz"
          ~expires:1893456030000 ~reach:[] ~tty:false ~now:1893456000000));
  line "fa-empty"
    (esc
       (Machine.format_add ~name:"alpha" ~join:"join-xyz"
          ~expires:1893456030000 ~reach:[] ~tty:true ~now:1893456000000));
  line "fa-iroh"
    (esc
       (Machine.format_add ~name:"beta" ~join:"join-1"
          ~expires:1893456090000
          ~reach:[ Machine.Url "http://127.0.0.1:4096"; Machine.Iroh ]
          ~tty:true ~now:1893456000000));
  line "fa-remote"
    (esc
       (Machine.format_add ~name:"gamma" ~join:"join-2"
          ~expires:1893456030000 ~reach:[ Machine.Url "https://example.com" ]
          ~tty:true ~now:1893456000000));
  line "fa-local"
    (esc
       (Machine.format_add ~name:"delta" ~join:"join-3"
          ~expires:1893456030000
          ~reach:
            [
              Machine.Url "http://localhost:4096";
              Machine.Url "http://[::1]:4096";
            ]
          ~tty:true ~now:1893456000000))

let mkerr tag message kind resource machine : Machine.api_error =
  { tag; message; kind; resource; machine }

let format_error () =
  line "fer-forbidden"
    (esc (Machine.format_error (mkerr "ForbiddenError" "no" None None None)));
  line "fer-invname"
    (esc
       (Machine.format_error ~name:"Bad Name"
          (mkerr "InvalidRequestError" "x" (Some "invalid_name") None None)));
  line "fer-invname-noname"
    (esc
       (Machine.format_error
          (mkerr "InvalidRequestError" "x" (Some "invalid_name") None None)));
  line "fer-invname-quote"
    (esc
       (Machine.format_error ~name:"a\"b\\c"
          (mkerr "InvalidRequestError" "x" (Some "invalid_name") None None)));
  line "fer-invname-ctrl"
    (esc
       (Machine.format_error ~name:"a\tb"
          (mkerr "InvalidRequestError" "x" (Some "invalid_name") None None)));
  line "fer-notfound-name"
    (esc
       (Machine.format_error ~name:"alpha"
          (mkerr "MachineNotFoundError" "x" None None (Some "beta"))));
  line "fer-notfound-mach"
    (esc
       (Machine.format_error
          (mkerr "MachineNotFoundError" "x" None None (Some "beta"))));
  line "fer-notfound-none"
    (esc (Machine.format_error (mkerr "MachineNotFoundError" "x" None None None)));
  line "fer-conflict-name"
    (esc
       (Machine.format_error ~name:"alpha"
          (mkerr "ConflictError" "x" None (Some "res") None)));
  line "fer-conflict-res"
    (esc
       (Machine.format_error (mkerr "ConflictError" "x" None (Some "res") None)));
  line "fer-conflict-none"
    (esc (Machine.format_error (mkerr "ConflictError" "x" None None None)));
  line "fer-other"
    (esc (Machine.format_error (mkerr "WeirdError" "weird msg" None None None)));
  line "fer-invother"
    (esc
       (Machine.format_error
          (mkerr "InvalidRequestError" "other kind msg" (Some "other") None
             None)))

let format_update () =
  let u state rp af : Machine.update_result =
    {
      machine = "alpha";
      version = "2.0";
      state;
      running_processes = rp;
      active_forwards = af;
    }
  in
  line "fu-uptodate" (esc (Machine.format_update (u "up-to-date" None None)));
  line "fu-downloading" (esc (Machine.format_update (u "downloading" None None)));
  line "fu-draining-00" (esc (Machine.format_update (u "draining" None None)));
  line "fu-draining-11"
    (esc (Machine.format_update (u "draining" (Some 1) (Some 1))));
  line "fu-draining-23"
    (esc (Machine.format_update (u "draining" (Some 2) (Some 3))));
  line "fu-restarting" (esc (Machine.format_update (u "restarting" None None)));
  line "fu-unknown" (esc (Machine.format_update (u "queued" None None)));
  line "fue-conflict"
    (esc
       (Machine.format_update_error ~name:"alpha"
          (mkerr "ConflictError" "conflict msg" None None None)));
  line "fue-unavail"
    (esc
       (Machine.format_update_error
          (mkerr "ServiceUnavailableError" "down msg" None None None)));
  line "fue-invver"
    (esc
       (Machine.format_update_error
          (mkerr "InvalidRequestError" "bad version" (Some "invalid_version")
             None None)));
  line "fue-invname"
    (esc
       (Machine.format_update_error ~name:"Bad"
          (mkerr "InvalidRequestError" "x" (Some "invalid_name") None None)));
  line "fue-notfound"
    (esc
       (Machine.format_update_error ~name:"alpha"
          (mkerr "MachineNotFoundError" "x" None None None)))

let machine_reach () =
  line "mr-mixed"
    (reach_list
       (Machine.machine_reach
          [
            "http://127.0.0.1:4096";
            "https://example.com";
            "http://localhost:4096";
            "https://example.com";
            "not a url";
            "http://[::1]:4096";
            "HTTPS://upper.example";
            "http://user@host:8080/path";
            "http://";
            "http://sub.localhost:1";
          ]));
  line "mr-empty" (reach_list (Machine.machine_reach []));
  line "mr-127" (reach_list (Machine.machine_reach [ "http://127.0.0.2:1" ]))

let percent_encode () =
  line "pe-plain" (esc (Machine.percent_encode "alpha-1_x.y~z"));
  line "pe-space" (esc (Machine.percent_encode "a b"));
  line "pe-slash" (esc (Machine.percent_encode "a/b?c=d&e"));
  line "pe-pct" (esc (Machine.percent_encode "100%"));
  line "pe-plus" (esc (Machine.percent_encode "a+b"));
  line "pe-utf8" (esc (Machine.percent_encode "café"));
  line "pe-empty" (esc (Machine.percent_encode ""));
  line "pe-ctrl" (esc (Machine.percent_encode "a\tb"))

let sr label raw =
  (* Upstream bug in lib/machine.ml split_response: the inner
     find_header_end closes over the outer [raw], so [go body]
     re-finds the same (index, sep) and applies it to the
     shrinking body until String.sub raises Invalid_argument
     (Stack_overflow on very large inputs) whenever the first
     head is 1xx or a CONNECT 200. Catch it and emit a
     canonical marker; the SLA harness emits the same marker
     for the same input class. oracle_src/machine.ml is
     verbatim and stays untouched. *)
  match
    (try Some (Machine.split_response raw)
     with Stack_overflow | Invalid_argument _ -> None)
  with
  | Some (Some (code, body)) ->
      line label (Printf.sprintf "ok(%d,%s)" code (esc body))
  | Some None -> line label "none"
  | None -> line label "upstream-crash"

let split_response () =
  sr "sr-simple" "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\n\r\n{\"a\":1}";
  sr "sr-lf" "HTTP/1.1 404 Not Found\nX: y\n\nbody";
  sr "sr-100" "HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 200 OK\r\n\r\nok";
  sr "sr-101" "HTTP/1.1 101 Switching\r\n\r\nHTTP/1.1 204 No Content\r\n\r\n";
  sr "sr-connect"
    "HTTP/1.1 200 Connection established\r\n\r\nHTTP/1.1 200 OK\r\n\r\nreal";
  sr "sr-connect-case"
    "HTTP/1.1 200 CONNECTION ESTABLISHED\r\nProxy: x\r\n\r\nHTTP/1.1 201 Created\r\n\r\nmade";
  sr "sr-200-plain" "HTTP/1.1 200 OK\r\n\r\nplain";
  sr "sr-garbage" "garbage\r\n\r\nx";
  sr "sr-onetoken" "HTTP/1.1\r\n\r\nx";
  sr "sr-badcode" "HTTP/1.1 20x OK\r\n\r\nx";
  sr "sr-hexcode" "HTTP/1.1 0x10 Weird\r\n\r\nx";
  sr "sr-uscode" "HTTP/1.1 2_00 OK\r\n\r\nx";
  sr "sr-nocode-end" "HTTP/1.1 200 OK";
  sr "sr-empty" "";
  sr "sr-body-sep" "HTTP/1.1 200 OK\r\n\r\na\r\n\r\nb";
  sr "sr-doublespace" "HTTP/1.1  200 OK\r\n\r\nx";
  sr "sr-leading-blank" "\r\nHTTP/1.1 200 OK\r\n\r\nx";
  sr "sr-negcode" "HTTP/1.1 -5 Weird\r\n\r\nx";
  sr "sr-bigcode" "HTTP/1.1 999 Weird\r\n\r\nx"

(* Scripted client: same seam contract as the SLA side. *)
type outcome = (int * string, Machine.api_error) result

let script : outcome list ref = ref []

let requests : (string * string * string) list ref = ref []

let client : Machine.client =
  {
    request =
      (fun ~method_name ~path ~body ->
        let body_text =
          match body with Some j -> Json.to_string j | None -> "-"
        in
        requests := !requests @ [ (method_name, path, body_text) ];
        match !script with
        | [] -> Error (Machine.plain_error "script exhausted")
        | outcome :: rest ->
            script := rest;
            outcome);
  }

let set_script outcomes =
  script := outcomes;
  requests := []

let print_requests () =
  List.iter
    (fun (m, p, b) -> Printf.printf "req(%s,%s,%s)\n" m (esc p) (esc b))
    !requests

let ok status body : outcome = Ok (status, body)

let client_list () =
  set_script
    [
      ok 200
        {|{"data":[{"id":"alpha","status":{"type":"offline"}},{"id":"beta","status":{"type":"online","os":"linux","arch":"x64"}},{"id":"bad","status":{"type":"x"}}]}|};
    ];
  (match Machine.list client with
   | Ok machines ->
       Printf.printf "cl-ok=[%s]\n"
         (String.concat ";" (List.map info machines))
   | Error e -> line "cl-ok" (err e));
  print_requests ();
  set_script [ ok 200 {|{"data":{"not":"array"}}|} ];
  (match Machine.list client with
   | Ok _ -> line "cl-nonarray" "ok"
   | Error e -> line "cl-nonarray" (err e));
  set_script [ ok 200 "junk" ];
  (match Machine.list client with
   | Ok _ -> line "cl-junk" "ok"
   | Error e -> line "cl-junk" (err e));
  set_script [ ok 500 {|{"_tag":"BoomError","message":"kaput"}|} ];
  (match Machine.list client with
   | Ok _ -> line "cl-500" "ok"
   | Error e -> line "cl-500" (err e));
  set_script [ Error (Machine.plain_error "conn refused") ];
  (match Machine.list client with
   | Ok _ -> line "cl-transport" "ok"
   | Error e -> line "cl-transport" (err e));
  set_script [ ok 204 "" ];
  (match Machine.list client with
   | Ok _ -> line "cl-204" "ok"
   | Error e -> line "cl-204" (err e));
  set_script [];
  match Machine.list client with
  | Ok _ -> line "cl-exhausted" "ok"
  | Error e -> line "cl-exhausted" (err e)

let client_urls () =
  set_script [ ok 200 {|{"urls":["http://a",42,"https://b",null]}|} ];
  (match Machine.info_urls client with
   | Ok urls ->
       Printf.printf "cu-ok=[%s]\n" (String.concat ";" (List.map esc urls))
   | Error e -> line "cu-ok" (err e));
  print_requests ();
  set_script [ ok 200 {|{}|} ];
  (match Machine.info_urls client with
   | Ok urls -> line "cu-none" (string_of_int (List.length urls))
   | Error e -> line "cu-none" (err e));
  set_script [ ok 200 "junk" ];
  (match Machine.info_urls client with
   | Ok _ -> line "cu-junk" "ok"
   | Error e -> line "cu-junk" (err e));
  set_script [ ok 404 {|{"message":"no info"}|} ];
  match Machine.info_urls client with
  | Ok _ -> line "cu-404" "ok"
  | Error e -> line "cu-404" (err e)

let client_add () =
  let reach = [ Machine.Url "https://h:1"; Machine.Iroh ] in
  set_script
    [
      ok 200
        {|{"data":{"name":"alpha","join":"join-1","expires":1893456000000,"reach":[{"type":"iroh"}]}}|};
    ];
  (match Machine.add client ~name:"alpha" ~reach ~replace:true with
   | Ok inv -> line "ca-ok" (invite inv)
   | Error e -> line "ca-ok" (err e));
  print_requests ();
  set_script [ ok 200 {|{"data":{"name":"alpha"}}|} ];
  (match Machine.add client ~name:"a\"b" ~reach ~replace:false with
   | Ok inv -> line "ca-bad" (invite inv)
   | Error e -> line "ca-bad" (err e));
  print_requests ();
  set_script
    [ ok 409 {|{"_tag":"ConflictError","message":"exists","resource":"alpha"}|} ];
  match Machine.add client ~name:"alpha" ~reach ~replace:false with
  | Ok inv -> line "ca-409" (invite inv)
  | Error e -> line "ca-409" (err e)

let client_remove_update () =
  set_script [ ok 200 {|{"data":{}}|} ];
  (match Machine.remove client ~name:"alpha" with
   | Ok () -> line "crm-ok" "ok"
   | Error e -> line "crm-ok" (err e));
  print_requests ();
  set_script [ ok 404 {|{"_tag":"MachineNotFoundError","machine":"a b"}|} ];
  (match Machine.remove client ~name:"a b" with
   | Ok () -> line "crm-404" "ok"
   | Error e -> line "crm-404" (err e));
  print_requests ();
  set_script
    [
      ok 200
        {|{"data":{"machine":"alpha","version":"2.0","state":"draining","runningProcesses":1}}|};
    ];
  (match Machine.update client ~name:"alpha" ~version:(Some "2.0") ~force:true with
   | Ok res -> line "cup-ok" (upd res)
   | Error e -> line "cup-ok" (err e));
  print_requests ();
  set_script
    [ ok 200 {|{"data":{"machine":"alpha","version":"2.0","state":"up-to-date"}}|} ];
  (match Machine.update client ~name:"alpha" ~version:None ~force:false with
   | Ok res -> line "cup-drain" (upd res)
   | Error e -> line "cup-drain" (err e));
  print_requests ()

let list_body infos = "{\"data\":[" ^ infos ^ "]}"

let out_lines : string list ref = ref []

let sleeps : int list ref = ref []

let output : Machine.output =
  {
    stdout = (fun s -> out_lines := !out_lines @ [ "out:" ^ esc s ]);
    stderr = (fun s -> out_lines := !out_lines @ [ "err:" ^ esc s ]);
  }

let sleep ms = sleeps := !sleeps @ [ ms ]

let print_lines () = List.iter print_endline !out_lines

let print_sleeps () =
  Printf.printf "sleeps=[%s]\n"
    (String.concat "," (List.map string_of_int !sleeps))

let bool_text b = if b then "true" else "false"

let reconnect () =
  out_lines := [];
  sleeps := [];
  set_script
    [ ok 200 (list_body {|{"id":"alpha","status":{"type":"online","version":"2.0"}}|}) ];
  (match
     Machine.reconnect client ~pending:[ ("alpha", "2.0") ] ~output
       ~interval_ms:2000 ~attempts:45 ~sleep
   with
   | Ok failed ->
       line "rc-immediate" "ok=true";
       line "rc-immediate-failed" (bool_text failed)
   | Error e -> line "rc-immediate" (err e));
  print_lines ();
  print_sleeps ();
  out_lines := [];
  sleeps := [];
  set_script
    [
      ok 200 (list_body {|{"id":"alpha","status":{"type":"offline"}}|});
      ok 200 (list_body {|{"id":"alpha","status":{"type":"online","version":"1.0"}}|});
      ok 200 (list_body {|{"id":"alpha","status":{"type":"online","version":"2.0"}}|});
    ];
  (match
     Machine.reconnect client ~pending:[ ("alpha", "2.0") ] ~output
       ~interval_ms:2000 ~attempts:45 ~sleep
   with
   | Ok failed -> line "rc-third-failed" (bool_text failed)
   | Error e -> line "rc-third-failed" (err e));
  print_lines ();
  print_sleeps ();
  out_lines := [];
  sleeps := [];
  set_script
    [
      ok 200
        (list_body
           {|{"id":"alpha","status":{"type":"incompatible","reason":{"type":"protocol-error"}}}|});
    ];
  (match
     Machine.reconnect client ~pending:[ ("alpha", "2.0") ] ~output
       ~interval_ms:2000 ~attempts:45 ~sleep
   with
   | Ok failed -> line "rc-inc-failed" (bool_text failed)
   | Error e -> line "rc-inc-failed" (err e));
  print_lines ();
  print_sleeps ();
  out_lines := [];
  sleeps := [];
  set_script
    [
      ok 200 (list_body {|{"id":"alpha","status":{"type":"online","version":"1.0"}}|});
      ok 200 (list_body {|{"id":"alpha","status":{"type":"online","version":"1.0"}}|});
      ok 200 (list_body {|{"id":"alpha","status":{"type":"online","version":"1.0"}}|});
    ];
  (match
     Machine.reconnect client ~pending:[ ("alpha", "2.0") ] ~output
       ~interval_ms:2000 ~attempts:3 ~sleep
   with
   | Ok failed -> line "rc-timeout-failed" (bool_text failed)
   | Error e -> line "rc-timeout-failed" (err e));
  print_lines ();
  print_sleeps ();
  out_lines := [];
  sleeps := [];
  set_script
    [
      ok 200 (list_body {|{"id":"beta","status":{"type":"offline"}}|});
      ok 200 (list_body {|{"id":"beta","status":{"type":"offline"}}|});
    ];
  (match
     Machine.reconnect client ~pending:[ ("alpha", "2.0") ] ~output
       ~interval_ms:1500 ~attempts:2 ~sleep
   with
   | Ok _ -> ()
   | Error e -> line "rc-unseen" (err e));
  print_lines ();
  print_sleeps ();
  out_lines := [];
  sleeps := [];
  set_script
    [
      ok 200 (list_body {|{"id":"alpha","status":{"type":"offline"}}|});
      Error (Machine.plain_error "net down");
    ];
  (match
     Machine.reconnect client ~pending:[ ("alpha", "2.0") ] ~output
       ~interval_ms:2000 ~attempts:45 ~sleep
   with
   | Ok _ -> line "rc-err" "ok"
   | Error e -> line "rc-err" (err e));
  print_lines ();
  print_sleeps ();
  out_lines := [];
  sleeps := [];
  set_script
    [
      ok 200
        (list_body
           {|{"id":"alpha","status":{"type":"online","version":"2.0"}},{"id":"beta","status":{"type":"unpaired"}}|});
      ok 200
        (list_body
           {|{"id":"alpha","status":{"type":"online","version":"2.0"}},{"id":"beta","status":{"type":"unpaired"}}|});
    ];
  (match
     Machine.reconnect client
       ~pending:[ ("alpha", "2.0"); ("beta", "3.0") ]
       ~output ~interval_ms:1000 ~attempts:2 ~sleep
   with
   | Ok failed -> line "rc-two-failed" (bool_text failed)
   | Error e -> line "rc-two-failed" (err e));
  print_lines ();
  print_sleeps ()

let run_update () =
  out_lines := [];
  sleeps := [];
  set_script [];
  (match
     Machine.run_update client ~name:(Some "alpha") ~all:true ~version:None
       ~force:false ~wait:false ~output ()
   with
   | Ok _ -> line "ru-both" "ok"
   | Error e -> line "ru-both" (err e));
  (match
     Machine.run_update client ~name:None ~all:false ~version:None ~force:false
       ~wait:false ~output ()
   with
   | Ok _ -> line "ru-neither" "ok"
   | Error e -> line "ru-neither" (err e));
  out_lines := [];
  set_script
    [
      ok 200
        (list_body
           {|{"id":"alpha","status":{"type":"online","version":"1.0"}},{"id":"beta","status":{"type":"offline"}},{"id":"gamma","status":{"type":"incompatible","reason":{"type":"protocol-mismatch","worker":3,"server":5}}},{"id":"delta","status":{"type":"online","version":"1.0"}}|});
      ok 200
        {|{"data":{"machine":"alpha","version":"2.0","state":"draining","runningProcesses":1,"activeForwards":0}}|};
      ok 409 {|{"_tag":"ConflictError","message":"delta busy"}|};
    ];
  (match
     Machine.run_update client ~name:None ~all:true ~version:(Some "2.0")
       ~force:false ~wait:false ~output ()
   with
   | Ok failed -> line "ru-all-failed" (bool_text failed)
   | Error e -> line "ru-all-failed" (err e));
  print_lines ();
  print_requests ();
  out_lines := [];
  set_script [ ok 200 (list_body {|{"id":"beta","status":{"type":"offline"}}|}) ];
  (match
     Machine.run_update client ~name:None ~all:true ~version:None ~force:false
       ~wait:false ~output ()
   with
   | Ok failed -> line "ru-none-failed" (bool_text failed)
   | Error e -> line "ru-none-failed" (err e));
  print_lines ();
  out_lines := [];
  sleeps := [];
  set_script
    [ ok 200 {|{"data":{"machine":"alpha","version":"2.0","state":"up-to-date"}}|} ];
  (match
     Machine.run_update client ~name:(Some "alpha") ~all:false ~version:None
       ~force:false ~wait:true ~output ~interval_ms:2000 ~attempts:45 ~sleep ()
   with
   | Ok failed -> line "ru-uptodate-failed" (bool_text failed)
   | Error e -> line "ru-uptodate-failed" (err e));
  print_lines ();
  print_sleeps ();
  print_requests ();
  out_lines := [];
  sleeps := [];
  set_script
    [
      ok 200 {|{"data":{"machine":"alpha","version":"2.0","state":"restarting"}}|};
      ok 200 (list_body {|{"id":"alpha","status":{"type":"offline"}}|});
      ok 200 (list_body {|{"id":"alpha","status":{"type":"online","version":"2.0"}}|});
    ];
  (match
     Machine.run_update client ~name:(Some "alpha") ~all:false
       ~version:(Some "2.0") ~force:true ~wait:true ~output ~interval_ms:2000
       ~attempts:45 ~sleep ()
   with
   | Ok failed -> line "ru-wait-failed" (bool_text failed)
   | Error e -> line "ru-wait-failed" (err e));
  print_lines ();
  print_sleeps ();
  print_requests ();
  out_lines := [];
  set_script
    [ ok 400 {|{"_tag":"InvalidRequestError","message":"x","kind":"invalid_name"}|} ];
  (match
     Machine.run_update client ~name:(Some "Bad") ~all:false ~version:None
       ~force:false ~wait:false ~output ()
   with
   | Ok failed -> line "ru-invname-failed" (bool_text failed)
   | Error e -> line "ru-invname-failed" (err e));
  print_lines ();
  out_lines := [];
  set_script [ Error (Machine.plain_error "net down") ];
  (match
     Machine.run_update client ~name:None ~all:true ~version:None ~force:false
       ~wait:false ~output ()
   with
   | Ok _ -> line "ru-listerr" "ok"
   | Error e -> line "ru-listerr" (err e));
  out_lines := [];
  set_script
    [
      ok 200 {|{"data":{"machine":"alpha","version":"2.0","state":"downloading"}}|};
      Error (Machine.plain_error "net down");
    ];
  (match
     Machine.run_update client ~name:(Some "alpha") ~all:false ~version:None
       ~force:false ~wait:true ~output ~interval_ms:2000 ~attempts:45 ~sleep ()
   with
   | Ok _ -> line "ru-recerr" "ok"
   | Error e -> line "ru-recerr" (err e));
  print_lines ()

let http () =
  let endpoint : Service.endpoint =
    { url = "http://localhost:4096///"; password = Some "pw" }
  in
  let client = Machine.http_client ~endpoint in
  Http_engine.calls := [];
  Http_engine.script :=
    [
      Ok
        {
          Http_engine.raw = "HTTP/1.1 200 OK\r\n\r\n{\"data\":[]}";
          stderr = "";
          status = Unix.WEXITED 0;
        };
    ];
  let result =
    client.request ~method_name:"POST" ~path:"/api/experimental/machine"
      ~body:(Some (Json.Object []))
  in
  (match !Http_engine.calls with
   | [ call ] ->
       line "hp-url" (esc call.url);
       Printf.printf "hp-headers=[%s]\n"
         (String.concat ";"
            (List.map (fun (n, v) -> n ^ "=" ^ v) call.headers));
       line "hp-body" (esc (Option.value call.body ~default:"-"));
       Printf.printf "hp-argv=[%s]\n" (String.concat " " call.argv)
   | _ -> line "hp-url" "nocall");
  let endpoint2 : Service.endpoint = { url = "https://h"; password = None } in
  let client2 = Machine.http_client ~endpoint:endpoint2 in
  Http_engine.calls := [];
  Http_engine.script :=
    [
      Ok
        {
          Http_engine.raw = "HTTP/1.1 200 OK\r\n\r\n{}";
          stderr = "";
          status = Unix.WEXITED 0;
        };
    ];
  ignore
    (client2.request ~method_name:"GET" ~path:"/api/info" ~body:None);
  (match !Http_engine.calls with
   | [ call ] ->
       line "hp2-url" (esc call.url);
       line "hp2-nheaders" (string_of_int (List.length call.headers));
       line "hp2-body" (esc (Option.value call.body ~default:"-"))
   | _ -> line "hp2-url" "nocall");
  line "b64-a" (esc (Service.base64_encode "opencode:a"));
  line "b64-ab" (esc (Service.base64_encode "opencode:ab"));
  line "b64-abc" (esc (Service.base64_encode "opencode:abc"));
  line "b64-empty" (esc (Service.base64_encode ""));
  Http_engine.script := [ Error "dns failed" ];
  (match
     client.request ~method_name:"GET" ~path:"/api/info" ~body:None
   with
   | Ok _ -> line "hm-transport" "ok"
   | Error e -> line "hm-transport" (err e));
  (match result with
   | Ok (code, body) -> line "hm-ok" (Printf.sprintf "%d,%s" code (esc body))
   | Error e -> line "hm-ok" (err e));
  Http_engine.script :=
    [ Ok { Http_engine.raw = "garbage"; stderr = ""; status = Unix.WEXITED 0 } ];
  (match
     client.request ~method_name:"GET" ~path:"/api/info" ~body:None
   with
   | Ok _ -> line "hm-garbage" "ok"
   | Error e -> line "hm-garbage" (err e));
  Http_engine.script :=
    [
      Ok
        {
          Http_engine.raw = "";
          stderr = "  curl: (7) Failed to connect\n";
          status = Unix.WEXITED 7;
        };
    ];
  (match
     client.request ~method_name:"GET" ~path:"/api/info" ~body:None
   with
   | Ok _ -> line "hm-exit7" "ok"
   | Error e -> line "hm-exit7" (err e));
  Http_engine.script :=
    [ Ok { Http_engine.raw = ""; stderr = " \n"; status = Unix.WEXITED 7 } ];
  (match
     client.request ~method_name:"GET" ~path:"/api/info" ~body:None
   with
   | Ok _ -> line "hm-exit7-blank" "ok"
   | Error e -> line "hm-exit7-blank" (err e));
  Http_engine.script :=
    [ Ok { Http_engine.raw = ""; stderr = ""; status = Unix.WSIGNALED 9 } ];
  (match
     client.request ~method_name:"GET" ~path:"/api/info" ~body:None
   with
   | Ok _ -> line "hm-signaled" "ok"
   | Error e -> line "hm-signaled" (err e));
  Http_engine.script :=
    [ Ok { Http_engine.raw = ""; stderr = ""; status = Unix.WSTOPPED 19 } ];
  match client.request ~method_name:"GET" ~path:"/api/info" ~body:None with
  | Ok _ -> line "hm-stopped" "ok"
  | Error e -> line "hm-stopped" (err e)

let () =
  decode_status ();
  decode_info ();
  decode_invite ();
  decode_update ();
  decode_error ();
  format_details ();
  format_list ();
  format_expiry ();
  url_hostname ();
  format_add ();
  format_error ();
  format_update ();
  machine_reach ();
  percent_encode ();
  split_response ();
  client_list ();
  client_urls ();
  client_add ();
  client_remove_update ();
  reconnect ();
  run_update ();
  http ()
